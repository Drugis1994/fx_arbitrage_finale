#include "bybit_ws_input.h"
#include "bybit_adapter.h"
#include "parsing/fast_parser.h"
#include "utils/timer.h"

#include <simdjson.h>

using namespace simdjson;

namespace adapter {

void BybitWsIn::handle_message(BybitAdapter& adapter, std::string_view msg) {
    adapter.record_activity();
    const uint64_t now_cycles = tsc_cycles();

    adapter.emit_ws_message(msg);

    auto& parser = fast_json::get_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    auto doc_result = parser.iterate(buf, msg.size(), msg.size() + SIMDJSON_PADDING);
    if (doc_result.error()) [[unlikely]] return;
    auto doc = std::move(doc_result).value_unsafe();

    // Control messages
    auto op_result = doc["op"];
    if (!op_result.error()) [[unlikely]] {
        auto op_str = op_result.get_string();
        if (!op_str.error() && op_str.value_unsafe() == "pong") return;
    }

    auto topic_result = doc["topic"];
    if (topic_result.error()) [[unlikely]] return;
    std::string_view topic = topic_result.get_string().value_unsafe();

    size_t last_dot = topic.rfind('.');
    if (last_dot == std::string_view::npos) [[unlikely]] return;
    std::string_view sym_sv = topic.substr(last_dot + 1);

    const auto* entry = adapter.state_.sym_cache.lookup(sym_sv);

    bool is_snapshot = false;
    auto type_result = doc["type"];
    if (!type_result.error()) {
        auto type_str = type_result.get_string();
        if (!type_str.error()) is_snapshot = (type_str.value_unsafe() == "snapshot");
    }

    auto data_result = doc["data"];
    if (data_result.error()) [[unlikely]] return;

    // Orderbook
    if (topic.rfind("orderbook.", 0) == 0) {
        auto data = data_result.get_object();
        if (data.error()) [[unlikely]] return;
        auto data_obj = data.value_unsafe();

        // HOT PATH: Use string_view directly (transparent hash lookup, no allocation)
        venue_quote_t quote{};
        venue_depth_t depth{};
        bool emit_quote = false;
        bool emit_depth = false;
        bool need_resync = false;
        size_t depth_bids = 0;
        size_t depth_asks = 0;
        uint64_t update_id = 0;
        bool have_update_id = false;

        auto parse_u64 = [](simdjson::ondemand::value v, uint64_t* out) -> bool {
            if (!out) return false;
            uint64_t tmp = 0;
            auto u = v.get_uint64();
            if (!u.error()) {
                *out = u.value_unsafe();
                return true;
            }
            auto s = v.get_string();
            if (!s.error() && fast_parse::parse_uint64(s.value_unsafe(), tmp)) {
                *out = tmp;
                return true;
            }
            return false;
        };

        // HOT PATH: O(1) book access via instrument_id - NO LOCK, NO HASH
        hft::HftOrderBook* book_ptr = nullptr;
        if (entry) [[likely]] {
            book_ptr = adapter.state_.get_book_fast(entry->instrument_id);
        }
        if (!book_ptr) [[unlikely]] {
            return;
        }
        auto& book = *book_ptr;

        {
            have_update_id = parse_u64(data_obj["u"], &update_id);

            // Check sequence numbers from front buffer
            const auto& front = book.front();
            if (!is_snapshot && have_update_id) {
                if (!front.ready || front.update_id == 0) {
                    need_resync = true;
                } else if (update_id <= front.update_id) {
                    need_resync = true;
                } else if (update_id != front.update_id + 1) {
                    need_resync = true;
                }
            }

            if (need_resync) {
                book.clear();
            } else {
                auto& back = book.begin_write();
                if (is_snapshot) [[unlikely]] {
                    back.clear();
                }

                auto parse_level = [](simdjson::simdjson_result<simdjson::ondemand::value> lvl,
                                      double& px, double& qty) -> bool {
                    if (lvl.error()) return false;
                    auto arr = lvl.value_unsafe().get_array();
                    if (arr.error()) return false;
                    auto it = arr.value_unsafe().begin();
                    if (it == arr.value_unsafe().end()) return false;
                    auto px_elem = (*it).value_unsafe(); ++it;
                    if (it == arr.value_unsafe().end()) return false;
                    auto qty_elem = (*it).value_unsafe();
                    auto px_sv = px_elem.get_string();
                    if (px_sv.error()) return false;
                    auto qty_sv = qty_elem.get_string();
                    if (qty_sv.error()) return false;
                    fast_parse::parse_double(px_sv.value_unsafe(), px);
                    fast_parse::parse_double(qty_sv.value_unsafe(), qty);
                    return true;
                };

                hft::ob::ScratchBook scratch;
                scratch.reset();
                bool overflow = false;

                auto b_arr = data_obj["b"].get_array();
                if (!b_arr.error()) [[likely]] {
                    for (auto lvl : b_arr.value_unsafe()) {
                        double px = 0.0, qty = 0.0;
                        if (!parse_level(lvl, px, qty)) continue;
                        if (!scratch.bids.push(px, qty)) {
                            overflow = true;
                            break;
                        }
                    }
                }
                auto a_arr = data_obj["a"].get_array();
                if (!a_arr.error() && !overflow) [[likely]] {
                    for (auto lvl : a_arr.value_unsafe()) {
                        double px = 0.0, qty = 0.0;
                        if (!parse_level(lvl, px, qty)) continue;
                        if (!scratch.asks.push(px, qty)) {
                            overflow = true;
                            break;
                        }
                    }
                }

                if (overflow) {
                    back.clear();
                    back.update_id = 0;
                    back.ready = false;
                    book.end_write();
                    book.mark_gap(now_cycles);
                    need_resync = true;
                } else {
                    if (is_snapshot) [[unlikely]] {
                        back.apply_snapshot(scratch);
                        back.ready = (scratch.bids.count > 0 && scratch.asks.count > 0);
                    } else {
                        back.apply_delta(scratch);
                    }
                    depth_bids = scratch.bids.count;
                    depth_asks = scratch.asks.count;

                    if (have_update_id) back.update_id = update_id;
                    book.end_write();
                    if (is_snapshot) {
                        book.mark_snapshot(have_update_id ? update_id : 0, now_cycles);
                    } else if (have_update_id) {
                        book.mark_delta(update_id, now_cycles);
                    }

                    const auto& updated = book.front();
                    if (adapter.state_.cb_quote && updated.ready &&
                        !updated.bids_empty() && !updated.asks_empty()) [[likely]] {
                        adapter.init_quote(quote, sym_sv, entry);
                        quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
                        quote.bid = updated.best_bid();
                        quote.bid_size = updated.best_bid_size();
                        quote.ask = updated.best_ask();
                        quote.ask_size = updated.best_ask_size();
                        quote.ts_local_cycles = now_cycles;
                        emit_quote = true;
                    }
                }
            }
        }

        if (!need_resync && adapter.state_.cb_depth) [[likely]] {
            adapter.init_depth(depth, sym_sv, entry);
            depth.is_snapshot = is_snapshot ? 1 : 0;
            depth.update_id = have_update_id ? update_id : 0;
            depth.ts_local_cycles = now_cycles;
            depth.n_bids = depth_bids;
            depth.n_asks = depth_asks;
            emit_depth = true;
        }

        if (need_resync) {
            // Cold path: only allocate string when c_str() is needed
            adapter.request_book_resync("bybit_seq_gap", std::string(sym_sv).c_str());
        } else if (emit_quote) [[likely]] {
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        }
        if (emit_depth) {
            adapter.state_.cb_depth(&depth, adapter.state_.cb_depth_user);
        }
    }
    // Tickers
    else if (topic.rfind("tickers.", 0) == 0 && adapter.state_.cb_quote) [[likely]] {
        auto data = data_result.get_object();
        if (data.error()) [[unlikely]] return;
        auto data_obj = data.value_unsafe();

        venue_quote_t quote{};
        adapter.init_quote(quote, sym_sv, entry);
        quote.source = VENUE_QUOTE_SOURCE_WS;
        fast_parse::parse_double(data_obj["bid1Price"].get_string().value_unsafe(), quote.bid);
        fast_parse::parse_double(data_obj["bid1Size"].get_string().value_unsafe(), quote.bid_size);
        fast_parse::parse_double(data_obj["ask1Price"].get_string().value_unsafe(), quote.ask);
        fast_parse::parse_double(data_obj["ask1Size"].get_string().value_unsafe(), quote.ask_size);
        quote.ts_local_cycles = now_cycles;
        adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
    }
    // Trades
    else if (topic.rfind("publicTrade.", 0) == 0 && adapter.state_.cb_trade) [[likely]] {
        auto data_arr = data_result.get_array();
        if (data_arr.error()) [[unlikely]] return;

        for (auto trade_elem : data_arr.value_unsafe()) {
            auto td = trade_elem.get_object().value_unsafe();
            venue_trade_t trade{};
            adapter.init_trade(trade, sym_sv, entry);
            fast_parse::parse_double(td["p"].get_string().value_unsafe(), trade.price);
            fast_parse::parse_double(td["v"].get_string().value_unsafe(), trade.size);
            trade.is_buy = (td["S"].get_string().value_unsafe() == "Buy") ? 1 : 0;
            trade.ts_local_cycles = now_cycles;
            adapter.state_.cb_trade(&trade, adapter.state_.cb_trade_user);
        }
    }
}

} // namespace adapter
