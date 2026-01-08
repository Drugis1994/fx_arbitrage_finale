#include "gateio_ws_input.h"
#include "gateio_adapter.h"
#include "parsing/fast_parser.h"
#include "utils/timer.h"

#include <simdjson.h>

using namespace simdjson;

namespace adapter {

void GateioWsIn::handle_message(GateioAdapter& adapter, std::string_view msg) {
    adapter.record_activity();
    const uint64_t now_cycles = tsc_cycles();

    adapter.emit_ws_message(msg);

    auto& parser = fast_json::get_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    auto doc_result = parser.iterate(buf, msg.size(), ws_buf.capacity());
    if (doc_result.error()) [[unlikely]] return;
    auto doc = std::move(doc_result).value_unsafe();

    ondemand::object obj;
    if (doc.get_object().get(obj)) [[unlikely]] return;

    auto channel_res = obj["channel"].get_string();
    if (channel_res.error()) [[unlikely]] return;
    std::string_view channel = channel_res.value_unsafe();

    auto event_res = obj["event"].get_string();
    if (event_res.error()) [[unlikely]] return;
    if (event_res.value_unsafe() != "update") [[unlikely]] return;

    auto result_val = obj["result"];
    auto result_obj_res = result_val.get_object();
    if (result_obj_res.error()) [[unlikely]] return;
    auto result = result_obj_res.value_unsafe();

    auto parse_double_val = [](simdjson::ondemand::value v, double* out) -> bool {
        if (!out) return false;
        auto d = v.get_double();
        if (!d.error()) {
            *out = d.value_unsafe();
            return true;
        }
        auto i = v.get_int64();
        if (!i.error()) {
            *out = static_cast<double>(i.value_unsafe());
            return true;
        }
        auto u = v.get_uint64();
        if (!u.error()) {
            *out = static_cast<double>(u.value_unsafe());
            return true;
        }
        auto s = v.get_string();
        if (!s.error()) {
            return fast_parse::parse_double(s.value_unsafe(), *out);
        }
        return false;
    };

    auto parse_double_any = [&](simdjson_result<ondemand::value> v, double* out) -> bool {
        if (v.error()) return false;
        return parse_double_val(v.value_unsafe(), out);
    };

    auto parse_u64_any = [&](simdjson_result<ondemand::value> v, uint64_t* out) -> bool {
        if (v.error() || !out) return false;
        uint64_t tmp = 0;
        auto val = v.value_unsafe();
        if (!val.get_uint64().get(tmp)) {
            *out = tmp;
            return true;
        }
        std::string_view sv;
        if (!val.get_string().get(sv) && fast_parse::parse_uint64(sv, tmp)) {
            *out = tmp;
            return true;
        }
        return false;
    };

    if (channel == "spot.book_ticker" && adapter.state_.cb_quote) [[likely]] {
        // spot.book_ticker format: {"s": "BTC_USDT", "b": "price", "B": "size", "a": "price", "A": "size"}
        std::string_view sym_sv;
        if (result["s"].get_string().get(sym_sv)) [[unlikely]] return;

        const auto* entry = adapter.state_.sym_cache.lookup(sym_sv);
        venue_quote_t quote{};
        adapter.init_quote(quote, sym_sv, entry);
        quote.source = VENUE_QUOTE_SOURCE_WS;
        parse_double_any(result["b"], &quote.bid);
        parse_double_any(result["B"], &quote.bid_size);
        parse_double_any(result["a"], &quote.ask);
        parse_double_any(result["A"], &quote.ask_size);
        quote.ts_local_cycles = now_cycles;
        adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
    }
    else if (channel == "spot.trades" && adapter.state_.cb_trade) [[likely]] {
        std::string_view sym_sv;
        if (result["currency_pair"].get_string().get(sym_sv)) [[unlikely]] return;

        const auto* entry = adapter.state_.sym_cache.lookup(sym_sv);
        venue_trade_t trade{};
        adapter.init_trade(trade, sym_sv, entry);
        parse_double_any(result["price"], &trade.price);
        parse_double_any(result["amount"], &trade.size);
        std::string_view sv;
        if (!result["side"].get_string().get(sv)) trade.is_buy = (sv == "buy") ? 1 : 0;
        trade.ts_local_cycles = now_cycles;
        adapter.state_.cb_trade(&trade, adapter.state_.cb_trade_user);
    }
    else if (channel == "spot.order_book") {
        // spot.order_book format: {"s": "BTC_USDT", "bids": [["price","amt"],...], "asks": [...], "t": ms, "lastUpdateId": id}
        std::string_view sym_sv;
        if (result["s"].get_string().get(sym_sv)) [[unlikely]] return;

        const auto* entry = adapter.state_.sym_cache.lookup(sym_sv);
        // HOT PATH: Use string_view directly (transparent hash lookup, no allocation)

        venue_quote_t quote{};
        bool emit_quote = false;
        bool need_resync = false;
        uint64_t update_id = 0;
        (void)parse_u64_any(result["lastUpdateId"], &update_id);  // Optional field

        // HOT PATH FIX: Minimize mutex scope to only map lookup
        // Uses transparent hash - string_view lookup without allocation
        hft::HftOrderBook* book_ptr = nullptr;
        if (entry) [[likely]] {
            book_ptr = adapter.state_.get_book_fast(entry->instrument_id);
        }
        if (!book_ptr) [[unlikely]] {
            return;
        }
        auto& book = *book_ptr;

        {
            const auto& front = book.front();
            if (update_id > 0 && front.ready && front.update_id > 0 && update_id <= front.update_id) {
                need_resync = true;
            }

            if (need_resync) {
                book.clear();
            } else {
                auto& back = book.begin_write();
                back.clear();

                // Parse bids array: [["price", "amount"], ...]
                auto parse_level = [&](simdjson_result<ondemand::value> lvl, double& px, double& qty) -> bool {
                    if (lvl.error()) return false;
                    auto level_arr_res = lvl.value_unsafe().get_array();
                    if (level_arr_res.error()) return false;
                    auto level_arr = level_arr_res.value_unsafe();
                    auto it = level_arr.begin();
                    if (it == level_arr.end()) return false;
                    if (!parse_double_val(*it, &px)) return false;
                    ++it;
                    if (it == level_arr.end()) return false;
                    if (!parse_double_val(*it, &qty)) return false;
                    return true;
                };

                hft::ob::ScratchBook scratch;
                scratch.reset();

                auto bids_result = result["bids"];
                auto bids_arr = bids_result.get_array();
                if (!bids_arr.error()) [[likely]] {
                    for (auto lvl : bids_arr.value_unsafe()) {
                        double px = 0.0, qty = 0.0;
                        if (!parse_level(lvl, px, qty)) continue;
                        if (qty <= 0.0) continue;
                        if (!scratch.bids.push(px, qty)) {
                            need_resync = true;
                            break;
                        }
                    }
                }

                // Parse asks array
                auto asks_result = result["asks"];
                auto asks_arr = asks_result.get_array();
                if (!asks_arr.error() && !need_resync) [[likely]] {
                    for (auto lvl : asks_arr.value_unsafe()) {
                        double px = 0.0, qty = 0.0;
                        if (!parse_level(lvl, px, qty)) continue;
                        if (qty <= 0.0) continue;
                        if (!scratch.asks.push(px, qty)) {
                            need_resync = true;
                            break;
                        }
                    }
                }

                if (need_resync) {
                    back.clear();
                    back.ready = false;
                    back.update_id = 0;
                    book.end_write();
                    book.mark_gap(now_cycles);
                } else {
                    back.apply_snapshot(scratch);
                    back.ready = (scratch.bids.count > 0 && scratch.asks.count > 0);
                    back.update_id = update_id;
                    book.end_write();
                    book.mark_snapshot(update_id, now_cycles);
                }

                const auto& updated = book.front();
                if (!need_resync && adapter.state_.cb_quote &&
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

        if (need_resync) {
            // Cold path: only allocate string when c_str() is needed
            adapter.request_book_resync("gateio_seq_backwards", std::string(sym_sv).c_str());
        } else if (emit_quote) [[likely]] {
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        }

        if (adapter.state_.cb_depth) [[likely]] {
            venue_depth_t depth{};
            adapter.init_depth(depth, sym_sv, entry);
            depth.is_snapshot = 1;
            depth.update_id = update_id;
            depth.ts_local_cycles = now_cycles;
            adapter.state_.cb_depth(&depth, adapter.state_.cb_depth_user);
        }
    }
}

} // namespace adapter
