#include "okx_ws_input.h"
#include "okx_adapter.h"
#include "parsing/fast_parser.h"
#include "utils/logger.h"
#include "utils/timer.h"

using namespace simdjson;

namespace adapter {

void OkxWsIn::handle_message(OkxAdapter& adapter, std::string_view msg) {
    adapter.record_activity();
    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        TRACE_ONCE("ws_handle_message", "adapter=okx");
    }
    const uint64_t now_cycles = tsc_cycles();

    // OKX app-level ping/pong: Server responds with "pong" to client "ping"
    if (msg == "pong") [[unlikely]] {
        return;  // Ignore pong responses
    }

    adapter.emit_ws_message(msg);

    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    if (parser.parse(buf, msg.size()).get(doc)) [[unlikely]] return;

    // Check for event/op (subscription response)
    std::string_view event;
    if (!doc["event"].get_string().get(event)) [[unlikely]] {
        if (event == "subscribe" || event == "error") [[unlikely]] {
            std::string_view channel_sv;
            std::string_view inst_sv;
            auto arg = doc["arg"];
            if (!arg.error()) {
                if (arg["channel"].get_string().get(channel_sv)) channel_sv = std::string_view{};
                if (arg["instId"].get_string().get(inst_sv)) inst_sv = std::string_view{};
            }
            if constexpr (params::apps::ENABLE_HOT_LOGGING) {
                if (event == "subscribe") {
                    log_event("okx", "sub_ack", "chan=%.*s inst=%.*s",
                              (int)channel_sv.size(), channel_sv.data(),
                              (int)inst_sv.size(), inst_sv.data());
                } else {
                    std::string_view code_sv;
                    std::string_view msg_sv;
                    if (doc["code"].get_string().get(code_sv)) code_sv = std::string_view{};
                    if (doc["msg"].get_string().get(msg_sv)) msg_sv = std::string_view{};
                    log_event("okx", "sub_error", "code=%.*s msg=%.*s chan=%.*s inst=%.*s",
                              (int)code_sv.size(), code_sv.data(),
                              (int)msg_sv.size(), msg_sv.data(),
                              (int)channel_sv.size(), channel_sv.data(),
                              (int)inst_sv.size(), inst_sv.data());
                }
            }
            return;
        }
    }

    std::string_view channel, inst_id;
    auto arg = doc["arg"];
    if (arg.error()) [[unlikely]] return;
    if (arg["channel"].get_string().get(channel)) [[unlikely]] return;
    if (arg["instId"].get_string().get(inst_id)) [[unlikely]] return;

    const auto* entry = adapter.state_.sym_cache.lookup(inst_id);

    const bool is_bbo = (channel == "bbo-tbt");
    const bool is_trades = (channel == "trades");
    const bool is_books = (channel == "books" || channel == "books5");
    if (!is_bbo && !is_trades && !is_books) [[unlikely]] {
        return;
    }

    auto data = doc["data"];
    if (data.error()) [[unlikely]] return;
    auto data_array = data.get_array();
    if (data_array.error()) [[unlikely]] return;
    auto data_view = data_array.value_unsafe();

    // BBO-TBT (10ms tick-by-tick best bid/offer)
    // Format: {"asks": [["price","qty","0","count"]], "bids": [["price","qty","0","count"]], "ts": "..."}
    if (is_bbo && adapter.state_.cb_quote) [[likely]] {
        for (auto item : data_view) {
            venue_quote_t quote{};
            adapter.init_quote(quote, inst_id, entry);
            quote.source = VENUE_QUOTE_SOURCE_WS;
            // Parse bids array: [["price", "qty", "deprecated", "numOrders"]]
            auto bids_result = item["bids"];
            if (!bids_result.error()) [[likely]] {
                auto bids_arr = bids_result.get_array();
                if (!bids_arr.error()) [[likely]] {
                    for (auto lvl : bids_arr.value_unsafe()) {
                        auto arr_res = lvl.get_array();
                        if (arr_res.error()) [[unlikely]] continue;
                        auto arr = arr_res.value_unsafe();
                        auto it = arr.begin();
                        if (it != arr.end()) {
                            std::string_view sv;
                            if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, quote.bid);
                            ++it;
                            if (it != arr.end() && !(*it).get_string().get(sv)) fast_parse::parse_double(sv, quote.bid_size);
                        }
                        break;  // Only need first (best) level
                    }
                }
            }

            // Parse asks array
            auto asks_result = item["asks"];
            if (!asks_result.error()) [[likely]] {
                auto asks_arr = asks_result.get_array();
                if (!asks_arr.error()) [[likely]] {
                    for (auto lvl : asks_arr.value_unsafe()) {
                        auto arr_res = lvl.get_array();
                        if (arr_res.error()) [[unlikely]] continue;
                        auto arr = arr_res.value_unsafe();
                        auto it = arr.begin();
                        if (it != arr.end()) {
                            std::string_view sv;
                            if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, quote.ask);
                            ++it;
                            if (it != arr.end() && !(*it).get_string().get(sv)) fast_parse::parse_double(sv, quote.ask_size);
                        }
                        break;  // Only need first (best) level
                    }
                }
            }

            if (quote.bid <= 0.0 || quote.ask <= 0.0) continue;
            quote.ts_local_cycles = now_cycles;
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        }
    }
    // Trades
    else if (is_trades && adapter.state_.cb_trade) [[likely]] {
        for (auto item : data_view) {
            venue_trade_t trade{};
            adapter.init_trade(trade, inst_id, entry);
            std::string_view sv;
            if (!item["px"].get_string().get(sv)) fast_parse::parse_double(sv, trade.price);
            if (!item["sz"].get_string().get(sv)) fast_parse::parse_double(sv, trade.size);
            if (!item["side"].get_string().get(sv)) trade.is_buy = (sv == "buy") ? 1 : 0;
            trade.ts_local_cycles = now_cycles;
            adapter.state_.cb_trade(&trade, adapter.state_.cb_trade_user);
        }
    }
    // Books (400 levels, incremental) - also handles books5 for backwards compatibility
    else if (is_books) {
        // HOT PATH: Use string_view directly (transparent hash lookup, no allocation)
        venue_quote_t quote{};
        venue_depth_t depth{};
        bool emit_quote = false;
        bool emit_depth = false;
        bool need_resync = false;
        bool saw_snapshot = false;
        size_t depth_bids = 0;
        size_t depth_asks = 0;
        uint64_t depth_seq_id = 0;

        auto parse_u64 = [](simdjson::simdjson_result<simdjson::dom::element> elem,
                            uint64_t* out) -> bool {
            if (!out) return false;
            if (elem.error()) return false;
            uint64_t v = 0;
            auto value = elem.value_unsafe();
            if (!value.get_uint64().get(v)) {
                *out = v;
                return true;
            }
            std::string_view sv;
            if (!value.get_string().get(sv) && fast_parse::parse_uint64(sv, v)) {
                *out = v;
                return true;
            }
            return false;
        };

        auto parse_i64 = [](simdjson::simdjson_result<simdjson::dom::element> elem,
                            int64_t* out) -> bool {
            if (!out) return false;
            if (elem.error()) return false;
            int64_t v = 0;
            auto value = elem.value_unsafe();
            if (!value.get_int64().get(v)) {
                *out = v;
                return true;
            }
            std::string_view sv;
            if (!value.get_string().get(sv) && fast_parse::parse_int64(sv, v)) {
                *out = v;
                return true;
            }
            return false;
        };

        // Check action field for incremental updates
        std::string_view action;
        auto action_result = doc["action"];
        if (!action_result.error()) [[likely]] {
            if (action_result.get_string().get(action)) action = std::string_view{};
        }
        bool is_snapshot = (action == "snapshot" || channel == "books5");
        if (is_snapshot) {
            saw_snapshot = true;
        }

        // HOT PATH: O(1) book access via instrument_id - NO LOCK, NO HASH
        hft::HftOrderBook* book_ptr = nullptr;
        if (entry) [[likely]] {
            book_ptr = adapter.state_.get_book_fast(entry->instrument_id);
        }
        if (!book_ptr) [[unlikely]] {
            return;
        }
        auto& book = *book_ptr;

        size_t max_levels = adapter.state_.depth_levels > 0
            ? static_cast<size_t>(adapter.state_.depth_levels)
            : params::buffers::DEPTH_LEVELS;
        if (max_levels > params::buffers::ORDERBOOK_CAPACITY) {
            max_levels = params::buffers::ORDERBOOK_CAPACITY;
        }

        {
            // Check sequence numbers before applying updates
            const auto& front = book.front();
            for (auto item : data_view) {
                int64_t prev_seq = 0;
                bool have_prev = parse_i64(item["prevSeqId"], &prev_seq);
                bool item_snapshot = is_snapshot || (have_prev && prev_seq < 0);

                if (!item_snapshot && have_prev) {
                    if (!front.ready || front.update_id == 0 ||
                        static_cast<uint64_t>(prev_seq) != front.update_id) {
                        need_resync = true;
                        break;
                    }
                }
            }

            if (need_resync) {
                book.clear();
            } else {
                // Apply updates using double-buffer write
                auto& back = book.begin_write();

                // Clear book on snapshot
                if (is_snapshot) [[unlikely]] {
                    back.clear();
                }

                uint64_t last_seq_id = back.update_id;
                auto parse_level = [](simdjson::dom::element lvl, double& px, double& qty) -> bool {
                    auto arr_res = lvl.get_array();
                    if (arr_res.error()) return false;
                    auto arr = arr_res.value_unsafe();
                    auto it = arr.begin();
                    if (it == arr.end()) return false;
                    std::string_view sv;
                    if (!(*it).get_string().get(sv)) {
                        fast_parse::parse_double(sv, px);
                    } else {
                        return false;
                    }
                    ++it;
                    if (it == arr.end()) return false;
                    if (!(*it).get_string().get(sv)) {
                        fast_parse::parse_double(sv, qty);
                    } else {
                        return false;
                    }
                    return true;
                };
                bool applied_snapshot = false;
                for (auto item : data_view) {
                    uint64_t seq_id = 0;
                    int64_t prev_seq = 0;
                    bool have_seq = parse_u64(item["seqId"], &seq_id);
                    bool have_prev = parse_i64(item["prevSeqId"], &prev_seq);
                    bool item_snapshot = is_snapshot || (have_prev && prev_seq < 0);
                    if (item_snapshot) {
                        saw_snapshot = true;
                    }

                    hft::ob::ScratchBook scratch;
                    scratch.reset();
                    bool overflow = false;
                    bool cap_levels = item_snapshot;

                    auto bids = item["bids"].get_array();
                    if (!bids.error()) [[likely]] {
                        for (auto lvl : bids.value_unsafe()) {
                            if (scratch.bids.count >= max_levels) {
                                if (cap_levels) break;
                                overflow = true;
                                break;
                            }
                            double px = 0.0, qty = 0.0;
                            if (!parse_level(lvl, px, qty)) continue;
                            if (!scratch.bids.push(px, qty)) {
                                overflow = true;
                                break;
                            }
                        }
                    }
                    auto asks = item["asks"].get_array();
                    if (!asks.error()) [[likely]] {
                        for (auto lvl : asks.value_unsafe()) {
                            if (scratch.asks.count >= max_levels) {
                                if (cap_levels) break;
                                overflow = true;
                                break;
                            }
                            double px = 0.0, qty = 0.0;
                            if (!parse_level(lvl, px, qty)) continue;
                            if (!scratch.asks.push(px, qty)) {
                                overflow = true;
                                break;
                            }
                        }
                    }

                    if (overflow) {
                        need_resync = true;
                        break;
                    }

                    if (item_snapshot) [[unlikely]] {
                        back.apply_snapshot(scratch);
                        back.ready = (scratch.bids.count > 0 && scratch.asks.count > 0);
                        applied_snapshot = true;
                    } else {
                        back.apply_delta(scratch);
                    }
                    depth_bids += scratch.bids.count;
                    depth_asks += scratch.asks.count;
                    if (have_seq) {
                        last_seq_id = seq_id;
                    }
                }
                if (need_resync) {
                    back.clear();
                    back.ready = false;
                    back.update_id = 0;
                    book.end_write();
                    book.mark_gap(now_cycles);
                } else {
                    back.update_id = last_seq_id;
                    depth_seq_id = last_seq_id;
                    book.end_write();
                    if (applied_snapshot) {
                        book.mark_snapshot(last_seq_id, now_cycles);
                    } else if (last_seq_id > 0) {
                        book.mark_delta(last_seq_id, now_cycles);
                    }

                    // Read updated book for quote emission
                    const auto& updated = book.front();
                    if (adapter.state_.cb_quote && updated.ready &&
                        !updated.bids_empty() && !updated.asks_empty()) [[likely]] {
                        adapter.init_quote(quote, inst_id, entry);
                        quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
                        quote.bid = updated.best_bid();
                        quote.bid_size = updated.best_bid_size();
                        quote.ask = updated.best_ask();
                        quote.ask_size = updated.best_ask_size();
                        quote.ts_local_cycles = now_cycles;
                        if (quote.bid > 0.0 && quote.ask > 0.0) {
                            emit_quote = true;
                        }
                    }
                }
            }
        }
        if (!need_resync && adapter.state_.cb_depth) [[likely]] {
            adapter.init_depth(depth, inst_id, entry);
            depth.is_snapshot = saw_snapshot ? 1 : 0;
            depth.update_id = depth_seq_id;
            depth.ts_local_cycles = now_cycles;
            depth.n_bids = depth_bids;
            depth.n_asks = depth_asks;
            emit_depth = true;
        }

        if (need_resync) {
            // Cold path: only allocate string when c_str() is needed
            adapter.request_book_resync("okx_seq_gap", std::string(inst_id).c_str());
        } else if (emit_quote) [[likely]] {
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        }
        if (emit_depth) {
            adapter.state_.cb_depth(&depth, adapter.state_.cb_depth_user);
        }
    }
}

} // namespace adapter
