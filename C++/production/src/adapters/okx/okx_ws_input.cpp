#include "okx_ws_input.h"
#include "okx_adapter.h"
#include "parsing/fast_parser.h"
#include "orderbook/orderbook_checksum.h"
#include "utils/logger.h"
#include "utils/timer.h"

#include <atomic>
#include <utility>

using namespace simdjson;

namespace adapter {

// =============================================================================
// Market Data Diagnostic Helpers (for tracking quote/trade/l2 reception)
// =============================================================================

[[gnu::always_inline]]
inline MdDiag* get_md_diag(CommonState& state, int32_t instrument_id) noexcept {
    if (instrument_id < 0) return nullptr;
    size_t idx = static_cast<size_t>(instrument_id);
    if (idx >= state.md_diag.size()) return nullptr;
    return &state.md_diag[idx];
}

[[gnu::always_inline]]
inline void md_touch_quote(CommonState& state, int32_t instrument_id, uint64_t now_ns) noexcept {
    if (auto* diag = get_md_diag(state, instrument_id)) {
        diag->last_quote_ns.store(now_ns, std::memory_order_relaxed);
        diag->last_invalid_reason.store(static_cast<uint8_t>(MdInvalidReason::None),
                                        std::memory_order_relaxed);
    }
}

[[gnu::always_inline]]
inline void md_touch_l2(CommonState& state, int32_t instrument_id, uint64_t now_ns) noexcept {
    if (auto* diag = get_md_diag(state, instrument_id)) {
        diag->last_l2_ns.store(now_ns, std::memory_order_relaxed);
    }
}

[[gnu::always_inline]]
inline void md_touch_trade(CommonState& state, int32_t instrument_id, uint64_t now_ns) noexcept {
    if (auto* diag = get_md_diag(state, instrument_id)) {
        diag->last_trade_ns.store(now_ns, std::memory_order_relaxed);
    }
}

static void log_bad_payload_once(std::string_view msg) {
    static std::atomic_flag logged = ATOMIC_FLAG_INIT;
    if (!logged.test_and_set()) {
        const size_t len = msg.size() > 1024 ? 1024 : msg.size();
        log_event("okx", "ws_raw", "unexpected payload=%.*s", (int)len, msg.data());
    }
}

void OkxWsIn::handle_message(OkxAdapter& adapter, std::string_view msg) {
    adapter.record_activity();

    try {
        // OKX app-level ping/pong: Server responds with "pong" to client "ping"
        if (msg == "pong") [[unlikely]] {
            adapter.record_app_pong();
            return;  // Ignore pong responses
        }

        if (adapter.state_.cb_message) [[unlikely]] {
            std::string msg_copy(msg);
            adapter.state_.cb_message(adapter.state_.venue_id, msg_copy.c_str(), adapter.state_.cb_message_user);
        }

        auto& parser = fast_json::get_dom_parser();
        auto& ws_buf = fast_json::get_ws_buffer();
        const char* buf = ws_buf.prepare(msg);
        dom::element doc;
        if (parser.parse(buf, msg.size()).get(doc)) [[unlikely]] return;

        dom::object obj;
        if (doc.get_object().get(obj)) [[unlikely]] return;

        // Check for event/op (subscription response)
        std::string_view event;
        auto event_field = obj["event"];
        if (!event_field.error()) [[unlikely]] {
            if (event_field.get_string().get(event)) {
                event = std::string_view{};
            }
            if (event == "subscribe" || event == "error") [[unlikely]] {
                std::string_view channel_sv;
                std::string_view inst_sv;
                auto arg_field = obj["arg"];
                if (!arg_field.error()) {
                    dom::object arg_obj;
                    if (!arg_field.get_object().get(arg_obj)) {
                        auto channel_field = arg_obj["channel"];
                        if (!channel_field.error()) {
                            if (channel_field.get_string().get(channel_sv)) channel_sv = std::string_view{};
                        }
                        auto inst_field = arg_obj["instId"];
                        if (!inst_field.error()) {
                            if (inst_field.get_string().get(inst_sv)) inst_sv = std::string_view{};
                        }
                    }
                }
                if (event == "subscribe") {
                    log_event("okx", "sub_ack", "chan=%.*s inst=%.*s",
                              (int)channel_sv.size(), channel_sv.data(),
                              (int)inst_sv.size(), inst_sv.data());
                } else {
                    std::string_view code_sv;
                    std::string_view msg_sv;
                    auto code_field = obj["code"];
                    if (!code_field.error()) {
                        if (code_field.get_string().get(code_sv)) code_sv = std::string_view{};
                    }
                    auto msg_field = obj["msg"];
                    if (!msg_field.error()) {
                        if (msg_field.get_string().get(msg_sv)) msg_sv = std::string_view{};
                    }
                    log_event("okx", "sub_error", "code=%.*s msg=%.*s chan=%.*s inst=%.*s",
                              (int)code_sv.size(), code_sv.data(),
                              (int)msg_sv.size(), msg_sv.data(),
                              (int)channel_sv.size(), channel_sv.data(),
                              (int)inst_sv.size(), inst_sv.data());
                    if (!channel_sv.empty()) {
                        adapter.handle_subscribe_error(channel_sv, inst_sv);
                    }
                }
                return;
            }
        }

        std::string_view channel, inst_id;
        auto arg_field = obj["arg"];
        if (arg_field.error()) [[unlikely]] return;
        dom::object arg_obj;
        if (arg_field.get_object().get(arg_obj)) [[unlikely]] return;
        auto channel_field = arg_obj["channel"];
        if (channel_field.error()) [[unlikely]] return;
        if (channel_field.get_string().get(channel)) [[unlikely]] return;
        auto inst_field = arg_obj["instId"];
        if (inst_field.error()) [[unlikely]] return;
        if (inst_field.get_string().get(inst_id)) [[unlikely]] return;

        const auto* entry = adapter.state_.sym_cache.lookup(inst_id);

        auto data_field = obj["data"];
        if (data_field.error()) [[unlikely]] return;
        dom::array data_items;
        if (data_field.get_array().get(data_items)) [[unlikely]] {
            log_bad_payload_once(msg);
            return;
        }

    // BBO-TBT (10ms tick-by-tick best bid/offer)
    // Format: {"asks": [["price","qty","0","count"]], "bids": [["price","qty","0","count"]], "ts": "..."}
    if (channel == "bbo-tbt" && adapter.state_.cb_quote) [[likely]] {
        for (auto item : data_items) {
            dom::object item_obj;
            if (item.get_object().get(item_obj)) [[unlikely]] {
                log_bad_payload_once(msg);
                continue;
            }
            venue_quote_t quote{};
            adapter.init_quote(quote, inst_id, entry);
            quote.source = VENUE_QUOTE_SOURCE_WS;
            uint64_t ts_ms = 0;
            {
                auto ts_field = item_obj["ts"];
                if (!ts_field.error()) {
                    auto ts_val = ts_field.value_unsafe();
                    if (!ts_val.get_uint64().get(ts_ms)) {
                        // ok
                    } else {
                        std::string_view sv;
                        if (!ts_val.get_string().get(sv)) {
                            fast_parse::parse_uint64(sv, ts_ms);
                        }
                    }
                }
            }

            // Parse bids array: [["price", "qty", "deprecated", "numOrders"]]
            auto bids_result = item_obj["bids"];
            if (!bids_result.error()) [[likely]] {
                auto bids_arr = bids_result.get_array();
                if (!bids_arr.error()) {
                    for (auto lvl : bids_arr.value()) {
                        if (!lvl.is_array()) [[unlikely]] continue;
                        auto arr = lvl.get_array().value();
                        auto it = arr.begin();
                        if (it != arr.end()) {
                            std::string_view sv;
                            if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, quote.bid);
                            ++it;
                            if (it != arr.end() && !(*it).get_string().get(sv)) fast_parse::parse_double(sv, quote.bid_size);
                        }
                        break;  // Only need first (best) level
                    }
                } else {
                    log_bad_payload_once(msg);
                }
            }

            // Parse asks array
            auto asks_result = item_obj["asks"];
            if (!asks_result.error()) [[likely]] {
                auto asks_arr = asks_result.get_array();
                if (!asks_arr.error()) {
                    for (auto lvl : asks_arr.value()) {
                        if (!lvl.is_array()) [[unlikely]] continue;
                        auto arr = lvl.get_array().value();
                        auto it = arr.begin();
                        if (it != arr.end()) {
                            std::string_view sv;
                            if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, quote.ask);
                            ++it;
                            if (it != arr.end() && !(*it).get_string().get(sv)) fast_parse::parse_double(sv, quote.ask_size);
                        }
                        break;  // Only need first (best) level
                    }
                } else {
                    log_bad_payload_once(msg);
                }
            }

            quote.ts_local = tsc_cycles();
            if (ts_ms > 0) {
                quote.ts_exchange = ts_ms * params::timing::NS_PER_MS;
            }
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
            md_touch_quote(adapter.state_, quote.instrument_id, quote.ts_local);
        }
    }
    // Trades
    else if (channel == "trades" && adapter.state_.cb_trade) [[likely]] {
        for (auto item : data_items) {
            dom::object item_obj;
            if (item.get_object().get(item_obj)) [[unlikely]] {
                log_bad_payload_once(msg);
                continue;
            }
            venue_trade_t trade{};
            adapter.init_trade(trade, inst_id, entry);
            std::string_view sv;
            auto px_field = item_obj["px"];
            if (!px_field.error()) {
                if (!px_field.get_string().get(sv)) fast_parse::parse_double(sv, trade.price);
            }
            auto sz_field = item_obj["sz"];
            if (!sz_field.error()) {
                if (!sz_field.get_string().get(sv)) fast_parse::parse_double(sv, trade.size);
            }
            auto side_field = item_obj["side"];
            if (!side_field.error()) {
                if (!side_field.get_string().get(sv)) trade.is_buy = (sv == "buy") ? 1 : 0;
            }
            trade.ts_local = tsc_cycles();
            adapter.state_.cb_trade(&trade, adapter.state_.cb_trade_user);
            md_touch_trade(adapter.state_, trade.instrument_id, trade.ts_local);
        }
    }
    // Books (400 levels, incremental) - also handles books5/l2-tbt channels
    else if (channel == "books" || channel == "books5" ||
             channel == "books-l2-tbt" || channel == "books50-l2-tbt") {
        // HOT PATH: Use string_view directly (transparent hash lookup, no allocation)
        venue_quote_t quote{};
        bool emit_quote = false;
        bool need_resync = false;

        auto parse_u64 = [](simdjson::dom::element elem, uint64_t* out) -> bool {
            if (!out) return false;
            uint64_t v = 0;
            if (!elem.get_uint64().get(v)) {
                *out = v;
                return true;
            }
            std::string_view sv;
            if (!elem.get_string().get(sv) && fast_parse::parse_uint64(sv, v)) {
                *out = v;
                return true;
            }
            return false;
        };

        auto parse_i64 = [](simdjson::dom::element elem, int64_t* out) -> bool {
            if (!out) return false;
            int64_t v = 0;
            if (!elem.get_int64().get(v)) {
                *out = v;
                return true;
            }
            std::string_view sv;
            if (!elem.get_string().get(sv) && fast_parse::parse_int64(sv, v)) {
                *out = v;
                return true;
            }
            return false;
        };

        // Check action field for incremental updates
        std::string_view action;
        auto action_result = obj["action"];
        if (!action_result.error()) [[likely]] {
            if (action_result.get_string().get(action)) action = std::string_view{};
        }
        const bool force_snapshot = (channel == "books5");
        bool is_snapshot = (action == "snapshot" || force_snapshot);

        // HOT PATH: O(1) book access via instrument_id - NO LOCK, NO HASH
        hft::HftOrderBook* book_ptr = nullptr;
        if (entry) [[likely]] {
            book_ptr = adapter.state_.get_book_fast(entry->instrument_id);
        }
        if (!book_ptr) [[unlikely]] {
            std::lock_guard<std::mutex> lock(adapter.state_.books_mtx);
            book_ptr = &adapter.state_.get_or_create_book(inst_id);
        }
        auto& book = *book_ptr;

        {
            // Check sequence numbers before applying updates
            const auto& front = book.front();
            uint64_t ts_ms = 0;
            for (auto item : data_items) {
                dom::object item_obj;
                if (item.get_object().get(item_obj)) [[unlikely]] {
                    log_bad_payload_once(msg);
                    continue;
                }
                int64_t prev_seq = 0;
                bool have_prev = false;
                auto prev_field = item_obj["prevSeqId"];
                if (!prev_field.error()) {
                    have_prev = parse_i64(prev_field.value_unsafe(), &prev_seq);
                }
                uint64_t seq_id = 0;
                bool have_seq = false;
                auto seq_field = item_obj["seqId"];
                if (!seq_field.error()) {
                    have_seq = parse_u64(seq_field.value_unsafe(), &seq_id);
                }
                bool item_snapshot = is_snapshot || (have_prev && prev_seq < 0);
                if (force_snapshot) item_snapshot = true;
                auto ts_field = item_obj["ts"];
                if (!ts_field.error()) {
                    parse_u64(ts_field.value_unsafe(), &ts_ms);
                }

                if (have_seq && have_prev && seq_id < static_cast<uint64_t>(prev_seq)) {
                    need_resync = true;
                    break;
                }

                if (!item_snapshot && have_prev) {
                    dom::array bids;
                    bool bids_ok = false;
                    auto bids_field = item_obj["bids"];
                    if (!bids_field.error()) {
                        if (!bids_field.get_array().get(bids)) {
                            bids_ok = true;
                        }
                    }
                    dom::array asks;
                    bool asks_ok = false;
                    auto asks_field = item_obj["asks"];
                    if (!asks_field.error()) {
                        if (!asks_field.get_array().get(asks)) {
                            asks_ok = true;
                        }
                    }
                    bool bids_empty = (bids_ok && bids.size() == 0);
                    bool asks_empty = (asks_ok && asks.size() == 0);
                    const bool no_update = bids_empty && asks_empty;

                    if (!front.ready || front.update_id == 0) {
                        need_resync = true;
                        break;
                    }
                    if (static_cast<uint64_t>(prev_seq) != front.update_id) {
                        if (!(have_seq && static_cast<uint64_t>(prev_seq) == seq_id && no_update)) {
                            need_resync = true;
                            break;
                        }
                    }
                }
                if (item_snapshot && have_prev && prev_seq >= 0 && action == "snapshot") {
                    if (front.ready) {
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

                auto parse_level = [](const dom::element& lvl) {
                    auto arr_res = lvl.get_array();
                    if (arr_res.error()) {
                        return std::pair<double, double>{0.0, 0.0};
                    }
                    auto arr = arr_res.value();
                    auto it = arr.begin();
                    double px = 0.0, qty = 0.0;
                    std::string_view sv;
                    if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, px); ++it;
                    if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, qty);
                    return std::pair<double, double>{px, qty};
                };

                auto parse_checksum = [](dom::element elem, int64_t* out) -> bool {
                    if (!out) return false;
                    int64_t v = 0;
                    if (!elem.get_int64().get(v)) {
                        *out = v;
                        return true;
                    }
                    uint64_t u = 0;
                    if (!elem.get_uint64().get(u)) {
                        *out = static_cast<int64_t>(u);
                        return true;
                    }
                    std::string_view sv;
                    if (!elem.get_string().get(sv) && fast_parse::parse_int64(sv, v)) {
                        *out = v;
                        return true;
                    }
                    return false;
                };

                uint64_t last_seq_id = back.update_id;
                for (auto item : data_items) {
                    dom::object item_obj;
                    if (item.get_object().get(item_obj)) [[unlikely]] {
                        log_bad_payload_once(msg);
                        continue;
                    }
                    uint64_t seq_id = 0;
                    int64_t prev_seq = 0;
                    bool have_seq = false;
                    auto seq_field = item_obj["seqId"];
                    if (!seq_field.error()) {
                        have_seq = parse_u64(seq_field.value_unsafe(), &seq_id);
                    }
                    bool have_prev = false;
                    auto prev_field = item_obj["prevSeqId"];
                    if (!prev_field.error()) {
                        have_prev = parse_i64(prev_field.value_unsafe(), &prev_seq);
                    }
                    bool item_snapshot = is_snapshot || (have_prev && prev_seq < 0);
                    if (force_snapshot) item_snapshot = true;

                    int64_t checksum_val = 0;
                    bool have_checksum = false;
                    auto checksum_field = item_obj["checksum"];
                    if (!checksum_field.error()) {
                        have_checksum = parse_checksum(checksum_field.value_unsafe(), &checksum_val);
                    }

                    dom::array bids;
                    bool bids_ok = false;
                    auto bids_field = item_obj["bids"];
                    if (!bids_field.error()) {
                        if (!bids_field.get_array().get(bids)) {
                            bids_ok = true;
                        }
                    }
                    dom::array asks;
                    bool asks_ok = false;
                    auto asks_field = item_obj["asks"];
                    if (!asks_field.error()) {
                        if (!asks_field.get_array().get(asks)) {
                            asks_ok = true;
                        }
                    }
                    bool bids_empty = !bids_ok || bids.size() == 0;
                    bool asks_empty = !asks_ok || asks.size() == 0;
                    const bool no_update = bids_empty && asks_empty;

                    if (item_snapshot && is_snapshot && bids_ok && asks_ok) [[unlikely]] {
                        // Snapshot arrays are sorted; load directly into SoA.
                        back.load_sorted_snapshot(bids, asks, parse_level);
                    } else {
                        if (bids_ok && !bids_empty) [[likely]] {
                            for (auto lvl : bids) {
                                auto [px, qty] = parse_level(lvl);
                                back.set_bid(px, qty);  // SoA: handles qty=0 as erase
                            }
                        }
                        if (asks_ok && !asks_empty) [[likely]] {
                            for (auto lvl : asks) {
                                auto [px, qty] = parse_level(lvl);
                                back.set_ask(px, qty);  // SoA: handles qty=0 as erase
                            }
                        }
                    }

                    if (item_snapshot) [[unlikely]] {
                        back.ready = true;
                    }
                    if (have_seq) {
                        last_seq_id = seq_id;
                    }

                    if (have_checksum && back.ready &&
                        back.bid_count > 0 && back.ask_count > 0) [[unlikely]] {
                        int32_t computed = orderbook_checksum::okx_checksum(back);
                        if (computed != static_cast<int32_t>(checksum_val)) {
                            log_event("okx", "checksum_mismatch",
                                      "inst=%.*s exp=%d got=%d",
                                      (int)inst_id.size(), inst_id.data(),
                                      (int)checksum_val, (int)computed);
                            need_resync = true;
                            break;
                        }
                    }
                }
                if (need_resync) {
                    back.clear();
                    back.ready = false;
                    back.update_id = 0;
                } else {
                    back.update_id = last_seq_id;
                }
                book.end_write();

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
                    quote.ts_local = tsc_cycles();
                    if (ts_ms > 0) {
                        quote.ts_exchange = ts_ms * params::timing::NS_PER_MS;
                    }
                    emit_quote = true;
                }
            }
        }
        if (need_resync) {
            // Cold path: only allocate string when c_str() is needed
            adapter.request_book_resync("okx_seq_gap", std::string(inst_id).c_str());
        } else if (emit_quote) [[likely]] {
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
            md_touch_quote(adapter.state_, quote.instrument_id, quote.ts_local);
            md_touch_l2(adapter.state_, quote.instrument_id, quote.ts_local);
        }
    }
    }
    catch (const std::exception& e) {
        static std::atomic_flag logged = ATOMIC_FLAG_INIT;
        if (!logged.test_and_set()) {
            log_bad_payload_once(msg);
            const size_t len = msg.size() > 512 ? 512 : msg.size();
            log_warn("okx", "ws_parse_exception", "err=%s payload=%.*s",
                     e.what(), (int)len, msg.data());
        }
    } catch (...) {
        static std::atomic_flag logged = ATOMIC_FLAG_INIT;
        if (!logged.test_and_set()) {
            log_bad_payload_once(msg);
            const size_t len = msg.size() > 512 ? 512 : msg.size();
            log_warn("okx", "ws_parse_exception", "err=unknown payload=%.*s",
                     (int)len, msg.data());
        }
    }

}

} // namespace adapter
