#include "okx_ws_input.h"
#include "okx_adapter.h"
#include "parsing/fast_parser.h"
#include "parsing/simdjson_helpers.h"
#include "orderbook/orderbook_checksum.h"
#include "utilities/padded_buffer.h"
#include "utils/logger.h"
#include "utils/timer.h"

#include <atomic>
#include <utility>

using namespace simdjson;

namespace adapter {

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

        static thread_local PaddedJsonBuffer ws_buf;
        auto padded = ws_buf.prepare(msg);
        auto& parser = fast_json::get_parser();
        ondemand::document doc;
        if (parser.iterate(padded).get(doc)) [[unlikely]] return;

        ondemand::object obj;
        if (doc.get_object().get(obj)) [[unlikely]] return;

        // Check for event/op (subscription response)
        auto event_field = obj.find_field_unordered("event");
        if (!event_field.error()) [[unlikely]] {
            std::string_view event = sj::od_get_string(event_field);
            if (event == "subscribe" || event == "error") [[unlikely]] {
                std::string_view channel_sv;
                std::string_view inst_sv;
                auto arg_field = obj.find_field_unordered("arg");
                if (!arg_field.error()) {
                    ondemand::object arg_obj;
                    if (!arg_field.get_object().get(arg_obj)) {
                        channel_sv = sj::od_get_string(arg_obj.find_field_unordered("channel"));
                        inst_sv = sj::od_get_string(arg_obj.find_field_unordered("instId"));
                    }
                }
                if (event == "subscribe") {
                    log_event("okx", "sub_ack", "chan=%.*s inst=%.*s",
                              (int)channel_sv.size(), channel_sv.data(),
                              (int)inst_sv.size(), inst_sv.data());
                } else {
                    std::string_view code_sv = sj::od_get_string(obj.find_field_unordered("code"));
                    std::string_view msg_sv = sj::od_get_string(obj.find_field_unordered("msg"));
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

        std::string_view channel;
        std::string_view inst_id;
        auto arg_field = obj.find_field_unordered("arg");
        if (arg_field.error()) [[unlikely]] return;
        ondemand::object arg_obj;
        if (arg_field.get_object().get(arg_obj)) [[unlikely]] return;
        channel = sj::od_get_string(arg_obj.find_field_unordered("channel"));
        inst_id = sj::od_get_string(arg_obj.find_field_unordered("instId"));
        if (channel.empty() || inst_id.empty()) [[unlikely]] return;

        const auto* entry = adapter.state_.sym_cache.lookup(inst_id);

        auto data_field = obj.find_field_unordered("data");
        if (data_field.error()) [[unlikely]] return;
        ondemand::array data_items;
        if (data_field.get_array().get(data_items)) [[unlikely]] {
            log_bad_payload_once(msg);
            return;
        }

    // BBO-TBT (10ms tick-by-tick best bid/offer)
    // Format: {"asks": [["price","qty","0","count"]], "bids": [["price","qty","0","count"]], "ts": "..."}
    if (channel == "bbo-tbt" && adapter.state_.cb_quote) [[likely]] {
        for (auto item : data_items) {
            ondemand::object item_obj;
            if (item.get_object().get(item_obj)) [[unlikely]] {
                log_bad_payload_once(msg);
                continue;
            }
            venue_quote_t quote{};
            adapter.init_quote(quote, inst_id, entry);
            quote.source = VENUE_QUOTE_SOURCE_WS;
            uint64_t ts_ms = 0;
            auto ts_field = item_obj.find_field_unordered("ts");
            if (!ts_field.error()) {
                ts_ms = sj::od_get_uint64(ts_field.value_unsafe());
            }

            // Parse bids array: [["price", "qty", "deprecated", "numOrders"]]
            auto bids_result = item_obj.find_field_unordered("bids");
            if (!bids_result.error()) [[likely]] {
                auto bids_arr = bids_result.get_array();
                if (!bids_arr.error()) {
                    for (auto lvl : bids_arr.value_unsafe()) {
                        auto lvl_arr = lvl.get_array();
                        if (lvl_arr.error()) [[unlikely]] continue;
                        auto [px, qty] = sj::parse_level_od(lvl_arr.value_unsafe());
                        quote.bid = px;
                        quote.bid_size = qty;
                        break;  // Only need first (best) level
                    }
                } else {
                    log_bad_payload_once(msg);
                }
            }

            // Parse asks array
            auto asks_result = item_obj.find_field_unordered("asks");
            if (!asks_result.error()) [[likely]] {
                auto asks_arr = asks_result.get_array();
                if (!asks_arr.error()) {
                    for (auto lvl : asks_arr.value_unsafe()) {
                        auto lvl_arr = lvl.get_array();
                        if (lvl_arr.error()) [[unlikely]] continue;
                        auto [px, qty] = sj::parse_level_od(lvl_arr.value_unsafe());
                        quote.ask = px;
                        quote.ask_size = qty;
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
        }
    }
    // Trades
    else if (channel == "trades" && adapter.state_.cb_trade) [[likely]] {
        for (auto item : data_items) {
            ondemand::object item_obj;
            if (item.get_object().get(item_obj)) [[unlikely]] {
                log_bad_payload_once(msg);
                continue;
            }
            venue_trade_t trade{};
            adapter.init_trade(trade, inst_id, entry);
            auto px_field = item_obj.find_field_unordered("px");
            if (!px_field.error()) {
                trade.price = sj::od_get_double(px_field.value_unsafe());
            }
            auto sz_field = item_obj.find_field_unordered("sz");
            if (!sz_field.error()) {
                trade.size = sj::od_get_double(sz_field.value_unsafe());
            }
            std::string_view side_sv = sj::od_get_string(item_obj.find_field_unordered("side"));
            trade.is_buy = (side_sv == "buy") ? 1 : 0;
            trade.ts_local = tsc_cycles();
            adapter.state_.cb_trade(&trade, adapter.state_.cb_trade_user);
        }
    }
    // Books (400 levels, incremental) - also handles books5/l2-tbt channels
    else if (channel == "books" || channel == "books5" ||
             channel == "books-l2-tbt" || channel == "books50-l2-tbt") {
        // HOT PATH: Use string_view directly (transparent hash lookup, no allocation)
        venue_quote_t quote{};
        bool emit_quote = false;
        bool need_resync = false;

        // Check action field for incremental updates
        std::string_view action = sj::od_get_string(obj.find_field_unordered("action"));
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

            // Apply updates using double-buffer write
            auto& back = book.begin_write();
            if (is_snapshot) [[unlikely]] {
                back.clear();
            }

            uint64_t last_seq_id = back.update_id;
            for (auto item : data_items) {
                ondemand::object item_obj;
                if (item.get_object().get(item_obj)) [[unlikely]] {
                    log_bad_payload_once(msg);
                    continue;
                }

                int64_t prev_seq = 0;
                bool have_prev = false;
                auto prev_field = item_obj.find_field_unordered("prevSeqId");
                if (!prev_field.error()) {
                    prev_seq = sj::od_get_int64(prev_field.value_unsafe());
                    have_prev = true;
                }
                uint64_t seq_id = 0;
                bool have_seq = false;
                auto seq_field = item_obj.find_field_unordered("seqId");
                if (!seq_field.error()) {
                    seq_id = sj::od_get_uint64(seq_field.value_unsafe());
                    have_seq = true;
                }
                bool item_snapshot = is_snapshot || (have_prev && prev_seq < 0);
                if (force_snapshot) item_snapshot = true;

                auto ts_field = item_obj.find_field_unordered("ts");
                if (!ts_field.error()) {
                    ts_ms = sj::od_get_uint64(ts_field.value_unsafe());
                }

                if (have_seq && have_prev && seq_id < static_cast<uint64_t>(prev_seq)) {
                    need_resync = true;
                    break;
                }

                auto bids_field = item_obj.find_field_unordered("bids");
                auto asks_field = item_obj.find_field_unordered("asks");
                bool saw_bid = false;
                bool saw_ask = false;

                ondemand::array bids_arr;
                bool have_bids_arr = false;
                if (!bids_field.error()) {
                    if (!bids_field.get_array().get(bids_arr)) {
                        have_bids_arr = true;
                    } else {
                        log_bad_payload_once(msg);
                    }
                }

                ondemand::array asks_arr;
                bool have_asks_arr = false;
                if (!asks_field.error()) {
                    if (!asks_field.get_array().get(asks_arr)) {
                        have_asks_arr = true;
                    } else {
                        log_bad_payload_once(msg);
                    }
                }

                auto parse_level = [](auto&& lvl) -> std::pair<double, double> {
                    auto lvl_arr = lvl.get_array();
                    if (lvl_arr.error()) {
                        return {0.0, 0.0};
                    }
                    return sj::parse_level_od(lvl_arr.value_unsafe());
                };

                if (item_snapshot && is_snapshot) [[unlikely]] {
                    if (have_bids_arr && have_asks_arr) {
                        back.load_sorted_snapshot(bids_arr, asks_arr, parse_level);
                        saw_bid = true;
                        saw_ask = true;
                    } else {
                        if (have_bids_arr) {
                            back.load_sorted_bids(bids_arr, parse_level);
                            saw_bid = true;
                        }
                        if (have_asks_arr) {
                            back.load_sorted_asks(asks_arr, parse_level);
                            saw_ask = true;
                        }
                    }
                } else {
                    if (have_bids_arr) {
                        for (auto lvl : bids_arr) {
                            auto lvl_arr = lvl.get_array();
                            if (lvl_arr.error()) [[unlikely]] continue;
                            auto [px, qty] = sj::parse_level_od(lvl_arr.value_unsafe());
                            back.set_bid(px, qty);
                            saw_bid = true;
                        }
                    }
                    if (have_asks_arr) {
                        for (auto lvl : asks_arr) {
                            auto lvl_arr = lvl.get_array();
                            if (lvl_arr.error()) [[unlikely]] continue;
                            auto [px, qty] = sj::parse_level_od(lvl_arr.value_unsafe());
                            back.set_ask(px, qty);
                            saw_ask = true;
                        }
                    }
                }

                const bool no_update = !(saw_bid || saw_ask);
                if (!item_snapshot && have_prev) {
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

                int64_t checksum_val = 0;
                bool have_checksum = false;
                auto checksum_field = item_obj.find_field_unordered("checksum");
                if (!checksum_field.error()) {
                    checksum_val = sj::od_get_int64(checksum_field.value_unsafe());
                    have_checksum = true;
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
        if (need_resync) {
            // Cold path: only allocate string when c_str() is needed
            adapter.request_book_resync("okx_seq_gap", std::string(inst_id).c_str());
        } else if (emit_quote) [[likely]] {
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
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
