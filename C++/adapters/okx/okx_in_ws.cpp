#include "okx_in_ws.h"
#include "okx_adapter.h"
#include "fast_parser.h"
#include "utils/logger.h"
#include "utils/timer.h"

using namespace simdjson;

namespace adapter {

void OkxWsIn::handle_message(OkxAdapter& adapter, std::string_view msg) {
    adapter.record_activity();

    // OKX app-level ping/pong: Server responds with "pong" to client "ping"
    if (msg == "pong") [[unlikely]] {
        return;  // Ignore pong responses
    }

    if (adapter.state_.cb_message) [[unlikely]] {
        std::string msg_copy(msg);
        adapter.state_.cb_message(adapter.state_.venue_id, msg_copy.c_str(), adapter.state_.cb_message_user);
    }

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(msg.data(), msg.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) [[unlikely]] return;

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
            return;
        }
    }

    std::string_view channel, inst_id;
    auto arg = doc["arg"];
    if (arg.error()) [[unlikely]] return;
    if (arg["channel"].get_string().get(channel)) [[unlikely]] return;
    if (arg["instId"].get_string().get(inst_id)) [[unlikely]] return;

    const auto* entry = adapter.state_.sym_cache.lookup(inst_id);

    auto data = doc["data"];
    if (data.error()) [[unlikely]] return;

    // BBO-TBT (10ms tick-by-tick best bid/offer)
    // Format: {"asks": [["price","qty","0","count"]], "bids": [["price","qty","0","count"]], "ts": "..."}
    if (channel == "bbo-tbt" && adapter.state_.cb_quote) [[likely]] {
        for (auto item : data.get_array().value()) {
            venue_quote_t quote{};
            adapter.init_quote(quote, inst_id, entry);

            // Parse bids array: [["price", "qty", "deprecated", "numOrders"]]
            auto bids_result = item["bids"];
            if (!bids_result.error() && bids_result.is_array()) [[likely]] {
                for (auto lvl : bids_result.get_array().value()) {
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
            }

            // Parse asks array
            auto asks_result = item["asks"];
            if (!asks_result.error() && asks_result.is_array()) [[likely]] {
                for (auto lvl : asks_result.get_array().value()) {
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
            }

            quote.ts_local = tsc_cycles();
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        }
    }
    // Trades
    else if (channel == "trades" && adapter.state_.cb_trade) [[likely]] {
        for (auto item : data.get_array().value()) {
            venue_trade_t trade{};
            adapter.init_trade(trade, inst_id, entry);
            std::string_view sv;
            if (!item["px"].get_string().get(sv)) fast_parse::parse_double(sv, trade.price);
            if (!item["sz"].get_string().get(sv)) fast_parse::parse_double(sv, trade.size);
            if (!item["side"].get_string().get(sv)) trade.is_buy = (sv == "buy") ? 1 : 0;
            trade.ts_local = tsc_cycles();
            adapter.state_.cb_trade(&trade, adapter.state_.cb_trade_user);
        }
    }
    // Books (400 levels, incremental) - also handles books5 for backwards compatibility
    else if (channel == "books" || channel == "books5") {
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
        auto action_result = doc["action"];
        if (!action_result.error()) [[likely]] {
            if (action_result.get_string().get(action)) action = std::string_view{};
        }
        bool is_snapshot = (action == "snapshot" || channel == "books5");

        // HOT PATH FIX: Minimize mutex scope to only map lookup (~10ns vs ~200ns)
        // HftOrderBook is lock-free (double-buffer + seqlock), mutex only protects map access
        // Uses transparent hash - string_view lookup without allocation
        hft::HftOrderBook* book_ptr;
        {
            std::lock_guard<std::mutex> lock(adapter.state_.books_mtx);
            book_ptr = &adapter.state_.get_or_create_book(inst_id);
        }
        // Mutex released - rest is lock-free via HftOrderBook's double-buffer
        auto& book = *book_ptr;

        {
            // Check sequence numbers before applying updates
            const auto& front = book.front();
            for (auto item : data.get_array().value()) {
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
                    back.bids.clear();
                    back.asks.clear();
                }

                uint64_t last_seq_id = back.update_id;
                for (auto item : data.get_array().value()) {
                    uint64_t seq_id = 0;
                    int64_t prev_seq = 0;
                    bool have_seq = parse_u64(item["seqId"], &seq_id);
                    bool have_prev = parse_i64(item["prevSeqId"], &prev_seq);
                    bool item_snapshot = is_snapshot || (have_prev && prev_seq < 0);

                    auto bids = item["bids"].get_array();
                    if (!bids.error()) [[likely]] {
                        for (auto lvl : bids.value()) {
                            auto arr = lvl.get_array().value();
                            auto it = arr.begin();
                            double px = 0.0, qty = 0.0;
                            std::string_view sv;
                            if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, px); ++it;
                            if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, qty);
                            if (qty == 0.0) back.bids.erase(px);
                            else back.bids[px] = qty;
                        }
                    }
                    auto asks = item["asks"].get_array();
                    if (!asks.error()) [[likely]] {
                        for (auto lvl : asks.value()) {
                            auto arr = lvl.get_array().value();
                            auto it = arr.begin();
                            double px = 0.0, qty = 0.0;
                            std::string_view sv;
                            if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, px); ++it;
                            if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, qty);
                            if (qty == 0.0) back.asks.erase(px);
                            else back.asks[px] = qty;
                        }
                    }

                    if (item_snapshot) [[unlikely]] {
                        back.ready = true;
                    }
                    if (have_seq) {
                        last_seq_id = seq_id;
                    }
                }
                back.update_id = last_seq_id;
                book.end_write();

                // Read updated book for quote emission
                const auto& updated = book.front();
                if (adapter.state_.cb_quote && updated.ready &&
                    !updated.bids.empty() && !updated.asks.empty()) [[likely]] {
                    adapter.init_quote(quote, inst_id, entry);
                    quote.bid = updated.bids.begin()->first;
                    quote.bid_size = updated.bids.begin()->second;
                    quote.ask = updated.asks.begin()->first;
                    quote.ask_size = updated.asks.begin()->second;
                    quote.ts_local = tsc_cycles();
                    emit_quote = true;
                }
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

} // namespace adapter
