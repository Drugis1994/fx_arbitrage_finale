#include "gateio_in_ws.h"
#include "gateio_adapter.h"
#include "fast_parser.h"
#include "utils/timer.h"

#include <simdjson.h>

using namespace simdjson;

namespace adapter {

void GateioWsIn::handle_message(GateioAdapter& adapter, std::string_view msg) {
    adapter.record_activity();

    if (adapter.state_.cb_message) [[unlikely]] {
        std::string msg_copy(msg);
        adapter.state_.cb_message(adapter.state_.venue_id, msg_copy.c_str(), adapter.state_.cb_message_user);
    }

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(msg.data(), msg.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) [[unlikely]] return;

    std::string_view channel, event;
    if (doc["channel"].get_string().get(channel)) [[unlikely]] return;
    if (!doc["event"].get_string().get(event) && event != "update") [[unlikely]] return;

    auto result = doc["result"];
    if (result.error()) [[unlikely]] return;

    if (channel == "spot.book_ticker" && adapter.state_.cb_quote) [[likely]] {
        // spot.book_ticker format: {"s": "BTC_USDT", "b": "price", "B": "size", "a": "price", "A": "size"}
        std::string_view sym_sv;
        if (result["s"].get_string().get(sym_sv)) [[unlikely]] return;

        const auto* entry = adapter.state_.sym_cache.lookup(sym_sv);
        venue_quote_t quote{};
        adapter.init_quote(quote, sym_sv, entry);
        std::string_view sv;
        if (!result["b"].get_string().get(sv)) fast_parse::parse_double(sv, quote.bid);
        if (!result["B"].get_string().get(sv)) fast_parse::parse_double(sv, quote.bid_size);
        if (!result["a"].get_string().get(sv)) fast_parse::parse_double(sv, quote.ask);
        if (!result["A"].get_string().get(sv)) fast_parse::parse_double(sv, quote.ask_size);
        quote.ts_local = tsc_cycles();
        adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
    }
    else if (channel == "spot.trades" && adapter.state_.cb_trade) [[likely]] {
        std::string_view sym_sv;
        if (result["currency_pair"].get_string().get(sym_sv)) [[unlikely]] return;

        const auto* entry = adapter.state_.sym_cache.lookup(sym_sv);
        venue_trade_t trade{};
        adapter.init_trade(trade, sym_sv, entry);
        std::string_view sv;
        if (!result["price"].get_string().get(sv)) fast_parse::parse_double(sv, trade.price);
        if (!result["amount"].get_string().get(sv)) fast_parse::parse_double(sv, trade.size);
        if (!result["side"].get_string().get(sv)) trade.is_buy = (sv == "buy") ? 1 : 0;
        trade.ts_local = tsc_cycles();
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
        (void)result["lastUpdateId"].get_uint64().get(update_id);  // Optional field

        // HOT PATH FIX: Minimize mutex scope to only map lookup
        // Uses transparent hash - string_view lookup without allocation
        hft::HftOrderBook* book_ptr;
        {
            std::lock_guard<std::mutex> lock(adapter.state_.books_mtx);
            book_ptr = &adapter.state_.get_or_create_book(sym_sv);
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
                back.bids.clear();
                back.asks.clear();

                // Parse bids array: [["price", "amount"], ...]
                auto bids_result = result["bids"];
                if (!bids_result.error() && bids_result.is_array()) [[likely]] {
                    for (auto lvl : bids_result.get_array().value()) {
                        if (!lvl.is_array()) [[unlikely]] continue;
                        auto level_arr = lvl.get_array().value();
                        if (level_arr.size() < 2) continue;
                        double px = 0.0, qty = 0.0;
                        std::string_view px_sv, qty_sv;
                        auto it = level_arr.begin();
                        if (!(*it).get_string().get(px_sv)) fast_parse::parse_double(px_sv, px);
                        ++it;
                        if (!(*it).get_string().get(qty_sv)) fast_parse::parse_double(qty_sv, qty);
                        if (qty > 0.0) back.bids[px] = qty;
                    }
                }

                // Parse asks array
                auto asks_result = result["asks"];
                if (!asks_result.error() && asks_result.is_array()) [[likely]] {
                    for (auto lvl : asks_result.get_array().value()) {
                        if (!lvl.is_array()) [[unlikely]] continue;
                        auto level_arr = lvl.get_array().value();
                        if (level_arr.size() < 2) continue;
                        double px = 0.0, qty = 0.0;
                        std::string_view px_sv, qty_sv;
                        auto it = level_arr.begin();
                        if (!(*it).get_string().get(px_sv)) fast_parse::parse_double(px_sv, px);
                        ++it;
                        if (!(*it).get_string().get(qty_sv)) fast_parse::parse_double(qty_sv, qty);
                        if (qty > 0.0) back.asks[px] = qty;
                    }
                }

                back.ready = true;
                back.update_id = update_id;
                book.end_write();

                const auto& updated = book.front();
                if (adapter.state_.cb_quote &&
                    !updated.bids.empty() && !updated.asks.empty()) [[likely]] {
                    adapter.init_quote(quote, sym_sv, entry);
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
            adapter.request_book_resync("gateio_seq_backwards", std::string(sym_sv).c_str());
        } else if (emit_quote) [[likely]] {
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        }

        if (adapter.state_.cb_depth) [[likely]] {
            venue_depth_t depth{};
            adapter.init_depth(depth, sym_sv, entry);
            depth.is_snapshot = 1;
            depth.update_id = update_id;
            depth.ts_local = tsc_cycles();
            adapter.state_.cb_depth(&depth, adapter.state_.cb_depth_user);
        }
    }
}

} // namespace adapter
