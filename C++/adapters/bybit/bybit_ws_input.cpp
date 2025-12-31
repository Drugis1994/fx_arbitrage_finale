#include "bybit_ws_input.h"
#include "bybit_adapter.h"
#include "parsing/fast_parser.h"
#include "utils/timer.h"

#include <simdjson.h>

using namespace simdjson;

namespace adapter {

void BybitWsIn::handle_message(BybitAdapter& adapter, std::string_view msg) {
    adapter.record_activity();

    if (adapter.state_.cb_message) [[unlikely]] {
        std::string msg_copy(msg);
        adapter.state_.cb_message(adapter.state_.venue_id, msg_copy.c_str(), adapter.state_.cb_message_user);
    }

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
        bool emit_quote = false;
        bool need_resync = false;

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
            std::lock_guard<std::mutex> lock(adapter.state_.books_mtx);
            book_ptr = &adapter.state_.get_or_create_book(sym_sv);
        }
        auto& book = *book_ptr;

        {
            uint64_t update_id = 0;
            bool have_update_id = parse_u64(data_obj["u"], &update_id);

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
                if (is_snapshot) [[unlikely]] { back.clear(); }

                auto b_arr = data_obj["b"].get_array();
                if (!b_arr.error()) [[likely]] {
                    for (auto lvl : b_arr.value_unsafe()) {
                        auto arr = lvl.get_array().value_unsafe();
                        auto it = arr.begin();
                        double px = 0.0, qty = 0.0;
                        fast_parse::parse_double((*it).value_unsafe().get_string().value_unsafe(), px); ++it;
                        fast_parse::parse_double((*it).value_unsafe().get_string().value_unsafe(), qty);
                        // SoA: set_bid handles both insert (qty>0) and erase (qty=0)
                        if (is_snapshot) [[unlikely]] { if (qty > 0.0) back.set_bid(px, qty); }
                        else { back.set_bid(px, qty); }
                    }
                }

                auto a_arr = data_obj["a"].get_array();
                if (!a_arr.error()) [[likely]] {
                    for (auto lvl : a_arr.value_unsafe()) {
                        auto arr = lvl.get_array().value_unsafe();
                        auto it = arr.begin();
                        double px = 0.0, qty = 0.0;
                        fast_parse::parse_double((*it).value_unsafe().get_string().value_unsafe(), px); ++it;
                        fast_parse::parse_double((*it).value_unsafe().get_string().value_unsafe(), qty);
                        // SoA: set_ask handles both insert (qty>0) and erase (qty=0)
                        if (is_snapshot) [[unlikely]] { if (qty > 0.0) back.set_ask(px, qty); }
                        else { back.set_ask(px, qty); }
                    }
                }

                if (is_snapshot) [[unlikely]] back.ready = true;
                if (have_update_id) back.update_id = update_id;
                book.end_write();

                const auto& updated = book.front();
                if (adapter.state_.cb_quote && updated.ready &&
                    !updated.bids_empty() && !updated.asks_empty()) [[likely]] {
                    adapter.init_quote(quote, sym_sv, entry);
                    quote.bid = updated.best_bid();
                    quote.bid_size = updated.best_bid_size();
                    quote.ask = updated.best_ask();
                    quote.ask_size = updated.best_ask_size();
                    quote.ts_local = tsc_cycles();
                    emit_quote = true;
                }
            }
        }

        if (need_resync) {
            // Cold path: only allocate string when c_str() is needed
            adapter.request_book_resync("bybit_seq_gap", std::string(sym_sv).c_str());
        } else if (emit_quote) [[likely]] {
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        }
    }
    // Tickers
    else if (topic.rfind("tickers.", 0) == 0 && adapter.state_.cb_quote) [[likely]] {
        auto data = data_result.get_object();
        if (data.error()) [[unlikely]] return;
        auto data_obj = data.value_unsafe();

        venue_quote_t quote{};
        adapter.init_quote(quote, sym_sv, entry);
        fast_parse::parse_double(data_obj["bid1Price"].get_string().value_unsafe(), quote.bid);
        fast_parse::parse_double(data_obj["bid1Size"].get_string().value_unsafe(), quote.bid_size);
        fast_parse::parse_double(data_obj["ask1Price"].get_string().value_unsafe(), quote.ask);
        fast_parse::parse_double(data_obj["ask1Size"].get_string().value_unsafe(), quote.ask_size);
        quote.ts_local = tsc_cycles();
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
            trade.ts_local = tsc_cycles();
            adapter.state_.cb_trade(&trade, adapter.state_.cb_trade_user);
        }
    }
}

} // namespace adapter
