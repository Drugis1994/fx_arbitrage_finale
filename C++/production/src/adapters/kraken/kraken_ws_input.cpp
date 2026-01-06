#include "kraken_ws_input.h"
#include "kraken_adapter.h"
#include "parsing/fast_parser.h"
#include "utils/logger.h"
#include "utils/timer.h"

#include <simdjson.h>

using namespace simdjson;

namespace adapter {

namespace {

void log_subscription_status(dom::element& doc) {
    std::string_view status_sv;
    std::string_view pair_sv;
    std::string_view name_sv;
    std::string_view error_sv;

    auto status = doc["status"];
    if (!status.error() && status.is_string()) {
        status_sv = status.get_string().value();
    }
    auto pair = doc["pair"];
    if (!pair.error() && pair.is_string()) {
        pair_sv = pair.get_string().value();
    }
    auto sub = doc["subscription"];
    if (!sub.error() && sub.is_object()) {
        auto name = sub["name"];
        if (!name.error() && name.is_string()) {
            name_sv = name.get_string().value();
        }
    }
    auto err = doc["errorMessage"];
    if (!err.error() && err.is_string()) {
        error_sv = err.get_string().value();
    }

    if (status_sv == "subscribed") {
        log_event("kraken", "sub_ack", "name=%.*s pair=%.*s",
                  (int)name_sv.size(), name_sv.data(),
                  (int)pair_sv.size(), pair_sv.data());
    } else if (status_sv == "error") {
        log_event("kraken", "sub_error", "msg=%.*s name=%.*s pair=%.*s",
                  (int)error_sv.size(), error_sv.data(),
                  (int)name_sv.size(), name_sv.data(),
                  (int)pair_sv.size(), pair_sv.data());
    } else if (!status_sv.empty()) {
        log_event("kraken", "sub_status", "status=%.*s name=%.*s pair=%.*s",
                  (int)status_sv.size(), status_sv.data(),
                  (int)name_sv.size(), name_sv.data(),
                  (int)pair_sv.size(), pair_sv.data());
    }
}

} // namespace

void KrakenWsIn::handle_event(KrakenAdapter& /*adapter*/, dom::element& doc) {
    std::string_view event_sv;
    auto event = doc["event"];
    if (!event.error() && event.is_string()) {
        event_sv = event.get_string().value();
    }

    if (event_sv == "subscriptionStatus") {
        log_subscription_status(doc);
        return;
    }
    if (event_sv == "heartbeat") {
        return;
    }
    if (!event_sv.empty()) {
        log_event("kraken", "event", "type=%.*s",
                  (int)event_sv.size(), event_sv.data());
    }
}

void KrakenWsIn::handle_message(KrakenAdapter& adapter, std::string_view msg) {
    adapter.record_activity();

    if (adapter.state_.cb_message) [[unlikely]] {
        std::string msg_copy(msg);
        adapter.state_.cb_message(adapter.state_.venue_id, msg_copy.c_str(), adapter.state_.cb_message_user);
    }

    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    auto parse_result = parser.parse(buf, msg.size());
    if (parse_result.error()) [[unlikely]] return;
    doc = parse_result.value();

    if (doc.is_object()) [[unlikely]] {
        KrakenWsIn::handle_event(adapter, doc);
        return;
    }

    if (!doc.is_array()) [[unlikely]] return;
    dom::array arr = doc.get_array().value();

    const size_t arr_size = arr.size();
    if (arr_size < 3) [[unlikely]] return;

    dom::element last_elem = arr.at(arr_size - 1);
    if (!last_elem.is_string()) [[unlikely]] return;
    std::string_view pair_sv = last_elem.get_string().value();
    if (pair_sv.empty()) [[unlikely]] return;

    dom::element channel_elem = arr.at(arr_size - 2);
    std::string_view channel_sv;
    if (channel_elem.is_string()) [[likely]] {
        channel_sv = channel_elem.get_string().value();
    }

    const auto* entry = adapter.state_.sym_cache.lookup(pair_sv);
    // HOT PATH: Use string_view directly (transparent hash lookup, no allocation)

    if (channel_sv == "ticker" && adapter.state_.cb_quote) [[likely]] {
        dom::element data_elem = arr.at(1);
        if (!data_elem.is_object()) [[unlikely]] return;
        dom::object data = data_elem.get_object().value();

        venue_quote_t quote{};
        adapter.init_quote(quote, pair_sv, entry);
        quote.source = VENUE_QUOTE_SOURCE_WS;

        auto b_result = data["b"];
        if (!b_result.error() && b_result.is_array()) [[likely]] {
            auto b_arr = b_result.get_array().value();
            auto it = b_arr.begin();
            if (it != b_arr.end()) [[likely]] {
                if ((*it).is_string()) [[likely]] {
                    fast_parse::parse_double((*it).get_string().value(), quote.bid);
                } else if ((*it).is_double()) {
                    quote.bid = (*it).get_double().value();
                }
                ++it;
                ++it;
                if (it != b_arr.end()) [[likely]] {
                    if ((*it).is_string()) [[likely]] {
                        fast_parse::parse_double((*it).get_string().value(), quote.bid_size);
                    } else if ((*it).is_double()) {
                        quote.bid_size = (*it).get_double().value();
                    }
                }
            }
        }

        auto a_result = data["a"];
        if (!a_result.error() && a_result.is_array()) [[likely]] {
            auto a_arr = a_result.get_array().value();
            auto it = a_arr.begin();
            if (it != a_arr.end()) [[likely]] {
                if ((*it).is_string()) [[likely]] {
                    fast_parse::parse_double((*it).get_string().value(), quote.ask);
                } else if ((*it).is_double()) {
                    quote.ask = (*it).get_double().value();
                }
                ++it;
                ++it;
                if (it != a_arr.end()) [[likely]] {
                    if ((*it).is_string()) [[likely]] {
                        fast_parse::parse_double((*it).get_string().value(), quote.ask_size);
                    } else if ((*it).is_double()) {
                        quote.ask_size = (*it).get_double().value();
                    }
                }
            }
        }

        quote.ts_local = tsc_cycles();
        adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        return;
    }

    if (channel_sv == "trade" && adapter.state_.cb_trade) [[likely]] {
        dom::element data_elem = arr.at(1);
        if (!data_elem.is_array()) [[unlikely]] return;

        for (auto trade_arr : data_elem.get_array().value()) {
            if (!trade_arr.is_array()) [[unlikely]] continue;
            auto fields = trade_arr.get_array().value();
            if (fields.size() < 4) [[unlikely]] continue;

            venue_trade_t trade{};
            adapter.init_trade(trade, pair_sv, entry);

            auto it = fields.begin();
            if ((*it).is_string()) fast_parse::parse_double((*it).get_string().value(), trade.price);
            ++it;
            if ((*it).is_string()) fast_parse::parse_double((*it).get_string().value(), trade.size);
            ++it;
            ++it;
            if ((*it).is_string()) {
                std::string_view side = (*it).get_string().value();
                trade.is_buy = (side == "b") ? 1 : 0;
            }

            trade.ts_local = tsc_cycles();
            adapter.state_.cb_trade(&trade, adapter.state_.cb_trade_user);
        }
        return;
    }

    if (channel_sv.size() >= 4 && channel_sv.substr(0, 4) == "book") {
        venue_quote_t quote{};
        venue_depth_t depth{};
        bool emit_quote = false;
        bool emit_depth = false;
        bool need_resync = false;

        // HOT PATH: O(1) book access via instrument_id - NO LOCK, NO HASH
        hft::HftOrderBook* book_ptr = nullptr;
        if (entry) [[likely]] {
            book_ptr = adapter.state_.get_book_fast(entry->instrument_id);
        }
        if (!book_ptr) [[unlikely]] {
            std::lock_guard<std::mutex> lock(adapter.state_.books_mtx);
            book_ptr = &adapter.state_.get_or_create_book(pair_sv);
        }
        auto& book = *book_ptr;

        {
            bool saw_snapshot = false;
            bool saw_update = false;

            // Check if we need snapshot before modifying
            const auto& front = book.front();
            bool was_ready = front.ready;

            auto& back = book.begin_write();

            // Lambda to apply book updates using SoA interface
            auto apply_bids = [&back](dom::array arr) {
                for (dom::element lvl : arr) {
                    dom::array level_arr = lvl.get_array().value();
                    if (level_arr.size() < 2) continue;
                    double px = 0.0, qty = 0.0;
                    auto px_elem = level_arr.at(0);
                    auto qty_elem = level_arr.at(1);
                    if (px_elem.is_string()) fast_parse::parse_double(px_elem.get_string().value(), px);
                    else if (px_elem.is_double()) px = px_elem.get_double().value();
                    if (qty_elem.is_string()) fast_parse::parse_double(qty_elem.get_string().value(), qty);
                    else if (qty_elem.is_double()) qty = qty_elem.get_double().value();
                    back.set_bid(px, qty);  // SoA: handles qty=0 as erase
                }
            };
            auto apply_asks = [&back](dom::array arr) {
                for (dom::element lvl : arr) {
                    dom::array level_arr = lvl.get_array().value();
                    if (level_arr.size() < 2) continue;
                    double px = 0.0, qty = 0.0;
                    auto px_elem = level_arr.at(0);
                    auto qty_elem = level_arr.at(1);
                    if (px_elem.is_string()) fast_parse::parse_double(px_elem.get_string().value(), px);
                    else if (px_elem.is_double()) px = px_elem.get_double().value();
                    if (qty_elem.is_string()) fast_parse::parse_double(qty_elem.get_string().value(), qty);
                    else if (qty_elem.is_double()) qty = qty_elem.get_double().value();
                    back.set_ask(px, qty);  // SoA: handles qty=0 as erase
                }
            };

            for (size_t i = 1; i < arr_size - 2; ++i) {
                dom::element data_elem = arr.at(i);
                if (!data_elem.is_object()) [[unlikely]] continue;
                dom::object data = data_elem.get_object().value();

                auto as_result = data["as"];
                auto bs_result = data["bs"];
                if (!as_result.error() || !bs_result.error()) [[unlikely]] {
                    back.clear();
                    if (!as_result.error() && as_result.is_array()) {
                        apply_asks(as_result.get_array().value());
                    }
                    if (!bs_result.error() && bs_result.is_array()) {
                        apply_bids(bs_result.get_array().value());
                    }
                    back.ready = true;
                    saw_snapshot = true;
                }

                auto a_result = data["a"];
                if (!a_result.error() && a_result.is_array()) [[likely]] {
                    apply_asks(a_result.get_array().value());
                    saw_update = true;
                }
                auto b_result = data["b"];
                if (!b_result.error() && b_result.is_array()) [[likely]] {
                    apply_bids(b_result.get_array().value());
                    saw_update = true;
                }
            }

            if (saw_update && !was_ready && !saw_snapshot) {
                need_resync = true;
            }
            if (back.ready && !CommonState::validate_book(back)) {
                need_resync = true;
            }
            if (need_resync) {
                back.clear();
                back.ready = false;
                back.update_id = 0;
            }
            book.end_write();

            const auto& updated = book.front();
            if (!need_resync && adapter.state_.cb_quote && !updated.bids_empty() && !updated.asks_empty()) [[likely]] {
                adapter.init_quote(quote, pair_sv, entry);
                quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
                quote.bid = updated.best_bid();
                quote.bid_size = updated.best_bid_size();
                quote.ask = updated.best_ask();
                quote.ask_size = updated.best_ask_size();
                quote.ts_local = tsc_cycles();
                emit_quote = true;
            }

            if (!need_resync && adapter.state_.cb_depth) [[likely]] {
                adapter.init_depth(depth, pair_sv, entry);
                depth.is_snapshot = 0;
                depth.n_bids = updated.bid_count;
                depth.n_asks = updated.ask_count;
                depth.ts_local = tsc_cycles();
                emit_depth = true;
            }
        }

        if (need_resync) {
            // Cold path: only allocate string when c_str() is needed
            adapter.request_book_resync("kraken_book_gap", std::string(pair_sv).c_str());
            return;
        }

        if (emit_quote) [[likely]] {
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        }
        if (emit_depth) {
            adapter.state_.cb_depth(&depth, adapter.state_.cb_depth_user);
        }
    }
}

} // namespace adapter
