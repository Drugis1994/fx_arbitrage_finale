#include "coinbase_ws_input.h"
#include "coinbase_ws_output.h"
#include "coinbase_adapter.h"
#include "parsing/fast_parser.h"
#include "utils/logger.h"
#include "utils/timer.h"

#include <simdjson.h>

using namespace simdjson;

namespace adapter {

void CoinbaseWsIn::handle_cdp_message(CoinbaseAdapter& adapter,
                                      dom::element& doc,
                                      std::string_view raw_msg) {
    std::string_view type_sv;
    auto type_result = doc["type"];
    if (!type_result.error() && type_result.is_string()) [[likely]] {
        type_sv = type_result.get_string().value();
        if (type_sv == "subscriptions") [[unlikely]] {
            size_t channel_count = 0;
            size_t product_count = 0;
            auto channels = doc["channels"];
            if (!channels.error() && channels.is_array()) {
                for (auto ch : channels.get_array().value()) {
                    channel_count++;
                    auto pids = ch["product_ids"];
                    if (!pids.error() && pids.is_array()) {
                        for (auto _pid : pids.get_array().value()) {
                            (void)_pid;
                            product_count++;
                        }
                    }
                }
            }
            log_event("coinbase", "sub_ack", "type=subscriptions channels=%zu products=%zu",
                      channel_count, product_count);
            return;
        }
        if (type_sv == "error") [[unlikely]] {
            std::string_view channel_sv;
            auto channel_result = doc["channel"];
            if (!channel_result.error() && channel_result.is_string()) {
                channel_sv = channel_result.get_string().value();
            }
            std::string_view msg_sv;
            if (doc["message"].get_string().get(msg_sv)) msg_sv = std::string_view{};
            std::string_view reason_sv;
            if (doc["reason"].get_string().get(reason_sv)) reason_sv = std::string_view{};
            log_event("coinbase", "sub_error", "channel=%.*s msg=%.*s reason=%.*s payload=%.*s",
                      (int)channel_sv.size(), channel_sv.data(),
                      (int)msg_sv.size(), msg_sv.data(),
                      (int)reason_sv.size(), reason_sv.data(),
                      (int)raw_msg.size(), raw_msg.data());
            return;
        }
    }

    std::string_view channel_sv;
    auto channel_result = doc["channel"];
    if (!channel_result.error() && channel_result.is_string()) [[likely]] {
        channel_sv = channel_result.get_string().value();
    }

    if (channel_sv == "subscriptions") [[unlikely]] {
        log_event("coinbase", "sub_ack", "channel=subscriptions");
        return;
    }

    int64_t seq_num = -1;
    auto seq_result = doc["sequence_num"];
    if (!seq_result.error()) {
        if (seq_result.is_int64()) {
            seq_num = seq_result.get_int64().value();
        } else if (seq_result.is_uint64()) {
            seq_num = static_cast<int64_t>(seq_result.get_uint64().value());
        } else if (seq_result.is_string()) {
            std::string_view sv;
            if (!seq_result.get_string().get(sv)) {
                fast_parse::parse_int64(sv, seq_num);
            }
        }
    }
    // === Ticker Channel ===
    if (channel_sv == "ticker") {
        auto events_result = doc["events"];
        if (events_result.error() || !events_result.is_array()) [[unlikely]] return;

        for (dom::element event : events_result.get_array().value()) {
            auto tickers_result = event["tickers"];
            if (tickers_result.error() || !tickers_result.is_array()) [[unlikely]] continue;

            for (dom::element ticker : tickers_result.get_array().value()) {
                auto pid_result = ticker["product_id"];
                if (pid_result.error() || !pid_result.is_string()) [[unlikely]] continue;

                std::string_view product_id = pid_result.get_string().value();

                const auto* entry = adapter.state_.sym_cache.lookup(product_id);
                int32_t instrument_id = entry ? entry->instrument_id : -1;
                adapter.check_md_sequence(instrument_id, seq_num, product_id, channel_sv, false);

                if (adapter.state_.cb_quote) [[likely]] {
                    venue_quote_t quote{};
                    adapter.init_quote(quote, product_id, entry);
                    quote.source = VENUE_QUOTE_SOURCE_WS;

                    std::string_view sv;
                    if (!ticker["best_bid"].get_string().get(sv)) fast_parse::parse_double(sv, quote.bid);
                    if (!ticker["best_ask"].get_string().get(sv)) fast_parse::parse_double(sv, quote.ask);
                    if (!ticker["best_bid_quantity"].get_string().get(sv)) fast_parse::parse_double(sv, quote.bid_size);
                    if (!ticker["best_ask_quantity"].get_string().get(sv)) fast_parse::parse_double(sv, quote.ask_size);

                    quote.ts_local = tsc_cycles();
                    adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
                }
            }
        }
    }
    // === Market Trades Channel ===
    else if (channel_sv == "market_trades") {
        auto events_result = doc["events"];
        if (events_result.error() || !events_result.is_array()) [[unlikely]] return;

        for (dom::element event : events_result.get_array().value()) {
            auto trades_result = event["trades"];
            if (trades_result.error() || !trades_result.is_array()) [[unlikely]] continue;

            for (dom::element trade : trades_result.get_array().value()) {
                auto pid_result = trade["product_id"];
                if (pid_result.error() || !pid_result.is_string()) [[unlikely]] continue;

                std::string_view product_id = pid_result.get_string().value();

                const auto* entry = adapter.state_.sym_cache.lookup(product_id);
                int32_t instrument_id = entry ? entry->instrument_id : -1;
                adapter.check_md_sequence(instrument_id, seq_num, product_id, channel_sv, false);

                if (adapter.state_.cb_trade) [[likely]] {
                    venue_trade_t t{};
                    adapter.init_trade(t, product_id, entry);

                    std::string_view sv;
                    if (!trade["price"].get_string().get(sv)) fast_parse::parse_double(sv, t.price);
                    if (!trade["size"].get_string().get(sv)) fast_parse::parse_double(sv, t.size);
                    if (!trade["side"].get_string().get(sv)) t.is_buy = (sv == "BUY") ? 1 : 0;
                    if (!trade["trade_id"].get_string().get(sv)) {
                        fast_parse::copy_to_buffer(sv, t.trade_id, sizeof(t.trade_id));
                    }

                    t.ts_local = tsc_cycles();
                    adapter.state_.cb_trade(&t, adapter.state_.cb_trade_user);
                }
            }
        }
    }
    // === Level2 Channel ===
    else if (channel_sv == "level2" || channel_sv == "l2_data") {
        auto events_result = doc["events"];
        if (events_result.error() || !events_result.is_array()) [[unlikely]] return;

        for (dom::element event : events_result.get_array().value()) {
            std::string_view type_sv2;
            auto type_result = event["type"];
            if (!type_result.error() && type_result.is_string()) [[likely]] {
                type_sv2 = type_result.get_string().value();
            }
            bool is_snapshot = (type_sv2 == "snapshot");

            std::string_view product_id_sv;
            auto event_pid_result = event["product_id"];
            if (!event_pid_result.error() && event_pid_result.is_string()) {
                product_id_sv = event_pid_result.get_string().value();
            }

            auto updates_result = event["updates"];
            if (updates_result.error() || !updates_result.is_array()) [[unlikely]] continue;
            auto updates = updates_result.get_array().value();

            if (product_id_sv.empty()) [[unlikely]] {
                for (dom::element update : updates) {
                    auto pid_result = update["product_id"];
                    if (!pid_result.error() && pid_result.is_string()) {
                        product_id_sv = pid_result.get_string().value();
                        break;
                    }
                }
                if (product_id_sv.empty()) [[unlikely]] continue;
            }

            const auto* entry = adapter.state_.sym_cache.lookup(product_id_sv);
            int32_t instrument_id = entry ? entry->instrument_id : -1;
            adapter.check_md_sequence(instrument_id, seq_num, product_id_sv, channel_sv, is_snapshot);

            if (adapter.md_gap_active(instrument_id) && !is_snapshot) [[unlikely]] {
                continue;
            }

            venue_quote_t quote{};
            bool emit_quote = false;

            // HOT PATH: O(1) book access via instrument_id - NO LOCK, NO HASH
            hft::HftOrderBook* book_ptr = nullptr;
            if (entry) [[likely]] {
                book_ptr = adapter.state_.get_book_fast(entry->instrument_id);
            }
            if (!book_ptr) [[unlikely]] {
                std::lock_guard<std::mutex> lock(adapter.state_.books_mtx);
                book_ptr = &adapter.state_.get_or_create_book(product_id_sv);
            }
            auto& book = *book_ptr;

            {
                auto& back = book.begin_write();
                if (is_snapshot) [[unlikely]] {
                    back.clear();
                }

                for (dom::element update : updates) {
                    std::string_view side_sv;
                    auto side_result = update["side"];
                    if (!side_result.error() && side_result.is_string()) [[likely]] {
                        side_sv = side_result.get_string().value();
                    }

                    double px = 0.0, qty = 0.0;
                    std::string_view sv;
                    if (!update["price_level"].get_string().get(sv)) fast_parse::parse_double(sv, px);
                    if (!update["new_quantity"].get_string().get(sv)) fast_parse::parse_double(sv, qty);

                    if (side_sv == "bid") {
                        back.set_bid(px, qty);  // SoA: handles qty=0 as erase
                    } else if (side_sv == "offer" || side_sv == "ask") {
                        back.set_ask(px, qty);  // SoA: handles qty=0 as erase
                    }
                }

                back.update_id++;
                if (is_snapshot) {
                    back.ready = true;
                }
                book.end_write();

                const auto& updated = book.front();
                if (adapter.state_.cb_quote && updated.ready &&
                    !updated.bids_empty() && !updated.asks_empty()) [[likely]] {
                    adapter.init_quote(quote, product_id_sv, entry);
                    quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
                    quote.bid = updated.best_bid();
                    quote.bid_size = updated.best_bid_size();
                    quote.ask = updated.best_ask();
                    quote.ask_size = updated.best_ask_size();
                    quote.ts_local = tsc_cycles();
                    emit_quote = true;
                }
            }

            if (is_snapshot) {
                adapter.clear_md_gap(instrument_id);
            }

            if (emit_quote) [[likely]] {
                adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
            }
        }
    }
    else if (channel_sv == "user") {
        CoinbaseWsOut::handle_user_channel(adapter, doc);
    }
}

void CoinbaseWsIn::handle_message(CoinbaseAdapter& adapter, std::string_view msg) {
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

    if (!doc.is_object()) [[unlikely]] return;

    CoinbaseWsIn::handle_cdp_message(adapter, doc, msg);
}

} // namespace adapter
