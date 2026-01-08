#include "coinbase_ws_input.h"
#include "coinbase_adapter.h"
#include "parsing/fast_parser.h"
#include "utils/logger.h"
#include "utils/timer.h"

#include <cstdio>
#include <cstring>
#include <simdjson.h>

using namespace simdjson;

namespace adapter {

namespace {

std::string truncate_one_line(std::string_view s, size_t max_len) {
    if (s.size() <= max_len) return std::string(s);
    std::string out(s.substr(0, max_len));
    for (char& c : out) {
        if (c == '\n' || c == '\r') c = ' ';
    }
    return out;
}

} // namespace

void CoinbaseWsIn::handle_cdp_message(CoinbaseAdapter& adapter, dom::element& doc) {
    const uint64_t now_cycles = tsc_cycles();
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
            if constexpr (params::apps::ENABLE_HOT_LOGGING) {
                log_event("coinbase", "sub_ack", "type=subscriptions channels=%zu products=%zu",
                          channel_count, product_count);
            }
            if (adapter.ws_debug_enabled_) {
                std::fprintf(stderr,
                             "[coinbase-ws-debug] sub_ack channels=%zu products=%zu\n",
                             channel_count, product_count);
            }
            return;
        }
        if (type_sv == "error") [[unlikely]] {
            std::string_view msg_sv;
            if (doc["message"].get_string().get(msg_sv)) msg_sv = std::string_view{};
            if constexpr (params::apps::ENABLE_HOT_LOGGING) {
                log_event("coinbase", "sub_error", "msg=%.*s",
                          (int)msg_sv.size(), msg_sv.data());
            }
            if (adapter.ws_debug_enabled_) {
                std::fprintf(stderr,
                             "[coinbase-ws-debug] sub_error msg=%.*s\n",
                             (int)msg_sv.size(), msg_sv.data());
            }
            return;
        }
    }

    std::string_view channel_sv;
    auto channel_result = doc["channel"];
    if (!channel_result.error() && channel_result.is_string()) [[likely]] {
        channel_sv = channel_result.get_string().value();
    }

    if (channel_sv == "subscriptions") [[unlikely]] {
        if constexpr (params::apps::ENABLE_HOT_LOGGING) {
            log_event("coinbase", "sub_ack", "channel=subscriptions");
        }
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
    const bool skip_seq =
        adapter.l2_sharding_enabled() &&
        (channel_sv == "level2" || channel_sv == "l2_data");
    if (!skip_seq && seq_num >= 0 && !channel_sv.empty()) {
        if (!adapter.check_sequence(channel_sv, seq_num)) {
            // Drop out-of-sequence messages to avoid corrupting book state.
            return;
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

                if (adapter.state_.cb_quote) [[likely]] {
                    double bid = 0.0, ask = 0.0, bid_sz = 0.0, ask_sz = 0.0;
                    std::string_view sv;
                    if (!ticker["best_bid"].get_string().get(sv)) fast_parse::parse_double(sv, bid);
                    if (!ticker["best_ask"].get_string().get(sv)) fast_parse::parse_double(sv, ask);
                    if (!ticker["best_bid_quantity"].get_string().get(sv)) fast_parse::parse_double(sv, bid_sz);
                    if (!ticker["best_ask_quantity"].get_string().get(sv)) fast_parse::parse_double(sv, ask_sz);

                    if (bid <= 0.0 || ask <= 0.0) continue;

                    auto emit_quote = [&](const SymbolEntry* entry) {
                        if (!entry) return;
                        venue_quote_t quote{};
                        adapter.init_quote(quote, product_id, entry);
                        quote.source = VENUE_QUOTE_SOURCE_WS;
                        quote.bid = bid;
                        quote.ask = ask;
                        quote.bid_size = bid_sz;
                        quote.ask_size = ask_sz;
                        quote.ts_local_cycles = now_cycles;
                        adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
                    };

                    if (const auto* entries = adapter.resolve_public_entries(product_id)) {
                        for (const auto* entry : *entries) {
                            emit_quote(entry);
                        }
                    } else {
                        emit_quote(adapter.state_.sym_cache.lookup(product_id));
                    }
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

                if (adapter.state_.cb_trade) [[likely]] {
                    double price = 0.0;
                    double size = 0.0;
                    int is_buy = 0;
                    char trade_id_buf[sizeof(venue_trade_t{}.trade_id)]{};
                    std::string_view sv;
                    if (!trade["price"].get_string().get(sv)) fast_parse::parse_double(sv, price);
                    if (!trade["size"].get_string().get(sv)) fast_parse::parse_double(sv, size);
                    if (!trade["side"].get_string().get(sv)) is_buy = (sv == "BUY") ? 1 : 0;
                    if (!trade["trade_id"].get_string().get(sv)) {
                        fast_parse::copy_to_buffer(sv, trade_id_buf, sizeof(trade_id_buf));
                    }

                    auto emit_trade = [&](const SymbolEntry* entry) {
                        if (!entry) return;
                        venue_trade_t t{};
                        adapter.init_trade(t, product_id, entry);
                        t.price = price;
                        t.size = size;
                        t.is_buy = is_buy;
                        std::memcpy(t.trade_id, trade_id_buf, sizeof(trade_id_buf));
                        t.ts_local_cycles = now_cycles;
                        adapter.state_.cb_trade(&t, adapter.state_.cb_trade_user);
                    };

                    if (const auto* entries = adapter.resolve_public_entries(product_id)) {
                        for (const auto* entry : *entries) {
                            emit_trade(entry);
                        }
                    } else {
                        emit_trade(adapter.state_.sym_cache.lookup(product_id));
                    }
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

            std::string_view event_pid;
            auto event_pid_result = event["product_id"];
            if (!event_pid_result.error() && event_pid_result.is_string()) {
                event_pid = event_pid_result.get_string().value();
            }

            auto updates_result = event["updates"];
            if (updates_result.error() || !updates_result.is_array()) [[unlikely]] continue;

            for (dom::element update : updates_result.get_array().value()) {
                std::string_view product_id_sv = event_pid;
                if (product_id_sv.empty()) {
                    auto pid_result = update["product_id"];
                    if (pid_result.error() || !pid_result.is_string()) [[unlikely]] continue;
                    product_id_sv = pid_result.get_string().value();
                }
                if (!adapter.allow_public_depth(product_id_sv, is_snapshot)) [[unlikely]] {
                    continue;
                }

                std::string_view side_sv;
                auto side_result = update["side"];
                if (!side_result.error() && side_result.is_string()) [[likely]] {
                    side_sv = side_result.get_string().value();
                }

                double px = 0.0, qty = 0.0;
                std::string_view sv;
                if (!update["price_level"].get_string().get(sv)) fast_parse::parse_double(sv, px);
                if (!update["new_quantity"].get_string().get(sv)) fast_parse::parse_double(sv, qty);

                auto apply_update = [&](const SymbolEntry* entry) {
                    if (!entry) return;

                    venue_quote_t quote{};
                    bool emit_quote = false;

                    // HOT PATH: O(1) book access via instrument_id - NO LOCK, NO HASH
                    hft::HftOrderBook* book_ptr = adapter.state_.get_book_fast(entry->instrument_id);
                    if (!book_ptr) [[unlikely]] {
                        return;
                    }
                    auto& book = *book_ptr;

                    {
                        auto& back = book.begin_write();
                        if (is_snapshot) [[unlikely]] {
                            back.clear();
                        }

                        hft::ob::ScratchBook scratch;
                        scratch.reset();

                        if (side_sv == "bid") {
                            scratch.bids.push(px, qty);
                        } else if (side_sv == "offer" || side_sv == "ask") {
                            scratch.asks.push(px, qty);
                        }

                        if (is_snapshot) {
                            back.apply_snapshot(scratch);
                            back.ready = (scratch.bids.count > 0 && scratch.asks.count > 0);
                        } else {
                            back.apply_delta(scratch);
                        }
                        if (seq_num >= 0) {
                            back.update_id = static_cast<uint64_t>(seq_num);
                        } else {
                            back.update_id++;
                        }
                        book.end_write();
                        if (is_snapshot) {
                            book.mark_snapshot(seq_num >= 0 ? static_cast<uint64_t>(seq_num) : 0, now_cycles);
                        } else if (seq_num >= 0) {
                            book.mark_delta(static_cast<uint64_t>(seq_num), now_cycles);
                        }

                        if (adapter.state_.cb_depth) [[likely]] {
                            venue_depth_t depth{};
                            adapter.init_depth(depth, product_id_sv, entry);
                            depth.is_snapshot = is_snapshot ? 1 : 0;
                            depth.update_id = seq_num >= 0 ? static_cast<uint64_t>(seq_num) : 0;
                            depth.ts_local_cycles = now_cycles;
                            depth.n_bids = (side_sv == "bid") ? 1 : 0;
                            depth.n_asks = (side_sv == "offer" || side_sv == "ask") ? 1 : 0;
                            if (adapter.ws_debug_enabled_) {
                                static thread_local int depth_left = -1;
                                if (depth_left < 0) depth_left = 3;
                                if (depth_left > 0) {
                                    std::fprintf(stderr,
                                                 "[coinbase-ws-debug] depth_dispatch product=%.*s snapshot=%d seq=%lld\n",
                                                 (int)product_id_sv.size(), product_id_sv.data(),
                                                 is_snapshot ? 1 : 0,
                                                 static_cast<long long>(seq_num));
                                    --depth_left;
                                }
                            }
                            adapter.state_.cb_depth(&depth, adapter.state_.cb_depth_user);
                        }

                        const auto& updated = book.front();
                        if (adapter.state_.cb_quote && updated.ready &&
                            !updated.bids_empty() && !updated.asks_empty()) [[likely]] {
                            adapter.init_quote(quote, product_id_sv, entry);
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

                    if (emit_quote) [[likely]] {
                        adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
                    }
                };

                if (const auto* entries = adapter.resolve_public_entries(product_id_sv)) {
                    for (const auto* entry : *entries) {
                        apply_update(entry);
                    }
                } else {
                    apply_update(adapter.state_.sym_cache.lookup(product_id_sv));
                }
            }
        }
    }
    else if (channel_sv == "user") {
        // User channel disabled (OrderSocketExecutor-only execution path).
    }
}

void CoinbaseWsIn::handle_message(CoinbaseAdapter& adapter, std::string_view msg) {
    adapter.record_ws_activity();
    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        TRACE_ONCE("ws_handle_message", "adapter=coinbase");
    }

    adapter.emit_ws_message(msg);

    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    auto parse_result = parser.parse(buf, msg.size());
    if (parse_result.error()) [[unlikely]] return;
    doc = parse_result.value();

    if (!doc.is_object()) [[unlikely]] return;

    if (adapter.ws_debug_enabled_ && adapter.ws_debug_frames_left_ > 0) {
        std::string_view type_sv;
        std::string_view channel_sv;
        auto type_result = doc["type"];
        if (!type_result.error() && type_result.is_string()) {
            type_sv = type_result.get_string().value();
        }
        auto channel_result = doc["channel"];
        if (!channel_result.error() && channel_result.is_string()) {
            channel_sv = channel_result.get_string().value();
        }
        std::string_view tag = !channel_sv.empty() ? channel_sv : type_sv;
        int idx = adapter.ws_debug_frames_total_ - adapter.ws_debug_frames_left_ + 1;
        std::string trunc = truncate_one_line(msg, 200);
        std::fprintf(stderr,
                     "[coinbase-ws-debug] frame idx=%d opcode=text channel=%.*s payload=%s\n",
                     idx,
                     (int)tag.size(), tag.data(),
                     trunc.c_str());
        --adapter.ws_debug_frames_left_;
    }

    CoinbaseWsIn::handle_cdp_message(adapter, doc);
}

} // namespace adapter
