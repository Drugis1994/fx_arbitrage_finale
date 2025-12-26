/**
 * coinbase_ws_input.cpp - Coinbase Market Data WebSocket Implementation
 *
 * Coinbase Advanced Trade WebSocket: https://docs.cloud.coinbase.com/advanced-trade-api/docs/ws-overview
 */

#include "coinbase_ws_input.h"
#include "../common/fast_parser.h"

using namespace simdjson;

namespace ws {

// =============================================================================
// Required: parse_message_impl
// =============================================================================

void CoinbaseWsInput::parse_message_impl(std::string_view msg) {
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(msg.data(), msg.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    if (!doc.is_object()) return;

    // Check for subscription confirmation
    std::string_view type_sv;
    auto type_result = doc["type"];
    if (!type_result.error() && type_result.is_string()) {
        type_sv = type_result.get_string().value();
        if (type_sv == "subscriptions") {
            log_event("coinbase", "subscribed", "success");
            return;
        }
        if (type_sv == "error") {
            std::string_view msg_sv;
            doc["message"].get_string().get(msg_sv);
            log_event("coinbase", "error", "msg=%.*s",
                      static_cast<int>(msg_sv.size()), msg_sv.data());
            return;
        }
    }

    // Get channel
    std::string_view channel_sv;
    auto channel_result = doc["channel"];
    if (!channel_result.error() && channel_result.is_string()) {
        channel_sv = channel_result.get_string().value();
    }

    if (channel_sv == "subscriptions") {
        log_event("coinbase", "subscribed", "channel=subscriptions");
        return;
    }

    // Extract sequence_num for gap detection (if present)
    int64_t seq_num = -1;
    auto seq_result = doc["sequence_num"];
    if (!seq_result.error()) {
        if (seq_result.is_int64()) {
            seq_num = seq_result.get_int64().value();
        } else if (seq_result.is_uint64()) {
            seq_num = static_cast<int64_t>(seq_result.get_uint64().value());
        }
    }

    // Check sequence for gap detection (track per-channel)
    if (seq_num >= 0 && !channel_sv.empty()) {
        check_sequence(channel_sv, seq_num);
    }

    // Ticker channel
    if (channel_sv == "ticker" && (subscribed_channels() & adapter::CHANNEL_QUOTES)) {
        auto events = doc["events"];
        if (!events.error() && events.is_array()) {
            parse_ticker(events);
        }
    }
    // Market trades channel
    else if (channel_sv == "market_trades" && (subscribed_channels() & adapter::CHANNEL_TRADES)) {
        auto events = doc["events"];
        if (!events.error() && events.is_array()) {
            parse_market_trades(events);
        }
    }
    // Level2 channel
    else if (channel_sv == "level2" && (subscribed_channels() & adapter::CHANNEL_DEPTH)) {
        auto events = doc["events"];
        if (!events.error() && events.is_array()) {
            parse_level2(events);
        }
    }
}

// =============================================================================
// Required: build_subscribe_payload_impl
// =============================================================================

std::string CoinbaseWsInput::build_subscribe_payload_impl(
    const std::vector<std::string>& syms, int channels) const {

    // Build product_ids array
    std::string products = "[";
    bool first = true;
    for (const auto& sym : syms) {
        if (!first) products += ",";
        products += "\"" + sym + "\"";
        first = false;
    }
    products += "]";

    // Build channel array
    std::string channel_list = "[";
    first = true;
    if (channels & adapter::CHANNEL_QUOTES) {
        if (!first) channel_list += ",";
        channel_list += "\"ticker\"";
        first = false;
    }
    if (channels & adapter::CHANNEL_TRADES) {
        if (!first) channel_list += ",";
        channel_list += "\"market_trades\"";
        first = false;
    }
    if (channels & adapter::CHANNEL_DEPTH) {
        if (!first) channel_list += ",";
        channel_list += "\"level2\"";
        first = false;
    }
    channel_list += "]";

    // Generate JWT signature if we have credentials
    std::string jwt;
    if (!config_.api_key.empty() && !config_.api_secret.empty()) {
        jwt = jwt_es256::generate(config_.api_key, config_.api_secret);
    }

    std::string payload = R"({"type":"subscribe","product_ids":)" + products +
                          R"(,"channel":)" + channel_list;

    if (!jwt.empty()) {
        payload += R"(,"jwt":")" + jwt + "\"";
    }

    payload += "}";

    return payload;
}

// =============================================================================
// Ticker Parser (BBO)
// =============================================================================

void CoinbaseWsInput::parse_ticker(dom::element& events) {
    for (dom::element event : events.get_array().value()) {
        auto tickers_result = event["tickers"];
        if (tickers_result.error() || !tickers_result.is_array()) continue;

        for (dom::element ticker : tickers_result.get_array().value()) {
            auto pid_result = ticker["product_id"];
            if (pid_result.error() || !pid_result.is_string()) continue;

            std::string_view product_id = pid_result.get_string().value();
            const auto* entry = symbol_cache().lookup(product_id);

            venue_quote_t quote{};
            init_quote_coinbase(quote, product_id);

            std::string_view sv;
            if (!ticker["best_bid"].get_string().get(sv)) fast_parse::parse_double(sv, quote.bid);
            if (!ticker["best_ask"].get_string().get(sv)) fast_parse::parse_double(sv, quote.ask);
            if (!ticker["best_bid_quantity"].get_string().get(sv)) fast_parse::parse_double(sv, quote.bid_size);
            if (!ticker["best_ask_quantity"].get_string().get(sv)) fast_parse::parse_double(sv, quote.ask_size);

            quote.ts_local = timer::mono_ns();

            if (entry) {
                quote.instrument_id = entry->instrument_id;
                quote.i0 = entry->i0;
                quote.j0 = entry->j0;
                quote.indices_valid = entry->resolved;
            }

            emit_quote(quote);
        }
    }
}

// =============================================================================
// Market Trades Parser
// =============================================================================

void CoinbaseWsInput::parse_market_trades(dom::element& events) {
    for (dom::element event : events.get_array().value()) {
        auto trades_result = event["trades"];
        if (trades_result.error() || !trades_result.is_array()) continue;

        for (dom::element trade_elem : trades_result.get_array().value()) {
            auto pid_result = trade_elem["product_id"];
            if (pid_result.error() || !pid_result.is_string()) continue;

            std::string_view product_id = pid_result.get_string().value();
            const auto* entry = symbol_cache().lookup(product_id);

            venue_trade_t trade{};
            init_trade_coinbase(trade, product_id);

            std::string_view sv;
            if (!trade_elem["price"].get_string().get(sv)) fast_parse::parse_double(sv, trade.price);
            if (!trade_elem["size"].get_string().get(sv)) fast_parse::parse_double(sv, trade.size);
            if (!trade_elem["side"].get_string().get(sv)) trade.is_buy = (sv == "BUY") ? 1 : 0;
            if (!trade_elem["trade_id"].get_string().get(sv)) {
                fast_parse::copy_to_buffer(sv, trade.trade_id, sizeof(trade.trade_id));
            }

            trade.ts_local = timer::mono_ns();

            if (entry) {
                trade.instrument_id = entry->instrument_id;
            }

            emit_trade(trade);
        }
    }
}

// =============================================================================
// Level2 Parser (Orderbook)
// =============================================================================

void CoinbaseWsInput::parse_level2(dom::element& events) {
    for (dom::element event : events.get_array().value()) {
        std::string_view type_sv;
        auto type_result = event["type"];
        if (!type_result.error() && type_result.is_string()) {
            type_sv = type_result.get_string().value();
        }
        bool is_snapshot = (type_sv == "snapshot");

        auto updates_result = event["updates"];
        if (updates_result.error() || !updates_result.is_array()) continue;

        for (dom::element update : updates_result.get_array().value()) {
            auto pid_result = update["product_id"];
            if (pid_result.error() || !pid_result.is_string()) continue;

            std::string_view product_id_sv = pid_result.get_string().value();
            const auto* entry = symbol_cache().lookup(product_id_sv);

            venue_quote_t quote{};
            bool emit = false;

            {
                std::lock_guard<std::mutex> lock(books_mtx_);
                // Zero-copy lookup with transparent hash
                auto it = books_.find(product_id_sv);
                if (it == books_.end()) {
                    it = books_.try_emplace(std::string(product_id_sv)).first;
                }
                auto& book = it->second;

                if (is_snapshot) {
                    book.bids.clear();
                    book.asks.clear();
                }

                std::string_view side_sv;
                auto side_result = update["side"];
                if (!side_result.error() && side_result.is_string()) {
                    side_sv = side_result.get_string().value();
                }

                double px = 0.0, qty = 0.0;
                std::string_view sv;
                if (!update["price_level"].get_string().get(sv)) fast_parse::parse_double(sv, px);
                if (!update["new_quantity"].get_string().get(sv)) fast_parse::parse_double(sv, qty);

                if (side_sv == "bid") {
                    if (qty == 0.0) book.bids.erase(px);
                    else book.bids[px] = qty;
                } else if (side_sv == "offer") {
                    if (qty == 0.0) book.asks.erase(px);
                    else book.asks[px] = qty;
                }

                book.ready = true;

                if (book.ready && !book.bids.empty() && !book.asks.empty()) {
                    init_quote_coinbase(quote, product_id_sv);
                    quote.bid = book.bids.begin()->first;
                    quote.bid_size = book.bids.begin()->second;
                    quote.ask = book.asks.begin()->first;
                    quote.ask_size = book.asks.begin()->second;
                    quote.ts_local = timer::mono_ns();

                    if (entry) {
                        quote.instrument_id = entry->instrument_id;
                        quote.i0 = entry->i0;
                        quote.j0 = entry->j0;
                        quote.indices_valid = entry->resolved;
                    }
                    emit = true;
                }
            }

            if (emit) emit_quote(quote);
        }
    }
}

// =============================================================================
// Helpers
// =============================================================================

void CoinbaseWsInput::init_quote_coinbase(venue_quote_t& q, std::string_view product_id) {
    q.venue_id = venue_id();
    q.instrument_id = -1;
    fast_parse::copy_to_buffer(product_id, q.symbol, sizeof(q.symbol));
    fast_parse::copy_to_buffer(product_id, q.canonical, sizeof(q.canonical));
}

void CoinbaseWsInput::init_trade_coinbase(venue_trade_t& t, std::string_view product_id) {
    t.venue_id = venue_id();
    t.instrument_id = -1;
    fast_parse::copy_to_buffer(product_id, t.symbol, sizeof(t.symbol));
    fast_parse::copy_to_buffer(product_id, t.canonical, sizeof(t.canonical));
}

// =============================================================================
// Sequence Gap Detection
// =============================================================================

void CoinbaseWsInput::check_sequence(std::string_view channel, int64_t seq) {
    std::lock_guard<std::mutex> lock(seq_mtx_);
    // Zero-copy lookup with transparent hash
    auto it = seq_states_.find(channel);
    if (it == seq_states_.end()) {
        it = seq_states_.try_emplace(std::string(channel)).first;
    }
    it->second.check_and_update(seq);
}

}  // namespace ws
