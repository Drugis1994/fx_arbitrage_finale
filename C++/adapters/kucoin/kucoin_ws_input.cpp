/**
 * kucoin_ws_input.cpp - KuCoin Market Data WebSocket Implementation
 *
 * KuCoin WebSocket API: https://www.kucoin.com/docs/websocket/basic-info/introduction/overview
 * Note: KuCoin requires fetching a token via REST before connecting
 */

#include "kucoin_ws_input.h"
#include "../common/fast_parser.h"

using namespace simdjson;

namespace ws {

// =============================================================================
// Required: parse_message_impl
// =============================================================================

void KucoinWsInput::parse_message_impl(std::string_view msg) {
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(msg.data(), msg.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    if (!doc.is_object()) return;

    std::string_view type_sv;
    auto type_result = doc["type"];
    if (!type_result.error() && type_result.is_string()) {
        type_sv = type_result.get_string().value();
    }

    // Handle system messages
    if (type_sv == "pong" || type_sv == "welcome" || type_sv == "ack") return;
    if (type_sv == "error") {
        std::string_view err_msg;
        doc["data"].get_string().get(err_msg);
        log_event("kucoin", "error", "msg=%.*s",
                  static_cast<int>(err_msg.size()), err_msg.data());
        return;
    }
    if (type_sv != "message") return;

    // Get topic
    std::string_view topic_sv;
    auto topic_result = doc["topic"];
    if (topic_result.error() || !topic_result.is_string()) return;
    topic_sv = topic_result.get_string().value();
    if (topic_sv.empty()) return;

    // Get data object
    auto data_result = doc["data"];
    if (data_result.error() || !data_result.is_object()) return;
    dom::object data = data_result.get_object().value();

    // Channel prefixes
    static constexpr std::string_view PREFIX_TICKER = "/market/ticker:";
    static constexpr std::string_view PREFIX_MATCH = "/market/match:";
    static constexpr std::string_view PREFIX_DEPTH = "/spotMarket/level2Depth";

    // Ticker channel
    if (topic_sv.size() > PREFIX_TICKER.size() &&
        topic_sv.compare(0, PREFIX_TICKER.size(), PREFIX_TICKER) == 0) {
        if (subscribed_channels() & adapter::CHANNEL_QUOTES) {
            std::string_view sym_sv = topic_sv.substr(PREFIX_TICKER.size());
            parse_ticker(sym_sv, data);
        }
    }
    // Match/trade channel
    else if (topic_sv.size() > PREFIX_MATCH.size() &&
             topic_sv.compare(0, PREFIX_MATCH.size(), PREFIX_MATCH) == 0) {
        if (subscribed_channels() & adapter::CHANNEL_TRADES) {
            parse_match(data);
        }
    }
    // Depth channel
    else if (topic_sv.size() > PREFIX_DEPTH.size() &&
             topic_sv.compare(0, PREFIX_DEPTH.size(), PREFIX_DEPTH) == 0) {
        if (subscribed_channels() & adapter::CHANNEL_DEPTH) {
            // Extract symbol from topic: /spotMarket/level2Depth5:BTC-USDT
            size_t pos = topic_sv.rfind(':');
            if (pos != std::string_view::npos) {
                std::string_view sym_sv = topic_sv.substr(pos + 1);
                parse_depth(sym_sv, data);
            }
        }
    }
}

// =============================================================================
// Required: build_subscribe_payload_impl
// =============================================================================

std::string KucoinWsInput::build_subscribe_payload_impl(
    const std::vector<std::string>& syms, int channels) const {

    std::string result;
    int req_id = 1;

    if (channels & adapter::CHANNEL_QUOTES) {
        // Ticker subscription
        std::string topics;
        for (const auto& sym : syms) {
            if (!topics.empty()) topics += ",";
            topics += "/market/ticker:" + sym;
        }
        result += R"({"id":")" + std::to_string(req_id++) +
                  R"(","type":"subscribe","topic":")" + topics +
                  R"(","privateChannel":false,"response":true})";
        result += "\n";
    }

    if (channels & adapter::CHANNEL_TRADES) {
        // Match subscription
        std::string topics;
        for (const auto& sym : syms) {
            if (!topics.empty()) topics += ",";
            topics += "/market/match:" + sym;
        }
        result += R"({"id":")" + std::to_string(req_id++) +
                  R"(","type":"subscribe","topic":")" + topics +
                  R"(","privateChannel":false,"response":true})";
        result += "\n";
    }

    if (channels & adapter::CHANNEL_DEPTH) {
        // Depth subscription (level2Depth5 or level2Depth50)
        // KuCoin allows batching multiple topics in one subscription
        std::string depth_level = (config_.depth_levels <= 5) ? "5" : "50";
        std::string topics;
        for (const auto& sym : syms) {
            if (!topics.empty()) topics += ",";
            topics += "/spotMarket/level2Depth" + depth_level + ":" + sym;
        }
        result += R"({"id":")" + std::to_string(req_id++) +
                  R"(","type":"subscribe","topic":")" + topics +
                  R"(","privateChannel":false,"response":true})";
        result += "\n";
    }

    return result;
}

// =============================================================================
// Ticker Parser (BBO)
// =============================================================================

void KucoinWsInput::parse_ticker(std::string_view symbol, dom::object& data) {
    const auto* entry = symbol_cache().lookup(symbol);

    venue_quote_t quote{};
    init_quote_kucoin(quote, symbol);

    std::string_view sv;
    if (!data["bestBid"].get_string().get(sv)) fast_parse::parse_double(sv, quote.bid);
    if (!data["bestBidSize"].get_string().get(sv)) fast_parse::parse_double(sv, quote.bid_size);
    if (!data["bestAsk"].get_string().get(sv)) fast_parse::parse_double(sv, quote.ask);
    if (!data["bestAskSize"].get_string().get(sv)) fast_parse::parse_double(sv, quote.ask_size);

    quote.ts_local = timer::mono_ns();

    if (entry) {
        quote.instrument_id = entry->instrument_id;
        quote.i0 = entry->i0;
        quote.j0 = entry->j0;
        quote.indices_valid = entry->resolved;
    }

    emit_quote(quote);
}

// =============================================================================
// Match/Trade Parser
// =============================================================================

void KucoinWsInput::parse_match(dom::object& data) {
    std::string_view sym_sv;
    if (data["symbol"].get_string().get(sym_sv)) return;

    const auto* entry = symbol_cache().lookup(sym_sv);

    venue_trade_t trade{};
    init_trade_kucoin(trade, sym_sv);

    std::string_view sv;
    if (!data["price"].get_string().get(sv)) fast_parse::parse_double(sv, trade.price);
    if (!data["size"].get_string().get(sv)) fast_parse::parse_double(sv, trade.size);
    if (!data["side"].get_string().get(sv)) trade.is_buy = (sv == "buy") ? 1 : 0;
    if (!data["tradeId"].get_string().get(sv)) {
        fast_parse::copy_to_buffer(sv, trade.trade_id, sizeof(trade.trade_id));
    }

    trade.ts_local = timer::mono_ns();

    if (entry) {
        trade.instrument_id = entry->instrument_id;
    }

    emit_trade(trade);
}

// =============================================================================
// Depth Parser
// =============================================================================

void KucoinWsInput::parse_depth(std::string_view symbol, dom::object& data) {
    const auto* entry = symbol_cache().lookup(symbol);
    std::string sym(symbol);

    venue_quote_t quote{};
    bool emit = false;

    {
        std::lock_guard<std::mutex> lock(books_mtx_);
        auto& book = books_[sym];
        book.bids.clear();
        book.asks.clear();

        auto process_side = [](dom::array& arr, auto& book_side) {
            for (dom::element lvl : arr) {
                if (!lvl.is_array()) continue;
                dom::array level_arr = lvl.get_array().value();
                if (level_arr.size() < 2) continue;
                double px = 0.0, qty = 0.0;
                auto px_elem = level_arr.at(0);
                auto qty_elem = level_arr.at(1);
                if (px_elem.is_string()) fast_parse::parse_double(px_elem.get_string().value(), px);
                if (qty_elem.is_string()) fast_parse::parse_double(qty_elem.get_string().value(), qty);
                if (qty > 0.0) book_side[px] = qty;
            }
        };

        auto bids_result = data["bids"];
        if (!bids_result.error() && bids_result.is_array()) {
            dom::array bids_arr = bids_result.get_array().value();
            process_side(bids_arr, book.bids);
        }

        auto asks_result = data["asks"];
        if (!asks_result.error() && asks_result.is_array()) {
            dom::array asks_arr = asks_result.get_array().value();
            process_side(asks_arr, book.asks);
        }

        book.ready = true;

        if (book.ready && !book.bids.empty() && !book.asks.empty()) {
            init_quote_kucoin(quote, symbol);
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

// =============================================================================
// Helpers
// =============================================================================

void KucoinWsInput::init_quote_kucoin(venue_quote_t& q, std::string_view symbol) {
    q.venue_id = venue_id();
    q.instrument_id = -1;
    fast_parse::copy_to_buffer(symbol, q.symbol, sizeof(q.symbol));
    fast_parse::copy_to_buffer(symbol, q.canonical, sizeof(q.canonical));
}

void KucoinWsInput::init_trade_kucoin(venue_trade_t& t, std::string_view symbol) {
    t.venue_id = venue_id();
    t.instrument_id = -1;
    fast_parse::copy_to_buffer(symbol, t.symbol, sizeof(t.symbol));
    fast_parse::copy_to_buffer(symbol, t.canonical, sizeof(t.canonical));
}

}  // namespace ws
