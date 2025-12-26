/**
 * gateio_ws_input.cpp - Gate.io Market Data WebSocket Implementation
 *
 * Gate.io WebSocket API: https://www.gate.io/docs/developers/apiv4/ws/en/
 */

#include "gateio_ws_input.h"
#include "../common/fast_parser.h"

using namespace simdjson;

namespace ws {

// =============================================================================
// Required: parse_message_impl
// =============================================================================

void GateioWsInput::parse_message_impl(std::string_view msg) {
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(msg.data(), msg.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    std::string_view channel, event;
    if (doc["channel"].get_string().get(channel)) return;

    // Check event type
    if (!doc["event"].get_string().get(event)) {
        if (event == "subscribe") {
            log_event("gateio", "subscribed", "channel=%.*s",
                      static_cast<int>(channel.size()), channel.data());
            return;
        }
        if (event != "update") return;
    }

    auto result = doc["result"];
    if (result.error()) return;

    // Book ticker channel
    if (channel == "spot.book_ticker" && (subscribed_channels() & adapter::CHANNEL_QUOTES)) {
        parse_book_ticker(result);
    }
    // Trades channel
    else if (channel == "spot.trades" && (subscribed_channels() & adapter::CHANNEL_TRADES)) {
        parse_trades(result);
    }
    // Orderbook channel
    else if (channel == "spot.order_book" && (subscribed_channels() & adapter::CHANNEL_DEPTH)) {
        parse_order_book(result);
    }
}

// =============================================================================
// Required: build_subscribe_payload_impl
// =============================================================================

std::string GateioWsInput::build_subscribe_payload_impl(
    const std::vector<std::string>& syms, int channels) const {

    std::string result;
    int64_t ts = std::time(nullptr);

    if (channels & adapter::CHANNEL_QUOTES) {
        for (const auto& sym : syms) {
            result += R"({"time":)" + std::to_string(ts) +
                      R"(,"channel":"spot.book_ticker","event":"subscribe","payload":[")" +
                      sym + R"("]})";
            result += "\n";
        }
    }

    if (channels & adapter::CHANNEL_TRADES) {
        for (const auto& sym : syms) {
            result += R"({"time":)" + std::to_string(ts) +
                      R"(,"channel":"spot.trades","event":"subscribe","payload":[")" +
                      sym + R"("]})";
            result += "\n";
        }
    }

    if (channels & adapter::CHANNEL_DEPTH) {
        // Gate.io supports 20ms interval for 20 levels (fastest available)
        // Options: 100ms, 20ms (20ms only for 20 levels)
        for (const auto& sym : syms) {
            result += R"({"time":)" + std::to_string(ts) +
                      R"(,"channel":"spot.order_book","event":"subscribe","payload":[")" +
                      sym + R"(","20","20ms"]})";
            result += "\n";
        }
    }

    return result;
}

// =============================================================================
// Book Ticker Parser (BBO)
// =============================================================================

void GateioWsInput::parse_book_ticker(dom::element& result) {
    // Format: {"s": "BTC_USDT", "b": "price", "B": "size", "a": "price", "A": "size"}
    std::string_view sym_sv;
    if (result["s"].get_string().get(sym_sv)) return;

    const auto* entry = symbol_cache().lookup(sym_sv);

    venue_quote_t quote{};
    init_quote_gateio(quote, sym_sv);

    std::string_view sv;
    if (!result["b"].get_string().get(sv)) fast_parse::parse_double(sv, quote.bid);
    if (!result["B"].get_string().get(sv)) fast_parse::parse_double(sv, quote.bid_size);
    if (!result["a"].get_string().get(sv)) fast_parse::parse_double(sv, quote.ask);
    if (!result["A"].get_string().get(sv)) fast_parse::parse_double(sv, quote.ask_size);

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
// Trades Parser
// =============================================================================

void GateioWsInput::parse_trades(dom::element& result) {
    std::string_view sym_sv;
    if (result["currency_pair"].get_string().get(sym_sv)) return;

    const auto* entry = symbol_cache().lookup(sym_sv);

    venue_trade_t trade{};
    init_trade_gateio(trade, sym_sv);

    std::string_view sv;
    if (!result["price"].get_string().get(sv)) fast_parse::parse_double(sv, trade.price);
    if (!result["amount"].get_string().get(sv)) fast_parse::parse_double(sv, trade.size);
    if (!result["side"].get_string().get(sv)) trade.is_buy = (sv == "buy") ? 1 : 0;

    trade.ts_local = timer::mono_ns();

    if (entry) {
        trade.instrument_id = entry->instrument_id;
    }

    emit_trade(trade);
}

// =============================================================================
// Orderbook Parser
// =============================================================================

void GateioWsInput::parse_order_book(dom::element& result) {
    // Format: {"s": "BTC_USDT", "u": update_id, "bids": [["price","amt"],...], "asks": [...]}
    std::string_view sym_sv;
    if (result["s"].get_string().get(sym_sv)) return;

    // Extract update ID for sequence gap detection
    int64_t u = -1;
    auto u_result = result["u"];
    if (!u_result.error()) {
        if (u_result.is_int64()) {
            u = u_result.get_int64().value();
        } else if (u_result.is_uint64()) {
            u = static_cast<int64_t>(u_result.get_uint64().value());
        }
    }
    if (u >= 0) {
        check_sequence(sym_sv, u);
    }

    const auto* entry = symbol_cache().lookup(sym_sv);
    std::string sym(sym_sv);

    venue_quote_t quote{};
    bool emit = false;

    {
        std::lock_guard<std::mutex> lock(books_mtx_);
        auto& book = books_[sym];
        book.bids.clear();
        book.asks.clear();

        // Parse bids
        auto bids_result = result["bids"];
        if (!bids_result.error() && bids_result.is_array()) {
            for (auto lvl : bids_result.get_array().value()) {
                if (!lvl.is_array()) continue;
                auto level_arr = lvl.get_array().value();
                if (level_arr.size() < 2) continue;
                double px = 0.0, qty = 0.0;
                std::string_view px_sv, qty_sv;
                auto it = level_arr.begin();
                if (!(*it).get_string().get(px_sv)) fast_parse::parse_double(px_sv, px);
                ++it;
                if (!(*it).get_string().get(qty_sv)) fast_parse::parse_double(qty_sv, qty);
                if (qty > 0.0) book.bids[px] = qty;
            }
        }

        // Parse asks
        auto asks_result = result["asks"];
        if (!asks_result.error() && asks_result.is_array()) {
            for (auto lvl : asks_result.get_array().value()) {
                if (!lvl.is_array()) continue;
                auto level_arr = lvl.get_array().value();
                if (level_arr.size() < 2) continue;
                double px = 0.0, qty = 0.0;
                std::string_view px_sv, qty_sv;
                auto it = level_arr.begin();
                if (!(*it).get_string().get(px_sv)) fast_parse::parse_double(px_sv, px);
                ++it;
                if (!(*it).get_string().get(qty_sv)) fast_parse::parse_double(qty_sv, qty);
                if (qty > 0.0) book.asks[px] = qty;
            }
        }

        book.ready = true;

        if (book.ready && !book.bids.empty() && !book.asks.empty()) {
            init_quote_gateio(quote, sym_sv);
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

void GateioWsInput::init_quote_gateio(venue_quote_t& q, std::string_view symbol) {
    q.venue_id = venue_id();
    q.instrument_id = -1;
    fast_parse::copy_to_buffer(symbol, q.symbol, sizeof(q.symbol));
    fast_parse::copy_to_buffer(symbol, q.canonical, sizeof(q.canonical));
}

void GateioWsInput::init_trade_gateio(venue_trade_t& t, std::string_view symbol) {
    t.venue_id = venue_id();
    t.instrument_id = -1;
    fast_parse::copy_to_buffer(symbol, t.symbol, sizeof(t.symbol));
    fast_parse::copy_to_buffer(symbol, t.canonical, sizeof(t.canonical));
}

// =============================================================================
// Sequence Gap Detection
// =============================================================================

void GateioWsInput::check_sequence(std::string_view symbol, int64_t u) {
    std::string key(symbol);
    std::lock_guard<std::mutex> lock(seq_mtx_);
    seq_states_[key].check_and_update(u);
}

}  // namespace ws
