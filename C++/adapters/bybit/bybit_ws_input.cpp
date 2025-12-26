/**
 * bybit_ws_input.cpp - Bybit Market Data WebSocket Implementation
 */

#include "bybit_ws_input.h"
#include "../common/fast_parser.h"

using namespace simdjson;

namespace ws {

// =============================================================================
// Required: parse_message_impl
// =============================================================================

void BybitWsInput::parse_message_impl(std::string_view msg) {
    auto& parser = fast_json::get_parser();
    padded_string padded(msg.data(), msg.size());
    auto doc_result = parser.iterate(padded);
    if (doc_result.error()) return;
    auto doc = std::move(doc_result).value_unsafe();

    // Handle pong response
    auto op_result = doc["op"];
    if (!op_result.error()) {
        auto op_str = op_result.get_string();
        if (!op_str.error()) {
            std::string_view op = op_str.value_unsafe();
            if (op == "pong") return;
            if (op == "subscribe") {
                // Subscription confirmation
                auto success = doc["success"];
                if (!success.error() && success.get_bool().value_unsafe()) {
                    log_event("bybit", "subscribed", "success");
                }
                return;
            }
        }
    }

    // Get topic - format: "channel.symbol" (e.g., "tickers.BTCUSDT")
    auto topic_result = doc["topic"];
    if (topic_result.error()) return;
    std::string_view topic = topic_result.get_string().value_unsafe();

    // Extract symbol from topic (after last dot)
    size_t last_dot = topic.rfind('.');
    if (last_dot == std::string_view::npos) return;
    std::string_view symbol = topic.substr(last_dot + 1);

    // Check if snapshot or delta
    bool is_snapshot = false;
    auto type_result = doc["type"];
    if (!type_result.error()) {
        auto type_str = type_result.get_string();
        if (!type_str.error()) {
            is_snapshot = (type_str.value_unsafe() == "snapshot");
        }
    }

    // Get data
    auto data_result = doc["data"];
    if (data_result.error()) return;

    // Route based on channel prefix
    if (topic.rfind("tickers.", 0) == 0) {
        if (subscribed_channels() & adapter::CHANNEL_QUOTES) {
            auto data = data_result.get_object();
            if (!data.error()) {
                auto data_obj = data.value_unsafe();
                parse_tickers(symbol, data_obj);
            }
        }
    }
    else if (topic.rfind("publicTrade.", 0) == 0) {
        if (subscribed_channels() & adapter::CHANNEL_TRADES) {
            auto data = data_result.get_array();
            if (!data.error()) {
                auto data_arr = data.value_unsafe();
                parse_trades(symbol, data_arr);
            }
        }
    }
    else if (topic.rfind("orderbook.", 0) == 0) {
        if (subscribed_channels() & adapter::CHANNEL_DEPTH) {
            auto data = data_result.get_object();
            if (!data.error()) {
                auto data_obj = data.value_unsafe();
                parse_orderbook(symbol, data_obj, is_snapshot);
            }
        }
    }
}

// =============================================================================
// Required: build_subscribe_payload_impl
// =============================================================================

std::string BybitWsInput::build_subscribe_payload_impl(
    const std::vector<std::string>& syms, int channels) const {

    // Bybit format: {"op":"subscribe","args":["tickers.BTCUSDT","publicTrade.BTCUSDT"]}
    std::string payload = R"({"op":"subscribe","args":[)";
    bool first = true;

    for (const auto& sym : syms) {
        if (channels & adapter::CHANNEL_QUOTES) {
            if (!first) payload += ',';
            payload += "\"tickers." + sym + "\"";
            first = false;
        }
        if (channels & adapter::CHANNEL_TRADES) {
            if (!first) payload += ',';
            payload += "\"publicTrade." + sym + "\"";
            first = false;
        }
        if (channels & adapter::CHANNEL_DEPTH) {
            if (!first) payload += ',';
            payload += "\"orderbook." + std::to_string(config_.depth_levels) + "." + sym + "\"";
            first = false;
        }
    }

    payload += "]}";
    return payload;
}

// =============================================================================
// Tickers Parser (BBO)
// =============================================================================

void BybitWsInput::parse_tickers(std::string_view symbol, ondemand::object& data) {
    const auto* entry = symbol_cache().lookup(symbol);

    venue_quote_t quote{};
    init_quote_bybit(quote, symbol);

    // Bybit ticker format: {"bid1Price":"...", "bid1Size":"...", "ask1Price":"...", "ask1Size":"..."}
    auto bid_px = data["bid1Price"].get_string();
    auto bid_sz = data["bid1Size"].get_string();
    auto ask_px = data["ask1Price"].get_string();
    auto ask_sz = data["ask1Size"].get_string();

    if (!bid_px.error()) fast_parse::parse_double(bid_px.value_unsafe(), quote.bid);
    if (!bid_sz.error()) fast_parse::parse_double(bid_sz.value_unsafe(), quote.bid_size);
    if (!ask_px.error()) fast_parse::parse_double(ask_px.value_unsafe(), quote.ask);
    if (!ask_sz.error()) fast_parse::parse_double(ask_sz.value_unsafe(), quote.ask_size);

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

void BybitWsInput::parse_trades(std::string_view symbol, ondemand::array& data) {
    const auto* entry = symbol_cache().lookup(symbol);

    for (auto trade_elem : data) {
        auto td = trade_elem.get_object();
        if (td.error()) continue;
        auto trade_obj = td.value_unsafe();

        venue_trade_t trade{};
        init_trade_bybit(trade, symbol);

        // Bybit trade format: {"p":"price", "v":"size", "S":"Buy/Sell"}
        auto px = trade_obj["p"].get_string();
        auto sz = trade_obj["v"].get_string();
        auto side = trade_obj["S"].get_string();

        if (!px.error()) fast_parse::parse_double(px.value_unsafe(), trade.price);
        if (!sz.error()) fast_parse::parse_double(sz.value_unsafe(), trade.size);
        if (!side.error()) trade.is_buy = (side.value_unsafe() == "Buy") ? 1 : 0;

        trade.ts_local = timer::mono_ns();

        if (entry) {
            trade.instrument_id = entry->instrument_id;
        }

        emit_trade(trade);
    }
}

// =============================================================================
// Orderbook Parser (Incremental)
// =============================================================================

void BybitWsInput::parse_orderbook(std::string_view symbol, ondemand::object& data, bool is_snapshot) {
    std::string sym(symbol);
    const auto* entry = symbol_cache().lookup(symbol);
    venue_quote_t quote{};
    bool emit = false;

    // Extract update ID for sequence gap detection
    auto u_result = data["u"].get_uint64();
    if (!u_result.error()) {
        check_sequence(symbol, u_result.value_unsafe());
    }

    {
        std::lock_guard<std::mutex> lock(books_mtx_);
        auto& book = books_[sym];

        if (is_snapshot) {
            book.bids.clear();
            book.asks.clear();
        }

        // Bybit orderbook: {"b":[["price","qty"],...], "a":[["price","qty"],...]}
        auto b_arr = data["b"].get_array();
        if (!b_arr.error()) {
            for (auto lvl : b_arr.value_unsafe()) {
                auto arr = lvl.get_array();
                if (arr.error()) continue;
                auto arr_val = arr.value_unsafe();
                auto it = arr_val.begin();
                double px = 0.0, qty = 0.0;

                auto px_result = (*it).get_string();
                if (!px_result.error()) {
                    fast_parse::parse_double(px_result.value_unsafe(), px);
                }
                ++it;
                auto qty_result = (*it).get_string();
                if (!qty_result.error()) {
                    fast_parse::parse_double(qty_result.value_unsafe(), qty);
                }

                if (is_snapshot) {
                    if (qty > 0.0) book.bids[px] = qty;
                } else {
                    if (qty == 0.0) book.bids.erase(px);
                    else book.bids[px] = qty;
                }
            }
        }

        auto a_arr = data["a"].get_array();
        if (!a_arr.error()) {
            for (auto lvl : a_arr.value_unsafe()) {
                auto arr = lvl.get_array();
                if (arr.error()) continue;
                auto arr_val = arr.value_unsafe();
                auto it = arr_val.begin();
                double px = 0.0, qty = 0.0;

                auto px_result = (*it).get_string();
                if (!px_result.error()) {
                    fast_parse::parse_double(px_result.value_unsafe(), px);
                }
                ++it;
                auto qty_result = (*it).get_string();
                if (!qty_result.error()) {
                    fast_parse::parse_double(qty_result.value_unsafe(), qty);
                }

                if (is_snapshot) {
                    if (qty > 0.0) book.asks[px] = qty;
                } else {
                    if (qty == 0.0) book.asks.erase(px);
                    else book.asks[px] = qty;
                }
            }
        }

        if (is_snapshot) book.ready = true;

        if (book.ready && !book.bids.empty() && !book.asks.empty()) {
            init_quote_bybit(quote, symbol);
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

void BybitWsInput::init_quote_bybit(venue_quote_t& q, std::string_view symbol) {
    q.venue_id = venue_id();
    q.instrument_id = -1;
    fast_parse::copy_to_buffer(symbol, q.symbol, sizeof(q.symbol));
    fast_parse::copy_to_buffer(symbol, q.canonical, sizeof(q.canonical));
}

void BybitWsInput::init_trade_bybit(venue_trade_t& t, std::string_view symbol) {
    t.venue_id = venue_id();
    t.instrument_id = -1;
    fast_parse::copy_to_buffer(symbol, t.symbol, sizeof(t.symbol));
    fast_parse::copy_to_buffer(symbol, t.canonical, sizeof(t.canonical));
}

// =============================================================================
// Sequence Gap Detection
// =============================================================================

void BybitWsInput::check_sequence(std::string_view symbol, uint64_t u) {
    std::string key(symbol);
    std::lock_guard<std::mutex> lock(seq_mtx_);
    seq_states_[key].check_and_update(u);
}

}  // namespace ws
