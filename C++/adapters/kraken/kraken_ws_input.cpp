/**
 * kraken_ws_input.cpp - Kraken Market Data WebSocket Implementation
 *
 * Kraken WebSocket API: https://docs.kraken.com/websockets/
 * Note: Kraken WS uses unique array format: [channelID, data, channelName, pair]
 */

#include "kraken_ws_input.h"
#include "../common/fast_parser.h"

using namespace simdjson;

namespace ws {

// =============================================================================
// Required: parse_message_impl
// =============================================================================

void KrakenWsInput::parse_message_impl(std::string_view msg) {
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(msg.data(), msg.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    // Handle object messages (events)
    if (doc.is_object()) {
        std::string_view event_sv;
        auto event = doc["event"];
        if (!event.error() && event.is_string()) {
            event_sv = event.get_string().value();
        }

        if (event_sv == "subscriptionStatus") {
            std::string_view status_sv;
            if (!doc["status"].get_string().get(status_sv)) {
                if (status_sv == "subscribed") {
                    log_event("kraken", "subscribed", "success");
                } else if (status_sv == "error") {
                    std::string_view error_sv;
                    doc["errorMessage"].get_string().get(error_sv);
                    log_event("kraken", "sub_error", "msg=%.*s",
                              static_cast<int>(error_sv.size()), error_sv.data());
                }
            }
            return;
        }
        if (event_sv == "heartbeat" || event_sv == "pong") {
            return;
        }
        if (event_sv == "systemStatus") {
            return;
        }
        return;
    }

    // Data messages are arrays: [channelID, data, channelName, pair]
    if (!doc.is_array()) return;
    dom::array arr = doc.get_array().value();

    const size_t arr_size = arr.size();
    if (arr_size < 3) return;

    // Last element is the pair
    dom::element last_elem = arr.at(arr_size - 1);
    if (!last_elem.is_string()) return;
    std::string_view pair_sv = last_elem.get_string().value();
    if (pair_sv.empty()) return;

    // Second-to-last is the channel name
    dom::element channel_elem = arr.at(arr_size - 2);
    std::string_view channel_sv;
    if (channel_elem.is_string()) {
        channel_sv = channel_elem.get_string().value();
    }

    // Ticker channel
    if (channel_sv == "ticker" && (subscribed_channels() & adapter::CHANNEL_QUOTES)) {
        dom::element data_elem = arr.at(1);
        if (!data_elem.is_object()) return;
        dom::object data = data_elem.get_object().value();
        parse_ticker(pair_sv, data);
        return;
    }

    // Trade channel
    if (channel_sv == "trade" && (subscribed_channels() & adapter::CHANNEL_TRADES)) {
        dom::element data_elem = arr.at(1);
        if (!data_elem.is_array()) return;
        dom::array trades = data_elem.get_array().value();
        parse_trade(pair_sv, trades);
        return;
    }

    // Book channel (book-10, book-25, etc.)
    if (channel_sv.size() >= 4 && channel_sv.substr(0, 4) == "book") {
        if (subscribed_channels() & adapter::CHANNEL_DEPTH) {
            // Check for snapshot (has "as"/"bs") or delta (has "a"/"b")
            bool is_snapshot = false;
            for (size_t i = 1; i < arr_size - 2; ++i) {
                dom::element data_elem = arr.at(i);
                if (data_elem.is_object()) {
                    dom::object data = data_elem.get_object().value();
                    if (!data["as"].error() || !data["bs"].error()) {
                        is_snapshot = true;
                        break;
                    }
                }
            }
            parse_book(pair_sv, arr, is_snapshot);
        }
    }
}

// =============================================================================
// Required: build_subscribe_payload_impl
// =============================================================================

std::string KrakenWsInput::build_subscribe_payload_impl(
    const std::vector<std::string>& syms, int channels) const {

    // Kraken requires separate subscription messages per channel
    // We'll return multiple messages concatenated with a delimiter
    // The base class will need to handle this, or we send them individually

    std::string result;

    if (channels & adapter::CHANNEL_QUOTES) {
        result += R"({"event":"subscribe","pair":[)";
        bool first = true;
        for (const auto& sym : syms) {
            if (!first) result += ',';
            result += "\"" + sym + "\"";
            first = false;
        }
        result += R"(],"subscription":{"name":"ticker"}})";
        result += "\n";
    }

    if (channels & adapter::CHANNEL_TRADES) {
        result += R"({"event":"subscribe","pair":[)";
        bool first = true;
        for (const auto& sym : syms) {
            if (!first) result += ',';
            result += "\"" + sym + "\"";
            first = false;
        }
        result += R"(],"subscription":{"name":"trade"}})";
        result += "\n";
    }

    if (channels & adapter::CHANNEL_DEPTH) {
        result += R"({"event":"subscribe","pair":[)";
        bool first = true;
        for (const auto& sym : syms) {
            if (!first) result += ',';
            result += "\"" + sym + "\"";
            first = false;
        }
        result += R"(],"subscription":{"name":"book","depth":)" + std::to_string(config_.depth_levels) + "}}";
    }

    return result;
}

// =============================================================================
// Ticker Parser (BBO)
// =============================================================================

void KrakenWsInput::parse_ticker(std::string_view pair, dom::object& data) {
    const auto* entry = symbol_cache().lookup(pair);

    venue_quote_t quote{};
    init_quote_kraken(quote, pair);

    // Kraken ticker: {"b":["price","lot_size","lot_volume"],"a":["price","lot_size","lot_volume"]}
    auto b_result = data["b"];
    if (!b_result.error() && b_result.is_array()) {
        auto b_arr = b_result.get_array().value();
        auto it = b_arr.begin();
        if (it != b_arr.end()) {
            if ((*it).is_string()) {
                fast_parse::parse_double((*it).get_string().value(), quote.bid);
            }
            ++it;  // skip lot_size
            ++it;
            if (it != b_arr.end() && (*it).is_string()) {
                fast_parse::parse_double((*it).get_string().value(), quote.bid_size);
            }
        }
    }

    auto a_result = data["a"];
    if (!a_result.error() && a_result.is_array()) {
        auto a_arr = a_result.get_array().value();
        auto it = a_arr.begin();
        if (it != a_arr.end()) {
            if ((*it).is_string()) {
                fast_parse::parse_double((*it).get_string().value(), quote.ask);
            }
            ++it;
            ++it;
            if (it != a_arr.end() && (*it).is_string()) {
                fast_parse::parse_double((*it).get_string().value(), quote.ask_size);
            }
        }
    }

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

void KrakenWsInput::parse_trade(std::string_view pair, dom::array& trades) {
    const auto* entry = symbol_cache().lookup(pair);

    // Kraken trades: [[price, volume, time, side, orderType, misc], ...]
    for (auto trade_elem : trades) {
        if (!trade_elem.is_array()) continue;
        auto fields = trade_elem.get_array().value();
        if (fields.size() < 4) continue;

        venue_trade_t trade{};
        init_trade_kraken(trade, pair);

        auto it = fields.begin();
        // [0] = price
        if ((*it).is_string()) {
            fast_parse::parse_double((*it).get_string().value(), trade.price);
        }
        ++it;
        // [1] = volume
        if ((*it).is_string()) {
            fast_parse::parse_double((*it).get_string().value(), trade.size);
        }
        ++it;
        // [2] = time (skip)
        ++it;
        // [3] = side ("b" or "s")
        if ((*it).is_string()) {
            std::string_view side = (*it).get_string().value();
            trade.is_buy = (side == "b") ? 1 : 0;
        }

        trade.ts_local = timer::mono_ns();

        if (entry) {
            trade.instrument_id = entry->instrument_id;
        }

        emit_trade(trade);
    }
}

// =============================================================================
// Orderbook Parser
// =============================================================================

void KrakenWsInput::parse_book(std::string_view pair, dom::array& arr, bool is_snapshot) {
    std::string sym(pair);
    const auto* entry = symbol_cache().lookup(pair);
    venue_quote_t quote{};
    bool emit = false;

    {
        std::lock_guard<std::mutex> lock(books_mtx_);
        auto& book = books_[sym];

        const size_t arr_size = arr.size();

        for (size_t i = 1; i < arr_size - 2; ++i) {
            dom::element data_elem = arr.at(i);
            if (!data_elem.is_object()) continue;
            dom::object data = data_elem.get_object().value();

            // Snapshot fields: "as", "bs"
            auto as_result = data["as"];
            auto bs_result = data["bs"];
            if (!as_result.error() || !bs_result.error()) {
                book.bids.clear();
                book.asks.clear();

                if (!bs_result.error() && bs_result.is_array()) {
                    for (auto lvl : bs_result.get_array().value()) {
                        if (!lvl.is_array()) continue;
                        auto lvl_arr = lvl.get_array().value();
                        auto it = lvl_arr.begin();
                        double px = 0.0, qty = 0.0;
                        if (it != lvl_arr.end() && (*it).is_string()) {
                            fast_parse::parse_double((*it).get_string().value(), px);
                            ++it;
                        }
                        if (it != lvl_arr.end() && (*it).is_string()) {
                            fast_parse::parse_double((*it).get_string().value(), qty);
                        }
                        if (qty > 0.0) book.bids[px] = qty;
                    }
                }

                if (!as_result.error() && as_result.is_array()) {
                    for (auto lvl : as_result.get_array().value()) {
                        if (!lvl.is_array()) continue;
                        auto lvl_arr = lvl.get_array().value();
                        auto it = lvl_arr.begin();
                        double px = 0.0, qty = 0.0;
                        if (it != lvl_arr.end() && (*it).is_string()) {
                            fast_parse::parse_double((*it).get_string().value(), px);
                            ++it;
                        }
                        if (it != lvl_arr.end() && (*it).is_string()) {
                            fast_parse::parse_double((*it).get_string().value(), qty);
                        }
                        if (qty > 0.0) book.asks[px] = qty;
                    }
                }
                book.ready = true;
            }

            // Delta fields: "a", "b"
            auto a_result = data["a"];
            if (!a_result.error() && a_result.is_array()) {
                for (auto lvl : a_result.get_array().value()) {
                    if (!lvl.is_array()) continue;
                    auto lvl_arr = lvl.get_array().value();
                    auto it = lvl_arr.begin();
                    double px = 0.0, qty = 0.0;
                    if (it != lvl_arr.end() && (*it).is_string()) {
                        fast_parse::parse_double((*it).get_string().value(), px);
                        ++it;
                    }
                    if (it != lvl_arr.end() && (*it).is_string()) {
                        fast_parse::parse_double((*it).get_string().value(), qty);
                    }
                    if (qty == 0.0) book.asks.erase(px);
                    else book.asks[px] = qty;
                }
            }

            auto b_result = data["b"];
            if (!b_result.error() && b_result.is_array()) {
                for (auto lvl : b_result.get_array().value()) {
                    if (!lvl.is_array()) continue;
                    auto lvl_arr = lvl.get_array().value();
                    auto it = lvl_arr.begin();
                    double px = 0.0, qty = 0.0;
                    if (it != lvl_arr.end() && (*it).is_string()) {
                        fast_parse::parse_double((*it).get_string().value(), px);
                        ++it;
                    }
                    if (it != lvl_arr.end() && (*it).is_string()) {
                        fast_parse::parse_double((*it).get_string().value(), qty);
                    }
                    if (qty == 0.0) book.bids.erase(px);
                    else book.bids[px] = qty;
                }
            }
        }

        if (book.ready && !book.bids.empty() && !book.asks.empty()) {
            init_quote_kraken(quote, pair);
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

void KrakenWsInput::init_quote_kraken(venue_quote_t& q, std::string_view pair) {
    q.venue_id = venue_id();
    q.instrument_id = -1;
    fast_parse::copy_to_buffer(pair, q.symbol, sizeof(q.symbol));
    fast_parse::copy_to_buffer(pair, q.canonical, sizeof(q.canonical));
}

void KrakenWsInput::init_trade_kraken(venue_trade_t& t, std::string_view pair) {
    t.venue_id = venue_id();
    t.instrument_id = -1;
    fast_parse::copy_to_buffer(pair, t.symbol, sizeof(t.symbol));
    fast_parse::copy_to_buffer(pair, t.canonical, sizeof(t.canonical));
}

}  // namespace ws
