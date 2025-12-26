/**
 * okx_ws_input.cpp - OKX Market Data WebSocket Implementation
 *
 * Only implements venue-specific parsing logic.
 * All connection/callback/stats handling is in WsInputBase.
 */

#include "okx_ws_input.h"
#include "../common/fast_parser.h"

using namespace simdjson;

namespace ws {

// =============================================================================
// Required: parse_message_impl - Route messages to appropriate parser
// =============================================================================

void OkxWsInput::parse_message_impl(std::string_view msg) {
    // OKX ping/pong at application level
    if (msg == "pong") return;

    // Parse JSON
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(msg.data(), msg.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    // Check for subscription event response
    std::string_view event;
    if (!doc["event"].get_string().get(event)) {
        if (event == "subscribe") {
            std::string_view channel, inst_id;
            auto arg = doc["arg"];
            if (!arg.error()) {
                arg["channel"].get_string().get(channel);
                arg["instId"].get_string().get(inst_id);
            }
            log_event("okx", "subscribed", "channel=%.*s inst=%.*s",
                      static_cast<int>(channel.size()), channel.data(),
                      static_cast<int>(inst_id.size()), inst_id.data());
            return;
        }
        if (event == "error") {
            std::string_view code, error_msg;
            doc["code"].get_string().get(code);
            doc["msg"].get_string().get(error_msg);
            emit_error(error_msg);
            return;
        }
    }

    // Parse channel and instrument from arg
    std::string_view channel, inst_id;
    auto arg = doc["arg"];
    if (arg.error()) return;
    if (arg["channel"].get_string().get(channel)) return;
    if (arg["instId"].get_string().get(inst_id)) return;

    // Get data array
    auto data_result = doc["data"];
    if (data_result.error()) return;
    dom::array data;
    if (data_result.get_array().get(data)) return;

    // Route to parser based on channel
    if (channel == "bbo-tbt") {
        if (subscribed_channels() & adapter::CHANNEL_QUOTES) {
            parse_bbo(inst_id, data);
        }
    }
    else if (channel == "trades") {
        if (subscribed_channels() & adapter::CHANNEL_TRADES) {
            parse_trades(inst_id, data);
        }
    }
    else if (channel == "books" || channel == "books5") {
        if (subscribed_channels() & adapter::CHANNEL_DEPTH) {
            std::string_view action;
            doc["action"].get_string().get(action);
            bool is_snapshot = (action == "snapshot" || channel == "books5");
            parse_books(inst_id, data, is_snapshot);
        }
    }
}

// =============================================================================
// Required: build_subscribe_payload_impl - OKX subscription format
// =============================================================================

std::string OkxWsInput::build_subscribe_payload_impl(
    const std::vector<std::string>& syms, int channels) const {

    // OKX format: {"op":"subscribe","args":[{"channel":"bbo-tbt","instId":"BTC-USDT"},...]}
    std::string payload = R"({"op":"subscribe","args":[)";
    bool first = true;

    for (const auto& sym : syms) {
        if (channels & adapter::CHANNEL_QUOTES) {
            if (!first) payload += ',';
            payload += R"({"channel":"bbo-tbt","instId":")" + sym + R"("})";
            first = false;
        }
        if (channels & adapter::CHANNEL_TRADES) {
            if (!first) payload += ',';
            payload += R"({"channel":"trades","instId":")" + sym + R"("})";
            first = false;
        }
        if (channels & adapter::CHANNEL_DEPTH) {
            if (!first) payload += ',';
            payload += R"({"channel":"books","instId":")" + sym + R"("})";
            first = false;
        }
    }

    payload += "]}";
    return payload;
}

// =============================================================================
// BBO Parser
// =============================================================================

void OkxWsInput::parse_bbo(std::string_view inst_id, dom::array& data) {
    const auto* entry = symbol_cache().lookup(inst_id);

    for (auto item : data) {
        venue_quote_t quote{};
        init_quote_okx(quote, inst_id);

        // OKX BBO: {"bids":[["price","qty","","count"]], "asks":[...]}
        auto bids = item["bids"];
        if (!bids.error() && bids.is_array()) {
            for (auto lvl : bids.get_array().value()) {
                if (!lvl.is_array()) continue;
                auto arr = lvl.get_array().value();
                auto it = arr.begin();
                std::string_view sv;
                if (it != arr.end() && !(*it).get_string().get(sv)) {
                    fast_parse::parse_double(sv, quote.bid);
                    ++it;
                }
                if (it != arr.end() && !(*it).get_string().get(sv)) {
                    fast_parse::parse_double(sv, quote.bid_size);
                }
                break;
            }
        }

        auto asks = item["asks"];
        if (!asks.error() && asks.is_array()) {
            for (auto lvl : asks.get_array().value()) {
                if (!lvl.is_array()) continue;
                auto arr = lvl.get_array().value();
                auto it = arr.begin();
                std::string_view sv;
                if (it != arr.end() && !(*it).get_string().get(sv)) {
                    fast_parse::parse_double(sv, quote.ask);
                    ++it;
                }
                if (it != arr.end() && !(*it).get_string().get(sv)) {
                    fast_parse::parse_double(sv, quote.ask_size);
                }
                break;
            }
        }

        quote.ts_local = timer::mono_ns();

        // Use WsInputBase helper to fill indices from cache
        if (entry) {
            quote.instrument_id = entry->instrument_id;
            quote.i0 = entry->i0;
            quote.j0 = entry->j0;
            quote.indices_valid = entry->resolved;
        }

        emit_quote(quote);  // WsInputBase method
    }
}

// =============================================================================
// Trades Parser
// =============================================================================

void OkxWsInput::parse_trades(std::string_view inst_id, dom::array& data) {
    const auto* entry = symbol_cache().lookup(inst_id);

    for (auto item : data) {
        venue_trade_t trade{};
        init_trade_okx(trade, inst_id);

        std::string_view sv;
        if (!item["px"].get_string().get(sv)) {
            fast_parse::parse_double(sv, trade.price);
        }
        if (!item["sz"].get_string().get(sv)) {
            fast_parse::parse_double(sv, trade.size);
        }
        if (!item["side"].get_string().get(sv)) {
            trade.is_buy = (sv == "buy") ? 1 : 0;
        }

        trade.ts_local = timer::mono_ns();

        if (entry) {
            trade.instrument_id = entry->instrument_id;
        }

        emit_trade(trade);  // WsInputBase method
    }
}

// =============================================================================
// Books Parser (Incremental)
// =============================================================================

void OkxWsInput::parse_books(std::string_view inst_id, dom::array& data, bool is_snapshot) {
    std::string sym(inst_id);
    const auto* entry = symbol_cache().lookup(inst_id);
    venue_quote_t quote{};
    bool emit = false;

    {
        std::lock_guard<std::mutex> lock(books_mtx_);
        auto& book = books_[sym];

        if (is_snapshot) {
            book.bids.clear();
            book.asks.clear();
        }

        for (auto item : data) {
            // Extract seqId for sequence gap detection
            int64_t seq_id = -1;
            auto seq_result = item["seqId"];
            if (!seq_result.error()) {
                if (seq_result.is_int64()) {
                    seq_id = seq_result.get_int64().value();
                } else if (seq_result.is_string()) {
                    std::string_view sv;
                    if (!seq_result.get_string().get(sv)) {
                        seq_id = std::strtoll(sv.data(), nullptr, 10);
                    }
                }
            }
            if (seq_id >= 0) {
                check_sequence(inst_id, seq_id);
            }

            auto bids = item["bids"];
            if (!bids.error() && bids.is_array()) {
                for (auto lvl : bids.get_array().value()) {
                    if (!lvl.is_array()) continue;
                    auto arr = lvl.get_array().value();
                    auto it = arr.begin();
                    double px = 0.0, qty = 0.0;
                    std::string_view sv;
                    if (it != arr.end() && !(*it).get_string().get(sv)) {
                        fast_parse::parse_double(sv, px);
                        ++it;
                    }
                    if (it != arr.end() && !(*it).get_string().get(sv)) {
                        fast_parse::parse_double(sv, qty);
                    }
                    if (qty == 0.0) book.bids.erase(px);
                    else book.bids[px] = qty;
                }
            }

            auto asks = item["asks"];
            if (!asks.error() && asks.is_array()) {
                for (auto lvl : asks.get_array().value()) {
                    if (!lvl.is_array()) continue;
                    auto arr = lvl.get_array().value();
                    auto it = arr.begin();
                    double px = 0.0, qty = 0.0;
                    std::string_view sv;
                    if (it != arr.end() && !(*it).get_string().get(sv)) {
                        fast_parse::parse_double(sv, px);
                        ++it;
                    }
                    if (it != arr.end() && !(*it).get_string().get(sv)) {
                        fast_parse::parse_double(sv, qty);
                    }
                    if (qty == 0.0) book.asks.erase(px);
                    else book.asks[px] = qty;
                }
            }
        }

        if (is_snapshot) book.ready = true;

        if (book.ready && !book.bids.empty() && !book.asks.empty()) {
            init_quote_okx(quote, inst_id);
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

void OkxWsInput::init_quote_okx(venue_quote_t& q, std::string_view inst_id) {
    q.venue_id = venue_id();
    q.instrument_id = -1;
    fast_parse::copy_to_buffer(inst_id, q.symbol, sizeof(q.symbol));
    fast_parse::copy_to_buffer(inst_id, q.canonical, sizeof(q.canonical));
}

void OkxWsInput::init_trade_okx(venue_trade_t& t, std::string_view inst_id) {
    t.venue_id = venue_id();
    t.instrument_id = -1;
    fast_parse::copy_to_buffer(inst_id, t.symbol, sizeof(t.symbol));
    fast_parse::copy_to_buffer(inst_id, t.canonical, sizeof(t.canonical));
}

// =============================================================================
// Sequence Gap Detection
// =============================================================================

void OkxWsInput::check_sequence(std::string_view inst_id, int64_t seq) {
    std::string key(inst_id);
    std::lock_guard<std::mutex> lock(seq_mtx_);
    seq_states_[key].check_and_update(seq);
}

}  // namespace ws
