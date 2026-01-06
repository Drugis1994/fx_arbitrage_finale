/**
 * binance_ws_input.cpp - Binance Market Data WebSocket Implementation
 *
 * Clean, minimal implementation using:
 * - WsClientAsync for async WebSocket
 * - simdjson ondemand for hot path parsing
 * - FastSymbolCache for O(1) symbol lookups
 */

#include "binance_ws_input.h"
#include "parsing/fast_parser.h"
#include "utils/logger.h"
#include "utils/units.h"
#include "venue/venue_symbol_normalizer.h"
#include "core/config/params.h"

#include <nlohmann/json.hpp>
#include <simdjson.h>
#include <algorithm>
#include <cctype>

using json = nlohmann::json;
using namespace simdjson;

namespace adapter {

// =============================================================================
// simdjson helpers (extract numbers that may be strings)
// =============================================================================
namespace {

inline double sj_double(ondemand::value& v) {
    auto d = v.get_double();
    if (!d.error()) return d.value_unsafe();
    auto sv = v.get_string();
    if (!sv.error()) {
        double out;
        if (fast_parse::parse_double(sv.value_unsafe(), out)) return out;
    }
    return 0.0;
}

inline uint64_t sj_uint64(ondemand::value& v) {
    auto u = v.get_uint64();
    if (!u.error()) return u.value_unsafe();
    auto sv = v.get_string();
    if (!sv.error()) {
        uint64_t out;
        if (fast_parse::parse_uint64(sv.value_unsafe(), out)) return out;
    }
    return 0;
}

inline std::string to_lower(std::string s) {
    std::transform(s.begin(), s.end(), s.begin(), ::tolower);
    return s;
}

} // anonymous namespace

// =============================================================================
// Construction / Destruction
// =============================================================================
BinanceWsInput::BinanceWsInput(boost::asio::io_context& ioc)
    : ioc_(ioc)
    , msg_count_start_ns_(mono_ns_fast())
{
}

BinanceWsInput::~BinanceWsInput() {
    disconnect();
}

// =============================================================================
// Connection Lifecycle
// =============================================================================
bool BinanceWsInput::connect(const std::vector<std::string>& symbols, int channels) {
    if (symbols.empty()) {
        log_warn("binance_ws_input", "connect", "no symbols provided");
        return false;
    }

    subscribed_channels_ = channels;

    // Build symbol cache with pre-resolved lookups
    for (size_t i = 0; i < symbols.size(); ++i) {
        std::string canonical = sym_to_canonical(symbols[i]);
        std::string venue_sym = sym_to_venue(canonical, VENUE_BINANCE);

        sym_cache_.add(canonical, venue_sym,
                       static_cast<int32_t>(i),
                       config_.venue_id,
                       -1, -1, 0);  // i0, j0, resolved - set later if needed
    }

    // Build WebSocket URL and subscription payload
    std::string url = build_ws_url();
    std::string payload = build_subscribe_payload(symbols, channels);

    log_info("binance_ws_input", "connect", "url=%s symbols=%zu channels=%d",
             url.c_str(), symbols.size(), channels);

    // Create WebSocket client
    ws_ = std::make_shared<WsClientAsync>(
        ioc_,
        url,
        [this](std::string_view msg) { handle_message(msg); },
        [this](std::string_view err) { handle_error(err); }
    );

    ws_->set_ping_interval(config_.ping_interval_sec);
    ws_->set_on_connect([this]() { handle_connect(); });
    ws_->set_sub_delay_ms(params::network::BINANCE_SUB_DELAY_MS);  // Binance rate limit: 5 msg/sec

    // Set subscription payloads (may be multiple for large symbol sets)
    if (!payload.empty()) {
        size_t start = 0;
        size_t end = payload.find('\n');
        bool first = true;
        while (end != std::string::npos) {
            std::string msg = payload.substr(start, end - start);
            if (!msg.empty()) {
                if (first) { ws_->set_write_payload(msg); first = false; }
                else { ws_->add_write_payload(msg); }
            }
            start = end + 1;
            end = payload.find('\n', start);
        }
        std::string remaining = payload.substr(start);
        if (!remaining.empty()) {
            if (first) { ws_->set_write_payload(remaining); }
            else { ws_->add_write_payload(remaining); }
        }
    }

    // Start connection
    ws_->start();

    if (cb_status_) {
        cb_status_(config_.venue_id, VENUE_CONNECTING);
    }

    return true;
}

void BinanceWsInput::disconnect() {
    if (ws_) {
        ws_->stop();
        ws_.reset();
    }
    connected_.store(false, std::memory_order_relaxed);

    if (cb_status_) {
        cb_status_(config_.venue_id, VENUE_DISCONNECTED);
    }
}

double BinanceWsInput::messages_per_sec() const {
    uint64_t count = msg_count_.load(std::memory_order_relaxed);
    uint64_t elapsed = mono_ns_fast() - msg_count_start_ns_;
    if (elapsed == 0) return 0.0;
    return static_cast<double>(count) / (static_cast<double>(elapsed) / params::timing::NS_TO_SEC_DIVISOR);
}

// =============================================================================
// URL / Payload Builders
// =============================================================================
std::string BinanceWsInput::build_ws_url() const {
    std::string url = config_.ws_url;

    // Add /ws path if not present
    size_t scheme_pos = url.find("://");
    size_t path_pos = (scheme_pos != std::string::npos)
                      ? url.find('/', scheme_pos + 3)
                      : std::string::npos;
    bool has_path = (path_pos != std::string::npos && (path_pos + 1) < url.size());

    if (!has_path) {
        if (url.back() != '/') url += '/';
        url += "ws";
    }
    return url;
}

std::string BinanceWsInput::build_subscribe_payload(
    const std::vector<std::string>& symbols, int channels) const
{
    std::vector<std::string> streams;
    streams.reserve(symbols.size() * params::buffers::STREAMS_PER_SYMBOL_MAX);

    for (const auto& sym : symbols) {
        std::string bn_sym = to_lower(sym_to_venue(sym, VENUE_BINANCE));

        if (channels & CHANNEL_QUOTES) {
            streams.push_back(bn_sym + "@bookTicker");
        }
        if (channels & CHANNEL_TRADES) {
            streams.push_back(bn_sym + "@aggTrade");
        }
        if (channels & CHANNEL_DEPTH) {
            // Depth update interval: params::venues::binance::DEPTH_UPDATE_MS
            streams.push_back(bn_sym + "@depth@" + std::to_string(params::venues::binance::DEPTH_UPDATE_MS) + "ms");
        }
    }

    // Batch into chunks (Binance allows 200+ per message)
    // Larger batch = fewer messages = faster subscription setup
    const size_t BATCH_SIZE = params::buffers::BINANCE_WS_BATCH_SIZE;
    std::string result;
    int msg_id = 1;

    for (size_t i = 0; i < streams.size(); i += BATCH_SIZE) {
        size_t end = std::min(i + BATCH_SIZE, streams.size());
        std::vector<std::string> batch(streams.begin() + i, streams.begin() + end);

        json msg;
        msg["method"] = "SUBSCRIBE";
        msg["params"] = batch;
        msg["id"] = msg_id++;

        if (!result.empty()) result += '\n';
        result += msg.dump();
    }

    log_info("binance_ws_input", "subscribe", "streams=%zu batches=%d",
             streams.size(), msg_id - 1);
    return result;
}

// =============================================================================
// WebSocket Handlers
// =============================================================================
void BinanceWsInput::handle_connect() {
    connected_.store(true, std::memory_order_relaxed);
    log_info("binance_ws_input", "connected", "venue_id=%d", config_.venue_id);

    if (cb_status_) {
        cb_status_(config_.venue_id, VENUE_CONNECTED);
    }
}

void BinanceWsInput::handle_error(std::string_view err) {
    log_warn("binance_ws_input", "error", "%.*s", (int)err.size(), err.data());
    connected_.store(false, std::memory_order_relaxed);

    if (cb_error_) {
        std::string err_str(err);
        cb_error_(config_.venue_id, err_str.c_str());
    }
}

void BinanceWsInput::handle_message(std::string_view msg) {
    // Update activity
    last_activity_ns_.store(mono_ns_fast(), std::memory_order_relaxed);
    msg_count_.fetch_add(1, std::memory_order_relaxed);

    // Parse with simdjson (zero-allocation via thread-local buffer)
    auto& parser = fast_json::get_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    auto doc_result = parser.iterate(buf, msg.size(), msg.size() + SIMDJSON_PADDING);
    if (doc_result.error()) [[unlikely]] return;
    auto doc = std::move(doc_result).value_unsafe();

    // Check for subscription ack/error (has "id" field)
    {
        auto id_field = doc["id"];
        if (!id_field.error()) [[unlikely]] {
            auto error_field = doc["error"];
            if (!error_field.error()) [[unlikely]] {
                log_warn("binance_ws_input", "sub_error", "id=%lld",
                         id_field.get_int64().value_unsafe());
            }
            return;  // Subscription response, not market data
        }
    }

    // Detect message type by first key pattern
    // bookTicker: {"u":..., "s":..., "b":...}
    // aggTrade:   {"e":"aggTrade", "s":..., "p":...}
    // depth:      {"e":"depthUpdate", "s":..., "b":...}

    // Quick detection: bookTicker starts with "u" key
    bool is_book_ticker = (msg.size() > 5 && msg[2] == 'u' && msg[3] == '"');

    if (is_book_ticker && cb_quote_) [[likely]] {
        // Re-parse for bookTicker (reuse same buffer)
        doc_result = parser.iterate(buf, msg.size(), msg.size() + SIMDJSON_PADDING);
        if (doc_result.error()) [[unlikely]] return;
        doc = std::move(doc_result).value_unsafe();
        auto obj_result = doc.get_object();
        if (obj_result.error()) [[unlikely]] return;
        auto obj = obj_result.value_unsafe();
        parse_book_ticker(obj);
        return;
    }

    // Get event type for other messages
    auto obj_result = doc.get_object();
    if (obj_result.error()) [[unlikely]] return;
    auto obj = obj_result.value_unsafe();

    auto e_field = obj["e"].get_string();
    if (e_field.error()) [[unlikely]] return;
    std::string_view event_type = e_field.value_unsafe();

    if (event_type == "aggTrade" && cb_trade_) [[likely]] {
        parse_agg_trade(obj);
    } else if (event_type == "depthUpdate" && cb_depth_) [[likely]] {
        parse_depth_update(obj);
    }
}

// =============================================================================
// Message Parsers (Hot Path)
// =============================================================================
void BinanceWsInput::parse_book_ticker(ondemand::object& obj) {
    auto sym_val = obj["s"].get_string();
    if (sym_val.error()) [[unlikely]] return;
    std::string_view sym_sv = sym_val.value_unsafe();

    const auto* entry = sym_cache_.lookup(sym_sv);

    venue_quote_t quote{};
    quote.venue_id = config_.venue_id;
    quote.instrument_id = entry ? entry->instrument_id : -1;
    quote.source = VENUE_QUOTE_SOURCE_WS;

    // Fill symbol fields
    if (entry) [[likely]] {
        std::memcpy(quote.symbol, entry->venue_sym, entry->venue_sym_len + 1);
        std::memcpy(quote.canonical, entry->canonical, entry->canonical_len + 1);
        quote.i0 = entry->i0;
        quote.j0 = entry->j0;
        quote.indices_valid = entry->resolved;
    } else [[unlikely]] {
        fast_parse::copy_to_buffer(sym_sv, quote.symbol, sizeof(quote.symbol));
        std::string canon = sym_from_venue(sym_sv, VENUE_BINANCE);
        fast_parse::copy_to_buffer(canon, quote.canonical, sizeof(quote.canonical));
        quote.indices_valid = 0;
    }

    auto bid_val = obj["b"];
    auto bid_sz_val = obj["B"];
    auto ask_val = obj["a"];
    auto ask_sz_val = obj["A"];

    quote.bid = sj_double(bid_val.value_unsafe());
    quote.bid_size = sj_double(bid_sz_val.value_unsafe());
    quote.ask = sj_double(ask_val.value_unsafe());
    quote.ask_size = sj_double(ask_sz_val.value_unsafe());
    auto e_val = obj["E"];
    quote.ts_exchange = !e_val.error() ? sj_uint64(e_val.value_unsafe()) * NS_PER_MS : 0;
    quote.ts_local = tsc_cycles();

    cb_quote_(quote);
}

void BinanceWsInput::parse_agg_trade(ondemand::object& obj) {
    auto sym_val = obj["s"].get_string();
    if (sym_val.error()) [[unlikely]] return;
    std::string_view sym_sv = sym_val.value_unsafe();

    const auto* entry = sym_cache_.lookup(sym_sv);

    venue_trade_t trade{};
    trade.venue_id = config_.venue_id;
    trade.instrument_id = entry ? entry->instrument_id : -1;

    // Fill symbol fields
    if (entry) [[likely]] {
        std::memcpy(trade.symbol, entry->venue_sym, entry->venue_sym_len + 1);
        std::memcpy(trade.canonical, entry->canonical, entry->canonical_len + 1);
    } else [[unlikely]] {
        fast_parse::copy_to_buffer(sym_sv, trade.symbol, sizeof(trade.symbol));
        std::string canon = sym_from_venue(sym_sv, VENUE_BINANCE);
        fast_parse::copy_to_buffer(canon, trade.canonical, sizeof(trade.canonical));
    }

    auto p_val = obj["p"];
    auto q_val = obj["q"];
    trade.price = sj_double(p_val.value_unsafe());
    trade.size = sj_double(q_val.value_unsafe());

    auto m_val = obj["m"].get_bool();
    trade.is_buy = !m_val.error() ? (m_val.value_unsafe() ? 0 : 1) : -1;

    auto t_val = obj["t"];
    if (!t_val.error())
        snprintf(trade.trade_id, sizeof(trade.trade_id), "%llu",
                 (unsigned long long)sj_uint64(t_val.value_unsafe()));

    auto T_val = obj["T"];
    trade.ts_exchange = !T_val.error() ? sj_uint64(T_val.value_unsafe()) * NS_PER_MS : 0;
    trade.ts_local = tsc_cycles();

    cb_trade_(trade);
}

void BinanceWsInput::parse_depth_update(ondemand::object& obj) {
    auto sym_val = obj["s"].get_string();
    if (sym_val.error()) [[unlikely]] return;
    std::string_view sym_sv = sym_val.value_unsafe();

    const auto* entry = sym_cache_.lookup(sym_sv);

    venue_depth_t depth{};
    depth.venue_id = config_.venue_id;
    depth.instrument_id = entry ? entry->instrument_id : -1;

    // Fill symbol fields
    if (entry) [[likely]] {
        std::memcpy(depth.symbol, entry->venue_sym, entry->venue_sym_len + 1);
        std::memcpy(depth.canonical, entry->canonical, entry->canonical_len + 1);
    } else [[unlikely]] {
        fast_parse::copy_to_buffer(sym_sv, depth.symbol, sizeof(depth.symbol));
        std::string canon = sym_from_venue(sym_sv, VENUE_BINANCE);
        fast_parse::copy_to_buffer(canon, depth.canonical, sizeof(depth.canonical));
    }

    auto u_val = obj["u"];
    depth.update_id = !u_val.error() ? sj_uint64(u_val.value_unsafe()) : 0;
    depth.is_snapshot = 0;
    depth.ts_local = tsc_cycles();

    // Count levels (don't parse full book here - let callback handle)
    auto bids_arr = obj["b"].get_array();
    auto asks_arr = obj["a"].get_array();
    depth.n_bids = 0;
    depth.n_asks = 0;
    if (!bids_arr.error()) {
        for ([[maybe_unused]] auto _ : bids_arr.value_unsafe()) depth.n_bids++;
    }
    if (!asks_arr.error()) {
        for ([[maybe_unused]] auto _ : asks_arr.value_unsafe()) depth.n_asks++;
    }

    cb_depth_(depth);
}

// =============================================================================
// Factory Functions
// =============================================================================
BinanceWsInput* binance_ws_input_create(boost::asio::io_context& ioc) {
    return new BinanceWsInput(ioc);
}

void binance_ws_input_destroy(BinanceWsInput* input) {
    delete input;
}

} // namespace adapter
