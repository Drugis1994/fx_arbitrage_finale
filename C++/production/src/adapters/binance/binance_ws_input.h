#pragma once
/**
 * binance_ws_input.h - Binance Market Data WebSocket (Input Only)
 *
 * Clean, minimal implementation for receiving:
 * - Book ticker (BBO quotes)
 * - Trades (aggTrade)
 * - Depth updates
 *
 * Uses global wrappers:
 * - WsClientAsync for transport
 * - FastSymbolCache for O(1) lookups
 * - fast_parser for JSON parsing
 *
 * Thread model: All callbacks fire on io_context thread
 */

#include "websocket/ws_client_async.h"
#include "symbol_cache.h"
#include "parsing/fast_parser.h"
#include "venue/venue_stream.h"
#include "venue/venue_types.h"
#include "utils/timer.h"
#include "config/params.h"

#include <boost/asio/io_context.hpp>
#include <atomic>
#include <string>
#include <vector>
#include <functional>

namespace adapter {

// =============================================================================
// Configuration
// =============================================================================
struct BinanceWsInputConfig {
    int venue_id{params::venues::binance::DEFAULT_VENUE_ID};  // Venue identifier for callbacks
    std::string ws_url{"wss://stream.binance.com:9443"};
    int ping_interval_sec{params::venues::binance::WS_PING_SEC};
    int depth_levels{params::venues::binance::WS_DEPTH_LEVELS};  // For depth channel (5 sufficient for arb)
};

// =============================================================================
// Callbacks (all fire on io_context thread)
// =============================================================================
using QuoteCallback = std::function<void(const venue_quote_t&)>;
using TradeCallback = std::function<void(const venue_trade_t&)>;
using DepthCallback = std::function<void(const venue_depth_t&)>;
using ErrorCallback = std::function<void(int venue_id, const char* msg)>;
using StatusCallback = std::function<void(int venue_id, venue_conn_status_t)>;

// =============================================================================
// BinanceWsInput - Market Data WebSocket Client
// =============================================================================
class BinanceWsInput {
public:
    explicit BinanceWsInput(boost::asio::io_context& ioc);
    ~BinanceWsInput();

    // Non-copyable, movable
    BinanceWsInput(const BinanceWsInput&) = delete;
    BinanceWsInput& operator=(const BinanceWsInput&) = delete;
    BinanceWsInput(BinanceWsInput&&) = delete;
    BinanceWsInput& operator=(BinanceWsInput&&) = delete;

    // Configuration (call before connect)
    void set_config(const BinanceWsInputConfig& cfg) { config_ = cfg; }
    void set_venue_id(int id) { config_.venue_id = id; }

    // Callbacks (call before connect)
    void on_quote(QuoteCallback cb) { cb_quote_ = std::move(cb); }
    void on_trade(TradeCallback cb) { cb_trade_ = std::move(cb); }
    void on_depth(DepthCallback cb) { cb_depth_ = std::move(cb); }
    void on_error(ErrorCallback cb) { cb_error_ = std::move(cb); }
    void on_status(StatusCallback cb) { cb_status_ = std::move(cb); }

    // Connection lifecycle
    // channels: CHANNEL_QUOTES, CHANNEL_TRADES, CHANNEL_DEPTH (bitwise OR)
    bool connect(const std::vector<std::string>& symbols, int channels);
    void disconnect();
    bool is_connected() const { return connected_.load(std::memory_order_relaxed); }

    // Statistics
    int venue_id() const { return config_.venue_id; }
    uint64_t message_count() const { return msg_count_.load(std::memory_order_relaxed); }
    uint64_t last_activity_ns() const { return last_activity_ns_.load(std::memory_order_relaxed); }
    double messages_per_sec() const;

    // Symbol cache access (for pre-resolved indices)
    FastSymbolCache<params::buffers::BINANCE_WS_SYMBOL_CACHE>& symbol_cache() { return sym_cache_; }
    const FastSymbolCache<params::buffers::BINANCE_WS_SYMBOL_CACHE>& symbol_cache() const { return sym_cache_; }

private:
    // WebSocket handlers
    void handle_message(std::string_view msg);
    void handle_error(std::string_view err);
    void handle_connect();

    // Message parsers (hot path)
    void parse_book_ticker(simdjson::ondemand::object& obj);
    void parse_agg_trade(simdjson::ondemand::object& obj);
    void parse_depth_update(simdjson::ondemand::object& obj);

    // URL/payload builders
    std::string build_ws_url() const;
    std::string build_subscribe_payload(const std::vector<std::string>& symbols, int channels) const;

    // State
    boost::asio::io_context& ioc_;
    std::shared_ptr<WsClientAsync> ws_;
    BinanceWsInputConfig config_;
    FastSymbolCache<params::buffers::BINANCE_WS_SYMBOL_CACHE> sym_cache_;

    // Callbacks
    QuoteCallback cb_quote_;
    TradeCallback cb_trade_;
    DepthCallback cb_depth_;
    ErrorCallback cb_error_;
    StatusCallback cb_status_;

    // Statistics (atomic for thread-safe reads)
    std::atomic<bool> connected_{false};
    std::atomic<uint64_t> msg_count_{0};
    std::atomic<uint64_t> last_activity_ns_{0};
    uint64_t msg_count_start_ns_{0};

    // Subscribed channels (for filtering)
    int subscribed_channels_{0};
};

// =============================================================================
// Factory function for C interface compatibility
// =============================================================================
BinanceWsInput* binance_ws_input_create(boost::asio::io_context& ioc);
void binance_ws_input_destroy(BinanceWsInput* input);

} // namespace adapter
