#pragma once
/**
 * ws_base.h - Common Base Classes for Venue WebSocket Handlers
 *
 * Provides:
 * - WsInputBase<Derived>  : CRTP base for market data input handlers
 * - WsOutputBase<Derived> : CRTP base for order execution output handlers
 * - Common types, callbacks, and statistics tracking
 *
 * Usage:
 *   class BinanceWsInput : public WsInputBase<BinanceWsInput> { ... };
 *   class BinanceWsOutput : public WsOutputBase<BinanceWsOutput> { ... };
 *
 * Thread model:
 * - WsInputBase: Callbacks fire on io_context thread
 * - WsOutputBase: place_*() thread-safe, responses on io_context thread
 */

#include "common/ws_client_async.h"
#include "common/symbol_cache.h"
#include "common/fast_parser.h"
#include "venue/venue_stream.h"
#include "venue/venue_types.h"
#include "utils/timer.h"
#include "order_event_bus/order_event_types.h"

#include <boost/asio/io_context.hpp>
#include <boost/asio/executor_work_guard.hpp>
#include <atomic>
#include <functional>
#include <memory>
#include <mutex>
#include <string>
#include <string_view>
#include <thread>
#include <unordered_map>
#include <vector>

namespace adapter {

// =============================================================================
// Channel Flags (bitwise OR)
// =============================================================================
enum ChannelFlags : int {
    CHANNEL_NONE   = 0,
    CHANNEL_QUOTES = 1 << 0,  // Book ticker / BBO
    CHANNEL_TRADES = 1 << 1,  // Trades / aggTrades
    CHANNEL_DEPTH  = 1 << 2,  // Orderbook depth updates
    CHANNEL_USER   = 1 << 3,  // User data (orders, fills)
    CHANNEL_ALL    = CHANNEL_QUOTES | CHANNEL_TRADES | CHANNEL_DEPTH
};

// =============================================================================
// Common Callback Types
// =============================================================================
using QuoteCallback  = std::function<void(const venue_quote_t&)>;
using TradeCallback  = std::function<void(const venue_trade_t&)>;
using DepthCallback  = std::function<void(const venue_depth_t&)>;
using ErrorCallback  = std::function<void(int venue_id, const char* msg)>;
using StatusCallback = std::function<void(int venue_id, venue_conn_status_t)>;
using ConnectCallback = std::function<void(int venue_id, bool connected)>;

// =============================================================================
// Base Configuration (extend in derived classes)
// =============================================================================
struct WsConfigBase {
    int venue_id{0};
    std::string ws_url;
    int ping_interval_sec{30};
    int reconnect_delay_ms{1000};
    int max_reconnect_attempts{10};
    bool compression_enabled{false};  // permessage-deflate (recommended for Coinbase, OKX)
};

// =============================================================================
// Statistics tracking (shared between input/output)
// =============================================================================
struct WsStats {
    std::atomic<bool> connected{false};
    std::atomic<uint64_t> msg_count{0};
    std::atomic<uint64_t> last_activity_ns{0};
    std::atomic<uint64_t> reconnect_count{0};
    std::atomic<uint64_t> error_count{0};
    uint64_t msg_count_start_ns{0};

    void reset() {
        connected.store(false, std::memory_order_relaxed);
        msg_count.store(0, std::memory_order_relaxed);
        last_activity_ns.store(0, std::memory_order_relaxed);
        reconnect_count.store(0, std::memory_order_relaxed);
        error_count.store(0, std::memory_order_relaxed);
        msg_count_start_ns = 0;
    }

    void on_message() {
        msg_count.fetch_add(1, std::memory_order_relaxed);
        last_activity_ns.store(now_ns(), std::memory_order_relaxed);
    }

    void on_connect() {
        connected.store(true, std::memory_order_relaxed);
        if (msg_count_start_ns == 0) {
            msg_count_start_ns = now_ns();
        }
    }

    void on_disconnect() {
        connected.store(false, std::memory_order_relaxed);
    }

    void on_reconnect() {
        reconnect_count.fetch_add(1, std::memory_order_relaxed);
    }

    void on_error() {
        error_count.fetch_add(1, std::memory_order_relaxed);
    }

    double messages_per_sec() const {
        uint64_t count = msg_count.load(std::memory_order_relaxed);
        if (count == 0 || msg_count_start_ns == 0) return 0.0;
        uint64_t elapsed_ns = now_ns() - msg_count_start_ns;
        if (elapsed_ns == 0) return 0.0;
        return static_cast<double>(count) * 1e9 / static_cast<double>(elapsed_ns);
    }
};

// =============================================================================
// WsInputBase - CRTP Base for Market Data Input Handlers
// =============================================================================
/**
 * Base class for venue-specific market data WebSocket handlers.
 *
 * Derived class must implement:
 *   - void parse_message_impl(std::string_view msg)
 *   - std::string build_ws_url_impl() const
 *   - std::string build_subscribe_payload_impl(const std::vector<std::string>& symbols, int channels) const
 *   - void on_connect_impl() [optional]
 *   - void on_disconnect_impl() [optional]
 */
template <typename Derived>
class WsInputBase {
public:
    explicit WsInputBase(boost::asio::io_context& ioc)
        : ioc_(ioc) {}

    virtual ~WsInputBase() {
        disconnect();
    }

    // Non-copyable
    WsInputBase(const WsInputBase&) = delete;
    WsInputBase& operator=(const WsInputBase&) = delete;

    // ---------------------------------------------------------------------------
    // Configuration (call before connect)
    // ---------------------------------------------------------------------------
    void set_venue_id(int id) { venue_id_ = id; }
    int venue_id() const { return venue_id_; }

    // Enable permessage-deflate compression (reduces bandwidth ~70%, adds CPU cost)
    // Recommended for: Coinbase, OKX
    void set_compression_enabled(bool enabled) { compression_enabled_ = enabled; }

    // ---------------------------------------------------------------------------
    // Callbacks (call before connect)
    // ---------------------------------------------------------------------------
    void on_quote(QuoteCallback cb)   { cb_quote_ = std::move(cb); }
    void on_trade(TradeCallback cb)   { cb_trade_ = std::move(cb); }
    void on_depth(DepthCallback cb)   { cb_depth_ = std::move(cb); }
    void on_error(ErrorCallback cb)   { cb_error_ = std::move(cb); }
    void on_status(StatusCallback cb) { cb_status_ = std::move(cb); }

    // ---------------------------------------------------------------------------
    // Connection lifecycle
    // ---------------------------------------------------------------------------
    bool connect(const std::vector<std::string>& symbols, int channels) {
        if (stats_.connected.load(std::memory_order_relaxed)) {
            return true;
        }

        symbols_ = symbols;
        subscribed_channels_ = channels;

        // Build URL via derived class
        std::string url = static_cast<Derived*>(this)->build_ws_url_impl();

        // Create WebSocket client
        ws_ = std::make_shared<WsClientAsync>(ioc_);

        // Enable compression if configured (reduces bandwidth ~70%, recommended for Coinbase/OKX)
        if (compression_enabled_) {
            ws_->set_compression_enabled(true);
        }

        // Set handlers
        ws_->set_on_message([this](std::string_view msg) {
            handle_message(msg);
        });

        ws_->set_on_error([this](std::string_view err) {
            handle_error(err);
        });

        ws_->set_on_connect([this]() {
            handle_connect();
        });

        ws_->set_on_disconnect([this]() {
            handle_disconnect();
        });

        // Connect
        if (!ws_->connect(url)) {
            return false;
        }

        return true;
    }

    void disconnect() {
        if (ws_) {
            ws_->disconnect();
            ws_.reset();
        }
        stats_.on_disconnect();
    }

    bool is_connected() const {
        return stats_.connected.load(std::memory_order_relaxed);
    }

    // ---------------------------------------------------------------------------
    // Statistics
    // ---------------------------------------------------------------------------
    const WsStats& stats() const { return stats_; }
    uint64_t message_count() const { return stats_.msg_count.load(std::memory_order_relaxed); }
    uint64_t last_activity_ns() const { return stats_.last_activity_ns.load(std::memory_order_relaxed); }
    double messages_per_sec() const { return stats_.messages_per_sec(); }

    // ---------------------------------------------------------------------------
    // Symbol cache access
    // ---------------------------------------------------------------------------
    FastSymbolCache<512>& symbol_cache() { return sym_cache_; }
    const FastSymbolCache<512>& symbol_cache() const { return sym_cache_; }

protected:
    // ---------------------------------------------------------------------------
    // For derived classes to invoke callbacks
    // ---------------------------------------------------------------------------
    void emit_quote(const venue_quote_t& q) {
        if (cb_quote_) cb_quote_(q);
    }

    void emit_trade(const venue_trade_t& t) {
        if (cb_trade_) cb_trade_(t);
    }

    void emit_depth(const venue_depth_t& d) {
        if (cb_depth_) cb_depth_(d);
    }

    void emit_error(const char* msg) {
        stats_.on_error();
        if (cb_error_) cb_error_(venue_id_, msg);
    }

    // Zero-copy overload: stack buffer for null-termination
    void emit_error(std::string_view msg) {
        char buf[256];
        size_t len = std::min(msg.size(), sizeof(buf) - 1);
        std::memcpy(buf, msg.data(), len);
        buf[len] = '\0';
        emit_error(buf);
    }

    void emit_status(venue_conn_status_t status) {
        if (cb_status_) cb_status_(venue_id_, status);
    }

    // Access to WebSocket client
    WsClientAsync* ws() { return ws_.get(); }
    boost::asio::io_context& ioc() { return ioc_; }

    // Access to subscribed data
    const std::vector<std::string>& symbols() const { return symbols_; }
    int subscribed_channels() const { return subscribed_channels_; }

private:
    void handle_message(std::string_view msg) {
        stats_.on_message();
        // Dispatch to derived class
        static_cast<Derived*>(this)->parse_message_impl(msg);
    }

    void handle_error(std::string_view err) {
        emit_error(err);  // Zero-copy: uses string_view overload
    }

    void handle_connect() {
        stats_.on_connect();
        emit_status(venue_conn_status_t::CONNECTED);

        // Send subscription message
        std::string payload = static_cast<Derived*>(this)->build_subscribe_payload_impl(symbols_, subscribed_channels_);
        if (!payload.empty()) {
            ws_->send(payload);
        }

        // Let derived class do additional setup
        if constexpr (requires { static_cast<Derived*>(this)->on_connect_impl(); }) {
            static_cast<Derived*>(this)->on_connect_impl();
        }
    }

    void handle_disconnect() {
        stats_.on_disconnect();
        emit_status(venue_conn_status_t::DISCONNECTED);

        if constexpr (requires { static_cast<Derived*>(this)->on_disconnect_impl(); }) {
            static_cast<Derived*>(this)->on_disconnect_impl();
        }
    }

    // State
    boost::asio::io_context& ioc_;
    std::shared_ptr<WsClientAsync> ws_;
    int venue_id_{0};
    WsStats stats_;
    FastSymbolCache<512> sym_cache_;
    bool compression_enabled_{false};  // permessage-deflate

    // Callbacks
    QuoteCallback cb_quote_;
    TradeCallback cb_trade_;
    DepthCallback cb_depth_;
    ErrorCallback cb_error_;
    StatusCallback cb_status_;

    // Subscription state
    std::vector<std::string> symbols_;
    int subscribed_channels_{0};
};

// =============================================================================
// Order Result (common structure for all venues)
// =============================================================================
struct OrderResult {
    bool success{false};
    int venue_id{0};
    char order_id[64]{};
    char client_order_id[64]{};
    char symbol[32]{};
    char side[8]{};
    char status[24]{};
    double filled_qty{0.0};
    double remaining_qty{0.0};
    double avg_price{0.0};
    double last_fill_qty{0.0};
    double last_fill_price{0.0};
    double commission{0.0};
    char commission_asset[16]{};
    int64_t ts_exchange{0};
    int64_t ts_local{0};
    int error_code{0};
    const char* error_msg{nullptr};

    // Helper to copy strings safely
    static void copy_str(const char* src, char* dst, size_t dst_size) {
        if (!src || !dst || dst_size == 0) return;
        size_t len = std::strlen(src);
        if (len >= dst_size) len = dst_size - 1;
        std::memcpy(dst, src, len);
        dst[len] = '\0';
    }
};

using OrderCallback = std::function<void(const OrderResult&)>;

// =============================================================================
// Order Output Configuration
// =============================================================================
struct WsOutputConfig : WsConfigBase {
    std::string api_key;
    std::string api_secret;
    std::string passphrase;           // For OKX, Coinbase
    int order_timeout_ms{5000};
    bool use_dedicated_thread{true};  // Run on separate io_context
};

// =============================================================================
// Order Output Statistics
// =============================================================================
struct OrderStats {
    std::atomic<uint64_t> orders_sent{0};
    std::atomic<uint64_t> orders_filled{0};
    std::atomic<uint64_t> orders_partial{0};
    std::atomic<uint64_t> orders_rejected{0};
    std::atomic<uint64_t> orders_canceled{0};
    std::atomic<uint64_t> orders_timeout{0};
    std::atomic<uint64_t> total_latency_ns{0};

    void reset() {
        orders_sent.store(0, std::memory_order_relaxed);
        orders_filled.store(0, std::memory_order_relaxed);
        orders_partial.store(0, std::memory_order_relaxed);
        orders_rejected.store(0, std::memory_order_relaxed);
        orders_canceled.store(0, std::memory_order_relaxed);
        orders_timeout.store(0, std::memory_order_relaxed);
        total_latency_ns.store(0, std::memory_order_relaxed);
    }

    void on_sent() {
        orders_sent.fetch_add(1, std::memory_order_relaxed);
    }

    void on_filled() {
        orders_filled.fetch_add(1, std::memory_order_relaxed);
    }

    void on_partial() {
        orders_partial.fetch_add(1, std::memory_order_relaxed);
    }

    void on_rejected() {
        orders_rejected.fetch_add(1, std::memory_order_relaxed);
    }

    void on_canceled() {
        orders_canceled.fetch_add(1, std::memory_order_relaxed);
    }

    void on_timeout() {
        orders_timeout.fetch_add(1, std::memory_order_relaxed);
    }

    void add_latency(uint64_t latency_ns) {
        total_latency_ns.fetch_add(latency_ns, std::memory_order_relaxed);
    }

    double avg_latency_us() const {
        uint64_t sent = orders_sent.load(std::memory_order_relaxed);
        if (sent == 0) return 0.0;
        uint64_t total = total_latency_ns.load(std::memory_order_relaxed);
        return static_cast<double>(total) / static_cast<double>(sent) / 1000.0;
    }
};

// =============================================================================
// WsOutputBase - CRTP Base for Order Execution Output Handlers
// =============================================================================
/**
 * Base class for venue-specific order execution WebSocket handlers.
 *
 * Derived class must implement:
 *   - bool connect_impl()
 *   - void disconnect_impl()
 *   - std::string place_market_order_impl(const char* symbol, const char* side, double qty, OrderCallback cb)
 *   - std::string place_limit_order_impl(const char* symbol, const char* side, double qty, double price, const char* tif, OrderCallback cb)
 *   - std::string cancel_order_impl(const char* symbol, const char* order_id, OrderCallback cb)
 *   - void parse_response_impl(std::string_view msg)
 */
template <typename Derived>
class WsOutputBase {
public:
    WsOutputBase() = default;

    virtual ~WsOutputBase() {
        stop();
    }

    // Non-copyable, non-movable
    WsOutputBase(const WsOutputBase&) = delete;
    WsOutputBase& operator=(const WsOutputBase&) = delete;
    WsOutputBase(WsOutputBase&&) = delete;
    WsOutputBase& operator=(WsOutputBase&&) = delete;

    // ---------------------------------------------------------------------------
    // Configuration (call before start)
    // ---------------------------------------------------------------------------
    void set_config(const WsOutputConfig& cfg) { config_ = cfg; }
    void set_venue_id(int id) { config_.venue_id = id; }
    int venue_id() const { return config_.venue_id; }

    void set_credentials(const std::string& key, const std::string& secret,
                         const std::string& passphrase = "") {
        config_.api_key = key;
        config_.api_secret = secret;
        config_.passphrase = passphrase;
    }

    // ---------------------------------------------------------------------------
    // Callbacks
    // ---------------------------------------------------------------------------
    void on_error(ErrorCallback cb)     { cb_error_ = std::move(cb); }
    void on_connect(ConnectCallback cb) { cb_connect_ = std::move(cb); }

    // ---------------------------------------------------------------------------
    // Lifecycle
    // ---------------------------------------------------------------------------
    void start() {
        if (running_.load(std::memory_order_relaxed)) return;

        if (config_.use_dedicated_thread) {
            // Create dedicated io_context + thread for order traffic
            ioc_ = std::make_unique<boost::asio::io_context>();
            work_ = std::make_unique<boost::asio::executor_work_guard<
                boost::asio::io_context::executor_type>>(ioc_->get_executor());

            io_thread_ = std::thread([this]() {
                ioc_->run();
            });
        }

        running_.store(true, std::memory_order_relaxed);

        // Let derived class establish connection
        static_cast<Derived*>(this)->connect_impl();
    }

    void stop() {
        if (!running_.load(std::memory_order_relaxed)) return;

        running_.store(false, std::memory_order_relaxed);
        conn_stats_.on_disconnect();

        // Let derived class cleanup
        static_cast<Derived*>(this)->disconnect_impl();

        if (config_.use_dedicated_thread) {
            if (work_) work_.reset();
            if (ioc_) ioc_->stop();
            if (io_thread_.joinable()) io_thread_.join();
            ioc_.reset();
        }
    }

    bool is_connected() const {
        return conn_stats_.connected.load(std::memory_order_relaxed);
    }

    bool is_running() const {
        return running_.load(std::memory_order_relaxed);
    }

    // ---------------------------------------------------------------------------
    // Order Operations (thread-safe)
    // ---------------------------------------------------------------------------
    std::string place_market_order(const char* symbol, const char* side,
                                   double qty, OrderCallback cb) {
        order_stats_.on_sent();
        return static_cast<Derived*>(this)->place_market_order_impl(symbol, side, qty, std::move(cb));
    }

    std::string place_limit_order(const char* symbol, const char* side,
                                  double qty, double price,
                                  const char* time_in_force,
                                  OrderCallback cb) {
        order_stats_.on_sent();
        return static_cast<Derived*>(this)->place_limit_order_impl(
            symbol, side, qty, price, time_in_force, std::move(cb));
    }

    std::string cancel_order(const char* symbol, const char* order_id,
                             OrderCallback cb) {
        return static_cast<Derived*>(this)->cancel_order_impl(symbol, order_id, std::move(cb));
    }

    // ---------------------------------------------------------------------------
    // Statistics
    // ---------------------------------------------------------------------------
    const WsStats& conn_stats() const { return conn_stats_; }
    const OrderStats& order_stats() const { return order_stats_; }

    uint64_t orders_sent() const { return order_stats_.orders_sent.load(std::memory_order_relaxed); }
    uint64_t orders_filled() const { return order_stats_.orders_filled.load(std::memory_order_relaxed); }
    uint64_t orders_rejected() const { return order_stats_.orders_rejected.load(std::memory_order_relaxed); }
    double avg_latency_us() const { return order_stats_.avg_latency_us(); }

protected:
    // ---------------------------------------------------------------------------
    // For derived classes
    // ---------------------------------------------------------------------------
    boost::asio::io_context& ioc() {
        return config_.use_dedicated_thread ? *ioc_ : *external_ioc_;
    }

    void set_external_ioc(boost::asio::io_context& ioc) {
        external_ioc_ = &ioc;
    }

    const WsOutputConfig& config() const { return config_; }
    WsOutputConfig& config() { return config_; }

    // Callback helpers
    void emit_error(const char* msg) {
        conn_stats_.on_error();
        if (cb_error_) cb_error_(config_.venue_id, msg);
    }

    // Zero-copy overload: stack buffer for null-termination
    void emit_error(std::string_view msg) {
        char buf[256];
        size_t len = std::min(msg.size(), sizeof(buf) - 1);
        std::memcpy(buf, msg.data(), len);
        buf[len] = '\0';
        emit_error(buf);
    }

    void emit_connect(bool connected) {
        if (connected) {
            conn_stats_.on_connect();
        } else {
            conn_stats_.on_disconnect();
        }
        if (cb_connect_) cb_connect_(config_.venue_id, connected);
    }

    // Stats tracking helpers
    void on_fill()     { order_stats_.on_filled(); }
    void on_partial()  { order_stats_.on_partial(); }
    void on_reject()   { order_stats_.on_rejected(); }
    void on_cancel()   { order_stats_.on_canceled(); }
    void on_timeout()  { order_stats_.on_timeout(); }
    void add_latency(uint64_t ns) { order_stats_.add_latency(ns); }

    // ---------------------------------------------------------------------------
    // Pending order management
    // ---------------------------------------------------------------------------
    struct PendingOrder {
        std::string request_id;
        std::string symbol;
        std::string side;
        OrderCallback callback;
        uint64_t submit_time_ns{0};
    };

    void add_pending(const std::string& request_id, PendingOrder order) {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        pending_orders_[request_id] = std::move(order);
    }

    bool get_pending(const std::string& request_id, PendingOrder& out) {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        auto it = pending_orders_.find(request_id);
        if (it == pending_orders_.end()) return false;
        out = std::move(it->second);
        pending_orders_.erase(it);
        return true;
    }

    bool has_pending(const std::string& request_id) {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        return pending_orders_.find(request_id) != pending_orders_.end();
    }

    void clear_pending() {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        pending_orders_.clear();
    }

    // Generate unique request ID
    std::string generate_request_id() {
        uint64_t id = request_counter_.fetch_add(1, std::memory_order_relaxed);
        return std::to_string(now_ns()) + "_" + std::to_string(id);
    }

private:
    // Configuration
    WsOutputConfig config_;

    // Dedicated thread mode
    std::unique_ptr<boost::asio::io_context> ioc_;
    std::unique_ptr<boost::asio::executor_work_guard<
        boost::asio::io_context::executor_type>> work_;
    std::thread io_thread_;
    boost::asio::io_context* external_ioc_{nullptr};

    // State
    std::atomic<bool> running_{false};
    WsStats conn_stats_;
    OrderStats order_stats_;

    // Callbacks
    ErrorCallback cb_error_;
    ConnectCallback cb_connect_;

    // Pending orders
    std::mutex pending_mtx_;
    std::unordered_map<std::string, PendingOrder> pending_orders_;
    std::atomic<uint64_t> request_counter_{0};
};

// =============================================================================
// Utility: Symbol Normalization Helpers
// =============================================================================
namespace ws_util {

// Convert venue symbol format (e.g., "BTC-USDT" -> "BTCUSDT")
inline std::string normalize_symbol(std::string_view sym, char remove_char = '-') {
    std::string result;
    result.reserve(sym.size());
    for (char c : sym) {
        if (c != remove_char) result += c;
    }
    return result;
}

// Convert to lowercase
inline std::string to_lower(std::string_view s) {
    std::string result(s);
    for (char& c : result) {
        if (c >= 'A' && c <= 'Z') c += 32;
    }
    return result;
}

// Convert to uppercase
inline std::string to_upper(std::string_view s) {
    std::string result(s);
    for (char& c : result) {
        if (c >= 'a' && c <= 'z') c -= 32;
    }
    return result;
}

// Build combined stream name (Binance style)
// e.g., ["BTCUSDT", "ETHUSDT"] + CHANNEL_QUOTES -> "btcusdt@bookTicker/ethusdt@bookTicker"
inline std::string build_binance_streams(const std::vector<std::string>& symbols,
                                          int channels,
                                          const char* quote_suffix = "@bookTicker",
                                          const char* trade_suffix = "@aggTrade",
                                          const char* depth_suffix = "@depth20@100ms") {
    std::string streams;
    for (const auto& sym : symbols) {
        std::string lower = to_lower(sym);
        if (channels & CHANNEL_QUOTES) {
            if (!streams.empty()) streams += '/';
            streams += lower + quote_suffix;
        }
        if (channels & CHANNEL_TRADES) {
            if (!streams.empty()) streams += '/';
            streams += lower + trade_suffix;
        }
        if (channels & CHANNEL_DEPTH) {
            if (!streams.empty()) streams += '/';
            streams += lower + depth_suffix;
        }
    }
    return streams;
}

// Parse side string to int8_t
inline int8_t parse_side(const char* side) {
    if (!side) return 0;
    char c = side[0];
    if (c == 'B' || c == 'b') return 1;   // Buy
    if (c == 'S' || c == 's') return -1;  // Sell
    return 0;
}

// Side to string
inline const char* side_str(int8_t side) {
    return side > 0 ? "BUY" : (side < 0 ? "SELL" : "UNKNOWN");
}

} // namespace ws_util

} // namespace adapter
