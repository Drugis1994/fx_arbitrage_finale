#pragma once
/**
 * binance_ws_output.h - Binance Order WebSocket API (Output Only)
 *
 * Clean, minimal implementation for:
 * - Place market orders
 * - Place limit/IOC/FOK orders
 * - Cancel orders
 * - Query order status
 *
 * Uses global wrappers:
 * - WsClientAsync for transport
 * - OrderEventBus for event publishing
 * - auth/hmac_sha256 for signing
 * - fast_parser for response parsing
 *
 * Thread model:
 * - place_*() can be called from any thread
 * - Callbacks fire on io_context thread
 * - OrderEvents published to bus (drain from main thread)
 */

#include "../common/ws_client_async.h"
#include "../order_event_bus/order_event_bus_core.h"
#include "../common/auth/hmac_sha256.h"
#include "../common/auth/ed25519_sign.h"
#include "../common/fast_parser.h"
#include "venue/venue_stream.h"
#include "venue/venue_types.h"
#include "utils/timer.h"

#include <boost/asio/io_context.hpp>
#include <atomic>
#include <string>
#include <functional>
#include <unordered_map>
#include <mutex>
#include <memory>

namespace adapter {

// =============================================================================
// Configuration
// =============================================================================
struct BinanceWsOutputConfig {
    int venue_id{1};
    std::string ws_url{"wss://ws-api.binance.com/ws-api/v3"};
    std::string api_key;
    std::string api_secret;
    std::string ed25519_private_key;      // Optional: Ed25519 key for faster signing
    int ping_interval_sec{30};
    int order_timeout_ms{5000};           // Timeout for order responses
};

// =============================================================================
// Order Result (returned via callback)
// =============================================================================
struct BinanceOrderResult {
    bool success{false};
    int venue_id{0};
    char order_id[64]{};
    char client_order_id[64]{};
    char symbol[32]{};
    char side[8]{};
    char status[16]{};
    double filled_qty{0.0};
    double avg_price{0.0};
    double commission{0.0};
    char commission_asset[16]{};
    int64_t ts_exchange{0};
    int64_t ts_local{0};
    const char* error_msg{nullptr};
};

// =============================================================================
// Callbacks
// =============================================================================
using OrderCallback = std::function<void(const BinanceOrderResult&)>;
using ErrorCallback = std::function<void(int venue_id, const char* msg)>;
using ConnectCallback = std::function<void(int venue_id, bool connected)>;

// =============================================================================
// BinanceWsOutput - Order API WebSocket Client
// =============================================================================
class BinanceWsOutput {
public:
    explicit BinanceWsOutput(boost::asio::io_context& ioc);
    ~BinanceWsOutput();

    // Non-copyable
    BinanceWsOutput(const BinanceWsOutput&) = delete;
    BinanceWsOutput& operator=(const BinanceWsOutput&) = delete;

    // Configuration (call before connect)
    void set_config(const BinanceWsOutputConfig& cfg) { config_ = cfg; }
    void set_venue_id(int id) { config_.venue_id = id; }
    void set_credentials(const std::string& key, const std::string& secret);
    void set_ed25519_key(const std::string& pem_private_key);

    // Callbacks
    void on_error(ErrorCallback cb) { cb_error_ = std::move(cb); }
    void on_connect(ConnectCallback cb) { cb_connect_ = std::move(cb); }

    // Connection lifecycle
    bool connect();
    void disconnect();
    bool is_connected() const { return connected_.load(std::memory_order_relaxed); }

    // Order operations (thread-safe, non-blocking)
    // All return request_id for tracking, callback invoked on completion
    std::string place_market_order(const char* symbol, const char* side,
                                    double qty, OrderCallback cb);

    std::string place_limit_order(const char* symbol, const char* side,
                                   double qty, double price,
                                   const char* time_in_force,  // GTC, IOC, FOK
                                   OrderCallback cb);

    std::string cancel_order(const char* symbol, const char* order_id,
                              OrderCallback cb);

    std::string query_order(const char* symbol, const char* order_id,
                             OrderCallback cb);

    // Statistics
    int venue_id() const { return config_.venue_id; }
    uint64_t orders_sent() const { return orders_sent_.load(std::memory_order_relaxed); }
    uint64_t orders_filled() const { return orders_filled_.load(std::memory_order_relaxed); }
    uint64_t orders_failed() const { return orders_failed_.load(std::memory_order_relaxed); }
    double avg_latency_us() const;

private:
    // WebSocket handlers
    void handle_message(std::string_view msg);
    void handle_error(std::string_view err);
    void handle_connect();

    // Request/response management
    struct PendingOrder {
        std::string request_id;
        std::string symbol;
        std::string side;
        OrderCallback callback;
        uint64_t submit_time_ns;
    };

    std::string generate_request_id();
    std::string sign_params(const std::string& params);
    void send_request(const std::string& method, const std::string& params,
                      const std::string& request_id, PendingOrder pending);

    // Response parsing
    void parse_order_response(const std::string& request_id,
                               simdjson::ondemand::object& result);
    void fail_pending_order(const std::string& request_id, const char* error);

    // Publish to OrderEventBus
    void publish_fill_event(const BinanceOrderResult& result);

    // State
    boost::asio::io_context& ioc_;
    std::shared_ptr<WsClientAsync> ws_;
    BinanceWsOutputConfig config_;
    std::unique_ptr<auth::Ed25519Signer> ed25519_signer_;  // For Ed25519 signing

    // Pending orders (protected by mutex)
    std::mutex pending_mtx_;
    std::unordered_map<std::string, PendingOrder> pending_orders_;

    // Callbacks
    ErrorCallback cb_error_;
    ConnectCallback cb_connect_;

    // Statistics
    std::atomic<bool> connected_{false};
    std::atomic<uint64_t> orders_sent_{0};
    std::atomic<uint64_t> orders_filled_{0};
    std::atomic<uint64_t> orders_failed_{0};
    std::atomic<uint64_t> total_latency_ns_{0};
    std::atomic<uint64_t> request_counter_{0};
};

// =============================================================================
// Factory functions
// =============================================================================
BinanceWsOutput* binance_ws_output_create(boost::asio::io_context& ioc);
void binance_ws_output_destroy(BinanceWsOutput* output);

} // namespace adapter