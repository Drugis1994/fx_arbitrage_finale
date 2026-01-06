#pragma once
/**
 * OKX WebSocket API for Low-Latency Order Entry
 *
 * Uses OKX's WebSocket Private API (wss://wseea.okx.com:8443/ws/v5/private for EEA)
 * for faster order execution (~10-20ms vs ~50-100ms REST).
 *
 * Key differences from Binance:
 * - Signing uses Base64 encoding (not hex)
 * - Requires passphrase as third credential
 * - Timestamp in seconds (not milliseconds)
 * - 30-60 second inactivity disconnect - requires keep-alive ping
 *
 * Usage:
 *   OkxWsApi api(ioc, "api_key", "api_secret", "passphrase");
 *   api.connect();
 *   api.place_market_order("BTC-USDT", "buy", 0.001, [](bool ok, const std::string& resp) {
 *       if (ok) printf("Order placed: %s\n", resp.c_str());
 *   });
 */

#include <string>
#include <functional>
#include <atomic>
#include <mutex>
#include <condition_variable>
#include <unordered_map>
#include <memory>
#include <thread>
#include <vector>
#include "config/params.h"
#include <boost/asio/io_context.hpp>
#include <boost/asio/steady_timer.hpp>

class WsClientAsync;

class OkxWsApi {
public:
    using OrderCallback = std::function<void(bool success, const std::string& response)>;

    OkxWsApi(boost::asio::io_context& ioc,
             const std::string& api_key,
             const std::string& api_secret,
             const std::string& passphrase);
    ~OkxWsApi();

    // Connection management
    void connect();
    void disconnect();
    bool is_connected() const;

    // Order methods (all async with callback)
    void place_market_order(const std::string& inst_id,
                           const std::string& side,  // "buy" or "sell"
                           double quantity,
                           OrderCallback cb);

    void place_limit_order(const std::string& inst_id,
                          const std::string& side,
                          double quantity,
                          double price,
                          const std::string& time_in_force,  // "GTC", "IOC", "FOK"
                          OrderCallback cb);

    void cancel_order(const std::string& inst_id,
                     const std::string& order_id,
                     OrderCallback cb);

    // Symbol metadata
    struct SymbolMeta {
        double min_qty{0.0};
        double max_qty{0.0};
        double lot_step{0.0};
        double tick_size{0.0};
        double min_notional{0.0};
        int qty_precision{params::buffers::DEFAULT_QTY_PRECISION};
        int price_precision{params::buffers::DEFAULT_PRICE_PRECISION};
    };

    bool load_exchange_info(const std::vector<std::string>& symbols = {});
    const SymbolMeta* get_symbol_meta(const std::string& inst_id) const;
    double format_quantity(const std::string& inst_id, double qty) const;
    double format_price(const std::string& inst_id, double price) const;

    // Statistics
    uint64_t orders_sent() const { return orders_sent_.load(std::memory_order_relaxed); }
    uint64_t orders_acked() const { return orders_acked_.load(std::memory_order_relaxed); }
    uint64_t orders_failed() const { return orders_failed_.load(std::memory_order_relaxed); }
    uint64_t orders_timeout() const { return orders_timeout_.load(std::memory_order_relaxed); }
    double avg_latency_us() const;

    // Timeout configuration
    void set_request_timeout_ms(uint64_t timeout_ms) { request_timeout_ms_ = timeout_ms; }
    uint64_t get_request_timeout_ms() const { return request_timeout_ms_; }

private:
    void on_message(std::string_view msg);
    void on_error(std::string_view err);

    // OKX-specific signing: Base64(HMAC-SHA256(timestamp + "GET" + "/users/self/verify"))
    std::string sign_login(const std::string& timestamp);
    std::string generate_request_id();

    void send_login();
    void schedule_login_retry(int attempt);
    void send_request(const std::string& op,
                     const std::string& args_json,
                     OrderCallback cb);

    // Keep-alive (OKX: 30-60s inactivity disconnect)
    void start_keepalive_timer();
    void stop_keepalive_timer();
    void on_keepalive_timer(const boost::system::error_code& ec);

    // Timeout sweeper (background thread)
    void start_timeout_sweeper();
    void stop_timeout_sweeper();
    void sweep_timeouts();

    boost::asio::io_context& ioc_;
    std::string api_key_;
    std::string api_secret_;
    std::string passphrase_;  // OKX requires passphrase
    std::string ws_url_;
    std::string rest_url_;

    std::shared_ptr<WsClientAsync> ws_client_;
    std::atomic<bool> connected_{false};
    std::atomic<bool> authenticated_{false};

    // Request tracking
    struct PendingRequest {
        OrderCallback callback;
        uint64_t send_time_us;
        std::string op;  // For timeout logging
    };
    std::unordered_map<std::string, PendingRequest> pending_requests_;
    mutable std::mutex pending_mtx_;

    // Request ID counter
    std::atomic<uint64_t> request_id_{1};

    // Statistics
    std::atomic<uint64_t> orders_sent_{0};
    std::atomic<uint64_t> orders_acked_{0};
    std::atomic<uint64_t> orders_failed_{0};
    std::atomic<uint64_t> orders_timeout_{0};
    std::atomic<uint64_t> total_latency_us_{0};

    // Symbol metadata
    std::unordered_map<std::string, SymbolMeta> symbol_meta_;
    mutable std::mutex meta_mtx_;

    // Timeout configuration
    uint64_t request_timeout_ms_{params::timing::ORDER_TIMEOUT_NS / params::timing::NS_PER_MS};

    // Background timeout sweeper
    std::thread sweeper_thread_;
    std::atomic<bool> sweeper_running_{false};
    std::condition_variable sweeper_cv_;
    std::mutex sweeper_mtx_;

    // Keep-alive timer
    std::unique_ptr<boost::asio::steady_timer> keepalive_timer_;
    static constexpr int KEEPALIVE_INTERVAL_SEC = params::venues::okx::WS_KEEPALIVE_SEC;
};