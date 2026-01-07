#pragma once
#error "kraken_ws_api disabled; OrderSocketExecutor is the only execution path"
/**
 * Kraken WebSocket v2 API for Low-Latency Order Entry
 *
 * Uses Kraken's WebSocket v2 API (wss://ws-auth.kraken.com/v2) instead of REST
 * for faster order execution.
 *
 * Key differences from Binance:
 * - Authentication via token (fetched from REST, valid 15 min)
 * - No market orders - uses limit IOC with aggressive price
 * - Request/response format: {"method": "add_order", "params": {...}, "req_id": N}
 *
 * Usage:
 *   KrakenWsApi api(ioc, "api_key", "api_secret", "https://api.kraken.com");
 *   api.connect();  // Fetches token and connects
 *   api.place_ioc_order("BTC/USD", "buy", 0.001, 50000.0, [](bool ok, const std::string& resp) {
 *       if (ok) printf("Order placed: %s\n", resp.c_str());
 *   });
 */

#include <string>
#include <functional>
#include <atomic>
#include <mutex>
#include <unordered_map>
#include <memory>
#include <boost/asio/io_context.hpp>
#include <boost/asio/steady_timer.hpp>
#include "core/config/params.h"
#include "Websocket/ws_client_async.h"

class KrakenWsApi {
public:
    using OrderCallback = std::function<void(bool success, const std::string& response)>;

    KrakenWsApi(boost::asio::io_context& ioc,
                const std::string& api_key,
                const std::string& api_secret,
                const std::string& rest_url = "https://api.kraken.com");
    ~KrakenWsApi();

    // Connection management
    void connect();
    void disconnect();
    bool is_connected() const;
    void set_venue_id(int id) { venue_id_ = id; }

    // Order methods (all async with callback)
    // Note: Kraken doesn't have true market orders - we use IOC with aggressive price
    void place_ioc_order(const std::string& symbol,      // Kraken format: "BTC/USD"
                         const std::string& side,        // "buy" or "sell"
                         double quantity,
                         double price,                   // Required for Kraken
                         OrderCallback cb);

    // Convenience: "market-like" order using IOC with price from book
    // Caller must provide current best price (bid for sell, ask for buy)
    void place_market_order(const std::string& symbol,
                            const std::string& side,
                            double quantity,
                            double aggressive_price,     // Best bid (sell) or ask (buy)
                            OrderCallback cb);

    // Statistics
    uint64_t orders_sent() const { return orders_sent_.load(std::memory_order_relaxed); }
    uint64_t orders_acked() const { return orders_acked_.load(std::memory_order_relaxed); }
    uint64_t orders_failed() const { return orders_failed_.load(std::memory_order_relaxed); }
    double avg_latency_us() const;

    // Token status
    bool has_valid_token() const;
    int64_t token_expires_in_ms() const;

    // Dead Man's Switch - automatically cancels all orders if connection drops
    // https://docs.kraken.com/api/docs/websocket-v2/cancel_after/
    void enable_dead_mans_switch(int timeout_sec = params::venues::kraken::DEAD_MANS_SWITCH_SEC);
    void disable_dead_mans_switch();
    bool is_dead_mans_switch_enabled() const { return cancel_after_timeout_sec_ > 0; }

private:
    // Dead Man's Switch
    void send_cancel_after(int timeout_sec);
    void schedule_cancel_after_refresh();
    std::unique_ptr<boost::asio::steady_timer> cancel_after_timer_;
    int cancel_after_timeout_sec_{0};  // 0 = disabled
    // Token management
    bool fetch_ws_token();
    void schedule_token_refresh();
    std::string sign_request(const std::string& uri, const std::string& nonce,
                             const std::string& postdata);

    // WebSocket handling
    void on_message(std::string_view msg);
    void on_error(std::string_view err);
    std::string generate_request_id();
    void send_order_request(const std::string& order_type,
                            const std::string& symbol,
                            const std::string& side,
                            double quantity,
                            double price,
                            const std::string& time_in_force,
                            OrderCallback cb);

    boost::asio::io_context& ioc_;
    std::string api_key_;
    std::string api_secret_;
    std::string rest_url_;
    std::string ws_url_;

    std::shared_ptr<WsClientAsync> ws_client_;
    std::atomic<bool> connected_{false};
    std::atomic<bool> authenticated_{false};
    int venue_id_{-1};

    // Token management
    std::string ws_token_;
    int64_t token_expire_time_ms_{0};
    std::unique_ptr<boost::asio::steady_timer> token_refresh_timer_;
    std::mutex token_mtx_;

    // Request tracking for response matching
    struct PendingRequest {
        OrderCallback callback;
        uint64_t send_time_us;
    };
    std::unordered_map<std::string, PendingRequest> pending_requests_;
    std::mutex pending_mtx_;

    // Request ID counter
    std::atomic<uint64_t> request_id_{1};

    // Statistics
    std::atomic<uint64_t> orders_sent_{0};
    std::atomic<uint64_t> orders_acked_{0};
    std::atomic<uint64_t> orders_failed_{0};
    std::atomic<uint64_t> total_latency_us_{0};
};
