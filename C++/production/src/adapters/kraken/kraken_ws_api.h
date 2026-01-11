#pragma once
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
 *   KrakenWsApi api("api_key", "api_secret", "https://api.kraken.com");
 *   api.connect();  // Fetches token and connects
 *   api.place_ioc_order("BTC/USD", "buy", 0.001, 50000.0, [](bool ok, const std::string& resp) {
 *       if (ok) printf("Order placed: %s\n", resp.c_str());
 *   });
 */

#include <atomic>
#include <condition_variable>
#include <functional>
#include <memory>
#include <mutex>
#include <string>
#include <thread>

#include "core/config/params.h"
#include "venue/venue_stream.h"
#include "kraken_ws_protocol.h"
#include "kraken_constants.h"
#include "kraken_ws_transport.h"
#include "kraken_ws_auth.h"
#include "kraken_ws_order_entry.h"
#include "kraken_ws_user_stream.h"

class KrakenWsApi {
public:
    using OrderCallback = std::function<void(bool success, const std::string& response)>;

    KrakenWsApi(const std::string& api_key,
                const std::string& api_secret,
                const std::string& rest_url = adapter::kraken::kRestBaseUrl);
    ~KrakenWsApi();

    // Connection management
    void connect();
    void disconnect();
    bool is_connected() const;
    void set_venue_id(int id);

    // Order methods (all async with callback)
    // Note: Kraken doesn't have true market orders - we use IOC with aggressive price
    void place_ioc_order(const std::string& symbol,      // Kraken format: "BTC/USD"
                         const std::string& side,        // "buy" or "sell"
                         double quantity,
                         double price,                   // Required for Kraken
                         OrderCallback cb);

    void place_ioc_order(const std::string& symbol,
                         const std::string& side,
                         double quantity,
                         double price,
                         async_order_t* async_order,
                         on_async_order_cb async_cb,
                         void* async_user,
                         OrderCallback cb);

    // Convenience: "market-like" order using IOC with price from book
    // Caller must provide current best price (bid for sell, ask for buy)
    void place_market_order(const std::string& symbol,
                            const std::string& side,
                            double quantity,
                            double aggressive_price,     // Best bid (sell) or ask (buy)
                            OrderCallback cb);

    void place_market_order(const std::string& symbol,
                            const std::string& side,
                            double quantity,
                            double aggressive_price,
                            async_order_t* async_order,
                            on_async_order_cb async_cb,
                            void* async_user,
                            OrderCallback cb);

    // Statistics
    uint64_t orders_sent() const;
    uint64_t orders_acked() const;
    uint64_t orders_failed() const;
    double avg_latency_us() const;

    // Token status
    bool has_valid_token() const;
    int64_t token_expires_in_ms() const;

    // WS-only reconciliation snapshots
    bool wait_for_balances_snapshot(int timeout_ms);
    bool wait_for_executions_snapshot(int timeout_ms);
    size_t copy_balances(venue_balance_t* out, size_t max);
    size_t copy_open_orders(venue_order_t* out, size_t max);
    adapter::kraken::ws::ReconcileError reconcile_error(std::string* detail = nullptr,
                                                        uint64_t* ts_ms = nullptr) const;
    void clear_reconcile_error();
    void note_snapshot_timeout(std::string_view channel);

    // Cancel all open orders (optional reconcile step)
    void cancel_all_orders();
    void cancel_all_orders_after_once(int timeout_sec);

    // Dead Man's Switch - cancel_all_orders_after (kept fresh on a timer)
    // https://docs.kraken.com/api/docs/websocket-v2/cancel_after/
    void enable_dead_mans_switch(int timeout_sec = params::venues::kraken::DEAD_MANS_SWITCH_SEC);
    void disable_dead_mans_switch();
    bool is_dead_mans_switch_enabled() const {
        return cancel_after_timeout_sec_.load(std::memory_order_relaxed) > 0;
    }

private:
    void set_reconcile_error(adapter::kraken::ws::ReconcileError code, std::string_view detail);

    // Dead Man's Switch
    void send_cancel_after(int timeout_sec);
    void schedule_cancel_after_refresh();
    void cancel_after_loop();
    std::atomic<int> cancel_after_timeout_sec_{0};  // 0 = disabled
    std::atomic<bool> cancel_after_running_{false};
    std::atomic<bool> cancel_after_stop_{false};
    std::mutex cancel_after_mtx_;
    std::condition_variable cancel_after_cv_;
    std::thread cancel_after_thread_;

    // WebSocket handling
    void on_message(std::string_view msg);
    void on_error(std::string_view err);
    void on_ws_connect();
    void handle_subscribe_ack(simdjson::ondemand::document& doc);

    std::mutex api_mtx_;
    std::string api_key_;
    std::string api_secret_;
    std::string rest_url_;
    std::string ws_url_;

    adapter::KrakenWsTransport transport_;
    adapter::KrakenWsAuth auth_;
    adapter::KrakenWsUserStream user_stream_;
    adapter::KrakenWsOrderEntry order_entry_;
    std::atomic<bool> connected_{false};
    std::atomic<bool> authenticated_{false};
    int venue_id_{-1};

    std::atomic<int> reconcile_error_code_{0};
    std::atomic<uint64_t> reconcile_error_ts_ms_{0};
    mutable std::mutex reconcile_error_mtx_;
    std::string reconcile_error_detail_;

    std::atomic<uint64_t> executions_req_id_{0};
    std::atomic<uint64_t> balances_req_id_{0};
    std::atomic<bool> executions_subscribed_{false};
    std::atomic<bool> balances_subscribed_{false};
    std::atomic<bool> executions_snapshot_expected_{true};
    std::atomic<bool> balances_snapshot_expected_{true};
};
