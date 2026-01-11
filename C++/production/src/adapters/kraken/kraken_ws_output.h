#pragma once
/**
 * kraken_ws_output.h - Kraken Outgoing (Private) WebSocket Wrapper
 *
 * Uses KrakenWsApi (global wrapper) on a dedicated worker thread so order
 * traffic stays isolated from market-data IO.
 */

#include <atomic>
#include <condition_variable>
#include <deque>
#include <functional>
#include <memory>
#include <mutex>
#include <string>
#include <thread>

#include "kraken_ws_api.h"
#include "venue/venue_stream.h"

namespace adapter {

class KrakenWsOut {
public:
    KrakenWsOut(const std::string& api_key,
                const std::string& api_secret,
                const std::string& rest_url,
                int venue_id);
    ~KrakenWsOut();

    KrakenWsOut(const KrakenWsOut&) = delete;
    KrakenWsOut& operator=(const KrakenWsOut&) = delete;
    KrakenWsOut(KrakenWsOut&&) = delete;
    KrakenWsOut& operator=(KrakenWsOut&&) = delete;

    void start();
    void stop();
    bool is_connected() const;

    void place_market_order(const std::string& symbol,
                            const std::string& side,
                            double quantity,
                            double aggressive_price,
                            KrakenWsApi::OrderCallback cb);

    void place_market_order(const std::string& symbol,
                            const std::string& side,
                            double quantity,
                            double aggressive_price,
                            async_order_t* async_order,
                            on_async_order_cb async_cb,
                            void* async_user,
                            KrakenWsApi::OrderCallback cb);

    void place_ioc_order(const std::string& symbol,
                         const std::string& side,
                         double quantity,
                         double price,
                         KrakenWsApi::OrderCallback cb);

    void place_ioc_order(const std::string& symbol,
                         const std::string& side,
                         double quantity,
                         double price,
                         async_order_t* async_order,
                         on_async_order_cb async_cb,
                         void* async_user,
                         KrakenWsApi::OrderCallback cb);

    bool wait_for_balances_snapshot(int timeout_ms);
    bool wait_for_executions_snapshot(int timeout_ms);
    size_t copy_balances(venue_balance_t* out, size_t max);
    size_t copy_open_orders(venue_order_t* out, size_t max);
    kraken::ws::ReconcileError reconcile_error(std::string* detail = nullptr) const;
    void cancel_all_orders();
    void cancel_all_orders_after_once(int timeout_sec);

private:
    void run_loop();
    void enqueue_task(std::function<void()> fn);

    std::string api_key_;
    std::string api_secret_;
    std::string rest_url_;
    int venue_id_{-1};

    std::thread io_thread_;
    std::unique_ptr<KrakenWsApi> api_;
    std::atomic<bool> running_{false};
    std::atomic<bool> stop_{false};
    std::mutex task_mtx_;
    std::condition_variable task_cv_;
    std::deque<std::function<void()>> tasks_;
};

} // namespace adapter
