// binance_fix_order_executor.h - FIX order execution for BinanceAdapter
// Drop-in replacement for REST/WS API order execution
// Usage: Set use_fix=true in config, adapter will use this for orders
#pragma once

#include "binance_fix_client.h"
#include "venue/venue_stream.h"
#include "async_order_pool.h"
#include "core/config/params.h"
#include <memory>
#include <mutex>
#include <condition_variable>
#include <unordered_map>
#include <atomic>
#include <thread>

namespace binance_fix {

// =============================================================================
// BinanceFixOrderExecutor - FIX-based order execution
// =============================================================================

class BinanceFixOrderExecutor {
public:
    BinanceFixOrderExecutor() = default;
    ~BinanceFixOrderExecutor();

    // Initialize with credentials
    // ed25519_key: Base64-encoded Ed25519 private key (required for FIX)
    // sender_comp_id: 1-8 char identifier (optional, defaults to "FIXORD1")
    bool init(const std::string& api_key,
              const std::string& ed25519_key,
              bool use_testnet = false,
              const std::string& sender_comp_id = "FIXORD1");

    // Connect to FIX server (call after init)
    bool connect();

    // Disconnect
    void disconnect();

    // Check connection status
    bool is_connected() const;

    // Set fee rates (for commission calculation)
    void set_fees(double taker_fee_bps, double maker_fee_bps);

    // ==========================================================================
    // Synchronous Order Execution
    // ==========================================================================

    // Place market order (blocking)
    // Returns 0 on success, negative on error
    int place_market_order(const std::string& symbol,
                           const char* side,
                           double qty,
                           venue_fill_t* out);

    // Place limit order (blocking)
    int place_limit_order(const std::string& symbol,
                          const char* side,
                          double qty,
                          double price,
                          venue_order_t* out);

    // Place IOC order (blocking)
    int place_ioc_order(const std::string& symbol,
                        const char* side,
                        double qty,
                        double price,
                        venue_fill_t* out);

    // Place FOK order (blocking)
    int place_fok_order(const std::string& symbol,
                        const char* side,
                        double qty,
                        double price,
                        venue_fill_t* out);

    // Cancel order
    int cancel_order(const std::string& orig_cl_ord_id,
                     const std::string& symbol,
                     const char* side);

    // ==========================================================================
    // Asynchronous Order Execution
    // ==========================================================================

    // Place market order (async)
    async_order_t* place_market_order_async(const std::string& symbol,
                                            const char* side,
                                            double qty,
                                            on_async_order_cb callback,
                                            void* user_data);

    // Place IOC order (async)
    async_order_t* place_ioc_order_async(const std::string& symbol,
                                         const char* side,
                                         double qty,
                                         double price,
                                         on_async_order_cb callback,
                                         void* user_data);

    // ==========================================================================
    // Statistics
    // ==========================================================================

    uint64_t orders_sent() const { return orders_sent_.load(); }
    uint64_t orders_filled() const { return orders_filled_.load(); }
    uint64_t orders_rejected() const { return orders_rejected_.load(); }

private:
    // Convert side string to FIX side char
    static char to_fix_side(const char* side);

    // IO context and thread
    std::unique_ptr<boost::asio::io_context> io_ctx_;
    std::unique_ptr<boost::asio::executor_work_guard<boost::asio::io_context::executor_type>> work_guard_;
    std::thread io_thread_;

    // FIX client
    std::shared_ptr<BinanceFixClient> fix_client_;

    // Credentials
    std::string api_key_;
    std::string ed25519_key_;
    std::string sender_comp_id_;
    bool use_testnet_{false};

    // Fees
    double taker_fee_bps_{static_cast<double>(params::venues::binance::DEFAULT_COMMISSION)};
    double maker_fee_bps_{static_cast<double>(params::venues::binance::DEFAULT_COMMISSION)};

    // Pending sync orders
    struct PendingOrder {
        std::mutex mtx;
        std::condition_variable cv;
        bool completed{false};
        FixMessage result{};
        int error_code{0};
    };
    std::mutex pending_mutex_;
    std::unordered_map<std::string, std::shared_ptr<PendingOrder>> pending_orders_;

    // Async order pool
    adapter::AsyncOrderPool<params::adapters::ASYNC_ORDER_POOL_BINANCE_FIX_SIZE> async_pool_;

    // Stats
    std::atomic<uint64_t> orders_sent_{0};
    std::atomic<uint64_t> orders_filled_{0};
    std::atomic<uint64_t> orders_rejected_{0};
};

} // namespace binance_fix
