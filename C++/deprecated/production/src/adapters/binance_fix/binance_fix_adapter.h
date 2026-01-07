// binance_fix_adapter.h - Binance FIX API adapter
// Implements venue_stream_t interface using FIX 4.4 protocol
// Benefits over WebSocket:
//   - Binary SBE encoding (future)
//   - Persistent authenticated session
//   - Lower parsing overhead
//   - Institutional-grade reliability
#pragma once

#include "binance_fix_client.h"
#include "venue/venue_stream.h"
#include "venue/venue_symbol_normalizer.h"  // sym_to_venue, sym_from_venue
#include "async_order_pool.h"
#include "core/config/params.h"
#include <memory>
#include <mutex>
#include <condition_variable>
#include <unordered_map>
#include <vector>
#include <string>

namespace adapter {

// =============================================================================
// BinanceFixAdapter - FIX protocol adapter for Binance
// =============================================================================

class BinanceFixAdapter {
public:
    BinanceFixAdapter();
    ~BinanceFixAdapter();

    // Non-copyable
    BinanceFixAdapter(const BinanceFixAdapter&) = delete;
    BinanceFixAdapter& operator=(const BinanceFixAdapter&) = delete;

    // === Initialization ===

    // Initialize adapter with config
    bool init(const venue_config_t* cfg);

    // Connect to FIX server
    int connect(const char** symbols, size_t n_symbols, int channels);

    // Disconnect
    void disconnect();

    // Check if connected
    bool is_connected() const;

    // === Trading ===

    // Place market order (async)
    async_order_t* place_market_async(const char* symbol, const char* side, double size,
                                       on_async_order_cb callback, void* user_data);

    // Place IOC order (async)
    async_order_t* place_ioc_async(const char* symbol, const char* side, double size,
                                    double price, on_async_order_cb callback, void* user_data);

    // Place limit order (sync)
    int place_limit(const char* symbol, const char* side, double size, double price,
                    venue_order_t* out);

    // Cancel order
    int cancel_order(const char* order_id);

    // Get open orders
    int get_open_orders(venue_order_t* out, size_t max, size_t* n_out);

    // Get balances (via REST - FIX doesn't support this)
    int get_balances(venue_balance_t* out, size_t max, size_t* n_out);

    // === Accessors ===

    venue_stream_t* stream() { return &stream_; }
    const binance_fix::FixSessionStats& stats() const;

    // Get taker fee (fetched from REST API)
    double get_taker_fee_bps() const { return taker_fee_bps_; }
    double get_maker_fee_bps() const { return maker_fee_bps_; }

private:
    // === Internal Helpers ===

    // Convert our symbol to Binance symbol
    std::string to_binance_symbol(const char* symbol);

    // Convert side string to FIX side char
    char to_fix_side(const char* side);

    // Handle execution report
    void handle_execution_report(const binance_fix::FixMessage& msg);

    // Fetch trading fees from REST API
    void load_trading_fees();

    // Generate unique client order ID
    std::string generate_client_order_id();

private:
    // Venue stream interface (C API)
    venue_stream_t stream_{};

    // Configuration
    std::string api_key_;
    std::string api_secret_;
    std::string ed25519_key_;
    std::string rest_url_{"https://api.binance.com"};
    bool use_testnet_{false};

    // FIX client
    std::unique_ptr<boost::asio::io_context> io_ctx_;
    std::unique_ptr<boost::asio::executor_work_guard<boost::asio::io_context::executor_type>> work_guard_;
    std::shared_ptr<binance_fix::BinanceFixClient> fix_client_;
    std::thread io_thread_;

    // Symbol mapping
    std::unordered_map<std::string, std::string> symbol_to_binance_;
    std::unordered_map<std::string, std::string> binance_to_symbol_;

    // Fees
    double taker_fee_bps_{static_cast<double>(params::venues::binance::DEFAULT_COMMISSION)};  // Default 0.1%
    double maker_fee_bps_{static_cast<double>(params::venues::binance::DEFAULT_COMMISSION)};

    // Pending orders (for sync operations)
    struct PendingOrderResult {
        std::mutex mtx;
        std::condition_variable cv;
        bool completed{false};
        venue_fill_t fill{};
        int error_code{0};
    };
    std::mutex pending_mutex_;
    std::unordered_map<std::string, std::shared_ptr<PendingOrderResult>> pending_orders_;

    // Async order pool (max concurrent orders)
    AsyncOrderPool<params::adapters::ASYNC_ORDER_POOL_BINANCE_FIX_SIZE> async_pool_;

    // Stats
    std::atomic<uint64_t> orders_sent_{0};
    std::atomic<uint64_t> orders_filled_{0};
    std::atomic<uint64_t> orders_rejected_{0};
};

} // namespace adapter

// =============================================================================
// C API Factory
// =============================================================================

extern "C" {
    venue_stream_t* binance_fix_stream_create(const venue_config_t* cfg);
}
