// binance_adapter.h - Binance adapter using BaseAdapter CRTP
// Full trading support with HFT WebSocket Order API
#pragma once

#include "../common/base_adapter.h"
#include "../common/auth/hmac_sha256.h"
#include "../common/auth/ed25519_sign.h"
#include "venue/venue_symbol_normalizer.h"
#include "binance_ws_api.h"
#include "../binance_fix/binance_fix_order_executor.h"
#include <simdjson.h>
#include <nlohmann/json_fwd.hpp>
#include <future>
#include <mutex>
#include <thread>
#include <unordered_set>
#include <vector>

namespace adapter {

// =============================================================================
// BinanceAdapter - Binance-specific implementation
// =============================================================================

class BinanceAdapter : public BaseAdapter<BinanceAdapter> {
public:
    // === Required hooks for BaseAdapter ===

    // Binance WebSocket URL (minimal, subscribe via JSON)
    std::string build_ws_url(const std::vector<std::string>& symbols, int channels);

    // Binance subscribe payload (JSON SUBSCRIBE message sent after connect)
    std::string build_subscribe_payload(const std::vector<std::string>& symbols, int channels);

    // Server time fetch
    int64_t fetch_server_time_ms();

    // WebSocket message handler (HOT PATH - simdjson ondemand)
    void handle_ws_message(std::string_view msg);

    // Load exchange info (metadata for validation)
    void load_exchange_info(const std::vector<std::string>& symbols);

    // Load trading fees from account
    void load_trading_fees();

    // Extra state initialization
    void init_extra_state(const venue_config_t* cfg);
    void configure_ws_client(WsClientAsync& client);

    // REST trading with WS API fallback
    int get_balances_impl(venue_balance_t* out, size_t max, size_t* n);
    // get_balance_impl: Uses default from BaseAdapter
    int place_market_impl(const char* sym, const char* side, double size, venue_fill_t* out);
    int place_limit_impl(const char* sym, const char* side, double size, double price, venue_order_t* out);
    int place_ioc_impl(const char* sym, const char* side, double size, double price, venue_fill_t* out);
    int place_fok_impl(const char* sym, const char* side, double size, double price, venue_fill_t* out);
    int cancel_order_impl(const char* order_id);
    int get_open_orders_impl(venue_order_t* out, size_t max, size_t* n);

    // Async order execution (true async via WS API)
    async_order_t* place_market_async_impl(const char* sym, const char* side, double size,
                                            on_async_order_cb cb, void* user);
    async_order_t* place_ioc_async_impl(const char* sym, const char* side, double size, double price,
                                         on_async_order_cb cb, void* user);

    // Disconnect hook for WS API cleanup
    void on_disconnect();

private:
    // REST Safety Contract: mutex for all REST methods (see venue_types.h)
    mutable std::mutex rest_mutex_;

    // Binance-specific state
    std::string api_header_;  // Pre-built header for HFT
    std::unique_ptr<BinanceWsApi> ws_api_;
    std::atomic<bool> ws_api_enabled_{false};
    std::atomic<uint64_t> ws_orders_sent_{0};
    std::atomic<uint64_t> ws_orders_fallback_{0};

    // Ed25519 signing (faster than HMAC-SHA256)
    std::unique_ptr<auth::Ed25519Signer> ed25519_signer_;

    // FIX order execution (lowest latency, requires Ed25519 + whitelist)
    std::unique_ptr<binance_fix::BinanceFixOrderExecutor> fix_executor_;
    std::atomic<bool> use_fix_{false};

    // Order book snapshot (REST) for depth resync
    std::mutex book_snap_mtx_;
    std::unordered_set<std::string> book_snap_inflight_;
    std::vector<std::thread> book_snap_threads_;
    std::atomic<bool> book_snap_shutdown_{false};
    void schedule_book_snapshot(const std::string& bn_sym);
    void fetch_book_snapshot(const std::string& bn_sym);
    size_t depth_snapshot_limit() const;

    // Signing (uses Ed25519 if available, falls back to HMAC)
    std::string sign_query(const std::string& query);

    // REST order execution (fallback)
    int place_market_rest(const std::string& bn_sym, const char* side, double qty, venue_fill_t* out);

    // REST limit order with timeInForce (shared by IOC/FOK)
    int place_limit_tif_rest(const std::string& bn_sym, const char* side, double qty,
                              double price, const char* tif, venue_fill_t* out);

    // WS API result parsing
    bool parse_ws_fill(const std::string& response, const std::string& bn_sym,
                       const char* side, venue_fill_t* out);

    // User stream handler
    void handle_user_stream(std::string_view event_type, const nlohmann::json& data);

    // simdjson helpers
    static double sj_get_double(simdjson::ondemand::value& v);
    static uint64_t sj_get_uint64(simdjson::ondemand::value& v);
    static int64_t sj_get_int64(simdjson::ondemand::value& v);
};

// Traits specialization
template<>
struct AdapterTraits<BinanceAdapter> {
    static constexpr const char* name = "binance";
    static constexpr const char* venue_key = VENUE_BINANCE;
    static constexpr const char* default_rest_url = "https://api.binance.com";
    static constexpr const char* default_ws_url = "wss://stream.binance.com:9443";
    static constexpr int default_rate_limit = 20;
    static constexpr int default_rate_burst = 40;
};

} // namespace adapter

// C factory function
extern "C" venue_stream_t* binance_stream_create(const venue_config_t* cfg);
