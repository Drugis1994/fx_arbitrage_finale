// binance_adapter.h - Binance adapter using BaseAdapter CRTP
// Full trading support with HFT WebSocket Order API
#pragma once

#include "base_adapter.h"
#include "auth/hmac_sha256.h"
#include "auth/hmac_fast.h"
#include "auth/hmac_ultra.h"
#include "auth/ed25519_sign.h"
#include "prebuilt_order.h"
#include "venue/venue_symbol_normalizer.h"
#include "binance_ws_api.h"
#if USE_BINANCE_FIX
#include "../binance_fix/binance_fix_order_executor.h"
#endif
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
    int connect_impl(const char** symbols, size_t n_symbols, int channels);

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
    // Cache-line aligned to prevent false sharing
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<bool> ws_api_enabled_{false};
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<uint64_t> ws_orders_sent_{0};
    // ws_orders_fallback now in CommonState (state_.ws_orders_fallback)

    // Ed25519 signing (faster than HMAC-SHA256)
    std::unique_ptr<auth::Ed25519Signer> ed25519_signer_;

    // True IPAD/OPAD pre-computation (~95ns, fastest HMAC)
    auth::TrueIpadOpadHmac hmac_signer_;

    // FIX order execution (lowest latency, requires Ed25519 + whitelist)
#if USE_BINANCE_FIX
    std::unique_ptr<binance_fix::BinanceFixOrderExecutor> fix_executor_;
    std::atomic<bool> use_fix_{false};
#endif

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

    // Zero-allocation signing for prebuilt orders (returns view into thread-local buffer)
    std::string_view sign_query_view(std::string_view query);
    std::string sign_query_encoded(std::string_view encoded);
    std::string_view sign_query_view_encoded(std::string_view encoded);
    std::string build_signed_query(std::string_view raw_query);
    std::string_view build_signed_query_view(std::string_view raw_query);

    // Symbol-indexed prebuilt order cache for production use
    // Initialized during load_exchange_info() for all trading symbols
    BinancePrebuiltCache symbol_prebuilts_;

    // Route-based prebuilt orders (for triangle arbitrage)
    PrebuiltOrderCache prebuilt_orders_;

    // Get prebuilt order for a symbol/side (nullptr if not initialized)
    PrebuiltOrder* get_prebuilt(const std::string& bn_symbol, const char* side) {
        return symbol_prebuilts_.get(bn_symbol, side);
    }

    // REST order execution with prebuilt template (~380ns faster per order)
    int place_market_prebuilt(PrebuiltOrder* order, double qty, venue_fill_t* out);

    // REST order execution (fallback)
    int place_market_rest(const std::string& bn_sym, const char* side, double qty, venue_fill_t* out);

    // REST limit order with timeInForce (shared by IOC/FOK)
    int place_limit_tif_rest(const std::string& bn_sym, const char* side, double qty,
                              double price, const char* tif, venue_fill_t* out);

    // WS API result parsing
    bool parse_ws_fill(const std::string& response, const std::string& bn_sym,
                       const char* side, venue_fill_t* out);

    // User stream handler
    void handle_user_stream(std::string_view event_type, simdjson::dom::element& data);
    void start_user_ws();
    void stop_user_ws();
    void start_user_ws_keepalive();
    void stop_user_ws_keepalive();
    std::string build_user_ws_url(const std::string& listen_key) const;
    bool fetch_listen_key(std::string* out);
    bool keepalive_listen_key(const std::string& listen_key);
    bool close_listen_key(const std::string& listen_key);

    // simdjson helpers
    static double sj_get_double(simdjson::ondemand::value& v);
    static uint64_t sj_get_uint64(simdjson::ondemand::value& v);
    static int64_t sj_get_int64(simdjson::ondemand::value& v);
    static bool sj_try_get_double(simdjson::ondemand::value& v, double& out);
    static bool sj_try_get_uint64(simdjson::ondemand::value& v, uint64_t& out);
    static bool sj_try_get_int64(simdjson::ondemand::value& v, int64_t& out);

    std::shared_ptr<WsClientAsync> user_ws_client_;
    // Cache-line aligned to prevent false sharing between user WS state
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<bool> user_ws_running_{false};
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<bool> user_ws_connected_{false};
    std::mutex user_ws_mtx_;
    std::string user_listen_key_;
    std::thread user_ws_keepalive_thread_;
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<bool> user_ws_keepalive_running_{false};
    int user_ws_keepalive_sec_{params::venues::binance::WS_KEEPALIVE_SEC};
    std::string single_partial_depth_symbol_;
};

// Traits specialization
template<>
struct AdapterTraits<BinanceAdapter> {
    static constexpr const char* name = "binance";
    static constexpr const char* venue_key = VENUE_BINANCE;
    static constexpr const char* default_rest_url = "https://api.binance.com";
    static constexpr const char* default_ws_url = "wss://stream.binance.com:9443";
    static constexpr int default_rate_limit = params::venues::binance::RATE_LIMIT;
    static constexpr int default_rate_burst = params::venues::binance::RATE_BURST;
};

} // namespace adapter

// C factory function
extern "C" venue_stream_t* binance_stream_create(const venue_config_t* cfg);
