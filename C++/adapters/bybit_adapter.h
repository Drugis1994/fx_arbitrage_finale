// bybit_adapter.h - Bybit V5 adapter using BaseAdapter CRTP
// WebSocket Order API support for low-latency order execution
#pragma once

#include "common/base_adapter.h"
#include "common/auth/hmac_sha256.h"
#include "../core/venue_symbol_normalizer.h"
#include "../optimizations/bybit_ws_api.h"
#include <simdjson.h>
#include <mutex>
#include <memory>
#include <atomic>
#include <future>

namespace adapter {

class BybitAdapter : public BaseAdapter<BybitAdapter> {
public:
    // === Required hooks ===
    std::string symbol_to_venue(const std::string& canonical) const {
        return sym_to_venue(canonical, VENUE_BYBIT);
    }

    std::string symbol_from_venue(const std::string& venue_sym) const {
        return sym_from_venue(venue_sym, VENUE_BYBIT);
    }

    std::string build_ws_url(const std::vector<std::string>& symbols, int channels);
    std::string build_subscribe_payload(const std::vector<std::string>& symbols, int channels);
    int64_t fetch_server_time_ms();
    void handle_ws_message(std::string_view msg);
    void load_exchange_info(const std::vector<std::string>& symbols);
    void load_trading_fees();
    void init_extra_state(const venue_config_t* cfg);
    void configure_ws_client(WsClientAsync& client);

    // REST trading
    int get_balances_impl(venue_balance_t* out, size_t max, size_t* n);
    int get_balance_impl(const char* ccy, double* free, double* locked);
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

    // Dynamic subscription
    int subscribe_impl(const char** symbols, size_t n, int ch);
    int unsubscribe_impl(const char** symbols, size_t n, int ch);
    int subscribe_all_impl(const char* filter, int ch);

    // WebSocket Order API initialization (called from factory)
    void init_ws_order_api();

private:
    // REST Safety Contract: mutex for all REST methods (see venue_types.h)
    mutable std::mutex rest_mutex_;

    int recv_window_{5000};

    std::string sign_request(uint64_t timestamp, const std::string& params);
    std::vector<std::string> auth_headers(uint64_t timestamp, const std::string& params);

    // WebSocket Order API for low-latency order execution
    std::unique_ptr<BybitWsApi> ws_api_;
    std::atomic<bool> ws_api_enabled_{false};
    std::atomic<uint64_t> ws_orders_sent_{0};
    std::atomic<uint64_t> ws_orders_fallback_{0};

    // REST fallback implementations
    int place_market_rest(const std::string& bb_sym, const char* side, double qty, venue_fill_t* out);
    bool parse_ws_fill(const std::string& response, const std::string& bb_sym, const char* side, venue_fill_t* out);
};

template<>
struct AdapterTraits<BybitAdapter> {
    static constexpr const char* name = "bybit";
    static constexpr const char* default_rest_url = "https://api.bybit.com";
    static constexpr const char* default_ws_url = "wss://stream.bybit.com/v5/public/spot";
    static constexpr int default_rate_limit = 10;
    static constexpr int default_rate_burst = 20;
};

} // namespace adapter

extern "C" venue_stream_t* bybit_stream_create(const venue_config_t* cfg);
