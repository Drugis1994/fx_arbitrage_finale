// okx_adapter.h - OKX V5 adapter using BaseAdapter CRTP
// WebSocket Order API support for low-latency order execution
#pragma once

#include "base_adapter.h"
#include "auth/hmac_sha256.h"
#include "auth/hmac_fast.h"
#include "venue/venue_symbol_normalizer.h"
#include "okx_ws_output.h"
#include "okx_prebuilt.h"
#include <simdjson.h>
#include <mutex>
#include <memory>
#include <atomic>
#include <future>
#include <thread>

namespace adapter {

class OkxAdapter : public BaseAdapter<OkxAdapter> {
public:
    std::string build_subscribe_payload(const std::vector<std::string>& symbols, int channels);
    int64_t fetch_server_time_ms();
    void handle_ws_message(std::string_view msg);
    void load_exchange_info(const std::vector<std::string>& symbols);
    void load_trading_fees();
    void configure_ws_client(WsClientAsync& client);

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

    // WebSocket Order API initialization (called from factory)
    void init_ws_order_api();
    void on_disconnect();

    friend class OkxWsIn;

private:
    // REST Safety Contract: mutex for all REST methods (see venue_types.h)
    mutable std::mutex rest_mutex_;

    // Pre-keyed HMAC signer for base64 output (~130ns vs ~1.7μs)
    mutable auth::HmacSha256SignerB64 hmac_signer_;

    std::string_view iso_timestamp(int64_t ms = -1);
    std::string_view sign_request(std::string_view timestamp, std::string_view method,
                                  std::string_view path, std::string_view body = {});
    std::vector<std::string> auth_headers(std::string_view method, std::string_view path,
                                          std::string_view body = {});

    // WebSocket Order API for low-latency order execution (CRTP-based)
    std::unique_ptr<ws::OkxWsOutput> ws_out_;
    std::atomic<bool> ws_out_enabled_{false};
    std::atomic<uint64_t> ws_orders_sent_{0};
    // ws_orders_fallback now in CommonState (state_.ws_orders_fallback)

    // REST fallback implementations
    int place_market_rest(const std::string& okx_sym, const char* side, double qty, venue_fill_t* out);
    int place_limit_rest(const std::string& okx_sym, const char* side, double qty, double price, venue_order_t* out);
    bool parse_ws_fill(const std::string& response, const std::string& okx_sym, const char* side, venue_fill_t* out);
    bool fetch_order_fill_rest(const std::string& okx_sym, const std::string& order_id,
                               venue_fill_t* out, std::string* state_out);
    bool fetch_order_fill_with_retry(const std::string& okx_sym, const std::string& order_id,
                                     venue_fill_t* out);

    // Symbol-indexed prebuilt order cache for production use
    OkxPrebuiltCache symbol_prebuilts_;

    // Get prebuilt order for a symbol/side (nullptr if not initialized)
    OkxPrebuiltOrder* get_prebuilt(const std::string& okx_symbol, const char* side) {
        return symbol_prebuilts_.get(okx_symbol, side);
    }

    // REST order execution with prebuilt template (~200ns faster per order)
    int place_market_prebuilt(OkxPrebuiltOrder* order, double qty, venue_fill_t* out);

    void handle_subscribe_error(std::string_view channel, std::string_view inst_id);
    void record_app_pong();
    int order_expire_ms() const;

    std::atomic<uint64_t> last_app_pong_ns_{0};
    std::atomic<uint64_t> last_app_ping_ns_{0};
    std::atomic<bool> depth_l2_tbt_disabled_{false};
};

template<>
struct AdapterTraits<OkxAdapter> {
    static constexpr const char* name = "okx";
    static constexpr const char* venue_key = VENUE_OKX;
    static constexpr const char* default_rest_url = "https://eea.okx.com";
    static constexpr const char* default_ws_url = "wss://wseea.okx.com:8443/ws/v5/public";
    static constexpr int default_rate_limit = params::venues::okx::RATE_LIMIT;
    static constexpr int default_rate_burst = params::venues::okx::RATE_BURST;
};

} // namespace adapter

extern "C" venue_stream_t* okx_stream_create(const venue_config_t* cfg);
