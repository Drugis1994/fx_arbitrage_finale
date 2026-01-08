#pragma once
// =============================================================================
// KucoinAdapter - Minimal declaration for *_in_ws handlers
// =============================================================================

#include "base_adapter.h"
#include "auth/hmac_sha256.h"
#include <simdjson.h>
#include <mutex>

namespace adapter {

class KucoinAdapter : public BaseAdapter<KucoinAdapter> {
public:
    std::string build_ws_url(const std::vector<std::string>& symbols, int channels);
    std::string build_subscribe_payload(const std::vector<std::string>& symbols, int channels);
    int64_t fetch_server_time_ms();
    void handle_ws_message(std::string_view msg);
    void load_trading_fees();
    void load_exchange_info(const std::vector<std::string>& symbols);
    void configure_ws_client(WsClientAsync& client);

    int get_balances_impl(venue_balance_t* out, size_t max, size_t* n);
    int place_market_impl(const char* sym, const char* side, double size, venue_fill_t* out);
    int place_limit_impl(const char* sym, const char* side, double size, double price, venue_order_t* out);
    int place_ioc_impl(const char* sym, const char* side, double size, double price, venue_fill_t* out);
    int place_fok_impl(const char* sym, const char* side, double size, double price, venue_fill_t* out);
    int cancel_order_impl(const char* order_id);
    int get_open_orders_impl(venue_order_t* out, size_t max, size_t* n);

    friend class KucoinWsIn;

private:
    mutable std::mutex rest_mutex_;

    std::string ws_token_;
    std::string ws_endpoint_;
    int ping_interval_ms_{0};
    int ping_timeout_ms_{0};

    bool fetch_ws_token();
    std::string sign_request(uint64_t timestamp, const std::string& method,
                             const std::string& path, const std::string& body = "");
    std::vector<std::string> auth_headers(const std::string& method, const std::string& path,
                                          const std::string& body = "");
};

template<>
struct AdapterTraits<KucoinAdapter> {
    static constexpr const char* name = "kucoin";
    static constexpr const char* venue_key = VENUE_KUCOIN;
    static constexpr const char* default_rest_url = "https://api.kucoin.com";
    static constexpr const char* default_ws_url = "";  // Fetched via bullet endpoint
    static constexpr int default_rate_limit = params::venues::kucoin::RATE_LIMIT;
    static constexpr int default_rate_burst = params::venues::kucoin::RATE_BURST;
};

} // namespace adapter

extern "C" venue_stream_t* kucoin_stream_create(const venue_config_t* cfg);
