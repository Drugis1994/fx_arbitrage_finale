// gateio_adapter.h - Gate.io adapter using BaseAdapter CRTP
#pragma once

#include "base_adapter.h"
#include "auth/hmac_sha512.h"
#include "venue/venue_symbol_normalizer.h"
#include <simdjson.h>
#include <mutex>

namespace adapter {

class GateioAdapter : public BaseAdapter<GateioAdapter> {
public:
    std::string build_subscribe_payload(const std::vector<std::string>& symbols, int channels);
    int64_t fetch_server_time_ms();
    void handle_ws_message(std::string_view msg);
    void load_exchange_info(const std::vector<std::string>& symbols);
    void load_trading_fees();

    int get_balances_impl(venue_balance_t* out, size_t max, size_t* n);
    // get_balance_impl: Uses default from BaseAdapter
    int place_market_impl(const char* sym, const char* side, double size, venue_fill_t* out);
    int place_limit_impl(const char* sym, const char* side, double size, double price, venue_order_t* out);
    int place_ioc_impl(const char* sym, const char* side, double size, double price, venue_fill_t* out);
    int place_fok_impl(const char* sym, const char* side, double size, double price, venue_fill_t* out);
    int cancel_order_impl(const char* order_id);
    int get_open_orders_impl(venue_order_t* out, size_t max, size_t* n);

    friend class GateioWsIn;

private:
    // REST Safety Contract: mutex for all REST methods (see venue_types.h)
    mutable std::mutex rest_mutex_;

    std::string sign_request(const std::string& method, const std::string& path,
                             const std::string& query, const std::string& body);
    std::vector<std::string> auth_headers(const std::string& method, const std::string& path,
                                          const std::string& query = "", const std::string& body = "");
};

template<>
struct AdapterTraits<GateioAdapter> {
    static constexpr const char* name = "gateio";
    static constexpr const char* venue_key = VENUE_GATEIO;
    static constexpr const char* default_rest_url = "https://api.gateio.ws";
    static constexpr const char* default_ws_url = "wss://api.gateio.ws/ws/v4/";
    static constexpr int default_rate_limit = params::venues::gateio::RATE_LIMIT;
    static constexpr int default_rate_burst = params::venues::gateio::RATE_BURST;
};

} // namespace adapter

extern "C" venue_stream_t* gateio_stream_create(const venue_config_t* cfg);
