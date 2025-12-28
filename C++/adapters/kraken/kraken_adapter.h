#pragma once
// =============================================================================
// KrakenAdapter - Minimal declaration for *_in_ws handlers
// =============================================================================

#include "../common/base_adapter.h"
#include "../common/auth/hmac_sha512.h"
#include <simdjson.h>
#include <mutex>
#include <memory>
#include <atomic>
#include "kraken_ws_output.h"

namespace adapter {

class KrakenAdapter : public BaseAdapter<KrakenAdapter> {
public:
    std::string build_subscribe_payload(const std::vector<std::string>& symbols, int channels);
    int64_t fetch_server_time_ms();
    void handle_ws_message(std::string_view msg);
    void load_trading_fees();
    void load_exchange_info(const std::vector<std::string>& symbols);
    void init_extra_state(const venue_config_t* cfg);
    void configure_ws_client(WsClientAsync& client);

    int get_balances_impl(venue_balance_t* out, size_t max, size_t* n);
    int get_balance_impl(const char* ccy, double* free, double* locked);
    int place_market_impl(const char* sym, const char* side, double size, venue_fill_t* out);
    int place_limit_impl(const char* sym, const char* side, double size, double price, venue_order_t* out);
    int place_ioc_impl(const char* sym, const char* side, double size, double price, venue_fill_t* out);
    int place_fok_impl(const char* sym, const char* side, double size, double price, venue_fill_t* out);
    int cancel_order_impl(const char* order_id);
    int get_open_orders_impl(venue_order_t* out, size_t max, size_t* n);

    async_order_t* place_market_async_impl(const char* sym, const char* side, double size,
                                            on_async_order_cb cb, void* user);
    async_order_t* place_ioc_async_impl(const char* sym, const char* side, double size, double price,
                                         on_async_order_cb cb, void* user);

    void init_ws_order_api();
    void on_disconnect();

    friend class KrakenWsIn;

private:
    mutable std::mutex rest_mutex_;
    int depth_levels_{10};

    std::string sign_request(const std::string& uri, const std::string& nonce,
                             const std::string& postdata);

    void apply_book_side_bid(flat_book::bids_t& book, simdjson::dom::array arr);
    void apply_book_side_ask(flat_book::asks_t& book, simdjson::dom::array arr);

    // WebSocket Order API (CRTP-based)
    std::unique_ptr<ws::KrakenWsOutput> ws_out_;
    std::atomic<bool> ws_out_enabled_{false};
    std::atomic<uint64_t> ws_orders_sent_{0};
    // ws_orders_fallback now in CommonState (state_.ws_orders_fallback)

    bool parse_ws_fill(const std::string& response, const std::string& kr_sym,
                       const char* side, venue_fill_t* out);
    bool fetch_order_fill_rest(const std::string& order_id, venue_fill_t* out);
    bool fetch_order_fill_with_retry(const std::string& order_id, venue_fill_t* out);
};

template<>
struct AdapterTraits<KrakenAdapter> {
    static constexpr const char* name = "kraken";
    static constexpr const char* venue_key = VENUE_KRAKEN_WS;
    static constexpr const char* default_rest_url = "https://api.kraken.com";
    static constexpr const char* default_ws_url = "wss://ws.kraken.com";
    // Kraken rate limit: 15 units max, 0.33 units/sec decay (starter tier)
    // To avoid rate limit errors, wait ~3 seconds between private API calls
    static constexpr int default_rate_limit = 1;   // 1 request per second (conservative)
    static constexpr int default_rate_burst = 2;   // Minimal burst to reduce initial load
};

} // namespace adapter
