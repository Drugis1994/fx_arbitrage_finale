#pragma once
// =============================================================================
// KrakenAdapter - Minimal declaration for *_in_ws handlers
// =============================================================================

#include "base_adapter.h"
#include "auth/hmac_sha512.h"
#include <simdjson.h>
#include <mutex>
#include <memory>
#include <atomic>
#include "kraken_ws_output.h"
#include "kraken_constants.h"

namespace adapter {

class KrakenWsClientUsocket;

class KrakenAdapter : public BaseAdapter<KrakenAdapter> {
public:
    std::string build_subscribe_payload(const std::vector<std::string>& symbols, int channels);
    int64_t fetch_server_time_ms();
    void handle_ws_message(std::string_view msg);
    void load_trading_fees();
    void load_exchange_info(const std::vector<std::string>& symbols);
    void init_extra_state(const venue_config_t* cfg);
    void configure_ws_client(WsClientAsync& client);
    int connect_impl(const char** symbols, size_t n_symbols, int channels);
    void disconnect_impl();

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
    void request_book_resync(const char* reason, const char* symbol = nullptr);

    friend class KrakenWsIn;

private:
    mutable std::mutex rest_mutex_;
    int depth_levels_{params::venues::kraken::DEPTH_LEVELS};
    uint64_t last_balances_ms_{0};
    uint64_t last_open_orders_ms_{0};
    std::shared_ptr<KrakenWsClientUsocket> ws_public_;

    std::string sign_request(const std::string& uri, const std::string& nonce,
                             const std::string& postdata);

    void apply_book_side_bid(flat_book::bids_t& book, simdjson::dom::array arr);
    void apply_book_side_ask(flat_book::asks_t& book, simdjson::dom::array arr);
    // WebSocket Order API (dedicated io_context thread)
    std::unique_ptr<KrakenWsOut> ws_out_;
    std::atomic<bool> ws_out_enabled_{false};
    std::atomic<uint64_t> ws_orders_sent_{0};
    int ws_reconcile_timeout_ms_{params::venues::kraken::WS_RECONCILE_TIMEOUT_MS};
    bool ws_reconcile_cancel_all_{false};
    int ws_reconcile_cancel_after_sec_{0};
    bool ws_reconcile_fallback_rest_{false};
    std::atomic<bool> ws_reconcile_cancel_sent_{false};
    // ws_orders_fallback now in CommonState (state_.ws_orders_fallback)

    // WS order responses are ACK-only; fills come from executions stream.
};

template<>
struct AdapterTraits<KrakenAdapter> {
    static constexpr const char* name = "kraken";
    static constexpr const char* venue_key = VENUE_KRAKEN_WS;
    static constexpr const char* default_rest_url = kraken::kRestBaseUrl;
    static constexpr const char* default_ws_url = kraken::kWsPublicV2;
    // Kraken rate limit: 15 units max, 0.33 units/sec decay (starter tier)
    static constexpr int default_rate_limit = params::venues::kraken::RATE_LIMIT;
    static constexpr int default_rate_burst = params::venues::kraken::RATE_BURST;
};

} // namespace adapter
