#pragma once
// =============================================================================
// KrakenAdapter - Minimal declaration for *_in_ws handlers
// =============================================================================

#include "base_adapter.h"
#include "auth/hmac_sha512.h"
#include <simdjson.h>
#include <vector>
#include <mutex>
#include <memory>
#include <atomic>

namespace adapter {

constexpr size_t KRAKEN_CHECKSUM_STR_MAX = 32;

struct KrakenChecksumLevel {
    double price{0.0};
    double qty{0.0};
    uint8_t price_len{0};
    uint8_t qty_len{0};
    uint8_t price_trim_all{0};
    uint8_t price_trim_int{0};
    uint8_t qty_trim_all{0};
    uint8_t qty_trim_int{0};
    char price_digits[KRAKEN_CHECKSUM_STR_MAX]{};
    char qty_digits[KRAKEN_CHECKSUM_STR_MAX]{};
};

struct KrakenChecksumSide {
    KrakenChecksumLevel levels[params::buffers::ORDERBOOK_CAPACITY]{};
    uint32_t count{0};
};

struct KrakenChecksumBook {
    KrakenChecksumSide bids;
    KrakenChecksumSide asks;
    bool have_snapshot{false};
    bool checksum_verified{false};
    bool publish_snapshot{false};
    uint32_t updates_since_checksum{0};
    uint64_t last_checksum_cycles{0};
};

class KrakenAdapter : public BaseAdapter<KrakenAdapter> {
public:
    int connect_impl(const char** symbols, size_t n_symbols, int channels);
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

    void on_disconnect();

    friend class KrakenWsIn;

private:
    mutable std::mutex rest_mutex_;
    int depth_levels_{params::venues::kraken::DEPTH_LEVELS};
    std::vector<KrakenChecksumBook> checksum_books_;

    std::string sign_request(const std::string& uri, const std::string& nonce,
                             const std::string& postdata);

    void apply_book_side_bid(flat_book::bids_t& book, simdjson::dom::array arr);
    void apply_book_side_ask(flat_book::asks_t& book, simdjson::dom::array arr);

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
    static constexpr int default_rate_limit = params::venues::kraken::RATE_LIMIT;
    static constexpr int default_rate_burst = params::venues::kraken::RATE_BURST;
};

} // namespace adapter
