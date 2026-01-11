#pragma once

#include "base_adapter.h"
#include "binance_config.h"
#include "binance_constants.h"

#include <atomic>
#include <cstdint>
#include <memory>
#include <string>
#include <vector>

namespace adapter {

// Binance Spot SBE market-data adapter (public streams only).
class BinanceSbeAdapter : public BaseAdapter<BinanceSbeAdapter> {
public:
    BinanceSbeAdapter();
    ~BinanceSbeAdapter();

    // Required BaseAdapter hooks
    std::string build_ws_url(const std::vector<std::string>& symbols, int channels);
    std::string build_subscribe_payload(const std::vector<std::string>& symbols, int channels);
    int64_t fetch_server_time_ms();
    void handle_ws_message(std::string_view msg);
    void load_exchange_info(const std::vector<std::string>& symbols);
    void load_trading_fees();
    void init_extra_state(const venue_config_t* cfg);
    void configure_ws_client(WsClientAsync& client);
    void on_ws_connected();
    int connect_impl(const char** symbols, size_t n_symbols, int channels);

#ifdef BINANCE_SBE_BENCH
    void bench_handle_ws_message_ex(std::string_view msg, uint8_t opcode) { handle_ws_message_ex(msg, opcode); }
    void bench_init_book_sync(size_t n) { book_sync_.clear(); book_sync_.resize(n); }
#endif

    // REST trading stubs (WS API not wired yet)
    int get_balances_impl(venue_balance_t* out, size_t max, size_t* n);
    int place_market_impl(const char* sym, const char* side, double size, venue_fill_t* out);
    int place_limit_impl(const char* sym, const char* side, double size, double price, venue_order_t* out);
    int place_ioc_impl(const char* sym, const char* side, double size, double price, venue_fill_t* out);
    int place_fok_impl(const char* sym, const char* side, double size, double price, venue_fill_t* out);
    int cancel_order_impl(const char* order_id);
    int get_open_orders_impl(venue_order_t* out, size_t max, size_t* n);

private:
    const SymbolEntry* lookup_symbol(std::string_view symbol) const;
    struct DepthDiffMeta {
        uint64_t first_id{0};
        uint64_t last_id{0};
        uint64_t ts_local{0};
        uint32_t size{0};
    };

    struct DepthDiffRing {
        size_t capacity{0};
        size_t max_bytes{0};
        size_t head{0};
        size_t count{0};
        std::unique_ptr<char[]> storage;
        std::vector<DepthDiffMeta> meta;
    };

    struct BookSyncState {
        uint64_t last_update_id{0};
        bool ready{false};
        DepthDiffRing buffered;
    };

    struct MdCounters {
        uint64_t snapshot_applied{0};
        uint64_t diff_buffered{0};
        uint64_t diff_applied{0};
        uint64_t resync{0};
        uint64_t gap{0};
    };

    static void diff_ring_init(DepthDiffRing& ring, size_t capacity, size_t max_bytes);
    static void diff_ring_clear(DepthDiffRing& ring);
    static bool diff_ring_empty(const DepthDiffRing& ring);
    static size_t diff_ring_size(const DepthDiffRing& ring);
    static DepthDiffMeta* diff_ring_front(DepthDiffRing& ring);
    static std::string_view diff_ring_front_payload(const DepthDiffRing& ring);
    static void diff_ring_pop_front(DepthDiffRing& ring);
    static bool diff_ring_push(DepthDiffRing& ring, std::string_view payload,
                               uint64_t first_id, uint64_t last_id, uint64_t ts_local);

    void handle_ws_message_ex(std::string_view msg, uint8_t opcode);
    void handle_sbe_frame(std::string_view msg);

    void handle_depth_snapshot(std::string_view msg);
    void handle_depth_diff(std::string_view msg);
    void handle_trades(std::string_view msg);
    void handle_best_bid_ask(std::string_view msg);
    bool process_depth_diff(std::string_view msg, bool allow_buffer);

    bool apply_buffered_diffs(size_t instrument_id, uint64_t snapshot_update_id);

    binance::BinanceConfig cfg_;
    std::vector<BookSyncState> book_sync_;
    MdCounters md_stats_;
    size_t max_buffered_diffs_{512};
    size_t max_buffered_diff_bytes_{8192};
};

template<>
struct AdapterTraits<BinanceSbeAdapter> {
    static constexpr const char* name = "binance";
    static constexpr const char* venue_key = VENUE_BINANCE;
    static constexpr const char* default_rest_url = binance::kRestBaseUrl;
    static constexpr const char* default_ws_url = binance::kWsSbeBaseUrl;
    static constexpr int default_rate_limit = params::venues::binance::RATE_LIMIT;
    static constexpr int default_rate_burst = params::venues::binance::RATE_BURST;
};

} // namespace adapter

extern "C" venue_stream_t* binance_sbe_stream_create(const venue_config_t* cfg);
