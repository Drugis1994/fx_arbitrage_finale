// coinbase_adapter.h - Coinbase adapter using BaseAdapter CRTP
// CDP Advanced Trade API only
#pragma once

#include "base_adapter.h"
#include "auth/jwt_es256.h"
#include "coinbase_constants.h"
#include "venue/venue_symbol_normalizer.h"
#include <openssl/evp.h>
#include <array>
#include <atomic>
#include <condition_variable>
#include <deque>
#include <limits>
#include <mutex>
#include <string_view>
#include <thread>

namespace adapter {

class CoinbaseAdapter : public BaseAdapter<CoinbaseAdapter> {
public:
    ~CoinbaseAdapter();

    // Required BaseAdapter hooks
    std::string build_subscribe_payload(const std::vector<std::string>& symbols, int channels);
    int64_t fetch_server_time_ms();
    void handle_ws_message(std::string_view msg);
    void load_exchange_info(const std::vector<std::string>& symbols);
    void load_trading_fees();
    void init_extra_state(const venue_config_t* cfg);
    void configure_ws_client(WsClientAsync& client);
    int connect_impl(const char** symbols, size_t n_symbols, int channels);
    void on_ws_connected();
    void on_ws_disconnect();
    void on_disconnect();

    // REST trading
    int get_balances_impl(venue_balance_t* out, size_t max, size_t* n);
    // get_balance_impl: Uses default from BaseAdapter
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
    int poll_async_order_impl(async_order_t* order);
    void free_async_order_impl(async_order_t* order);

private:
    friend class CoinbaseWsIn;
    friend class CoinbaseWsOut;

    // REST Safety Contract: mutex for all REST methods (see venue_types.h)
    mutable std::mutex rest_mutex_;

    // CDP Advanced Trade API
    EVP_PKEY* ec_key_{nullptr};

    // CDP JWT creation
    std::string create_jwt(const std::string& method, const std::string& path);
    std::string create_ws_jwt();

    // Message handlers
    void start_user_ws(const std::vector<std::string>& symbols);
    void stop_user_ws();
    void start_single_ws_refresh();
    std::vector<std::string> build_user_subscribe_messages(const std::vector<std::string>& symbols);
    std::string build_user_subscribe_payload(const std::vector<std::string>& symbols);
    void start_rest_order_worker();
    void stop_rest_order_worker();
    void rest_order_worker();
    void update_pending_async_order(const OrderEvent& ev, double leaves_qty);
    void reset_md_sequence_state();
    bool check_md_sequence(int32_t instrument_id, int64_t seq,
                           std::string_view product_id,
                           std::string_view channel,
                           bool is_snapshot,
                           bool gap_affects_book);
    void request_level2_resync(std::string_view product_id);
    bool md_gap_active(int32_t instrument_id) const noexcept;
    void clear_md_gap(int32_t instrument_id) noexcept;
    bool user_ws_active() const noexcept;

    std::string ws_user_url_;
    bool single_ws_{false};
    std::shared_ptr<WsClientAsync> user_ws_client_;
    std::atomic<bool> user_ws_running_{false};
    std::atomic<bool> user_ws_connected_{false};
    std::atomic<bool> user_ws_ever_connected_{false};
    std::thread user_ws_refresh_thread_;
    std::mutex user_ws_refresh_mtx_;
    std::condition_variable user_ws_refresh_cv_;
    std::atomic<bool> user_ws_refresh_stop_{false};
    std::vector<std::string> user_ws_symbols_;
    int user_ws_refresh_sec_{params::venues::coinbase::WS_USER_REFRESH_SEC};

    enum class RestOrderType { Market, IOC };

    struct RestOrderTask {
        RestOrderType type{RestOrderType::Market};
        std::string symbol;
        std::string side;
        double size{0.0};
        double price{0.0};
        std::string client_order_id;
        async_order_t* order{nullptr};
        on_async_order_cb callback{nullptr};
        void* user{nullptr};
        double ref_price{0.0};
    };

    struct PendingAsyncOrder {
        async_order_t* order{nullptr};
        on_async_order_cb callback{nullptr};
        void* user{nullptr};
        char client_order_id[params::buffers::WS_CLIENT_ORDER_ID_SIZE]{};
        char venue_order_id[params::buffers::WS_ORDER_ID_SIZE]{};
        char symbol[params::buffers::WS_SYMBOL_SIZE]{};
        char side[params::buffers::WS_SIDE_SIZE]{};
        double ref_price{0.0};
        double qty{0.0};
        uint64_t deadline_ns{0};
    };

    struct RestOrderResponse {
        bool ok{false};
        bool have_fill{false};
        std::string order_id;
        double filled_size{0.0};
        double avg_price{0.0};
        std::string error_msg;
    };

    RestOrderResponse submit_cdp_order(RestOrderType type, const std::string& product_id,
                                       const char* side, double size, double price,
                                       const std::string& client_order_id);

    std::mutex rest_order_mtx_;
    std::condition_variable rest_order_cv_;
    std::deque<RestOrderTask> rest_order_queue_;
    std::thread rest_order_thread_;
    std::atomic<bool> rest_order_running_{false};

    // Per-product sequence tracking (hot path, no locks)
    std::vector<int64_t> md_seq_last_l2_;
    std::vector<int64_t> md_seq_last_ticker_;
    std::vector<int64_t> md_seq_last_trades_;
    std::vector<uint8_t> md_seq_gap_;
    std::vector<uint64_t> md_seq_gap_log_ns_l2_;
    std::vector<uint64_t> md_seq_gap_log_ns_ticker_;
    std::vector<uint64_t> md_seq_gap_log_ns_trades_;

    struct RequestId {
        uint64_t seq{0};
        char buf[params::buffers::WS_CLIENT_ORDER_ID_SIZE]{};
        size_t len{0};
        const char* c_str() const { return buf; }
        std::string_view view() const { return std::string_view(buf, len); }
    };

    static constexpr size_t kPendingRingSize = 4096;
    static constexpr uint64_t kPendingRingMask = kPendingRingSize - 1;
    static_assert((kPendingRingSize & (kPendingRingSize - 1)) == 0, "Pending ring must be pow2");

    struct PendingSlot {
        uint64_t seq{0};
        PendingAsyncOrder order{};
    };

    static constexpr size_t kVenueIndexSize = 8192;
    static constexpr uint64_t kVenueIndexMask = kVenueIndexSize - 1;
    static constexpr uint64_t kVenueIndexTombstone = std::numeric_limits<uint64_t>::max();
    static_assert((kVenueIndexSize & (kVenueIndexSize - 1)) == 0, "Venue index must be pow2");

    struct VenueIndexEntry {
        uint64_t seq{0};
        uint64_t hash{0};
        uint16_t key_len{0};
        char key[params::buffers::WS_ORDER_ID_SIZE]{};
    };

    RequestId next_request_id();
    bool add_pending(uint64_t seq, PendingAsyncOrder&& order);
    PendingSlot* find_pending_slot(uint64_t seq);
    bool remove_pending(uint64_t seq, PendingAsyncOrder& out);
    bool venue_index_insert(std::string_view key, uint64_t seq);
    bool venue_index_find(std::string_view key, uint64_t& seq_out) const;
    void venue_index_erase(std::string_view key);

    std::mutex pending_orders_mtx_;
    std::array<PendingSlot, kPendingRingSize> pending_ring_{};
    std::array<VenueIndexEntry, kVenueIndexSize> venue_index_{};
    std::atomic<uint64_t> pending_request_id_{1};
    uint64_t pending_order_timeout_ns_{params::timing::ORDER_TIMEOUT_NS};
};

template<>
struct AdapterTraits<CoinbaseAdapter> {
    static constexpr const char* name = "coinbase";
    static constexpr const char* venue_key = VENUE_COINBASE;
    static constexpr const char* default_rest_url = coinbase::kRestBaseUrl;
    static constexpr const char* default_ws_url = coinbase::kWsBaseUrl;
    static constexpr int default_rate_limit = params::venues::coinbase::RATE_LIMIT;
    static constexpr int default_rate_burst = params::venues::coinbase::RATE_BURST;
};

} // namespace adapter

extern "C" venue_stream_t* coinbase_stream_create(const venue_config_t* cfg);
