// coinbase_adapter.h - Coinbase adapter using BaseAdapter CRTP
// CDP Advanced Trade API only
#pragma once

#include "base_adapter.h"
#include "auth/jwt_es256.h"
#include "coinbase_l2_shard_manager.h"
#include "venue/venue_symbol_normalizer.h"
#include <openssl/evp.h>
#include <condition_variable>
#include <deque>
#include <mutex>
#include <thread>
#include <unordered_map>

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
    void on_disconnect();
    const std::vector<const SymbolEntry*>* resolve_public_entries(std::string_view product_id) const;
    bool allow_public_depth(std::string_view product_id, bool is_snapshot);
    void record_ws_activity();
    bool l2_sharding_enabled() const;
    bool public_ws_jwt_enabled() const { return ws_public_jwt_enabled_; }
    std::string build_public_ws_jwt();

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

    // REST Safety Contract: mutex for all REST methods (see venue_types.h)
    mutable std::mutex rest_mutex_;

    // CDP Advanced Trade API
    EVP_PKEY* ec_key_{nullptr};
    bool ws_debug_enabled_{false};
    int ws_debug_frames_left_{0};
    int ws_debug_frames_total_{0};
    bool ws_public_jwt_enabled_{false};

    // CDP JWT creation
    std::string create_jwt(const std::string& method, const std::string& path);

    // Message handlers
    void start_user_ws(const std::vector<std::string>& symbols);
    void stop_user_ws();
    std::string build_user_subscribe_payload(const std::vector<std::string>& symbols);
    void start_rest_order_worker();
    void stop_rest_order_worker();
    void rest_order_worker();
    void update_pending_async_order(const OrderEvent& ev, double leaves_qty);

    std::string ws_user_url_;
    std::shared_ptr<WsClientAsync> user_ws_client_;
    std::atomic<bool> user_ws_running_{false};
    std::atomic<bool> user_ws_connected_{false};
    std::atomic<bool> user_ws_ever_connected_{false};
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
        std::string client_order_id;
        std::string venue_order_id;
        std::string symbol;
        std::string side;
        double ref_price{0.0};
        double qty{0.0};
        uint64_t deadline_cycles{0};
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

    // Sequence tracking for gap detection
    std::mutex seq_mtx_;
    std::unordered_map<std::string, int64_t> seq_last_;
    bool check_sequence(std::string_view channel, int64_t seq);

    std::mutex pending_orders_mtx_;
    std::unordered_map<std::string, PendingAsyncOrder> pending_orders_;
    uint64_t pending_order_timeout_cycles_{0};  // cycles (initialized in init_extra_state)

    // L2 sharding (public WS)
    CoinbaseL2ShardManager l2_shards_;
};

template<>
struct AdapterTraits<CoinbaseAdapter> {
    static constexpr const char* name = "coinbase";
    static constexpr const char* venue_key = VENUE_COINBASE;
    static constexpr const char* default_rest_url = "https://api.coinbase.com";
    static constexpr const char* default_ws_url = "wss://advanced-trade-ws.coinbase.com";
    static constexpr int default_rate_limit = params::venues::coinbase::RATE_LIMIT;
    static constexpr int default_rate_burst = params::venues::coinbase::RATE_BURST;
};

} // namespace adapter

extern "C" venue_stream_t* coinbase_stream_create(const venue_config_t* cfg);
