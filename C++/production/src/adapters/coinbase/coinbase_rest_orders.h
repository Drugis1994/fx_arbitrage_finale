#pragma once
/**
 * coinbase_rest_orders.h - Coinbase REST Order Execution
 *
 * Coinbase Advanced Trade API only supports order placement via REST (not WebSocket).
 * This module handles:
 *   - Synchronous REST order methods (place_market, place_limit, place_ioc, etc.)
 *   - Async REST order queue with background worker thread
 *   - Pending order tracking for WebSocket fill confirmation
 *
 * The user WebSocket (coinbase_out_ws) receives order status updates.
 */

#include "venue/venue_types.h"
#include "../order_event_bus/order_event_types.h"
#include <atomic>
#include <condition_variable>
#include <deque>
#include <mutex>
#include <string>
#include <thread>
#include <unordered_map>

namespace adapter {

class CoinbaseAdapter;

// =============================================================================
// REST Order Types
// =============================================================================

enum class CoinbaseRestOrderType { Market, IOC };

struct CoinbaseRestOrderTask {
    CoinbaseRestOrderType type{CoinbaseRestOrderType::Market};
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

struct CoinbasePendingAsyncOrder {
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

struct CoinbaseRestOrderResponse {
    bool ok{false};
    bool have_fill{false};
    std::string order_id;
    double filled_size{0.0};
    double avg_price{0.0};
    std::string error_msg;
};

// =============================================================================
// CoinbaseRestOrders - REST Order Execution Handler
// =============================================================================

class CoinbaseRestOrders {
public:
    // Lifecycle
    static void start_worker(CoinbaseAdapter& adapter);
    static void stop_worker(CoinbaseAdapter& adapter);

    // Sync REST order methods
    static int place_market(CoinbaseAdapter& adapter, const char* sym, const char* side,
                            double size, venue_fill_t* out);
    static int place_limit(CoinbaseAdapter& adapter, const char* sym, const char* side,
                           double size, double price, venue_order_t* out);
    static int place_ioc(CoinbaseAdapter& adapter, const char* sym, const char* side,
                         double size, double price, venue_fill_t* out);
    static int place_fok(CoinbaseAdapter& adapter, const char* sym, const char* side,
                         double size, double price, venue_fill_t* out);
    static int cancel_order(CoinbaseAdapter& adapter, const char* order_id);
    static int get_open_orders(CoinbaseAdapter& adapter, venue_order_t* out, size_t max, size_t* n);
    static int get_balances(CoinbaseAdapter& adapter, venue_balance_t* out, size_t max, size_t* n);

    // Async REST order methods
    static async_order_t* place_market_async(CoinbaseAdapter& adapter, const char* symbol,
                                             const char* side, double size,
                                             on_async_order_cb cb, void* user);
    static async_order_t* place_ioc_async(CoinbaseAdapter& adapter, const char* symbol,
                                          const char* side, double size, double price,
                                          on_async_order_cb cb, void* user);
    static int poll_async_order(CoinbaseAdapter& adapter, async_order_t* order);
    static void free_async_order(CoinbaseAdapter& adapter, async_order_t* order);

    // Called by coinbase_out_ws when user channel receives order events
    static void update_pending_async_order(CoinbaseAdapter& adapter,
                                           const order_bus::OrderEvent& ev, double leaves_qty);

private:
    static void rest_order_worker(CoinbaseAdapter& adapter);
    static CoinbaseRestOrderResponse submit_cdp_order(CoinbaseAdapter& adapter,
                                                      CoinbaseRestOrderType type,
                                                      const std::string& product_id,
                                                      const char* side, double size, double price,
                                                      const std::string& client_order_id);
};

} // namespace adapter
