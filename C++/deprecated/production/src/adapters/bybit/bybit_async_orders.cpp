// bybit_async_orders.cpp - Bybit async/WebSocket order execution
// Split from bybit_adapter.cpp for modularity

#include "bybit_adapter.h"
#include "utilities/lock_free_pool.h"
#include "config/params.h"
#include "utils/logger.h"
#include "utils/timer.h"

namespace adapter {

// =============================================================================
// Async Order Context
// =============================================================================

// Context for tracking async order and invoking callback
// Uses fixed-size buffers to enable lock-free pooling (no std::string allocation)
struct BybitAsyncOrderContext {
    async_order_t* order;
    on_async_order_cb callback;
    void* user;
    char bb_sym[params::buffers::PAIR_STR_SIZE];       // Fixed buffer (symbols max ~20 chars)
    char side[params::buffers::VENUE_SIDE_BUFFER_SIZE]; // "buy" or "sell"
    bool from_pool;    // Track if allocated from pool (for release)
};

// DRY: Use consolidated lock-free pool template (replaces ~35 lines of manual pool code)
static LockFreePool<BybitAsyncOrderContext, params::adapters::ASYNC_ORDER_CONTEXT_POOL_SIZE> g_bybit_async_pool;

// =============================================================================
// Async Market Order
// =============================================================================

async_order_t* BybitAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                      double size, on_async_order_cb cb, void* user) {
    if (!ws_out_enabled_.load() || !ws_out_ || !ws_out_->is_connected()) {
        log_event("bybit", "async_market", "WS API not available");
        return nullptr;
    }

    if (feed_stale(params::venues::bybit::STALE_TIMEOUT_MS)) {
        emit_error("async order rejected: stale feed");
        return nullptr;
    }

    std::string bb_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(bb_sym, size, 0.0, &adj_qty)) {
        emit_error("async order rejected: validation failed");
        return nullptr;
    }

    static std::atomic<uint64_t> s_order_id{1};
    // Use object pool (falls back to heap if exhausted)
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_cycles = tsc_cycles();
    order->user_data = user;

    // Create context (pool-allocated to avoid hot path heap allocation)
    auto [ctx, from_pool] = g_bybit_async_pool.acquire();
    ctx->from_pool = from_pool;
    ctx->order = order;
    ctx->callback = cb;
    ctx->user = user;
    strncpy(ctx->bb_sym, bb_sym.c_str(), sizeof(ctx->bb_sym) - 1);
    ctx->bb_sym[sizeof(ctx->bb_sym) - 1] = '\0';
    strncpy(ctx->side, side, sizeof(ctx->side) - 1);
    ctx->side[sizeof(ctx->side) - 1] = '\0';

    const char* bb_side = (strcmp(side, "buy") == 0) ? "Buy" : "Sell";
    ws_out_->place_market_order(bb_sym.c_str(), bb_side, adj_qty,
        [this, ctx](const adapter::OrderResult& result) {
            const int64_t ts_local = tsc_cycles();
            ctx->order->complete_time_cycles = ts_local;

            char client_id[params::buffers::PAIR_STR_SIZE];
            snprintf(client_id, sizeof(client_id), "%llu", (unsigned long long)ctx->order->id);

            OrderEvent ev{};
            ev.venue_id = state_.venue_id;
            ev.ts_local_cycles = ts_local;
            ev.client_order_id = client_id;
            ev.symbol = ctx->bb_sym;
            ev.side = (ctx->side[0] == 'b' || ctx->side[0] == 'B') ? 1 :
                      (ctx->side[0] == 's' || ctx->side[0] == 'S') ? -1 : 0;

            if (result.success) {
                // Copy order ID from result
                strncpy(ctx->order->fill.order_id, result.order_id, sizeof(ctx->order->fill.order_id) - 1);
                ctx->order->fill.order_id[sizeof(ctx->order->fill.order_id) - 1] = '\0';
                ev.venue_order_id = result.order_id;

                // Note: actual fill details come via execution.fast stream
                // Keep as PENDING until fill arrives (no ACKED status exists)
                ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                ev.type = OrderEventType::ACKED;
            } else {
                ctx->order->error_msg = result.error_msg ? result.error_msg : "Bybit WS order failed";
                async_order_status_update(ctx->order, ASYNC_ORDER_REJECTED);
                ev.type = OrderEventType::REJECTED;
                ev.error_code = result.error_code;
            }

            queue_order_event(ev);

            if (ctx->callback && async_order_status_load(ctx->order) != ASYNC_ORDER_PENDING) {
                ctx->callback(ctx->order, ctx->user);
            }
            g_bybit_async_pool.release(ctx, ctx->from_pool);
        });

    return order;
}

// =============================================================================
// Async IOC Order (not implemented)
// =============================================================================

async_order_t* BybitAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                   double size, double price,
                                                   on_async_order_cb cb, void* user) {
    log_event("bybit", "ioc_async", "NOT IMPLEMENTED");
    (void)symbol; (void)side; (void)size; (void)price; (void)cb; (void)user;
    return nullptr;
}

// =============================================================================
// WebSocket Order API Initialization
// =============================================================================

void BybitAdapter::init_ws_order_api() {
    if (!state_.api_key.empty() && !state_.api_secret.empty()) {
        log_info("bybit", "ws_out_init", "initializing WebSocket Order API (CRTP)");

        ws::BybitOutputConfig cfg;
        cfg.api_key = state_.api_key;
        cfg.api_secret = state_.api_secret;

        ws_out_ = std::make_unique<ws::BybitWsOutput>();
        ws_out_->set_bybit_config(cfg);
        ws_out_->on_connect([this](int, bool connected) {
            ws_out_enabled_.store(connected, std::memory_order_relaxed);
        });
        ws_out_->start();
    }
}

void BybitAdapter::on_disconnect() {
    if (ws_out_) {
        ws_out_->stop();
        ws_out_.reset();
    }
    ws_out_enabled_.store(false, std::memory_order_relaxed);
}

} // namespace adapter
