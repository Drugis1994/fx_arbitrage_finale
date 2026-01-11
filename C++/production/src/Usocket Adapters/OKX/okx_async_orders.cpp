// okx_async_orders.cpp - OKX async/WebSocket order execution
// Split from okx_adapter.cpp for modularity

#include "okx_adapter.h"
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
struct OkxAsyncOrderContext {
    async_order_t* order;
    on_async_order_cb callback;
    void* user;
    char okx_sym[params::buffers::PAIR_STR_SIZE];        // Fixed buffer (symbols max ~20 chars)
    char side[params::buffers::VENUE_SIDE_BUFFER_SIZE];  // "buy" or "sell"
    bool from_pool;     // Track if allocated from pool (for release)
};

// DRY: Use consolidated lock-free pool template (replaces ~35 lines of manual pool code)
static LockFreePool<OkxAsyncOrderContext, params::adapters::ASYNC_ORDER_CONTEXT_POOL_SIZE> g_okx_async_pool;

// =============================================================================
// Async Market Order
// =============================================================================

async_order_t* OkxAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                    double size, on_async_order_cb cb, void* user) {
    if (!ws_out_enabled_.load() || !ws_out_ || !ws_out_->is_connected()) {
        log_event("okx", "async_market", "WS API not available");
        return nullptr;
    }

    if (feed_stale(params::venues::okx::STALE_TIMEOUT_MS)) {
        emit_error("async order rejected: stale feed");
        return nullptr;
    }

    std::string okx_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(okx_sym, size, 0.0, &adj_qty)) {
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
    order->submit_time_ns = tsc_cycles();
    order->user_data = user;

    // Create context (pool-allocated to avoid hot path heap allocation)
    auto [ctx, from_pool] = g_okx_async_pool.acquire();
    ctx->from_pool = from_pool;
    ctx->order = order;
    ctx->callback = cb;
    ctx->user = user;
    strncpy(ctx->okx_sym, okx_sym.c_str(), sizeof(ctx->okx_sym) - 1);
    ctx->okx_sym[sizeof(ctx->okx_sym) - 1] = '\0';
    strncpy(ctx->side, side, sizeof(ctx->side) - 1);
    ctx->side[sizeof(ctx->side) - 1] = '\0';

    ws_out_->place_market_order(okx_sym.c_str(), side, adj_qty,
        [this, ctx](const adapter::OrderResult& result) {
            const int64_t ts_local = mono_ns_fast();
            ctx->order->complete_time_ns = ts_local;

            OrderEvent ev{};
            ev.venue_id = state_.venue_id;
            ev.ts_ns_local = ts_local;
            ev.symbol = ctx->okx_sym;
            ev.side = (ctx->side[0] == 'b' || ctx->side[0] == 'B') ? 1 :
                      (ctx->side[0] == 's' || ctx->side[0] == 'S') ? -1 : 0;

            bool have_fill = false;
            if (result.success) {
                // Copy order info from OrderResult
                strncpy(ctx->order->fill.order_id, result.order_id, sizeof(ctx->order->fill.order_id) - 1);
                ctx->order->fill.order_id[sizeof(ctx->order->fill.order_id) - 1] = '\0';
                ctx->order->fill.size = result.filled_qty;
                ctx->order->fill.price = result.avg_price;
                ctx->order->fill.venue_id = state_.venue_id;

                if (ctx->order->fill.order_id[0]) {
                    ev.venue_order_id = ctx->order->fill.order_id;
                }
                if (!(ctx->order->fill.size > 0.0 && ctx->order->fill.price > 0.0) &&
                    ctx->order->fill.order_id[0]) {
                    venue_fill_t tmp = ctx->order->fill;
                    if (fetch_order_fill_with_retry(ctx->okx_sym, ctx->order->fill.order_id, &tmp)) {
                        ctx->order->fill = tmp;
                    }
                }
                have_fill = (ctx->order->fill.size > 0.0 && ctx->order->fill.price > 0.0);
                if (have_fill) {
                    async_order_status_update(ctx->order, ASYNC_ORDER_FILLED);
                    ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                    ev.type = OrderEventType::FILLED;
                    ev.filled_qty = ctx->order->fill.size;
                    ev.avg_price = ctx->order->fill.price;
                    ev.last_fill_qty = ctx->order->fill.size;
                    ev.last_fill_price = ctx->order->fill.price;
                    ev.cumulative_quote = ctx->order->fill.size * ctx->order->fill.price;
                } else {
                    ctx->order->error_msg = "OKX WS order acknowledged but no fill";
                    async_order_status_update(ctx->order, ASYNC_ORDER_REJECTED);
                    ev.type = OrderEventType::REJECTED;
                    ev.error_code = -2;
                }
            } else {
                ctx->order->error_msg = result.error_msg[0] ? result.error_msg : "OKX WS order failed";
                async_order_status_update(ctx->order, ASYNC_ORDER_REJECTED);
                ev.type = OrderEventType::REJECTED;
                ev.error_code = -1;
            }

            queue_order_event(ev);

            if (ctx->callback && async_order_status_load(ctx->order) != ASYNC_ORDER_PENDING) {
                ctx->callback(ctx->order, ctx->user);
            }
            g_okx_async_pool.release(ctx, ctx->from_pool);
        });

    return order;
}

// =============================================================================
// Async IOC Order (not implemented)
// =============================================================================

async_order_t* OkxAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                 double size, double price,
                                                 on_async_order_cb cb, void* user) {
    log_event("okx", "ioc_async", "NOT IMPLEMENTED");
    (void)symbol; (void)side; (void)size; (void)price; (void)cb; (void)user;
    return nullptr;
}

// =============================================================================
// WebSocket Order API Initialization
// =============================================================================

void OkxAdapter::init_ws_order_api() {
    if (!state_.api_key.empty() && !state_.api_secret.empty() &&
        !state_.api_passphrase.empty()) {
        log_info("okx", "ws_out_init", "initializing WebSocket Order API (CRTP)");
        ws::OkxOutputConfig cfg;
        cfg.api_key = state_.api_key;
        cfg.api_secret = state_.api_secret;
        cfg.passphrase = state_.api_passphrase;
        cfg.order_expire_ms = order_expire_ms();
        cfg.compression_enabled = state_.ws_compression;
        if (!state_.ws_url.empty()) {
            std::string ws_url = state_.ws_url;
            const std::string kPublic = "/public";
            auto pos = ws_url.rfind(kPublic);
            if (pos != std::string::npos) {
                ws_url.replace(pos, kPublic.size(), "/private");
            } else if (ws_url.find("/ws/v5") != std::string::npos) {
                if (!ws_url.empty() && ws_url.back() == '/') ws_url.pop_back();
                ws_url += "/private";
            }
            cfg.ws_url = ws_url;
        }
        ws_out_ = std::make_unique<ws::OkxWsOutput>();
        ws_out_->set_okx_config(cfg);
        ws_out_->on_connect([this](int, bool connected) {
            ws_out_enabled_.store(connected, std::memory_order_relaxed);
        });
        ws_out_->start();
    }
}

void OkxAdapter::on_disconnect() {
    if (ws_out_) {
        ws_out_->stop();
        ws_out_.reset();
    }
    ws_out_enabled_.store(false, std::memory_order_relaxed);
}

} // namespace adapter
