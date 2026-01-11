// kraken_async_orders.cpp - Kraken async/WebSocket order execution
// Split from kraken_adapter.cpp for modularity

#include "kraken_adapter.h"
#include "./kraken_ws_output.h"
#include "common/utilities/lock_free_pool.h"
#include "config/params.h"
#include "utils/logger.h"
#include "utils/timer.h"

#include <cstdio>

namespace adapter {

// =============================================================================
// WebSocket Order API Initialization
// =============================================================================

void KrakenAdapter::init_ws_order_api() {
    if (state_.api_key.empty() || state_.api_secret.empty()) {
        log_event("kraken", "ws_out_skip", "no API credentials");
        return;
    }

    try {
        ws_out_ = std::make_unique<KrakenWsOut>(
            state_.api_key,
            state_.api_secret,
            state_.rest_url,
            state_.venue_id
        );
        ws_out_->start();
        ws_out_enabled_.store(true, std::memory_order_relaxed);
        log_event("kraken", "ws_out_enabled", "low-latency order execution ready");
    } catch (const std::exception& e) {
        log_event("kraken", "ws_out_failed", "%s", e.what());
    }
}

void KrakenAdapter::on_disconnect() {
    if (ws_out_) {
        ws_out_->stop();
        ws_out_.reset();
    }
    ws_out_enabled_.store(false, std::memory_order_relaxed);
    ws_reconcile_cancel_sent_.store(false, std::memory_order_relaxed);
}

// =============================================================================
// Async Order Context
// =============================================================================

struct KrakenAsyncOrderContext {
    async_order_t* order;
    on_async_order_cb callback;
    void* user;
    char symbol[params::buffers::PAIR_STR_SIZE];
    char side[params::buffers::VENUE_SIDE_BUFFER_SIZE];
    double price;
    double qty;
    bool from_pool;
};

static adapter::LockFreePool<KrakenAsyncOrderContext, params::adapters::ASYNC_ORDER_CONTEXT_POOL_SIZE> s_ctx_pool;

static KrakenAsyncOrderContext* acquire_ctx() {
    auto [ctx, pooled] = s_ctx_pool.acquire();
    ctx->from_pool = pooled;
    return ctx;
}

static void release_ctx(KrakenAsyncOrderContext* ctx) {
    if (!ctx) return;
    s_ctx_pool.release(ctx, ctx->from_pool);
}

// =============================================================================
// Async Market Order
// =============================================================================

async_order_t* KrakenAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                        double size, on_async_order_cb cb, void* user) {
    // Pre-flight checks
    if (!ws_out_enabled_.load() || !ws_out_ || !ws_out_->is_connected()) {
        log_event("kraken", "async_market", "WS API not available, use sync path");
        return nullptr;
    }

    if (feed_stale(params::venues::kraken::STALE_TIMEOUT_MS)) {
        emit_error("async order rejected: stale feed");
        return nullptr;
    }

    std::string kr_sym = symbol_to_venue(symbol);

    // Get current price from book (needed for IOC order)
    // HOT PATH: Use lock-free O(1) book access via instrument_id
    double ref_price = 0.0;
    const auto* cache_entry = state_.sym_cache.lookup(kr_sym);
    if (cache_entry && cache_entry->instrument_id >= 0) {
        // Lock-free path: O(1) array lookup
        hft::HftOrderBook* book = state_.get_book_fast(cache_entry->instrument_id);
        if (book && book->is_ready()) {
            const auto& snap = book->front();
            if (strcmp(side, "buy") == 0 && !snap.asks_empty()) {
                ref_price = snap.best_ask();
            } else if (strcmp(side, "sell") == 0 && !snap.bids_empty()) {
                ref_price = snap.best_bid();
            }
        }
    } else {
        // Fallback: hash lookup (cold path for unmapped symbols)
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        auto it = state_.books.find(kr_sym);
        if (it != state_.books.end() && it->second && it->second->is_ready()) {
            const auto& book = it->second->front();
            if (strcmp(side, "buy") == 0 && !book.asks_empty()) {
                ref_price = book.best_ask();
            } else if (strcmp(side, "sell") == 0 && !book.bids_empty()) {
                ref_price = book.best_bid();
            }
        }
    }

    if (ref_price <= 0.0) {
        emit_error("async order rejected: no price available");
        return nullptr;
    }

    // Create async order handle (from pool or heap)
    static std::atomic<uint64_t> s_order_id{1};
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = tsc_cycles();
    order->user_data = user;

    // Create context for callback (lock-free pool, heap fallback)
    KrakenAsyncOrderContext* ctx = acquire_ctx();
    ctx->order = order;
    ctx->callback = cb;
    ctx->user = user;
    std::snprintf(ctx->symbol, sizeof(ctx->symbol), "%s", kr_sym.c_str());
    std::snprintf(ctx->side, sizeof(ctx->side), "%s", side);
    ctx->price = ref_price;
    ctx->qty = size;

    // Submit to WS API (non-blocking)
    // Kraken uses "buy"/"sell" directly (not uppercase)
    ws_out_->place_market_order(kr_sym, side, size, ref_price,
                                order, cb, user,
        [ctx](bool success, const std::string& response) {
            if (success) {
                log_event("kraken", "async_ack", "sym=%s side=%s qty=%.8f",
                          ctx->symbol, ctx->side, ctx->qty);
            } else {
                log_event("kraken", "async_reject", "response=%s", response.c_str());
            }
            release_ctx(ctx);
        });

    log_event("kraken", "async_submit", "id=%llu sym=%s side=%s qty=%.8f price=%.8f",
              (unsigned long long)order->id, kr_sym.c_str(), side, size, ref_price);

    return order;
}

// =============================================================================
// Async IOC Order
// =============================================================================

async_order_t* KrakenAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                     double size, double price,
                                                     on_async_order_cb cb, void* user) {
    // Pre-flight checks
    if (!ws_out_enabled_.load() || !ws_out_ || !ws_out_->is_connected()) {
        log_event("kraken", "ioc_async", "WS API not available, use sync path");
        return nullptr;
    }

    if (feed_stale(params::venues::kraken::STALE_TIMEOUT_MS)) {
        emit_error("async ioc rejected: stale feed");
        return nullptr;
    }

    std::string kr_sym = symbol_to_venue(symbol);

    // Create async order handle (from pool or heap)
    static std::atomic<uint64_t> s_order_id{1};
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = tsc_cycles();
    order->user_data = user;

    // Create context for callback (lock-free pool, heap fallback)
    KrakenAsyncOrderContext* ctx = acquire_ctx();
    ctx->order = order;
    ctx->callback = cb;
    ctx->user = user;
    std::snprintf(ctx->symbol, sizeof(ctx->symbol), "%s", kr_sym.c_str());
    std::snprintf(ctx->side, sizeof(ctx->side), "%s", side);
    ctx->price = price;
    ctx->qty = size;

    // Submit to WS API (non-blocking)
    ws_out_->place_ioc_order(kr_sym, side, size, price,
                             order, cb, user,
        [ctx](bool success, const std::string& response) {
            if (success) {
                log_event("kraken", "async_ioc_ack", "sym=%s side=%s qty=%.8f",
                          ctx->symbol, ctx->side, ctx->qty);
            } else {
                log_event("kraken", "async_ioc_reject", "response=%s", response.c_str());
            }
            release_ctx(ctx);
        });

    log_event("kraken", "async_ioc_submit", "id=%llu sym=%s side=%s qty=%.8f price=%.8f",
              (unsigned long long)order->id, kr_sym.c_str(), side, size, price);

    return order;
}

} // namespace adapter
