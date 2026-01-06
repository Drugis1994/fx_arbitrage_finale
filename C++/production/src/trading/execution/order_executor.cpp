/**
 * Order Executor Implementation
 *
 * Centralized order execution with:
 * - Pre-trade validation (LOT_SIZE, MIN_NOTIONAL)
 * - Order placement to any venue
 * - Post-trade metrics (RTT, slippage)
 *
 * Design: No retry, no automatic fallback. Caller has full control.
 */

#include "execution/order_executor.h"
#include "logging/order_journal.h"
#include "utils/ticks.h"
#include "utils/math_utils.h"
#include "core/config/params.h"

#include <cstdio>
#include <cstring>
#include <cmath>
#include <atomic>

// Safe string copy: avoids repeated strlen computation in hot paths
// Returns number of bytes written (excluding null terminator)
[[gnu::always_inline]]
static inline size_t safe_copy_str(char* dest, size_t dest_size, const char* src) {
    size_t len = strlen(src);
    size_t copy_len = (len < dest_size - 1) ? len : dest_size - 1;
    memcpy(dest, src, copy_len);
    dest[copy_len] = '\0';
    return copy_len;
}

// Use centralized cache line and pool sizes from params
static constexpr size_t CACHE_LINE = params::tuning::CACHE_LINE;

// =============================================================================
// Lock-Free Order Handle Pool (~50ns vs ~200-500ns for new/delete)
// =============================================================================

static constexpr size_t ORDER_HANDLE_POOL_SIZE = params::buffers::ORDER_HANDLE_POOL_SIZE;

struct alignas(CACHE_LINE) PooledOrderHandle {
    order_handle_t handle;
};

static PooledOrderHandle g_handle_pool[ORDER_HANDLE_POOL_SIZE];
// Note: (1ULL << 64) - 1 is UB, use ~0ULL for 64 bits (all bits set = all handles free)
alignas(CACHE_LINE) static std::atomic<uint64_t> g_handle_pool_free{~0ULL};

// Pool statistics
alignas(CACHE_LINE) static std::atomic<uint64_t> g_pool_hits{0};
alignas(CACHE_LINE) static std::atomic<uint64_t> g_pool_misses{0};

static order_handle_t* pool_acquire_handle() noexcept {
    uint64_t mask = g_handle_pool_free.load(std::memory_order_acquire);

    while (mask != 0) {
        int slot = __builtin_ctzll(mask);
        uint64_t bit = 1ULL << slot;
        uint64_t new_mask = mask & ~bit;

        if (g_handle_pool_free.compare_exchange_weak(mask, new_mask,
                                                      std::memory_order_acquire,
                                                      std::memory_order_relaxed)) {
            g_pool_hits.fetch_add(1, std::memory_order_relaxed);
            order_handle_t* h = &g_handle_pool[slot].handle;
            // Reset fields
            h->venue_order = nullptr;
            h->valid_qty = 0.0;
            h->submit_ns = 0;
            h->from_heap = false;  // Pool-allocated
            std::memset(&h->request, 0, sizeof(h->request));
            // Reset event-driven signal fields
            h->fill_ready.store(false, std::memory_order_relaxed);
            h->fill_status.store(0, std::memory_order_relaxed);
            return h;
        }
    }

    // Pool exhausted, fall back to heap with marker
    g_pool_misses.fetch_add(1, std::memory_order_relaxed);
    order_handle_t* h = new order_handle_t{};
    h->from_heap = true;  // Mark as heap-allocated for safe release
    return h;
}

static void pool_release_handle(order_handle_t* handle) noexcept {
    if (!handle) return;

    // Fast path: check heap marker first (set in pool_acquire if heap-allocated)
    if (handle->from_heap) {
        delete handle;
        return;
    }

    // Verify pool membership with bounds check
    intptr_t base = reinterpret_cast<intptr_t>(g_handle_pool);
    intptr_t addr = reinterpret_cast<intptr_t>(handle);
    intptr_t offset = addr - base;

    if (offset >= 0 && offset < static_cast<intptr_t>(sizeof(g_handle_pool))) {
        size_t slot = offset / sizeof(PooledOrderHandle);
        if (slot < ORDER_HANDLE_POOL_SIZE && &g_handle_pool[slot].handle == handle) {
            // Return to pool with double-free detection
            uint64_t bit = 1ULL << slot;
            uint64_t old_mask = g_handle_pool_free.fetch_or(bit, std::memory_order_acq_rel);

            // Double-free detection: if bit was already set, this slot was already free
            if (old_mask & bit) [[unlikely]] {
                fprintf(stderr, "order_executor: CRITICAL double-free detected for pool slot %zu\n", slot);
                // Do NOT delete - slot is already in free pool
                // This prevents corruption and alerts us to the bug
                return;
            }
            return;
        }
    }

    // Fallback: unknown origin, safe delete (shouldn't happen with from_heap marker)
    fprintf(stderr, "order_executor: WARNING releasing handle with unknown origin\n");
    delete handle;
}

// =============================================================================
// Lock-Free AsyncExecContext Pool (similar to order handle pool)
// =============================================================================

// Internal context for async order completion (defined here for pool usage)
struct AsyncExecContext {
    order_handle_t* handle;
    order_async_cb callback;
    void* user;
    order_request_t request;  // Copy for slippage calc
    bool from_heap = false;   // Track if heap-allocated (pool miss fallback)
};

// Pool uses 32-bit bitmask for slot tracking, so max is 32 slots
static constexpr size_t ASYNC_CTX_POOL_SIZE = params::buffers::ASYNC_CTX_POOL_BITMASK;

struct alignas(CACHE_LINE) PooledAsyncContext {
    AsyncExecContext ctx;
};

// Note: Can't static-init array of incomplete type, so we do lazy init
static PooledAsyncContext* g_ctx_pool = nullptr;
alignas(CACHE_LINE) static std::atomic<uint32_t> g_ctx_pool_free{0xFFFFFFFF};  // 32 bits = 32 slots

// Pool statistics
alignas(CACHE_LINE) static std::atomic<uint64_t> g_ctx_pool_hits{0};
alignas(CACHE_LINE) static std::atomic<uint64_t> g_ctx_pool_misses{0};

static void ctx_pool_init() {
    static std::once_flag once;
    std::call_once(once, []() {
        g_ctx_pool = new PooledAsyncContext[ASYNC_CTX_POOL_SIZE]();
    });
}

// Forward declare for pool functions (defined after AsyncExecContext)
static AsyncExecContext* ctx_pool_acquire();
static void ctx_pool_release(AsyncExecContext* ctx);

// =============================================================================
// Statistics (lock-free counters, cache-line aligned to prevent false sharing)
// =============================================================================
alignas(CACHE_LINE) static std::atomic<uint64_t> g_orders_sent{0};
alignas(CACHE_LINE) static std::atomic<uint64_t> g_orders_filled{0};
alignas(CACHE_LINE) static std::atomic<uint64_t> g_orders_failed{0};
alignas(CACHE_LINE) static std::atomic<double> g_last_rtt_us{0.0};  // Last order RTT for monitoring

// RTT histogram buckets: <1ms, <2ms, <5ms, <10ms, <25ms, <50ms, <100ms, <500ms, >=500ms
static constexpr size_t RTT_BUCKET_COUNT = params::buffers::RTT_BUCKET_COUNT;
alignas(CACHE_LINE) static std::atomic<uint64_t> g_rtt_buckets[RTT_BUCKET_COUNT] = {};
alignas(CACHE_LINE) static std::atomic<uint64_t> g_rtt_sum_us{0};
alignas(CACHE_LINE) static std::atomic<uint64_t> g_rtt_count{0};
alignas(CACHE_LINE) static std::atomic<double> g_rtt_max_ms{0.0};

// Record RTT sample to histogram
[[gnu::always_inline]]
static inline void record_rtt_sample(double rtt_ms) {
    // Find bucket using params thresholds
    int bucket = RTT_BUCKET_COUNT - 1;  // Default to last bucket
    for (int i = 0; i < (int)RTT_BUCKET_COUNT - 1; ++i) {
        if (rtt_ms < params::tuning::RTT_BUCKET_THRESHOLDS_MS[i]) {
            bucket = i;
            break;
        }
    }
    g_rtt_buckets[bucket].fetch_add(1, std::memory_order_relaxed);
    g_rtt_sum_us.fetch_add(static_cast<uint64_t>(rtt_ms * params::timing::US_PER_MS), std::memory_order_relaxed);
    g_rtt_count.fetch_add(1, std::memory_order_relaxed);

    // Update max (lock-free)
    double old_max = g_rtt_max_ms.load(std::memory_order_relaxed);
    while (rtt_ms > old_max) {
        if (g_rtt_max_ms.compare_exchange_weak(old_max, rtt_ms, std::memory_order_relaxed)) break;
    }
}

// =============================================================================
// Slippage Calculation
// =============================================================================

double order_calc_slippage_bps(double expected, double actual) {
    if (expected <= 0.0 || actual <= 0.0) return 0.0;
    // Positive slippage = worse than expected (paid more for buy, received less for sell)
    // Note: For directional slippage, caller should negate for SELL orders
    return ((actual - expected) / expected) * params::tuning::BPS_SCALE;
}

// Direction-aware slippage: positive = unfavorable for the trader
// Branchless version: eliminates misprediction on sell orders (~2-5ns saved)
[[gnu::hot, gnu::always_inline]]
static inline double calc_directional_slippage_bps(double expected, double actual, const char* side) {
    if (expected <= 0.0 || actual <= 0.0) [[unlikely]] return 0.0;
    double raw_slip = ((actual - expected) / expected) * params::tuning::BPS_SCALE;
    // Branchless: multiply by 1 for BUY, -1 for SELL
    // is_sell = 1 if side starts with 's' or 'S', else 0
    int is_sell = (side && (side[0] == 's' || side[0] == 'S')) ? 1 : 0;
    return raw_slip * (1 - 2 * is_sell);  // 1 - 2*0 = 1 (BUY), 1 - 2*1 = -1 (SELL)
}

// =============================================================================
// Order Execution Core
// =============================================================================

order_result_t order_execute(const order_request_t* req) {
    order_result_t result = {};  // Zero-init, no memset needed

    // 1. Validate request parameters (fast early-out with branch hints)
    if (!req) [[unlikely]] {
        result.rc = ORDER_ERR_INVALID_REQ;
        result.error_msg = "NULL request";
        return result;
    }

    if (!req->venue) [[unlikely]] {
        result.rc = ORDER_ERR_INVALID_REQ;
        result.error_msg = "NULL venue";
        return result;
    }

    if (!req->symbol || !req->symbol[0]) [[unlikely]] {
        result.rc = ORDER_ERR_INVALID_REQ;
        result.error_msg = "Empty symbol";
        return result;
    }

    if (!req->side || !req->side[0]) [[unlikely]] {
        result.rc = ORDER_ERR_INVALID_REQ;
        result.error_msg = "Empty side";
        return result;
    }

    if (!(req->qty > 0.0)) [[unlikely]] {
        result.rc = ORDER_ERR_INVALID_REQ;
        result.error_msg = "Invalid quantity";
        return result;
    }

    // 2. LOT_SIZE rounding (if step_size provided)
    double valid_qty = round_qty_down(req->qty, req->step_size);
    if (req->step_size > 0.0 && !(valid_qty > 0.0)) {
        result.rc = ORDER_ERR_QTY_ZERO;
        result.error_msg = "Quantity rounds to zero";
        return result;
    }
    result.valid_qty = valid_qty;

    // 3. MIN_NOTIONAL check
    // For MARKET orders, use plan_price since req->price is not set
    double check_price = (req->type == ORDER_TYPE_MARKET) ? req->plan_price : req->price;
    if (req->min_notional > 0.0 && check_price > 0.0) {
        double notional = valid_qty * check_price;
        if (notional < req->min_notional) {
            result.rc = ORDER_ERR_MIN_NOTIONAL;
            result.error_msg = "Below minimum notional";
            return result;
        }
    }

    order_journal_log_submit(req, valid_qty, false);
    auto log_result = [&]() {
        order_journal_log_result(req, &result, valid_qty, false);
    };

    // 4. Place order based on type
    g_orders_sent.fetch_add(1, std::memory_order_relaxed);
    uint64_t t0 = ticks_now_ns();
    int rc = 0;

    switch (req->type) {
        case ORDER_TYPE_MARKET:
            if (req->venue->place_market) {
                rc = req->venue->place_market(req->venue, req->symbol, req->side,
                                               valid_qty, &result.fill);
            } else {
                result.rc = ORDER_ERR_VENUE_FAIL;
                result.error_msg = "Venue does not support market orders";
                g_orders_failed.fetch_add(1, std::memory_order_relaxed);
                log_result();
                return result;
            }
            break;

        case ORDER_TYPE_LIMIT:
            if (req->venue->place_limit) {
                venue_order_t order = {};
                rc = req->venue->place_limit(req->venue, req->symbol, req->side,
                                              valid_qty, req->price, &order);
                // Convert order to fill (limit may not fill immediately)
                if (rc == 0) {
                    // Use safe_copy_str helper (cleaner, same perf)
                    safe_copy_str(result.fill.order_id, sizeof(result.fill.order_id), order.order_id);
                    safe_copy_str(result.fill.symbol, sizeof(result.fill.symbol), order.symbol);
                    safe_copy_str(result.fill.side, sizeof(result.fill.side), order.side);
                    result.fill.price = order.avg_price;
                    result.fill.size = order.filled;
                    result.fill.venue_id = order.venue_id;
                }
            } else {
                result.rc = ORDER_ERR_VENUE_FAIL;
                result.error_msg = "Venue does not support limit orders";
                g_orders_failed.fetch_add(1, std::memory_order_relaxed);
                log_result();
                return result;
            }
            break;

        case ORDER_TYPE_IOC:
            if (req->venue->place_ioc) {
                rc = req->venue->place_ioc(req->venue, req->symbol, req->side,
                                            valid_qty, req->price, &result.fill);
            } else {
                result.rc = ORDER_ERR_VENUE_FAIL;
                result.error_msg = "Venue does not support IOC orders";
                g_orders_failed.fetch_add(1, std::memory_order_relaxed);
                log_result();
                return result;
            }
            break;

        case ORDER_TYPE_FOK:
            if (req->venue->place_fok) {
                rc = req->venue->place_fok(req->venue, req->symbol, req->side,
                                            valid_qty, req->price, &result.fill);
            } else {
                result.rc = ORDER_ERR_VENUE_FAIL;
                result.error_msg = "Venue does not support FOK orders";
                g_orders_failed.fetch_add(1, std::memory_order_relaxed);
                log_result();
                return result;
            }
            break;

        default:
            result.rc = ORDER_ERR_INVALID_REQ;
            result.error_msg = "Unknown order type";
            g_orders_failed.fetch_add(1, std::memory_order_relaxed);
            log_result();
            return result;
    }

    // 5. Calculate RTT
    uint64_t t1 = ticks_now_ns();
    result.rtt_ms = (double)(t1 - t0) / params::timing::NS_TO_MS_DIVISOR;
    g_last_rtt_us.store((double)(t1 - t0) / params::timing::NS_TO_US_DIVISOR, std::memory_order_relaxed);
    record_rtt_sample(result.rtt_ms);

    // 6. Check venue result
    if (rc != 0) {
        result.rc = ORDER_ERR_VENUE_FAIL;
        result.error_msg = "Venue rejected order";
        g_orders_failed.fetch_add(1, std::memory_order_relaxed);
        log_result();
        return result;
    }

    // 7. Verify we got a valid fill (checks NaN/Inf and positive values)
    if (!fill_valid_strict(result.fill.price, result.fill.size)) {
        result.rc = ORDER_ERR_NO_FILL;
        result.error_msg = "No valid fill received (NaN/Inf or non-positive)";
        g_orders_failed.fetch_add(1, std::memory_order_relaxed);
        log_result();
        return result;
    }

    // 8. Calculate directional slippage (if plan_price provided)
    // Positive slippage = unfavorable for trader (paid more on buy, received less on sell)
    if (req->plan_price > 0.0) {
        result.slip_bps = calc_directional_slippage_bps(req->plan_price, result.fill.price, req->side);

        // 9. Check slippage against max allowed (if specified)
        // IMPORTANT: Order is already placed at this point!
        // We still mark success but set slip_bps so caller can decide to unwind
        if (req->max_slip_bps > 0.0 && result.slip_bps > req->max_slip_bps) {
            result.rc = ORDER_ERR_SLIPPAGE;
            result.error_msg = "Slippage exceeded (order placed, may need unwind)";
            // Note: Count as failed for stats, but fill data is valid
            g_orders_failed.fetch_add(1, std::memory_order_relaxed);
            log_result();
            return result;
        }
    }

    // Success
    result.rc = ORDER_OK;
    result.error_msg = nullptr;
    g_orders_filled.fetch_add(1, std::memory_order_relaxed);

    log_result();
    return result;
}

// =============================================================================
// Convenience Functions
// =============================================================================

order_result_t order_execute_market(
    venue_stream_t* venue,
    const char* symbol,
    const char* side,
    double qty,
    double step_size
) {
    order_request_t req = {};
    req.venue = venue;
    req.symbol = symbol;
    req.side = side;
    req.qty = qty;
    req.type = ORDER_TYPE_MARKET;
    req.step_size = step_size;
    return order_execute(&req);
}

order_result_t order_execute_ioc(
    venue_stream_t* venue,
    const char* symbol,
    const char* side,
    double qty,
    double price,
    double step_size
) {
    order_request_t req = {};
    req.venue = venue;
    req.symbol = symbol;
    req.side = side;
    req.qty = qty;
    req.price = price;
    req.type = ORDER_TYPE_IOC;
    req.step_size = step_size;
    return order_execute(&req);
}

// =============================================================================
// Async Order Execution
// =============================================================================

// Thread-local error message for validation failures
static thread_local const char* g_last_error = nullptr;

const char* order_get_last_error(void) {
    return g_last_error;
}

// AsyncExecContext pool acquire/release (struct defined earlier for pool usage)
static AsyncExecContext* ctx_pool_acquire() {
    ctx_pool_init();

    uint32_t mask = g_ctx_pool_free.load(std::memory_order_acquire);
    while (mask != 0) {
        int slot = __builtin_ctz(mask);
        uint32_t bit = 1u << slot;
        uint32_t new_mask = mask & ~bit;

        if (g_ctx_pool_free.compare_exchange_weak(mask, new_mask,
                                                   std::memory_order_acquire,
                                                   std::memory_order_relaxed)) {
            g_ctx_pool_hits.fetch_add(1, std::memory_order_relaxed);
            auto* ctx = &g_ctx_pool[slot].ctx;
            ctx->from_heap = false;
            return ctx;
        }
    }

    // Pool exhausted, fall back to heap
    g_ctx_pool_misses.fetch_add(1, std::memory_order_relaxed);
    auto* ctx = new AsyncExecContext{};
    ctx->from_heap = true;
    return ctx;
}

static void ctx_pool_release(AsyncExecContext* ctx) {
    if (!ctx) return;

    if (ctx->from_heap) {
        delete ctx;
        return;
    }

    // Check if from pool
    if (g_ctx_pool) {
        intptr_t base = reinterpret_cast<intptr_t>(g_ctx_pool);
        intptr_t addr = reinterpret_cast<intptr_t>(ctx);
        intptr_t offset = addr - base;

        if (offset >= 0 && offset < static_cast<intptr_t>(sizeof(PooledAsyncContext) * ASYNC_CTX_POOL_SIZE)) {
            size_t slot = offset / sizeof(PooledAsyncContext);
            if (slot < ASYNC_CTX_POOL_SIZE) {
                uint32_t bit = 1u << slot;
                g_ctx_pool_free.fetch_or(bit, std::memory_order_release);
                return;
            }
        }
    }

    // Unknown origin fallback
    delete ctx;
}

// Internal callback invoked when venue order completes
static void on_venue_order_complete(async_order_t* venue_order, void* ctx_ptr) {
    auto* ctx = static_cast<AsyncExecContext*>(ctx_ptr);

    // Build result from venue order
    order_result_t result = {};
    result.valid_qty = ctx->handle->valid_qty;

    uint64_t now = ticks_now_ns();
    result.rtt_ms = static_cast<double>(now - ctx->handle->submit_ns) / params::timing::NS_TO_MS_DIVISOR;
    record_rtt_sample(result.rtt_ms);

    if (async_order_status_load(venue_order) == ASYNC_ORDER_FILLED) [[likely]] {
        result.fill = venue_order->fill;

        // Validate fill data (catches venue bugs: NaN/Inf, non-positive)
        if (!fill_valid_strict(result.fill.price, result.fill.size)) [[unlikely]] {
            result.rc = ORDER_ERR_NO_FILL;
            result.error_msg = "Invalid fill data (NaN/Inf or non-positive)";
            g_orders_failed.fetch_add(1, std::memory_order_relaxed);
            if (ctx->callback) {
                ctx->callback(&result, ctx->handle, ctx->user);
            }
            ctx_pool_release(ctx);
            return;
        }

        result.rc = ORDER_OK;

        // Calculate slippage if plan_price provided
        if (ctx->request.plan_price > 0.0) {
            double raw_slip = ((result.fill.price - ctx->request.plan_price) / ctx->request.plan_price) * params::tuning::BPS_SCALE;
            if (ctx->request.side && (ctx->request.side[0] == 's' || ctx->request.side[0] == 'S')) {
                result.slip_bps = -raw_slip;
            } else {
                result.slip_bps = raw_slip;
            }

            // Check slippage limit (order already placed)
            if (ctx->request.max_slip_bps > 0.0 && result.slip_bps > ctx->request.max_slip_bps) [[unlikely]] {
                result.rc = ORDER_ERR_SLIPPAGE;
                result.error_msg = "Slippage exceeded (order placed)";
            }
        }

        g_orders_filled.fetch_add(1, std::memory_order_relaxed);
    } else [[unlikely]] {
        result.rc = ORDER_ERR_VENUE_FAIL;
        result.error_msg = venue_order->error_msg ? venue_order->error_msg : "Order failed";
        g_orders_failed.fetch_add(1, std::memory_order_relaxed);
    }

    g_last_rtt_us.store(result.rtt_ms * params::timing::US_PER_MS, std::memory_order_relaxed);

    order_journal_log_result(&ctx->request, &result, ctx->handle->valid_qty, true);

    // Set atomic signal for event-driven detection (before callback)
    // This allows trading thread to detect fill without polling
    int final_status = async_order_status_load(venue_order);
    ctx->handle->fill_status.store(final_status, std::memory_order_release);
    ctx->handle->fill_ready.store(true, std::memory_order_release);

    // Invoke user callback
    if (ctx->callback) {
        ctx->callback(&result, ctx->handle, ctx->user);
    }

    ctx_pool_release(ctx);
}

order_handle_t* order_execute_async(
    const order_request_t* req,
    order_async_cb cb,
    void* user
) {
    g_last_error = nullptr;

    // Validate request (same as sync path)
    if (!req) {
        g_last_error = "NULL request";
        return nullptr;
    }

    if (!req->venue) {
        g_last_error = "NULL venue";
        return nullptr;
    }

    if (!req->symbol || !req->symbol[0]) {
        g_last_error = "Empty symbol";
        return nullptr;
    }

    if (!req->side || !req->side[0]) {
        g_last_error = "Empty side";
        return nullptr;
    }

    if (!(req->qty > 0.0)) {
        g_last_error = "Invalid quantity";
        return nullptr;
    }

    // Check if venue supports async
    if (!req->venue->place_market_async) {
        g_last_error = "Venue does not support async orders";
        return nullptr;
    }

    // LOT_SIZE rounding
    double valid_qty = req->qty;
    if (req->step_size > 0.0) {
        valid_qty = round_qty_down(req->qty, req->step_size);
        if (!(valid_qty > 0.0)) {
            g_last_error = "Quantity rounds to zero";
            return nullptr;
        }
    }

    // MIN_NOTIONAL check
    double check_price = (req->type == ORDER_TYPE_MARKET) ? req->plan_price : req->price;
    if (req->min_notional > 0.0 && check_price > 0.0) {
        double notional = valid_qty * check_price;
        if (notional < req->min_notional) {
            g_last_error = "Below minimum notional";
            return nullptr;
        }
    }

    // Create handle from pool (eliminates heap allocation overhead)
    order_handle_t* handle = pool_acquire_handle();
    handle->request = *req;  // Copy request for later slippage calc
    handle->valid_qty = valid_qty;
    handle->submit_ns = ticks_now_ns();

    // Create async context (from pool to avoid heap allocation)
    auto* ctx = ctx_pool_acquire();
    ctx->handle = handle;
    ctx->callback = cb;
    ctx->user = user;
    ctx->request = *req;

    // Submit to venue
    g_orders_sent.fetch_add(1, std::memory_order_relaxed);

    async_order_t* venue_order = nullptr;
    switch (req->type) {
        case ORDER_TYPE_MARKET:
            venue_order = req->venue->place_market_async(
                req->venue, req->symbol, req->side, valid_qty,
                on_venue_order_complete, ctx);
            break;

        case ORDER_TYPE_IOC:
            venue_order = req->venue->place_ioc_async(
                req->venue, req->symbol, req->side, valid_qty, req->price,
                on_venue_order_complete, ctx);
            break;

        default:
            g_last_error = "Order type not supported for async";
            ctx_pool_release(ctx);
            pool_release_handle(handle);
            return nullptr;
    }

    if (!venue_order) {
        g_last_error = "Venue rejected async order";
        g_orders_failed.fetch_add(1, std::memory_order_relaxed);
        ctx_pool_release(ctx);
        pool_release_handle(handle);
        return nullptr;
    }

    order_journal_log_submit(req, valid_qty, true);

    handle->venue_order = venue_order;
    return handle;
}

int order_poll_async(order_handle_t* handle) {
    if (!handle || !handle->venue_order) return ASYNC_ORDER_ERROR;
    return async_order_status_load(handle->venue_order);
}

order_result_t order_await(order_handle_t* handle, uint32_t timeout_ms) {
    order_result_t result = {};

    if (!handle || !handle->venue_order) {
        result.rc = ORDER_ERR_INVALID_REQ;
        result.error_msg = "Invalid handle";
        return result;
    }

    // Adaptive wait: tight spin initially, then exponential backoff
    // Phase 1: ~1-5µs tight spin with PAUSE (catches sub-10µs responses)
    // Phase 2: Exponential backoff 10µs → 100µs → 1ms (efficient for slower responses)
    uint64_t start = ticks_now_ns();
    uint64_t timeout_ns = static_cast<uint64_t>(timeout_ms) * params::timing::NS_PER_MS;

    // Phase 1: Tight spin with PAUSE instruction (~50 iterations = ~1-2µs)
    for (int i = 0; i < params::tuning::ORDER_EXECUTOR_TIGHT_SPINS; ++i) {
        if (async_order_status_load(handle->venue_order) != ASYNC_ORDER_PENDING) [[likely]] {
            goto done;
        }
#if defined(__x86_64__) || defined(_M_X64)
        __builtin_ia32_pause();
#elif defined(__aarch64__)
        asm volatile("yield" ::: "memory");
#endif
    }

    // Phase 2: Spin-only backoff (NO kernel syscalls - stays in userspace)
    // Replaces yield() which caused 3-10µs context switch overhead
    {
        int spin_count = 0;
        while (async_order_status_load(handle->venue_order) == ASYNC_ORDER_PENDING) {
            if (timeout_ms > 0 && (ticks_now_ns() - start) > timeout_ns) {
                result.rc = ORDER_ERR_TIMEOUT;
                result.error_msg = "Async order timeout";
                return result;
            }
            ++spin_count;
            if (spin_count < params::tuning::ORDER_EXECUTOR_PHASE2A_LIMIT) {
                // Phase 2a: Single PAUSE (~10-20 cycles)
#if defined(__x86_64__) || defined(_M_X64)
                __builtin_ia32_pause();
#elif defined(__aarch64__)
                asm volatile("yield" ::: "memory");
#endif
            } else if (spin_count < params::tuning::ORDER_EXECUTOR_PHASE2B_LIMIT) {
                // Phase 2b: Multiple PAUSE (~100-200 cycles, still userspace)
                for (int p = 0; p < params::tuning::ORDER_EXECUTOR_PHASE2B_PAUSES; ++p) {
#if defined(__x86_64__) || defined(_M_X64)
                    __builtin_ia32_pause();
#elif defined(__aarch64__)
                    asm volatile("yield" ::: "memory");
#endif
                }
            } else {
                // Phase 2c: Longer spin burst, then reset to avoid infinite tight loop
                for (int p = 0; p < params::tuning::ORDER_EXECUTOR_PHASE3_PAUSES; ++p) {
#if defined(__x86_64__) || defined(_M_X64)
                    __builtin_ia32_pause();
#elif defined(__aarch64__)
                    asm volatile("yield" ::: "memory");
#endif
                }
                spin_count = params::tuning::VERSION_SPIN_LIMIT;  // Stay in medium-spin phase
            }
        }
    }

done:

    // Build result
    result.valid_qty = handle->valid_qty;
    result.rtt_ms = static_cast<double>(handle->venue_order->complete_time_ns - handle->submit_ns) / params::timing::NS_TO_MS_DIVISOR;
    record_rtt_sample(result.rtt_ms);

    const int final_status = async_order_status_load(handle->venue_order);
    if (final_status == ASYNC_ORDER_FILLED) {
        result.fill = handle->venue_order->fill;

        // Validate fill data (catches venue bugs: NaN/Inf, non-positive)
        if (!fill_valid_strict(result.fill.price, result.fill.size)) {
            result.rc = ORDER_ERR_NO_FILL;
            result.error_msg = "Invalid fill data (NaN/Inf or non-positive)";
            return result;
        }

        result.rc = ORDER_OK;

        // Calculate slippage
        if (handle->request.plan_price > 0.0) {
            double raw_slip = ((result.fill.price - handle->request.plan_price) / handle->request.plan_price) * params::tuning::BPS_SCALE;
            if (handle->request.side && (handle->request.side[0] == 's' || handle->request.side[0] == 'S')) {
                result.slip_bps = -raw_slip;
            } else {
                result.slip_bps = raw_slip;
            }
        }
    } else {
        result.rc = ORDER_ERR_VENUE_FAIL;
        result.error_msg = handle->venue_order->error_msg;
    }

    return result;
}

void order_free_handle(order_handle_t* handle) {
    if (handle) {
        if (handle->venue_order && handle->request.venue && handle->request.venue->free_async_order) {
            handle->request.venue->free_async_order(handle->request.venue, handle->venue_order);
        }
        pool_release_handle(handle);
    }
}

// =============================================================================
// Statistics
// =============================================================================

OrderExecutorStats order_executor_stats() {
    OrderExecutorStats stats = {};
    stats.orders_sent = g_orders_sent.load(std::memory_order_relaxed);
    stats.orders_filled = g_orders_filled.load(std::memory_order_relaxed);
    stats.orders_failed = g_orders_failed.load(std::memory_order_relaxed);

    // Use last RTT as representative latency (avoids lock contention of averaging)
    stats.avg_latency_us = g_last_rtt_us.load(std::memory_order_relaxed);

    // RTT histogram and percentiles
    stats.rtt_total_count = g_rtt_count.load(std::memory_order_relaxed);
    stats.rtt_max_ms = g_rtt_max_ms.load(std::memory_order_relaxed);

    // Load bucket counts
    uint64_t total = 0;
    for (size_t i = 0; i < RTT_BUCKET_COUNT; ++i) {
        stats.rtt_buckets[i] = g_rtt_buckets[i].load(std::memory_order_relaxed);
        total += stats.rtt_buckets[i];
    }

    // Calculate percentiles from histogram
    // Bucket thresholds: <1ms, <2ms, <5ms, <10ms, <25ms, <50ms, <100ms, <500ms, >=500ms
    if (total > 0) {
        uint64_t p50_target = total * params::tuning::PERCENTILE_P50 / params::tuning::PERCENTILE_P100;
        uint64_t p90_target = total * params::tuning::PERCENTILE_P90 / params::tuning::PERCENTILE_P100;
        uint64_t p99_target = total * params::tuning::PERCENTILE_P99 / params::tuning::PERCENTILE_P100;

        uint64_t cumsum = 0;
        stats.rtt_p50_ms = 0.0;
        stats.rtt_p90_ms = 0.0;
        stats.rtt_p99_ms = 0.0;

        for (size_t i = 0; i < RTT_BUCKET_COUNT; ++i) {
            cumsum += stats.rtt_buckets[i];
            double threshold = params::tuning::RTT_BUCKET_THRESHOLDS_MS[i];

            if (stats.rtt_p50_ms == 0.0 && cumsum >= p50_target) {
                stats.rtt_p50_ms = threshold;
            }
            if (stats.rtt_p90_ms == 0.0 && cumsum >= p90_target) {
                stats.rtt_p90_ms = threshold;
            }
            if (stats.rtt_p99_ms == 0.0 && cumsum >= p99_target) {
                stats.rtt_p99_ms = threshold;
            }
        }
    }

    // Calculate true average from sum/count if available
    if (stats.rtt_total_count > 0) {
        uint64_t sum_us = g_rtt_sum_us.load(std::memory_order_relaxed);
        stats.avg_latency_us = static_cast<double>(sum_us) / static_cast<double>(stats.rtt_total_count);
    }

    return stats;
}
