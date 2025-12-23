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

// Boost must be included before _POSIX_C_SOURCE
#include <boost/asio/io_context.hpp>
#include <boost/asio/executor_work_guard.hpp>

#include "order_executor.h"
#include "binance_ws_api.h"
#include "../optimizations/cpu_affinity.h"
#include "../core/ticks.h"

#include <thread>
#include <cstdio>
#include <cstring>
#include <cmath>
#include <atomic>

// =============================================================================
// Internal State
// =============================================================================

static boost::asio::io_context* g_ioc = nullptr;
static BinanceWsApi* g_ws_api = nullptr;
static std::thread g_io_thread;
static std::atomic<bool> g_initialized{false};

// Statistics (lock-free counters)
static std::atomic<uint64_t> g_orders_sent{0};
static std::atomic<uint64_t> g_orders_filled{0};
static std::atomic<uint64_t> g_orders_failed{0};
static std::atomic<double> g_last_rtt_us{0.0};  // Last order RTT for monitoring

// =============================================================================
// Slippage Calculation
// =============================================================================

double order_calc_slippage_bps(double expected, double actual) {
    if (expected <= 0.0 || actual <= 0.0) return 0.0;
    // Positive slippage = worse than expected (paid more for buy, received less for sell)
    // Note: For directional slippage, caller should negate for SELL orders
    return ((actual - expected) / expected) * 10000.0;
}

// Direction-aware slippage: positive = unfavorable for the trader
static inline double calc_directional_slippage_bps(double expected, double actual, const char* side) {
    if (expected <= 0.0 || actual <= 0.0) return 0.0;
    double raw_slip = ((actual - expected) / expected) * 10000.0;
    // For BUY: higher price is worse (positive slip is bad)
    // For SELL: lower price is worse (negative slip is bad, so we negate)
    if (side && (side[0] == 's' || side[0] == 'S')) {
        return -raw_slip;  // Flip sign for sells
    }
    return raw_slip;
}

// =============================================================================
// Order Execution Core
// =============================================================================

order_result_t order_execute(const order_request_t* req) {
    order_result_t result = {};  // Zero-init, no memset needed

    // 1. Validate request parameters (fast early-out)
    if (!req) {
        result.rc = ORDER_ERR_INVALID_REQ;
        result.error_msg = "NULL request";
        return result;
    }

    if (!req->venue) {
        result.rc = ORDER_ERR_INVALID_REQ;
        result.error_msg = "NULL venue";
        return result;
    }

    if (!req->symbol || !req->symbol[0]) {
        result.rc = ORDER_ERR_INVALID_REQ;
        result.error_msg = "Empty symbol";
        return result;
    }

    if (!req->side || !req->side[0]) {
        result.rc = ORDER_ERR_INVALID_REQ;
        result.error_msg = "Empty side";
        return result;
    }

    if (!(req->qty > 0.0)) {
        result.rc = ORDER_ERR_INVALID_REQ;
        result.error_msg = "Invalid quantity";
        return result;
    }

    // 2. LOT_SIZE rounding (if step_size provided)
    double valid_qty = req->qty;
    if (req->step_size > 0.0) {
        valid_qty = floor(req->qty / req->step_size) * req->step_size;
        if (!(valid_qty > 0.0)) {
            result.rc = ORDER_ERR_QTY_ZERO;
            result.error_msg = "Quantity rounds to zero";
            return result;
        }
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
                    strncpy(result.fill.order_id, order.order_id, sizeof(result.fill.order_id) - 1);
                    strncpy(result.fill.symbol, order.symbol, sizeof(result.fill.symbol) - 1);
                    strncpy(result.fill.side, order.side, sizeof(result.fill.side) - 1);
                    result.fill.price = order.avg_price;
                    result.fill.size = order.filled;
                    result.fill.venue_id = order.venue_id;
                }
            } else {
                result.rc = ORDER_ERR_VENUE_FAIL;
                result.error_msg = "Venue does not support limit orders";
                g_orders_failed.fetch_add(1, std::memory_order_relaxed);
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
                return result;
            }
            break;

        default:
            result.rc = ORDER_ERR_INVALID_REQ;
            result.error_msg = "Unknown order type";
            g_orders_failed.fetch_add(1, std::memory_order_relaxed);
            return result;
    }

    // 5. Calculate RTT
    uint64_t t1 = ticks_now_ns();
    result.rtt_ms = (double)(t1 - t0) / 1e6;
    g_last_rtt_us.store((double)(t1 - t0) / 1e3, std::memory_order_relaxed);

    // 6. Check venue result
    if (rc != 0) {
        result.rc = ORDER_ERR_VENUE_FAIL;
        result.error_msg = "Venue rejected order";
        g_orders_failed.fetch_add(1, std::memory_order_relaxed);
        return result;
    }

    // 7. Verify we got a fill
    if (!(result.fill.size > 0.0) || !(result.fill.price > 0.0)) {
        result.rc = ORDER_ERR_NO_FILL;
        result.error_msg = "No fill received";
        g_orders_failed.fetch_add(1, std::memory_order_relaxed);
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
            return result;
        }
    }

    // Success
    result.rc = ORDER_OK;
    result.error_msg = nullptr;
    g_orders_filled.fetch_add(1, std::memory_order_relaxed);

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

// Internal context for async order completion
struct AsyncExecContext {
    order_handle_t* handle;
    order_async_cb callback;
    void* user;
    order_request_t request;  // Copy for slippage calc
};

// Internal callback invoked when venue order completes
static void on_venue_order_complete(async_order_t* venue_order, void* ctx_ptr) {
    auto* ctx = static_cast<AsyncExecContext*>(ctx_ptr);

    // Build result from venue order
    order_result_t result = {};
    result.valid_qty = ctx->handle->valid_qty;

    uint64_t now = ticks_now_ns();
    result.rtt_ms = static_cast<double>(now - ctx->handle->submit_ns) / 1e6;

    if (venue_order->status == ASYNC_ORDER_FILLED) {
        result.rc = ORDER_OK;
        result.fill = venue_order->fill;

        // Calculate slippage if plan_price provided
        if (ctx->request.plan_price > 0.0) {
            double raw_slip = ((result.fill.price - ctx->request.plan_price) / ctx->request.plan_price) * 10000.0;
            if (ctx->request.side && (ctx->request.side[0] == 's' || ctx->request.side[0] == 'S')) {
                result.slip_bps = -raw_slip;
            } else {
                result.slip_bps = raw_slip;
            }

            // Check slippage limit (order already placed)
            if (ctx->request.max_slip_bps > 0.0 && result.slip_bps > ctx->request.max_slip_bps) {
                result.rc = ORDER_ERR_SLIPPAGE;
                result.error_msg = "Slippage exceeded (order placed)";
            }
        }

        g_orders_filled.fetch_add(1, std::memory_order_relaxed);
    } else {
        result.rc = ORDER_ERR_VENUE_FAIL;
        result.error_msg = venue_order->error_msg ? venue_order->error_msg : "Order failed";
        g_orders_failed.fetch_add(1, std::memory_order_relaxed);
    }

    g_last_rtt_us.store(result.rtt_ms * 1000.0, std::memory_order_relaxed);

    // Invoke user callback
    if (ctx->callback) {
        ctx->callback(&result, ctx->handle, ctx->user);
    }

    delete ctx;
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
        valid_qty = floor(req->qty / req->step_size) * req->step_size;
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

    // Create handle
    order_handle_t* handle = new order_handle_t{};
    handle->request = *req;  // Copy request for later slippage calc
    handle->valid_qty = valid_qty;
    handle->submit_ns = ticks_now_ns();

    // Create async context
    auto* ctx = new AsyncExecContext{handle, cb, user, *req};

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
            delete ctx;
            delete handle;
            return nullptr;
    }

    if (!venue_order) {
        g_last_error = "Venue rejected async order";
        g_orders_failed.fetch_add(1, std::memory_order_relaxed);
        delete ctx;
        delete handle;
        return nullptr;
    }

    handle->venue_order = venue_order;
    return handle;
}

int order_poll_async(order_handle_t* handle) {
    if (!handle || !handle->venue_order) return ASYNC_ORDER_ERROR;
    return handle->venue_order->status;
}

order_result_t order_await(order_handle_t* handle, uint32_t timeout_ms) {
    order_result_t result = {};

    if (!handle || !handle->venue_order) {
        result.rc = ORDER_ERR_INVALID_REQ;
        result.error_msg = "Invalid handle";
        return result;
    }

    // Busy-wait for completion (simple implementation)
    uint64_t start = ticks_now_ns();
    uint64_t timeout_ns = static_cast<uint64_t>(timeout_ms) * 1000000ULL;

    while (handle->venue_order->status == ASYNC_ORDER_PENDING) {
        if (timeout_ms > 0 && (ticks_now_ns() - start) > timeout_ns) {
            result.rc = ORDER_ERR_TIMEOUT;
            result.error_msg = "Async order timeout";
            return result;
        }
        std::this_thread::sleep_for(std::chrono::microseconds(100));
    }

    // Build result
    result.valid_qty = handle->valid_qty;
    result.rtt_ms = static_cast<double>(handle->venue_order->complete_time_ns - handle->submit_ns) / 1e6;

    if (handle->venue_order->status == ASYNC_ORDER_FILLED) {
        result.rc = ORDER_OK;
        result.fill = handle->venue_order->fill;

        // Calculate slippage
        if (handle->request.plan_price > 0.0) {
            double raw_slip = ((result.fill.price - handle->request.plan_price) / handle->request.plan_price) * 10000.0;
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
        delete handle;
    }
}

// =============================================================================
// Legacy Initialization (Binance WS API)
// =============================================================================

bool order_executor_init(const char* api_key,
                         const char* api_secret) {
    if (g_initialized.load(std::memory_order_relaxed)) {
        fprintf(stderr, "order_executor: already initialized\n");
        return false;
    }

    if (!api_key || !api_secret || !*api_key || !*api_secret) {
        fprintf(stderr, "order_executor: missing API credentials\n");
        return false;
    }

    g_ioc = new boost::asio::io_context();
    g_ws_api = new BinanceWsApi(*g_ioc, api_key, api_secret);

    // Load exchange info for LOT_SIZE validation BEFORE connecting
    fprintf(stderr, "order_executor: loading exchange info...\n");
    if (!g_ws_api->load_exchange_info()) {
        fprintf(stderr, "order_executor: WARNING - failed to load exchange info, orders may fail\n");
    }

    g_ws_api->connect();

    // Run io_context in background thread with CPU pinning
    g_io_thread = std::thread([]() {
        // Pin order execution thread to dedicated CPU (role 2 = execution)
        cpu_topology_t* topo = cpu_topology_get_global();
        if (topo && cpu_pinning_supported()) {
            int cpu = cpu_recommend_for_role(topo, 2);  // Role 2 = execution thread
            if (cpu >= 0 && cpu_pin_thread(cpu) == 0) {
                fprintf(stderr, "order_executor: pinned to CPU %d\n", cpu);
            }
        }
        auto work_guard = boost::asio::make_work_guard(*g_ioc);
        g_ioc->run();
    });

    g_initialized.store(true, std::memory_order_release);

    fprintf(stderr, "order_executor: initialized (PRODUCTION)\n");
    return true;
}

void order_executor_shutdown() {
    if (!g_initialized.load(std::memory_order_relaxed)) return;

    g_initialized.store(false, std::memory_order_release);

    if (g_ws_api) {
        g_ws_api->disconnect();
        delete g_ws_api;
        g_ws_api = nullptr;
    }

    if (g_ioc) {
        g_ioc->stop();
        if (g_io_thread.joinable()) {
            g_io_thread.join();
        }
        delete g_ioc;
        g_ioc = nullptr;
    }

    fprintf(stderr, "order_executor: shutdown complete\n");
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
    if (stats.avg_latency_us <= 0.0 && g_ws_api) {
        stats.avg_latency_us = g_ws_api->avg_latency_us();
    }

    return stats;
}
