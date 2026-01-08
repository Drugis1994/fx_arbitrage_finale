#pragma once
/**
 * Order Executor - Centralized Order Execution
 *
 * All order execution goes through this module for:
 * - Pre-trade validation (LOT_SIZE, MIN_NOTIONAL)
 * - Order placement to any venue
 * - Post-trade metrics (RTT, slippage)
 *
 * Design decisions:
 * - No automatic retry (dangerous for arbitrage - stale signals)
 * - No automatic IOC fallback (caller chooses order type explicitly)
 * - Returns immediately on failure, caller decides next action
 */

#include <cstdint>
#include <functional>
#include <atomic>
#include "core/config/params.h"
#include "venue/venue_stream.h"
#include "venue/venue_types.h"

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// Order Types
// =============================================================================

typedef enum order_type_t {
    ORDER_TYPE_MARKET = 0,  // Immediate execution at best available price
    ORDER_TYPE_LIMIT  = 1,  // Execute at specified price or better
    ORDER_TYPE_IOC    = 2,  // Immediate-or-Cancel: fill what's available, cancel rest
    ORDER_TYPE_FOK    = 3   // Fill-or-Kill: fill completely or reject entirely
} order_type_t;

// =============================================================================
// Error Codes
// =============================================================================

typedef enum order_error_t {
    ORDER_OK              =  0,  // Success
    ORDER_ERR_INVALID_REQ = -1,  // Invalid request (NULL venue, symbol, etc.)
    ORDER_ERR_QTY_ZERO    = -2,  // Quantity rounds to zero after LOT_SIZE
    ORDER_ERR_MIN_NOTIONAL= -3,  // Below minimum notional value
    ORDER_ERR_VENUE_FAIL  = -4,  // Venue returned error
    ORDER_ERR_NO_FILL     = -5,  // Order placed but no fill received
    ORDER_ERR_SLIPPAGE    = -6,  // Slippage exceeded max allowed
    ORDER_ERR_TIMEOUT     = -7   // Order timed out
} order_error_t;

// =============================================================================
// Order Request
// =============================================================================

typedef struct order_request_t {
    venue_stream_t* venue;      // Target venue for execution
    const char* symbol;         // Venue-format symbol (e.g., "BTCUSDT")
    const char* side;           // "buy" or "sell"
    double qty;                 // Requested quantity
    double price;               // Limit price (used for LIMIT/IOC/FOK, ignored for MARKET)
    order_type_t type;          // Order type

    // Pre-trade validation parameters
    double step_size;           // LOT_SIZE step for rounding (0 = skip rounding)
    double min_notional;        // MIN_NOTIONAL check (0 = skip check)
    double max_slip_bps;        // Maximum allowed slippage in bps (0 = no check)
    double plan_price;          // Expected execution price for slippage calc
} order_request_t;

// =============================================================================
// Order Result
// =============================================================================

typedef struct order_result_t {
    int rc;                     // 0 = success, negative = error code
    venue_fill_t fill;          // Fill details from venue
    double rtt_ms;              // Round-trip time in milliseconds
    double slip_bps;            // Actual slippage in basis points
    double valid_qty;           // Quantity after LOT_SIZE rounding
    const char* error_msg;      // Human-readable error message (static string)
} order_result_t;

// =============================================================================
// Order Execution API
// =============================================================================

/**
 * Execute an order with full validation and metrics.
 *
 * Flow:
 * 1. Validate request parameters
 * 2. Round quantity to LOT_SIZE step
 * 3. Check MIN_NOTIONAL requirement
 * 4. Place order to venue based on order type
 * 5. Calculate RTT and slippage
 * 6. Check slippage against max allowed
 *
 * @param req  Order request with all parameters
 * @return     Order result with fill, metrics, or error
 */
order_result_t order_execute(const order_request_t* req);

/**
 * Convenience function for market orders.
 *
 * @param venue       Target venue
 * @param symbol      Venue-format symbol
 * @param side        "buy" or "sell"
 * @param qty         Quantity to trade
 * @param step_size   LOT_SIZE step for rounding (0 = no rounding)
 * @return            Order result
 */
order_result_t order_execute_market(
    venue_stream_t* venue,
    const char* symbol,
    const char* side,
    double qty,
    double step_size
);

/**
 * Convenience function for IOC orders (useful for Kraken which lacks market orders).
 *
 * @param venue       Target venue
 * @param symbol      Venue-format symbol
 * @param side        "buy" or "sell"
 * @param qty         Quantity to trade
 * @param price       Limit price
 * @param step_size   LOT_SIZE step for rounding (0 = no rounding)
 * @return            Order result
 */
order_result_t order_execute_ioc(
    venue_stream_t* venue,
    const char* symbol,
    const char* side,
    double qty,
    double price,
    double step_size
);

// =============================================================================
// Async Order Execution API
// =============================================================================

/**
 * Async order handle - wraps venue async_order_t with executor context.
 * Contains validated quantity and timing info for slippage calc.
 */
typedef struct order_handle_t {
    async_order_t* venue_order;     // Underlying venue order handle
    order_request_t request;        // Copy of original request (for slippage calc)
    double valid_qty;               // Quantity after LOT_SIZE rounding
    uint64_t submit_cycles;             // Submission timestamp for RTT (cycles)
    bool from_heap;                 // True if heap-allocated (vs pool), for safe release

    // Event-driven fill detection: IO thread sets these when order completes
    // Trading thread checks fill_ready first (O(1) atomic load) before polling
    std::atomic<bool> fill_ready{false};   // True when fill data is valid
    std::atomic<int> fill_status{0};       // async_order_status_t value
} order_handle_t;

/**
 * Callback for async order completion.
 * Called from IO thread when order completes (fill, reject, or timeout).
 *
 * @param result  Complete order result with fill, RTT, slippage
 * @param handle  Order handle (caller should free with order_free_handle)
 * @param user    User-provided context from order_execute_async
 */
typedef void (*order_async_cb)(const order_result_t* result, order_handle_t* handle, void* user);

/**
 * Execute order asynchronously.
 *
 * Returns immediately after validation and order submission.
 * Callback is invoked when order completes (from IO thread).
 *
 * Flow:
 * 1. Validate request parameters (synchronous)
 * 2. Round quantity to LOT_SIZE step (synchronous)
 * 3. Check MIN_NOTIONAL requirement (synchronous)
 * 4. Submit order to venue (async, returns immediately)
 * 5. When venue responds: calculate RTT/slippage, invoke callback
 *
 * @param req   Order request with all parameters
 * @param cb    Callback invoked on completion (may be NULL for fire-and-forget)
 * @param user  User context passed to callback
 * @return      Order handle on successful submission, NULL on validation failure
 *              If NULL, check order_get_last_error() for reason
 */
order_handle_t* order_execute_async(
    const order_request_t* req,
    order_async_cb cb,
    void* user
);

/**
 * Poll async order status (non-blocking).
 *
 * @param handle  Order handle from order_execute_async
 * @return        async_order_status_t value
 */
int order_poll_async(order_handle_t* handle);

/**
 * Wait for async order to complete (blocking).
 * Useful for gradual migration from sync to async.
 *
 * @param handle      Order handle from order_execute_async
 * @param timeout_ms  Maximum time to wait (0 = infinite)
 * @return            Order result with fill, RTT, slippage
 */
order_result_t order_await(order_handle_t* handle, uint32_t timeout_ms);

/**
 * Free async order handle.
 * Must be called after order completes and result is extracted.
 *
 * @param handle  Order handle to free
 */
void order_free_handle(order_handle_t* handle);

/**
 * Get last validation error (for when order_execute_async returns NULL).
 *
 * @return  Static error message string
 */
const char* order_get_last_error(void);

// =============================================================================
// Slippage Calculation
// =============================================================================

/**
 * Calculate slippage in basis points.
 *
 * @param expected  Expected/planned price
 * @param actual    Actual fill price
 * @return          Slippage in bps (positive = worse than expected)
 */
double order_calc_slippage_bps(double expected, double actual);

// =============================================================================
// Statistics
// =============================================================================

typedef struct OrderExecutorStats {
    double avg_latency_us;      // Average round-trip latency (microseconds)
    uint64_t orders_sent;       // Total orders sent
    uint64_t orders_filled;     // Orders successfully filled
    uint64_t orders_failed;     // Orders that failed

    // RTT histogram for percentile calculation
    // Buckets: <1ms, <2ms, <5ms, <10ms, <25ms, <50ms, <100ms, <500ms, >=500ms
    uint64_t rtt_buckets[params::buffers::RTT_BUCKET_COUNT];
    uint64_t rtt_total_count;   // Total RTT samples
    double rtt_p50_ms;          // 50th percentile (median)
    double rtt_p90_ms;          // 90th percentile
    double rtt_p99_ms;          // 99th percentile
    double rtt_max_ms;          // Maximum observed RTT
} OrderExecutorStats;

/**
 * Get current order execution statistics.
 */
OrderExecutorStats order_executor_stats(void);

#ifdef __cplusplus
}
#endif
