#pragma once
/**
 * Triangle Burst Executor - Parallel IOC Order Execution for Triangular Arbitrage
 *
 * Architecture:
 * ┌─────────────────────────────────────────────────────────────────────────┐
 * │  ENGINE THREAD (22ns hot path) - Isolated CPU Core                      │
 * │  Tick → VWAP Check → Depth Verify → PROFIT? → burst_submit()            │
 * │                                         │                               │
 * │                                         ▼ (lock-free SPSC queue)        │
 * └─────────────────────────────────────────┼───────────────────────────────┘
 *                                           │
 * ┌─────────────────────────────────────────┼───────────────────────────────┐
 * │  BURST SENDER THREAD - Isolated CPU Core                                │
 * │                                         ▼                               │
 * │  Burst Send: Leg1 → Leg2 → Leg3 (no waiting, ~300-500ns total)          │
 * └─────────────────────────────────────────────────────────────────────────┘
 *                                           │
 *                                           ▼ (WebSocket to exchange)
 * ┌─────────────────────────────────────────────────────────────────────────┐
 * │  RECONCILER THREAD - Monitors ExecutionReports                          │
 * │  Detects imbalance → Sends Market Exit → Updates P&L                    │
 * └─────────────────────────────────────────────────────────────────────────┘
 *
 * Design principles:
 * - Lock-free throughout (SPSC queues, atomic bitsets)
 * - No heap allocation in hot path (pre-allocated pools)
 * - CPU pinning for jitter control
 * - Optimistic execution with async reconciliation
 *
 * Order type: IOC (Immediate-Or-Cancel) for all legs
 * - Partial fills are acceptable
 * - Reconciler handles imbalances via Market Exit orders
 */

#ifndef TRIANGLE_BURST_EXECUTOR_H
#define TRIANGLE_BURST_EXECUTOR_H

// C++ standard includes
#include <atomic>
#include <array>
#include <cstdint>
#include <cstring>
#include <functional>

// Internal includes (must be outside extern "C" for C++ inline functions)
#include "core/utils/ringbuffer.h"
#include "infra/tsc_timer.h"

// C API section
#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// Configuration Constants (sourced from params.h)
// =============================================================================

// Queue sizes (must be power of 2 for bitmask optimization)
static constexpr size_t BURST_REQUEST_QUEUE_SIZE   = params::buffers::BURST_REQUEST_QUEUE_SIZE;
static constexpr size_t BURST_COMPLETED_QUEUE_SIZE = params::buffers::BURST_COMPLETED_QUEUE_SIZE;
static constexpr size_t BURST_MAX_ACTIVE           = params::buffers::BURST_MAX_ACTIVE_LIMIT;
static constexpr size_t BURST_MAX_SYMBOL_LEN       = params::buffers::CURRENCY_STR_SIZE;
static constexpr size_t BURST_ORDER_ID_LEN         = params::buffers::CLIENT_ORDER_ID_LEN;

// =============================================================================
// Burst Request - Sent from Engine to Burst Sender (lock-free)
// =============================================================================

/**
 * Triangle leg specification.
 * Packed for cache efficiency.
 */
typedef struct burst_leg_t {
    char symbol[BURST_MAX_SYMBOL_LEN];  // Venue-format symbol (e.g., "BTCUSDT")
    double qty;                          // Order quantity
    double price;                        // IOC limit price
    int8_t side;                         // 1 = BUY, -1 = SELL
    int8_t _pad[7];                      // Alignment padding
} burst_leg_t;

static_assert(sizeof(burst_leg_t) == 40, "burst_leg_t should be 40 bytes");

/**
 * Complete burst request for 3-leg triangular arbitrage.
 * Submitted by engine hot path via burst_submit().
 *
 * Memory layout: 4 cache lines (256 bytes) for optimal access.
 */
typedef struct alignas(params::tuning::CACHE_LINE) burst_request_t {
    // Identifiers (cache line 1)
    uint64_t burst_id;                   // Unique burst identifier
    uint64_t signal_ts_cycles;               // Engine signal timestamp (cycles)
    int32_t venue_id;                    // Target venue for all legs
    int32_t route_id;                    // Engine route ID (for diagnostics)

    // Profit expectation
    double expected_edge_bps;            // Expected profit in basis points
    double min_fill_ratio;               // Abort threshold (e.g., 0.5 = 50%)
    double notional_usd;                 // Total notional for risk tracking

    // Padding to align legs
    uint64_t _reserved[2];

    // Legs (cache lines 2-4)
    burst_leg_t legs[params::buffers::TRIANGLE_LEGS]; // Leg 0: Start→Mid, Leg 1: Mid→End, Leg 2: End→Start

    // Currency indices for reconciler (to calculate unwind path)
    int16_t start_ccy_idx;               // Starting currency index
    int16_t mid_ccy_idx;                 // Middle currency index
    int16_t end_ccy_idx;                 // End currency index
    int16_t _pad2;
} burst_request_t;

static_assert(sizeof(burst_request_t) <= 256, "burst_request_t should fit in 256 bytes (4 cache lines)");

// =============================================================================
// Burst Status & State
// =============================================================================

/**
 * Burst lifecycle status.
 */
typedef enum burst_status_t {
    BURST_STATUS_EMPTY = 0,      // Slot available
    BURST_STATUS_PENDING,        // Orders sent, awaiting reports
    BURST_STATUS_PARTIAL,        // Some legs filled, monitoring
    BURST_STATUS_SUCCESS,        // All legs filled proportionally
    BURST_STATUS_UNWINDING,      // Imbalance detected, exit in progress
    BURST_STATUS_UNWIND_DONE,    // Unwind completed
    BURST_STATUS_FAILED,         // Failed (timeout, rejection, etc.)
    BURST_STATUS_COMPLETED       // Terminal state, ready for GC
} burst_status_t;

/**
 * Per-leg execution state.
 * Updated by reconciler as ExecutionReports arrive.
 */
typedef struct burst_leg_state_t {
    char client_order_id[BURST_ORDER_ID_LEN];  // Order ID for matching
    double requested_qty;                       // Original requested quantity
    double filled_qty;                          // Cumulative filled quantity
    double avg_price;                           // Volume-weighted average price
    double commission;                          // Total commission paid
    uint64_t ack_ts_cycles;                         // Order ack timestamp (cycles)
    uint64_t fill_ts_cycles;                        // Final fill timestamp (cycles)
    uint8_t resolved;                           // 1 = terminal state reached
    uint8_t status;                             // order_bus::OrderStatus value
    uint8_t _pad[6];
} burst_leg_state_t;

static_assert(sizeof(burst_leg_state_t) == 80, "burst_leg_state_t should be 80 bytes");

/**
 * Complete burst state tracked by reconciler.
 * Note: 128-byte alignment for false-sharing prevention (Apple Silicon cache lines)
 */
typedef struct alignas(params::tuning::CACHE_LINE * 2) burst_state_t {
    // Identifiers
    uint64_t burst_id;
    int32_t venue_id;
    int32_t route_id;

    // Timing
    uint64_t signal_ts_cycles;               // When engine detected opportunity (cycles)
    uint64_t sent_ts_cycles;                 // When orders were sent (cycles)
    uint64_t first_fill_ts_cycles;           // First fill received (cycles)
    uint64_t complete_ts_cycles;             // Terminal state reached (cycles)

    // Status
    burst_status_t status;
    uint8_t unwind_attempts;             // Number of unwind order attempts
    uint8_t _pad1[2];

    // Original request data (for unwind calculation)
    double expected_edge_bps;
    double min_fill_ratio;
    double notional_usd;
    int16_t start_ccy_idx;
    int16_t mid_ccy_idx;
    int16_t end_ccy_idx;
    int16_t _pad2;

    // Per-leg state
    burst_leg_state_t legs[params::buffers::TRIANGLE_LEGS];

    // Exit/unwind tracking
    char exit_order_id[BURST_ORDER_ID_LEN];
    double exit_requested_qty;
    double exit_filled_qty;
    double exit_avg_price;

    // P&L calculation
    double realized_pnl_usd;             // Actual profit/loss
    double slippage_bps;                 // Total slippage across legs
    double unwind_cost_usd;              // Cost of unwinding (negative)
} burst_state_t;

static_assert(sizeof(burst_state_t) <= 512, "burst_state_t should fit in 512 bytes");

// =============================================================================
// Configuration
// =============================================================================

typedef struct burst_config_t {
    // CPU pinning
    int sender_core;                     // CPU core for sender thread (-1 = no pinning)
    int reconciler_core;                 // CPU core for reconciler thread (-1 = no pinning)

    // Timeouts (ns input; convert to cycles)
    uint64_t leg_timeout_ns;             // Per-leg timeout (default: 500ms)
    uint64_t burst_timeout_ns;           // Total burst timeout (default: 2s)
    uint64_t unwind_timeout_ns;          // Unwind order timeout (default: 1s)

    // Thresholds
    double min_fill_ratio;               // Global minimum fill ratio (default: 0.5)
    double max_imbalance_ratio;          // Max allowed imbalance before unwind (default: 0.3)
    double max_exit_slippage_bps;        // Max slippage for exit orders (default: 50)

    // Behavior
    int use_market_exit;                 // 1 = MARKET orders for exit, 0 = aggressive IOC
    int enable_partial_unwind;           // 1 = unwind partial fills, 0 = all-or-nothing
    int log_all_bursts;                  // 1 = log every burst, 0 = only failures
} burst_config_t;

/**
 * Get default configuration.
 */
burst_config_t burst_default_config(void);

/**
 * Set configuration (call before burst_start).
 */
void burst_set_config(const burst_config_t* cfg);

/**
 * Get current configuration.
 */
burst_config_t burst_get_config(void);

// =============================================================================
// Lifecycle API
// =============================================================================

/**
 * Initialize burst executor subsystem.
 * Allocates queues and state pools.
 * Must be called before any other burst_* functions.
 *
 * @return 1 on success, 0 on failure
 */
int burst_init(void);

/**
 * Start burst executor threads.
 * Call after venue adapters are connected and ready.
 *
 * @return 1 on success, 0 on failure
 */
int burst_start(void);

/**
 * Stop burst executor threads gracefully.
 * Waits for pending bursts to complete or timeout.
 */
void burst_stop(void);

/**
 * Shutdown and free all resources.
 */
void burst_destroy(void);

/**
 * Check if burst executor is running.
 */
int burst_is_running(void);

// =============================================================================
// Submission API (called from engine hot path)
// =============================================================================

/**
 * Submit a triangle burst for execution.
 *
 * This is the primary API called from the engine hot path.
 * MUST be lock-free and complete in <100ns.
 *
 * Thread safety: Single-producer only (engine thread).
 *
 * @param req  Burst request with all 3 legs populated
 * @return burst_id on success (>0), 0 on failure (queue full or not running)
 */
uint64_t burst_submit(const burst_request_t* req);

/**
 * Generate next burst ID (for caller to populate request).
 * Thread-safe via atomic increment.
 */
uint64_t burst_next_id(void);

// =============================================================================
// Polling API (called from main/logging thread)
// =============================================================================

/**
 * Poll completed bursts for logging and metrics.
 * Non-blocking, returns immediately.
 *
 * Thread safety: Single-consumer only.
 *
 * @param out  Buffer for completed burst states
 * @param cap  Capacity of buffer
 * @return Number of completed bursts written to buffer
 */
size_t burst_poll_completed(burst_state_t* out, size_t cap);

/**
 * Get current active burst count.
 */
size_t burst_active_count(void);

// =============================================================================
// Statistics
// =============================================================================

typedef struct burst_stats_t {
    // Submission stats
    uint64_t bursts_submitted;           // Total burst_submit() calls
    uint64_t bursts_accepted;            // Successfully queued
    uint64_t bursts_rejected;            // Rejected (queue full, not running)

    // Execution stats
    uint64_t bursts_sent;                // Orders actually sent to venue
    uint64_t bursts_succeeded;           // All legs filled successfully
    uint64_t bursts_partial;             // Partial fills (no unwind needed)
    uint64_t bursts_unwound;             // Required unwind
    uint64_t bursts_failed;              // Failed (timeout, rejection)
    uint64_t bursts_timeout;             // Timed out waiting for fills

    // Order stats
    uint64_t orders_sent;                // Total IOC orders sent
    uint64_t orders_filled;              // Fully filled
    uint64_t orders_partial;             // Partially filled
    uint64_t orders_rejected;            // Rejected by venue
    uint64_t orders_expired;             // IOC expired with no fill

    // Unwind stats
    uint64_t unwind_orders_sent;
    uint64_t unwind_orders_filled;
    uint64_t unwind_orders_failed;

    // Queue stats
    uint64_t request_queue_drops;        // Dropped due to full queue
    uint64_t request_queue_highwater;    // Max queue depth observed
    uint64_t completed_queue_drops;

    // Latency stats (cycles)
    uint64_t avg_signal_to_send_ns;      // Engine signal → orders sent
    uint64_t avg_send_to_first_fill_ns;  // Orders sent → first fill
    uint64_t avg_total_burst_ns;         // Signal → completion
    uint64_t max_signal_to_send_ns;
    uint64_t min_signal_to_send_ns;

    // P&L stats (USD)
    double total_realized_pnl;
    double total_unwind_cost;
    double total_commission;
    double best_burst_pnl;
    double worst_burst_pnl;

    // Fill quality
    double avg_fill_ratio;               // Average across all legs
    double avg_slippage_bps;
} burst_stats_t;

/**
 * Get current statistics (lock-free snapshot).
 */
burst_stats_t burst_get_stats(void);

/**
 * Reset statistics counters.
 */
void burst_reset_stats(void);

// =============================================================================
// Callbacks (for custom handling)
// =============================================================================

/**
 * Callback invoked when burst completes (success or failure).
 * Called from reconciler thread - keep processing minimal.
 *
 * @param state  Complete burst state
 * @param user   User-provided context
 */
typedef void (*burst_complete_cb)(const burst_state_t* state, void* user);

/**
 * Callback invoked when unwind is triggered.
 * Can be used for custom unwind logic or alerts.
 *
 * @param state  Burst state at unwind trigger
 * @param user   User-provided context
 * @return 1 to proceed with default unwind, 0 to skip (caller handles)
 */
typedef int (*burst_unwind_cb)(const burst_state_t* state, void* user);

/**
 * Register callbacks.
 */
void burst_set_complete_callback(burst_complete_cb cb, void* user);
void burst_set_unwind_callback(burst_unwind_cb cb, void* user);

// =============================================================================
// Venue Integration (must be implemented by adapter layer)
// =============================================================================

/**
 * Send IOC order to venue (implemented by adapter).
 * Called from burst sender thread.
 *
 * @param venue_id       Target venue
 * @param symbol         Venue-format symbol
 * @param side           1 = BUY, -1 = SELL
 * @param qty            Order quantity
 * @param price          Limit price
 * @param client_order_id Output: filled with generated order ID
 * @return 1 on send success, 0 on failure
 */
typedef int (*burst_send_order_fn)(
    int32_t venue_id,
    const char* symbol,
    int8_t side,
    double qty,
    double price,
    char* client_order_id  // Output buffer, BURST_ORDER_ID_LEN bytes
);

/**
 * Send market exit order (for unwinding).
 */
typedef int (*burst_send_exit_fn)(
    int32_t venue_id,
    const char* symbol,
    int8_t side,
    double qty,
    char* client_order_id
);

/**
 * Register venue order functions.
 * Must be called before burst_start().
 */
void burst_set_order_functions(burst_send_order_fn send_order, burst_send_exit_fn send_exit);

#ifdef __cplusplus
}

// =============================================================================
// C++ API Extensions
// =============================================================================

#include "core/config/params.h"

namespace burst {

/**
 * RAII wrapper for burst executor lifecycle.
 */
class BurstExecutor {
public:
    BurstExecutor() { burst_init(); }
    ~BurstExecutor() { burst_destroy(); }

    BurstExecutor(const BurstExecutor&) = delete;
    BurstExecutor& operator=(const BurstExecutor&) = delete;

    bool start() { return burst_start() == 1; }
    void stop() { burst_stop(); }
    bool is_running() const { return burst_is_running() == 1; }

    uint64_t submit(const burst_request_t& req) { return burst_submit(&req); }

    burst_stats_t stats() const { return burst_get_stats(); }
};

/**
 * Builder for burst requests.
 * Zero-allocation, uses stack buffer.
 */
class BurstRequestBuilder {
public:
    BurstRequestBuilder() : req_{} {
        req_.burst_id = burst_next_id();
        req_.signal_ts_cycles = tsc_cycles();
        req_.min_fill_ratio = params::risk::BURST_DEFAULT_MIN_FILL_RATIO;
    }

    BurstRequestBuilder& venue(int32_t v) { req_.venue_id = v; return *this; }
    BurstRequestBuilder& route(int32_t r) { req_.route_id = r; return *this; }
    BurstRequestBuilder& edge(double bps) { req_.expected_edge_bps = bps; return *this; }
    BurstRequestBuilder& notional(double usd) { req_.notional_usd = usd; return *this; }
    BurstRequestBuilder& min_fill(double ratio) { req_.min_fill_ratio = ratio; return *this; }

    BurstRequestBuilder& currencies(int16_t start, int16_t mid, int16_t end) {
        req_.start_ccy_idx = start;
        req_.mid_ccy_idx = mid;
        req_.end_ccy_idx = end;
        return *this;
    }

    BurstRequestBuilder& leg(int idx, const char* symbol, int8_t side, double qty, double price) {
        if (idx < 0 || idx > 2) return *this;
        // HFT: memcpy is faster than strncpy (no null-scanning/padding)
        size_t len = strnlen(symbol, BURST_MAX_SYMBOL_LEN - 1);
        std::memcpy(req_.legs[idx].symbol, symbol, len);
        req_.legs[idx].symbol[len] = '\0';
        req_.legs[idx].side = side;
        req_.legs[idx].qty = qty;
        req_.legs[idx].price = price;
        return *this;
    }

    const burst_request_t& build() const { return req_; }

    uint64_t submit() { return burst_submit(&req_); }

private:
    burst_request_t req_;
};

}  // namespace burst

#endif  // __cplusplus
#endif  // TRIANGLE_BURST_EXECUTOR_H
