#pragma once
/**
 * Pair Arb Executor - Parallel IOC Order Execution for Cross-Venue Pair Arbitrage
 *
 * Architecture:
 * ┌─────────────────────────────────────────────────────────────────────────┐
 * │  VERIFIER (main loop) - pair_arb_verify_step()                          │
 * │  Verified signal → pair_arb_exec_submit()                               │
 * │                              │                                          │
 * │                              ▼ (lock-free SPSC queue)                   │
 * └──────────────────────────────┼──────────────────────────────────────────┘
 *                                │
 * ┌──────────────────────────────┼──────────────────────────────────────────┐
 * │  SENDER THREAD - Isolated CPU Core                                      │
 * │                              ▼                                          │
 * │  Leg 1: BUY on venue A (IOC)  ─┬─  Parallel sends to different venues   │
 * │  Leg 2: SELL on venue B (IOC) ─┘                                        │
 * └─────────────────────────────────────────────────────────────────────────┘
 *                                │
 *                                ▼ (WebSocket to exchanges)
 * ┌─────────────────────────────────────────────────────────────────────────┐
 * │  RECONCILER THREAD - Monitors ExecutionReports                          │
 * │  Detects imbalance → Sends Exit Order → Updates P&L                     │
 * └─────────────────────────────────────────────────────────────────────────┘
 *
 * Design principles:
 * - Lock-free SPSC queue for order submission
 * - Cache-line aligned data structures
 * - No heap allocation in hot path
 * - CPU pinning for jitter control
 * - Parallel execution of both legs (cross-venue)
 */

#ifndef PAIR_ARB_EXECUTOR_H
#define PAIR_ARB_EXECUTOR_H

#include <cstdint>
#include <atomic>
#include "core/config/params.h"

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// Configuration Constants (sourced from params.h)
// =============================================================================

// HFT: Queue size must be power of 2 for bitmask indexing
static constexpr size_t PAIR_ARB_QUEUE_SIZE     = params::buffers::BURST_REQUEST_QUEUE_SIZE;
static constexpr size_t PAIR_ARB_MAX_SYMBOL_LEN = params::buffers::CURRENCY_STR_SIZE;
static constexpr size_t PAIR_ARB_ORDER_ID_LEN   = params::buffers::CLIENT_ORDER_ID_LEN;
static constexpr size_t PAIR_ARB_MAX_ACTIVE     = params::buffers::PAIR_MAX_ACTIVE_LIMIT;
static constexpr size_t PAIR_ARB_COMPLETED_QUEUE_SIZE = params::buffers::PAIR_ARB_COMPLETED_QUEUE_SIZE;

// =============================================================================
// Order Request - Sent from Verifier to Sender (lock-free)
// =============================================================================

/**
 * 2-leg pair arb order request.
 * HFT: 2 cache lines (128 bytes) - hot data first
 */
typedef struct alignas(params::tuning::CACHE_LINE) pair_arb_order_t {
    // CACHE LINE 1: Hot identifiers + buy leg (64 bytes)
    uint64_t order_id;                    // Unique order identifier
    uint64_t signal_ts_cycles;                // Signal timestamp (cycles)
    int32_t buy_venue_id;                 // Venue to buy on
    int8_t buy_side;                      // Always 1 (BUY)
    int8_t _pad1[3];
    double buy_qty;                       // Quantity to buy
    double buy_price;                     // Limit price for IOC
    char buy_symbol[PAIR_ARB_MAX_SYMBOL_LEN];  // Venue-format symbol
    uint8_t _pad2[8];

    // CACHE LINE 2: Sell leg + profit expectations (64 bytes)
    int32_t sell_venue_id;                // Venue to sell on
    int8_t sell_side;                     // Always -1 (SELL)
    int8_t _pad3[3];
    double sell_qty;                      // Quantity to sell
    double sell_price;                    // Limit price for IOC
    char sell_symbol[PAIR_ARB_MAX_SYMBOL_LEN];
    double expected_edge_bps;             // Expected profit in bps
    double notional_usd;                  // Total notional for risk tracking
} pair_arb_order_t;

static_assert(sizeof(pair_arb_order_t) == 128, "pair_arb_order_t must be 128 bytes");

// =============================================================================
// Order Status & State
// =============================================================================

typedef enum pair_arb_exec_status_t {
    PAIR_ARB_STATUS_EMPTY = 0,    // Slot available
    PAIR_ARB_STATUS_PENDING,      // Orders sent, awaiting reports
    PAIR_ARB_STATUS_PARTIAL,      // One leg filled
    PAIR_ARB_STATUS_SUCCESS,      // Both legs filled
    PAIR_ARB_STATUS_UNWINDING,    // Imbalance detected, exit in progress
    PAIR_ARB_STATUS_FAILED,       // Failed (timeout, rejection)
    PAIR_ARB_STATUS_COMPLETED     // Terminal state
} pair_arb_exec_status_t;

/**
 * Per-leg execution state.
 */
typedef struct pair_arb_leg_state_t {
    char client_order_id[PAIR_ARB_ORDER_ID_LEN];
    double requested_qty;
    double filled_qty;
    double avg_price;
    double commission;
    uint64_t ack_ts_cycles;                   // cycles
    uint64_t fill_ts_cycles;                  // cycles
    uint8_t resolved;                     // 1 = terminal state
    uint8_t status;                       // OrderStatus value
    uint8_t _pad[6];
} pair_arb_leg_state_t;

static_assert(sizeof(pair_arb_leg_state_t) == 80, "pair_arb_leg_state_t must be 80 bytes");

/**
 * Complete execution state for a pair arb order.
 * Note: 128-byte alignment for false-sharing prevention (Apple Silicon cache lines)
 */
typedef struct alignas(params::tuning::CACHE_LINE * 2) pair_arb_exec_state_t {
    // Identifiers
    uint64_t order_id;
    int32_t buy_venue_id;
    int32_t sell_venue_id;

    // Timing
    uint64_t signal_ts_cycles;                // cycles
    uint64_t sent_ts_cycles;                  // cycles
    uint64_t first_fill_ts_cycles;            // cycles
    uint64_t complete_ts_cycles;              // cycles

    // Status
    pair_arb_exec_status_t status;
    uint8_t unwind_attempts;
    uint8_t _pad1[2];

    // Original request data
    double expected_edge_bps;
    double notional_usd;

    // Per-leg state
    pair_arb_leg_state_t buy_leg;
    pair_arb_leg_state_t sell_leg;

    // P&L
    double realized_pnl_usd;
    double slippage_bps;
    double unwind_cost_usd;
} pair_arb_exec_state_t;

static_assert(sizeof(pair_arb_exec_state_t) <= 384, "pair_arb_exec_state_t too large");

// =============================================================================
// Configuration
// =============================================================================

typedef struct pair_arb_exec_config_t {
    // CPU pinning
    int sender_core;                      // CPU core for sender thread (-1 = no pinning)
    int reconciler_core;                  // CPU core for reconciler (-1 = no pinning)

    // Timeouts (ns input; convert to cycles)
    uint64_t leg_timeout_ns;              // Per-leg timeout (default: 500ms)
    uint64_t total_timeout_ns;            // Total order timeout (default: 2s)

    // Thresholds
    double max_imbalance_ratio;           // Max imbalance before unwind (default: 0.3)

    // Behavior
    int use_market_exit;                  // 1 = MARKET orders for exit
    int log_all_orders;                   // 1 = log every order
} pair_arb_exec_config_t;

pair_arb_exec_config_t pair_arb_exec_default_config(void);
void pair_arb_exec_set_config(const pair_arb_exec_config_t* cfg);

// =============================================================================
// Lifecycle API
// =============================================================================

/**
 * Initialize the pair arb executor.
 * Allocates queues and state pools.
 *
 * @return 1 on success, 0 on failure
 */
int pair_arb_exec_init(void);

/**
 * Start the sender and reconciler threads.
 * Call after venue adapters are connected.
 *
 * @return 1 on success, 0 on failure
 */
int pair_arb_exec_start(void);

/**
 * Stop threads gracefully.
 */
void pair_arb_exec_stop(void);

/**
 * Shutdown and free resources.
 */
void pair_arb_exec_destroy(void);

/**
 * Check if executor is running.
 */
int pair_arb_exec_is_running(void);

// =============================================================================
// Submission API (called from verifier)
// =============================================================================

/**
 * Submit a pair arb order for execution.
 *
 * HFT: Lock-free SPSC submit, target <100ns.
 *
 * @param order Order with both legs populated
 * @return order_id on success (>0), 0 on failure
 */
[[gnu::hot]]
uint64_t pair_arb_exec_submit(const pair_arb_order_t* order);

/**
 * Generate next order ID.
 */
uint64_t pair_arb_exec_next_id(void);

// =============================================================================
// Polling API (called from main loop)
// =============================================================================

/**
 * Poll completed orders for logging.
 * Non-blocking.
 *
 * @param out Buffer for completed states
 * @param cap Capacity
 * @return Number of completed orders written
 */
size_t pair_arb_exec_poll_completed(pair_arb_exec_state_t* out, size_t cap);

/**
 * Get active order count.
 */
size_t pair_arb_exec_active_count(void);

// =============================================================================
// Statistics
// =============================================================================

typedef struct pair_arb_exec_stats_t {
    // Submission
    uint64_t orders_submitted;
    uint64_t orders_accepted;
    uint64_t orders_rejected;

    // Execution
    uint64_t orders_sent;
    uint64_t orders_succeeded;
    uint64_t orders_partial;
    uint64_t orders_unwound;
    uint64_t orders_failed;
    uint64_t orders_timeout;

    // Latency (cycles)
    uint64_t avg_signal_to_send_ns;
    uint64_t avg_total_order_ns;
    uint64_t max_signal_to_send_ns;

    // P&L
    double total_realized_pnl;
    double total_unwind_cost;
    double avg_slippage_bps;
} pair_arb_exec_stats_t;

pair_arb_exec_stats_t pair_arb_exec_get_stats(void);
void pair_arb_exec_reset_stats(void);

// =============================================================================
// Venue Integration
// =============================================================================

/**
 * Send IOC order to venue.
 * Called from sender thread.
 *
 * @param venue_id Target venue
 * @param symbol Venue-format symbol
 * @param side 1 = BUY, -1 = SELL
 * @param qty Order quantity
 * @param price Limit price
 * @param out_order_id Output: order ID (PAIR_ARB_ORDER_ID_LEN bytes)
 * @return 1 on success, 0 on failure
 */
typedef int (*pair_arb_send_order_fn)(
    int32_t venue_id,
    const char* symbol,
    int8_t side,
    double qty,
    double price,
    char* out_order_id
);

/**
 * Send market exit order (for unwinding).
 */
typedef int (*pair_arb_send_exit_fn)(
    int32_t venue_id,
    const char* symbol,
    int8_t side,
    double qty,
    char* out_order_id
);

/**
 * Register venue order functions.
 * Must be called before pair_arb_exec_start().
 */
void pair_arb_exec_set_order_functions(pair_arb_send_order_fn send_order,
                                        pair_arb_send_exit_fn send_exit);

#ifdef __cplusplus
}

// =============================================================================
// C++ API Extensions
// =============================================================================

namespace pair_arb {

/**
 * RAII wrapper for executor lifecycle.
 */
class PairArbExecutor {
public:
    PairArbExecutor() { pair_arb_exec_init(); }
    ~PairArbExecutor() { pair_arb_exec_destroy(); }

    PairArbExecutor(const PairArbExecutor&) = delete;
    PairArbExecutor& operator=(const PairArbExecutor&) = delete;

    bool start() { return pair_arb_exec_start() == 1; }
    void stop() { pair_arb_exec_stop(); }
    bool is_running() const { return pair_arb_exec_is_running() == 1; }

    uint64_t submit(const pair_arb_order_t& order) {
        return pair_arb_exec_submit(&order);
    }

    pair_arb_exec_stats_t stats() const { return pair_arb_exec_get_stats(); }
};

/**
 * Builder for order requests.
 */
class OrderBuilder {
public:
    OrderBuilder() : order_{} {
        order_.order_id = pair_arb_exec_next_id();
        order_.buy_side = 1;
        order_.sell_side = -1;
    }

    OrderBuilder& buy(int32_t venue_id, const char* symbol, double qty, double price) {
        order_.buy_venue_id = venue_id;
        // HFT: memcpy is faster than strncpy (no null-scanning/padding)
        size_t len = strnlen(symbol, PAIR_ARB_MAX_SYMBOL_LEN - 1);
        std::memcpy(order_.buy_symbol, symbol, len);
        order_.buy_symbol[len] = '\0';
        order_.buy_qty = qty;
        order_.buy_price = price;
        return *this;
    }

    OrderBuilder& sell(int32_t venue_id, const char* symbol, double qty, double price) {
        order_.sell_venue_id = venue_id;
        size_t len = strnlen(symbol, PAIR_ARB_MAX_SYMBOL_LEN - 1);
        std::memcpy(order_.sell_symbol, symbol, len);
        order_.sell_symbol[len] = '\0';
        order_.sell_qty = qty;
        order_.sell_price = price;
        return *this;
    }

    OrderBuilder& edge(double bps) { order_.expected_edge_bps = bps; return *this; }
    OrderBuilder& notional(double usd) { order_.notional_usd = usd; return *this; }
    OrderBuilder& timestamp(uint64_t ts) { order_.signal_ts_cycles = ts; return *this; }

    const pair_arb_order_t& build() const { return order_; }
    uint64_t submit() { return pair_arb_exec_submit(&order_); }

private:
    pair_arb_order_t order_;
};

}  // namespace pair_arb

#endif  // __cplusplus
#endif  // PAIR_ARB_EXECUTOR_H
