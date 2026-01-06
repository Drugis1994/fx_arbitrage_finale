#pragma once
/**
 * triangle_seq_coordinator.h - Sequential Intra-Venue Triangle Arbitrage Coordinator
 *
 * Manages execution of 3-leg intra-venue triangle arbitrage:
 * - Leg1: start → mid (e.g., USDT → BTC)
 * - Leg2: mid → end   (e.g., BTC → ETH)
 * - Leg3: end → start (e.g., ETH → USDT)
 *
 * Key design decisions:
 * - SEQUENTIAL execution: Each leg waits for previous fill
 *   This is REQUIRED because:
 *   1. Leg2 needs output from Leg1 (BTC) to execute
 *   2. Leg3 needs output from Leg2 (ETH) to execute
 *   3. Exchange rejects orders for assets you don't have
 *
 * - Intra-venue: All legs on same exchange (lower latency, atomic fills)
 * - Unwind: If any leg fails after partial progress, exit to start currency
 *
 * Latency expectations (same venue):
 * - Per-leg RTT: 1-5ms (same matching engine)
 * - Total 3-leg: 3-15ms (much faster than cross-venue)
 */

#include <stdint.h>
#include <stdbool.h>
#include <atomic>
#include "core/config/params.h"

// Forward declarations
struct runtime_ctx;
struct engine_t;
struct order_handle_t;

// result_t and helpers are in results.h
#include "core/engine/results.h"

// Runtime API declarations (C linkage - must match runtime.h)
#ifdef __cplusplus
extern "C" {
#endif
int runtime_start_index(const runtime_ctx* ctx);
const char* runtime_ccy_at(const runtime_ctx* ctx, int idx);

// =============================================================================
// CONFIGURATION
// =============================================================================

struct TriangleSeqConfig {
    double min_edge_bps;           // Minimum edge to execute (default 5.0)
    double max_edge_bps;           // Reject suspiciously large edges (default 200.0)
    double max_slip_bps;           // Per-leg slippage limit (default 30.0)
    double target_notional_usd;    // Trade size in start currency (default 1000.0)
    double min_notional_usd;       // Minimum viable trade (default 10.0)
    uint64_t order_timeout_ns;     // Per-order timeout (default 3s)
    uint64_t max_staleness_ns;     // Max signal age (default 50us)
    double balance_buffer;         // Extra balance margin (default 0.02 = 2%)
    bool print_decisions;          // Log execution decisions
    uint8_t max_unwind_retries;    // Max unwind retry attempts (default 3)
    uint64_t unwind_retry_delay_ns; // Delay between retry attempts (default 100ms)
};

inline TriangleSeqConfig triangle_seq_config_default() {
    return TriangleSeqConfig{
        .min_edge_bps = params::risk::TRI_MIN_EDGE_BPS,
        .max_edge_bps = params::risk::TRI_MAX_EDGE_BPS,
        .max_slip_bps = params::risk::TRI_MAX_SLIP_BPS,
        .target_notional_usd = params::risk::TRI_TARGET_NOTIONAL_USD,
        .min_notional_usd = params::risk::TRI_MIN_NOTIONAL_USD,
        .order_timeout_ns = params::timing::LEG_ORDER_TIMEOUT_NS,
        .max_staleness_ns = params::timing::SIGNAL_MAX_STALENESS_NS,
        .balance_buffer = params::risk::TRI_BALANCE_BUFFER,
        .print_decisions = params::apps::TRI_SEQ_PRINT_DECISIONS,  // P0: Disable fprintf in hot path (50-750μs overhead)
        .max_unwind_retries = params::execution::TRI_UNWIND_MAX_RETRIES,
        .unwind_retry_delay_ns = params::execution::TRI_UNWIND_RETRY_DELAY_NS
    };
}

// =============================================================================
// STATE MACHINE
// =============================================================================

enum class TriangleSeqState {
    IDLE = 0,         // No active execution
    LEG1_PENDING,     // Leg1 order sent (start → mid)
    LEG1_DONE,        // Leg1 filled, preparing Leg2
    LEG2_PENDING,     // Leg2 order sent (mid → end)
    LEG2_DONE,        // Leg2 filled, preparing Leg3
    LEG3_PENDING,     // Leg3 order sent (end → start)
    COMPLETE,         // All 3 legs filled successfully
    UNWIND,           // Preparing unwind (cancel pending, submit exit)
    UNWIND_PENDING,   // Unwind order sent, waiting for fill
    UNWIND_WAIT,      // Waiting before retry attempt
    ABORT             // Aborted (no fills or cleanup done)
};

const char* triangle_seq_state_name(TriangleSeqState state);

// =============================================================================
// LEG RESULT
// =============================================================================

// OPTIMIZED: Separate hot atomic flags to prevent false sharing
// Main loop reads fill_received/rejected; order callback thread writes them
struct TriangleSeqLegResult {
    // === HOT PATH: Atomic flags (cache-line aligned to prevent false sharing) ===
    alignas(params::tuning::CACHE_LINE) std::atomic<bool> fill_received{false};  // Set by callback when FILLED/PARTIAL received
    std::atomic<bool> rejected{false};       // Set by callback when REJECTED/EXPIRED received
    char _pad1[params::tuning::CACHE_LINE - 2];  // Pad to cache line boundary

    // === WARM PATH: Order metadata ===
    char symbol[params::buffers::PAIR_STR_SIZE];           // Venue-format symbol
    char order_id[params::buffers::ORDER_ID_MAX_LENGTH];   // Client order ID (for matching fills)
    uint64_t order_id_hash{0}; // OPTIMIZATION: FNV-1a hash for O(1) lookup instead of strcmp
    int8_t side;               // +1 = BUY, -1 = SELL
    double planned_qty;        // Planned quantity (in base currency)
    double planned_price;      // Expected price
    double step_size;          // LOT_SIZE step

    // Fill result (updated by order_event_bus callback)
    double filled_qty;
    double avg_fill_price;
    double fee_paid;
    double rtt_ms;
    double slip_bps;
    int rc;                    // 0 = success, -1 = failed/rejected

    // Timing
    uint64_t submit_ns;
    uint64_t fill_ns;
};

// =============================================================================
// EXECUTION CONTEXT
// =============================================================================

struct TriangleSeqExecution {
    TriangleSeqState state;

    // Route identification
    uint64_t triangle_id;
    uint16_t route_id;
    int venue_id;
    int start_i;               // Start currency index (0-based)
    int mid_i;                 // Mid currency index
    int end_i;                 // End currency index

    // Currency names (for logging)
    char start_ccy[params::buffers::CURRENCY_SYMBOL_SIZE];
    char mid_ccy[params::buffers::CURRENCY_SYMBOL_SIZE];
    char end_ccy[params::buffers::CURRENCY_SYMBOL_SIZE];

    // Inverted flags (from result_t)
    int leg1_inv;
    int leg2_inv;
    int leg3_inv;

    // Expected quantities (cascaded calculation)
    double start_qty;          // Input to triangle (in start currency)
    double expected_mid_qty;   // Expected output from Leg1
    double expected_end_qty;   // Expected output from Leg2
    double expected_final_qty; // Expected output from Leg3 (should be > start_qty)
    double expected_edge_bps;  // Pre-trade edge estimate

    // Leg results
    TriangleSeqLegResult leg1;
    TriangleSeqLegResult leg2;
    TriangleSeqLegResult leg3;

    // Unwind tracking
    TriangleSeqLegResult unwind_leg;  // Exit order for unwind
    int failed_at_leg;                // 1, 2, or 3 - which leg triggered unwind
    double holding_qty;               // Current stuck inventory (MID or END)
    char holding_ccy[params::buffers::CURRENCY_SYMBOL_SIZE];  // Currency we're holding
    uint8_t unwind_retries;           // Unwind retry counter (max 3)
    uint64_t unwind_retry_at_ns;      // Timestamp for next retry attempt

    // Secondary unwind tracking (for partial fills with dual-currency exposure)
    double secondary_holding_qty;     // Secondary stuck inventory (from partial fill)
    char secondary_holding_ccy[params::buffers::CURRENCY_SYMBOL_SIZE];  // Secondary currency we're holding
    bool has_secondary_unwind;        // True if secondary unwind needed after primary

    // Pending order handle
    order_handle_t* pending_order;

    // Timing
    uint64_t signal_ts_ns;     // When signal was generated
    uint64_t start_ns;         // When execution started
    uint64_t complete_ns;      // When execution completed

    // Final PnL
    double realized_pnl;
    double realized_edge_bps;

    // Balance reservation tracking
    double reserved_balance;       // Amount reserved in start_ccy
    bool balance_reserved;         // True if we reserved balance (need to release on exit)

    // Error tracking
    const char* error_msg;
    int error_code;
};

// =============================================================================
// STATISTICS
// =============================================================================

struct TriangleSeqStats {
    uint64_t signals_received;      // Total signals from bridge
    uint64_t rejected_stale;        // Rejected due to staleness
    uint64_t rejected_edge;         // Rejected due to insufficient edge
    uint64_t rejected_balance;      // Rejected due to insufficient balance
    uint64_t rejected_slippage;     // Rejected due to Leg1 slippage exceeding threshold
    uint64_t rejected_busy;         // Rejected due to no free slots

    uint64_t leg1_submitted;        // Leg1 orders sent
    uint64_t leg1_filled;           // Leg1 filled
    uint64_t leg1_failed;           // Leg1 failed (timeout/reject)

    uint64_t leg2_submitted;
    uint64_t leg2_filled;
    uint64_t leg2_failed;

    uint64_t leg3_submitted;
    uint64_t leg3_filled;
    uint64_t leg3_failed;

    uint64_t full_success;          // All 3 legs completed
    uint64_t unwinds;               // Partial fill unwinds
    uint64_t unwind_failures;       // Failed unwinds

    double total_pnl;
    double best_trade_pnl;
    double worst_trade_pnl;

    // Latency stats (in microseconds)
    double avg_leg1_rtt_us;
    double avg_leg2_rtt_us;
    double avg_leg3_rtt_us;
    double avg_total_execution_us;
};

// =============================================================================
// COORDINATOR
// =============================================================================

// Use params::execution::TRIANGLE_MAX_CONCURRENT for consistency
constexpr int TRIANGLE_SEQ_MAX_CONCURRENT = params::execution::TRIANGLE_MAX_CONCURRENT;

// Forward declaration for risk context
struct risk_ctx;

struct TriangleSeqCoordinator {
    runtime_ctx* rt;
    engine_t* engine;
    risk_ctx* risk;  // Risk controller for circuit breaker integration
    TriangleSeqConfig cfg;

    // Venue info
    int venue_id;
    char start_ccy[params::buffers::CURRENCY_SYMBOL_SIZE];  // Venue-specific start currency (e.g., "USDT", "USDC", "USD")
    double fee_bps;
    double fee_mult;  // 1.0 - fee_bps/10000

    // Active executions
    TriangleSeqExecution executions[TRIANGLE_SEQ_MAX_CONCURRENT];
    int n_active;

    // Trading gate (fail-closed)
    bool trading_enabled;

    // Send function pointer (set by trading bot)
    // Signature matches order_send_ioc:
    //   venue_id, symbol, side, qty, price, client_order_id (output buffer)
    int (*send_order_fn)(int venue_id, const char* symbol, int8_t side,
                         double qty, double price, char* client_order_id_out);

    // Statistics
    TriangleSeqStats stats;
};

// =============================================================================
// PUBLIC API
// =============================================================================

/**
 * Initialize triangle sequential coordinator.
 * @param start_ccy  Venue-specific start currency (e.g., "USDT", "USDC", "USD")
 */
int triangle_seq_init(TriangleSeqCoordinator* c,
                      runtime_ctx* rt,
                      engine_t* engine,
                      int venue_id,
                      const char* start_ccy,
                      double fee_bps,
                      const TriangleSeqConfig* cfg);

/**
 * Cleanup coordinator resources.
 */
void triangle_seq_destroy(TriangleSeqCoordinator* c);

/**
 * Set order send function.
 * Signature matches order_send_ioc: venue_id, symbol, side, qty, price, client_order_id_out
 */
void triangle_seq_set_send_fn(TriangleSeqCoordinator* c,
                               int (*fn)(int, const char*, int8_t, double, double, char*));

/**
 * Set risk controller context for circuit breaker integration.
 * Must be called before trading is enabled.
 */
void triangle_seq_set_risk_ctx(TriangleSeqCoordinator* c, risk_ctx* risk);

/**
 * Enable/disable trading.
 */
void triangle_seq_set_trading_enabled(TriangleSeqCoordinator* c, bool enabled);
bool triangle_seq_is_trading_enabled(const TriangleSeqCoordinator* c);

/**
 * Check if coordinator can accept new executions.
 */
bool triangle_seq_can_accept(const TriangleSeqCoordinator* c);

/**
 * Submit triangle signal for sequential execution.
 *
 * @param c         Coordinator
 * @param r         Result from engine (contains route, edge, etc.)
 * @param start_qty Amount in start currency to trade
 * @return          Execution slot index (>=0), or -1 if rejected
 */
int triangle_seq_submit(TriangleSeqCoordinator* c,
                        const result_t* r,
                        double start_qty);

/**
 * Tick all active execution state machines.
 * Call this from main loop on every iteration.
 *
 * Handles:
 * - Checking for order fills
 * - Transitioning state machine
 * - Submitting next leg when previous fills
 * - Triggering unwind on failures
 *
 * @param c  Coordinator
 * @return   Number of state transitions
 */
size_t triangle_seq_step(TriangleSeqCoordinator* c);

/**
 * Get current statistics.
 */
TriangleSeqStats triangle_seq_get_stats(const TriangleSeqCoordinator* c);

/**
 * Reset statistics.
 */
void triangle_seq_reset_stats(TriangleSeqCoordinator* c);

/**
 * Handle order event from order_event_bus.
 * Call this from the order_bus callback to update fill status.
 *
 * Thread-safe: Uses atomic flags to communicate with main loop.
 *
 * @param c           Coordinator
 * @param order_id    Client order ID from event
 * @param event_type  0=FILLED, 1=PARTIAL, 2=REJECTED, 3=EXPIRED, 4=CANCELED
 * @param filled_qty  Cumulative filled quantity
 * @param avg_price   Average fill price
 * @param fee         Fee paid (if available)
 */
void triangle_seq_on_order_event(TriangleSeqCoordinator* c,
                                  const char* order_id,
                                  int event_type,
                                  double filled_qty,
                                  double avg_price,
                                  double fee);

/**
 * Get pointer to global coordinator (for use in order_bus callback).
 * Set via triangle_seq_set_global().
 */
TriangleSeqCoordinator* triangle_seq_get_global(void);

/**
 * Set global coordinator pointer (for order_bus callback access).
 */
void triangle_seq_set_global(TriangleSeqCoordinator* c);

#ifdef __cplusplus
}
#endif
