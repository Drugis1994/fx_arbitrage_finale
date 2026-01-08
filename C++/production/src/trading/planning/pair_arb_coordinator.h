#pragma once
/**
 * pair_arb_coordinator.h - Cross-Venue Pair Arbitrage Coordinator
 *
 * Manages execution of 2-leg cross-venue arbitrage:
 * - Buy on venue A (best ask)
 * - Sell on venue B (best bid)
 *
 * Key differences from triangle arb:
 * - Cross-venue: Two different venue_stream_t* instances
 * - Sequential execution: Leg1 fills before Leg2 to minimize stuck inventory
 * - Unwind: If Leg2 fails, market sell on buy_venue to recover
 */

#include <stdint.h>
#include <stdbool.h>
#include <atomic>
#include "config/params.h"
#include "core/utils/ticks.h"
#include "pair_arb_planner.h"
#include "runtime/runtime.h"
#include "venue/venue_stream.h"
#include "execution/order_executor.h"
#include "registry/instrument_registry.h"

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// CONFIGURATION
// =============================================================================

struct PairArbConfig {
    double min_edge_bps;           // Minimum edge after depth verification (default 3.0)
    double max_edge_bps;           // Reject suspiciously large edges (default 100.0)
    double max_slip_bps;           // Per-leg slippage limit (default 50.0)
    double max_notional_usd;       // Maximum trade size in USD (default 1000.0)
    double min_notional_usd;       // Minimum viable trade (default 10.0)
    uint64_t order_timeout_cycles;     // Per-order timeout (cycles after init)
    uint64_t max_exposure_cycles;      // Max time with one-sided position (cycles after init)
    double balance_buffer;         // Extra balance margin (default 0.01 = 1%)
    bool print_decisions;          // Log execution decisions
};

// Default configuration
inline PairArbConfig pair_arb_config_default() {
    return PairArbConfig{
        .min_edge_bps = params::risk::PAIR_MIN_EDGE_BPS,
        .max_edge_bps = params::risk::PAIR_MAX_EDGE_SANITY_BPS,
        .max_slip_bps = params::risk::PAIR_MAX_SLIP_BPS,
        .max_notional_usd = params::risk::PAIR_MAX_NOTIONAL_USD,
        .min_notional_usd = params::risk::MIN_ORDER_SIZE_USD,
        .order_timeout_cycles = ticks_ns_to_cycles(params::timing::ORDER_TIMEOUT_NS),
        .max_exposure_cycles = ticks_ns_to_cycles(params::timing::PAIR_MAX_EXPOSURE_NS),
        .balance_buffer = params::risk::MIN_BALANCE_BUFFER,
        .print_decisions = params::apps::PAIR_ARB_PRINT_DECISIONS
    };
}

// =============================================================================
// STATE MACHINE
// =============================================================================

enum class PairArbState {
    IDLE = 0,         // No active execution
    LEG1_PENDING,     // Buy order sent, waiting for fill
    LEG1_DONE,        // Buy filled, preparing sell
    LEG2_PENDING,     // Sell order sent, waiting for fill
    COMPLETE,         // Both legs filled successfully
    UNWIND,           // Leg1 filled but Leg2 failed - unwinding
    ABORT             // Aborted (no fills or cleanup done)
};

const char* pair_arb_state_name(PairArbState state);

// =============================================================================
// LEG RESULT
// =============================================================================

struct PairArbLegResult {
    char symbol[params::buffers::PAIR_STR_SIZE];  // Venue-format symbol
    const char* side;          // "buy" or "sell"
    double planned_qty;        // Planned quantity
    double planned_price;      // Expected price (from depth)
    double step_size;          // LOT_SIZE step

    // Fill result
    double fill_qty;
    double fill_price;
    double fee_paid;
    double rtt_ms;
    double slip_bps;
    int rc;                    // 0 = success

    // Balance tracking
    double reserved_amount;
    bool balance_reserved;
};

// =============================================================================
// EXECUTION CONTEXT
// =============================================================================

struct PairArbExecution {
    PairArbState state;

    // Opportunity data
    char pair[params::buffers::PAIR_STR_SIZE];  // Canonical pair (e.g., "BTC/USDT")
    int from_idx;               // Base currency index
    int to_idx;                 // Quote currency index
    int buy_venue_id;           // Venue for Leg1 (buy)
    int sell_venue_id;          // Venue for Leg2 (sell)

    // Venue streams
    venue_stream_t* buy_stream;
    venue_stream_t* sell_stream;

    // Execution parameters
    double planned_qty;         // Base currency quantity
    double buy_price;           // Expected buy price (from depth VWAP)
    double sell_price;          // Expected sell price (from depth VWAP)
    double expected_edge_bps;   // Pre-trade edge estimate
    double expected_pnl;        // Pre-trade PnL estimate

    // Pending order
    order_handle_t* pending_order;

    // Leg results
    PairArbLegResult leg1;      // Buy leg
    PairArbLegResult leg2;      // Sell leg

    // Timing
    uint64_t start_cycles;       // cycles
    uint64_t leg1_submit_cycles; // cycles
    uint64_t leg1_fill_cycles;   // cycles
    uint64_t leg2_submit_cycles; // cycles
    uint64_t leg2_fill_cycles;   // cycles

    // Final PnL
    double realized_pnl;

    // Error tracking
    const char* error_msg;
    int error_code;
};

// =============================================================================
// STATISTICS
// =============================================================================

struct PairArbStats {
    uint64_t total_attempts;        // Total submissions
    uint64_t rejected;              // Rejected before execution
    uint64_t leg1_fills;            // Leg1 filled
    uint64_t leg1_failures;         // Leg1 failed (no fill)
    uint64_t leg2_fills;            // Leg2 filled (full success)
    uint64_t leg2_failures;         // Leg2 failed (stuck inventory)
    uint64_t unwinds;               // Successful unwinds
    uint64_t unwind_failures;       // Failed unwinds (manual intervention needed)
    double total_pnl;               // Cumulative PnL
    double best_trade_pnl;          // Best single trade
    double worst_trade_pnl;         // Worst single trade
};

// =============================================================================
// COORDINATOR
// =============================================================================

// Use params constant for max concurrent executions
constexpr int PAIR_ARB_MAX_CONCURRENT = params::buffers::PAIR_ARB_MAX_CONCURRENT;

struct PairArbCoordinator {
    runtime_ctx* rt;
    instrument_registry* ireg;
    PairArbConfig cfg;

    // Venue lookup (uses params::buffers::PAIR_ARB_MAX_VENUES)
    venue_stream_t* venue_streams[params::buffers::PAIR_ARB_MAX_VENUES];
    double venue_fee_bps[params::buffers::PAIR_ARB_MAX_VENUES];
    bool venue_enabled[params::buffers::PAIR_ARB_MAX_VENUES];
    int n_venues;

    // Active executions
    PairArbExecution executions[PAIR_ARB_MAX_CONCURRENT];
    int n_active;

    // Trading gate (fail-closed)
    bool trading_enabled;

    // Statistics
    PairArbStats stats;
};

// =============================================================================
// PUBLIC API
// =============================================================================

/**
 * Initialize pair arb coordinator.
 *
 * @param c      Coordinator to initialize
 * @param rt     Runtime context (for currency lookups)
 * @param ireg   Instrument registry (for symbol mapping)
 * @param cfg    Configuration (NULL for defaults)
 * @return       0 on success, -1 on failure
 */
int pair_arb_coordinator_init(PairArbCoordinator* c,
                               runtime_ctx* rt,
                               instrument_registry* ireg,
                               const PairArbConfig* cfg);

/**
 * Cleanup coordinator resources.
 */
void pair_arb_coordinator_destroy(PairArbCoordinator* c);

/**
 * Register a venue for pair arb execution.
 *
 * @param c         Coordinator
 * @param venue_id  Venue ID (0-15)
 * @param stream    Venue stream for order execution
 * @param fee_bps   Taker fee in basis points
 */
void pair_arb_coordinator_add_venue(PairArbCoordinator* c,
                                     int venue_id,
                                     venue_stream_t* stream,
                                     double fee_bps);

/**
 * Enable/disable trading (fail-closed gate).
 */
void pair_arb_coordinator_set_trading_enabled(PairArbCoordinator* c, bool enabled);
bool pair_arb_coordinator_is_trading_enabled(const PairArbCoordinator* c);

/**
 * Check if coordinator can accept new executions.
 *
 * @return true if at least one execution slot is free
 */
bool pair_arb_coordinator_can_accept(const PairArbCoordinator* c);

/**
 * Submit verified opportunity for execution.
 *
 * Pre-conditions:
 * - trading_enabled must be true
 * - At least one execution slot must be free
 * - Both venues must be registered
 * - Balance must be available for Leg1
 *
 * @param c    Coordinator
 * @param opp  Depth-verified pair arb result
 * @return     Execution slot index (>=0), or -1 if rejected
 */
int pair_arb_coordinator_submit(PairArbCoordinator* c, const pair_arb_result* opp);

/**
 * Tick all active execution state machines.
 * Call this from main loop on every iteration.
 *
 * @param c  Coordinator
 * @return   Number of state transitions
 */
size_t pair_arb_coordinator_step(PairArbCoordinator* c);

/**
 * Get execution context for monitoring.
 *
 * @param c    Coordinator
 * @param idx  Execution slot index
 * @return     Execution context (NULL if invalid index)
 */
const PairArbExecution* pair_arb_coordinator_get_execution(const PairArbCoordinator* c, int idx);

/**
 * Get current statistics.
 */
PairArbStats pair_arb_coordinator_get_stats(const PairArbCoordinator* c);

#ifdef __cplusplus
}
#endif
