#pragma once
/**
 * pair_arb_depth_verifier.h - Depth Verification for Tick-Triggered Pair Arb
 *
 * This module bridges the hot-path PairArbCache signals with depth verification.
 *
 * Architecture:
 *   Hot path (18ns):    pair_arb_cache_on_tick() → queue signal
 *   Main loop (1-5us):  pair_arb_verify_step() → drain queue, verify depth, return results
 *
 * Usage:
 *   1. Initialize verifier with PairArbCache and venue stream callback
 *   2. Call pair_arb_verify_step() from main loop
 *   3. Process verified results (execute trades, log, etc.)
 */

#include "strategies/pair_arb/pair_strategy.h"
#include "pair_arb_planner.h"
#include "execution/depth_simulator.h"
#include "core/venue/venue_stream.h"
#include "adapters/common/ticks/tick_sizes.h"
#include "core/config/params.h"
#include <functional>

// =============================================================================
// CONFIGURATION
// =============================================================================

struct pair_arb_verifier_cfg {
    double min_spread_bps = params::risk::MIN_SPREAD_BPS;   // Minimum spread after depth simulation
    double min_fill_ratio = params::risk::MIN_FILL_RATIO;   // Minimum fill ratio (0.0-1.0)
    double quantity = params::risk::PAIR_DEFAULT_QTY; // Trade size in base currency
    size_t max_depth_levels = params::buffers::DEPTH_LEVELS_EXTENDED;  // Max order book levels to fetch

    // =========================================================================
    // PRE-FLIGHT THRESHOLDS (skip expensive math if depth too thin)
    // =========================================================================
    double min_depth_qty = params::risk::PAIR_DEPTH_MIN_QTY;       // Skip if best level < this (in base currency)
    double min_total_depth = params::risk::PAIR_DEPTH_MIN_TOTAL;   // Skip if sum(top 3 levels) < this

    // =========================================================================
    // EXPECTED PNL SCORING (prioritize by USD profit, not just bps margin)
    // =========================================================================
    bool use_expected_pnl = true;     // Score by min_depth * margin instead of margin alone

    // =========================================================================
    // BALANCE CONSTRAINT (filter out opportunities we can't execute)
    // =========================================================================
    bool check_balance = true;        // Verify balance before emitting signal
    double balance_buffer = params::risk::PAIR_DEPTH_BALANCE_BUFFER;  // 2% extra buffer (for slippage/fees)
};

// =============================================================================
// DEPTH VERIFIER
// =============================================================================

/**
 * Callback to get venue stream by venue_id.
 * Set by Run.cpp using find_venue_stream().
 */
typedef venue_stream_t* (*get_venue_stream_fn)(int venue_id, void* user);

struct PairArbDepthVerifier {
    PairArbCache* cache = nullptr;

    // Venue stream lookup (set by Run.cpp)
    get_venue_stream_fn get_venue_stream = nullptr;
    void* venue_user = nullptr;

    // Runtime context for currency name lookups (needed for balance check)
    const runtime_ctx* rt = nullptr;

    // Configuration
    pair_arb_verifier_cfg cfg{};

    // Per-venue fee lookup (venue_id → fee_bps)
    // Used to calculate accurate PnL after depth simulation
    double venue_fee_bps[PAIR_ARB_MAX_VENUES] = {};
};

// =============================================================================
// API
// =============================================================================

/**
 * Initialize the depth verifier.
 *
 * @param v The verifier to initialize
 * @param cache The PairArbCache to drain signals from
 * @param get_stream Callback to get venue stream by ID
 * @param user User data for the callback
 */
inline void pair_arb_verifier_init(PairArbDepthVerifier* v,
                                    PairArbCache* cache,
                                    get_venue_stream_fn get_stream,
                                    void* user,
                                    const runtime_ctx* rt = nullptr) {
    if (!v) return;
    v->cache = cache;
    v->get_venue_stream = get_stream;
    v->venue_user = user;
    v->rt = rt;  // For balance check currency lookups
}

/**
 * Set per-venue fee for accurate PnL calculation.
 */
inline void pair_arb_verifier_set_fee(PairArbDepthVerifier* v, int venue_id, double fee_bps) {
    if (!v || venue_id < 0 || venue_id >= PAIR_ARB_MAX_VENUES) return;
    v->venue_fee_bps[venue_id] = fee_bps;
}

/**
 * Process pending signals from PairArbCache queue.
 * For each signal:
 *   1. Fetch depth from buy and sell venues
 *   2. Run verify_pair_arb_depth() simulation
 *   3. Add to output if verified profitable
 *
 * @param v The depth verifier
 * @param out Output buffer for verified results
 * @param cap Maximum number of results
 * @return Number of verified opportunities
 */
size_t pair_arb_verify_step(PairArbDepthVerifier* v, pair_arb_result* out, size_t cap);

/**
 * Verify pair arbitrage opportunity through depth simulation (legacy API).
 *
 * Walks both order books to calculate true VWAP at target quantity.
 * Updates result with depth-verified prices and recalculated edge.
 *
 * @param result        In/out: pair_arb_result with initial values
 * @param buy_depth     Order book for buy venue (we walk asks)
 * @param sell_depth    Order book for sell venue (we walk bids)
 * @param min_spread_bps Minimum net spread after depth simulation
 * @param min_fill_ratio Minimum fill ratio (0.0-1.0)
 * @return 1 if verified profitable, 0 if rejected
 */
int verify_pair_arb_depth(pair_arb_result* result,
                           const depth_snapshot_t* buy_depth,
                           const depth_snapshot_t* sell_depth,
                           double min_spread_bps,
                           double min_fill_ratio);
