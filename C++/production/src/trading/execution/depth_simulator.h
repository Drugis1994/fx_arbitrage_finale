// trading/depth_simulator.h - Depth simulation for order book impact analysis
#pragma once

#include <stdint.h>
#include <stddef.h>
#include <stdbool.h>
#include "core/config/params.h"

#ifdef __cplusplus
extern "C" {
#endif

// ============================================================================
// DEPTH SNAPSHOT TYPES
// ============================================================================

typedef struct depth_level_t {
    double price;
    double quantity;
} depth_level_t;

typedef struct depth_snapshot_t {
    int venue_id;
    char pair[params::buffers::PAIR_STR_SIZE];
    uint64_t ts_cycles; // local monotonic timestamp (cycles)
    uint64_t sequence;

    depth_level_t *bids;
    size_t n_bids;
    size_t max_bids;

    depth_level_t *asks;
    size_t n_asks;
    size_t max_asks;

    int ready;
} depth_snapshot_t;

typedef struct {
    double max_start_qty;
    double final_qty;
    double realized_pnl;
    double realized_edge_bps;
    double vwap_leg1;
    double vwap_leg2;
    double vwap_leg3;
    int limiting_leg;
} depth_result_t;

// ============================================================================
// DEPTH SNAPSHOT UTILITIES
// ============================================================================

depth_snapshot_t *depth_snapshot_create(size_t max_levels);
void depth_snapshot_free(depth_snapshot_t *snap);

// ============================================================================
// DEPTH SIMULATION
// ============================================================================

// Simulate triangle execution through full order book depth.
// inverted flags (from result_t) determine which side of the book to use:
//   leg1/leg2 (ask-legs): inverted=0 -> asks, inverted=1 -> bids
//   leg3 (bid-leg):       inverted=0 -> bids, inverted=1 -> asks
// step_leg1/2/3: LOT_SIZE step for per-leg quantization (0 = no quantization)
// Quantization ensures simulation matches actual execution rounding.
int depth_simulate_route(
    int start_idx, int mid_idx, int end_idx,
    double start_qty,
    const depth_snapshot_t *snap_leg1,
    const depth_snapshot_t *snap_leg2,
    const depth_snapshot_t *snap_leg3,
    int leg1_inverted, int leg2_inverted, int leg3_inverted,
    double fee_bps_leg1, double fee_bps_leg2, double fee_bps_leg3,
    double step_leg1, double step_leg2, double step_leg3,
    depth_result_t *out);

// Find trade size that maximizes realized PnL using O(L1+L2+L3) incremental walk.
// Walks all three legs forward, cascading quantities, tracking peak cumulative PnL.
// Supports per-leg fees and LOT_SIZE rounding.
// Returns: optimal start_qty (0 if no profitable size found)
// out_result: filled with simulation at optimal size (VWAPs, PnL, limiting_leg)
double depth_find_max_pnl_incremental(
    const depth_snapshot_t *snap_leg1,
    const depth_snapshot_t *snap_leg2,
    const depth_snapshot_t *snap_leg3,
    int leg1_inverted, int leg2_inverted, int leg3_inverted,
    double fee_bps_leg1, double fee_bps_leg2, double fee_bps_leg3,
    double min_start_qty,     // lower bound (e.g., min order size)
    double step_leg1, double step_leg2, double step_leg3,
    depth_result_t *out_result);

// Legacy wrapper - delegates to depth_find_max_pnl_incremental
// Kept for backward compatibility; prefer using depth_find_max_pnl_incremental directly
double depth_find_max_size(
    const depth_snapshot_t *snap_leg1,
    const depth_snapshot_t *snap_leg2,
    const depth_snapshot_t *snap_leg3,
    int leg1_inverted, int leg2_inverted, int leg3_inverted,
    double fee_bps,
    double min_edge_bps,      // ignored - new algo optimizes for max PnL
    double max_start_qty,     // ignored - new algo finds natural optimal size
    double min_start_qty,     // lower bound (e.g., min order size)
    double step_leg1, double step_leg2, double step_leg3,
    depth_result_t *out_result);

// ============================================================================
// EXIT PATH TYPES
// ============================================================================

// Simulate single-leg exit (SELL holding for target currency)
// Returns quote_received after fees
double depth_simulate_single_leg_exit(
    const depth_snapshot_t *snap,  // orderbook for this pair
    double holding_qty,            // amount we're holding (in base currency)
    double fee_bps,                // fee to apply
    double *out_vwap);

// Simulate two-leg exit (holding -> intermediate -> target)
// Leg 1: BUY intermediate with holding (walk asks)
// Leg 2: SELL intermediate for target (walk bids)
double depth_simulate_two_leg_exit(
    const depth_snapshot_t *snap_leg1,  // orderbook: holding/intermediate (need asks)
    const depth_snapshot_t *snap_leg2,  // orderbook: intermediate/target (need bids)
    double holding_qty,                  // amount we're holding
    double fee_bps);

#ifdef __cplusplus
}
#endif
