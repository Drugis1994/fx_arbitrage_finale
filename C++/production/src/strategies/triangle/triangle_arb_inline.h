#pragma once
/**
 * triangle_arb_inline.h - T3 Optimized Triangle Arbitrage Depth Verification
 *
 * Zero-switch architecture for triangular routes:
 *   T2: FlatOrderbook read (~10ns x 3 legs = 30ns)
 *   T3: Cascaded depth verification (~30ns)
 *   T4: Edge verification (~5ns)
 *
 * Total inline latency: ~65ns (vs ~10-100μs using get_depth_snapshot)
 *
 * Performance target: tick-to-verified-signal in ~100ns
 */

#include <cstring>
#include <algorithm>
#include "trading/planning/flat_orderbook.h"
#include "adapters/common/adapter_state.h"
#include "core/venue/venue_stream.h"
#include "core/venue/instrument_id_cache.h"  // T3: O(1) instrument_id lookup
#include "core/engine/results.h"
#include "core/utils/units.h"
#include "config/params.h"

namespace strategies::triangle {

// =============================================================================
// INLINE VERIFICATION CONFIG
// =============================================================================

struct TriangleInlineConfig {
    double min_edge_bps{params::risk::TRI_MIN_EDGE_BPS};   // Minimum net edge after depth + fees
    double min_qty{params::risk::TRI_MIN_NOTIONAL_USD};    // Minimum notional in start currency
    double max_qty{params::risk::RISK_MAX_NOTIONAL_PER_LEG}; // Maximum notional
    bool check_balance{false};       // Balance check (disabled by default for speed)
};

// =============================================================================
// VERIFIED TRIANGLE RESULT
// =============================================================================

struct VerifiedTriangleSignal {
    // Route identification
    int start_i, mid_i, end_i;       // Currency indices (0-based)
    int venue_id;                     // Single venue for intra-venue triangle
    int route_id;                     // Engine route ID

    // Leg flags (0=BUY/walk asks, 1=SELL/walk bids)
    int leg1_inverted;
    int leg2_inverted;
    int leg3_inverted;

    // Depth-verified values
    double optimal_qty;               // Start quantity in start_ccy
    double final_qty;                 // Expected final quantity
    double net_edge_bps;              // Edge after fees and slippage
    double pnl;                       // Expected profit

    // VWAPs for each leg
    double vwap_leg1;
    double vwap_leg2;
    double vwap_leg3;

    // Fee info
    double fee_bps;

    // Timestamps
    uint64_t tick_ts_ns;
    uint64_t verify_ts_ns;

    // Status
    bool verified;
    int limiting_leg;                 // Which leg limited the size (0=none, 1/2/3)
};

// =============================================================================
// INLINE VENUE CONTEXT (set during initialization)
// =============================================================================

struct TriangleInlineVenueContext {
    static constexpr int MAX_VENUES = params::buffers::MAX_VENUES;

    venue_stream_t* streams[MAX_VENUES]{};
    double fee_bps[MAX_VENUES]{};

    void set_stream(int venue_id, venue_stream_t* stream) {
        if (venue_id >= 0 && venue_id < MAX_VENUES) {
            streams[venue_id] = stream;
        }
    }

    void set_fee(int venue_id, double fee) {
        if (venue_id >= 0 && venue_id < MAX_VENUES) {
            fee_bps[venue_id] = fee;
        }
    }
};

// Global inline venue context (set once at startup)
inline TriangleInlineVenueContext g_triangle_inline_ctx;

// =============================================================================
// CASCADED DEPTH WALK (Core Algorithm) - O(log L) via Binary Search
// =============================================================================

/**
 * Binary search to find first index where arr[i] >= target.
 * Returns n if target > arr[n-1].
 */
[[gnu::hot, gnu::always_inline]]
inline uint32_t binary_search_cumulative(
    const double* arr, uint32_t n, double target) noexcept
{
    uint32_t lo = 0, hi = n;
    while (lo < hi) {
        uint32_t mid = lo + (hi - lo) / 2;
        if (arr[mid] < target) {
            lo = mid + 1;
        } else {
            hi = mid;
        }
    }
    return lo;
}

/**
 * Walk through a single leg of the orderbook, consuming up to input_qty.
 * O(log L) via binary search on pre-computed cumulative arrays.
 *
 * Returns: output quantity after walking depth
 * Updates: vwap_out with volume-weighted average price
 *
 * @param book        FlatOrderbook to walk (asks if buying, bids if selling)
 * @param input_qty   Quantity to consume (in base currency for asks, quote for bids)
 * @param inverted    0=walk asks (BUY), 1=walk bids (SELL)
 * @param fee_mult    Fee multiplier (1.0 - fee_bps/10000)
 * @param vwap_out    Output VWAP
 * @return Output quantity (0 if insufficient depth)
 */
[[gnu::hot, gnu::always_inline]]
inline double walk_leg_fast(
    const flat_ob::FlatOrderbook& book,
    double input_qty,
    int inverted,
    double fee_mult,
    double* vwap_out) noexcept
{
    if (book.n_levels == 0 || input_qty <= 0.0) {
        *vwap_out = 0.0;
        return 0.0;
    }

    const uint32_t n = book.n_levels;

    if (inverted == 0) {
        // =====================================================================
        // BUY: input is quote currency, output is base
        // Search cum_cost[] to find level where we've spent input_qty quote
        // =====================================================================

        // Check if we have enough depth
        if (input_qty > book.total_cost) {
            // Use all available depth
            *vwap_out = book.total_cost / book.total_qty;  // VWAP = total_cost / total_base
            return book.total_qty * fee_mult;
        }

        // Binary search: find first level where cum_cost[i] >= input_qty
        uint32_t lvl = binary_search_cumulative(book.cum_cost, n, input_qty);

        double prev_cost = (lvl > 0) ? book.cum_cost[lvl - 1] : 0.0;
        double prev_qty = (lvl > 0) ? book.cum_qty[lvl - 1] : 0.0;

        if (lvl >= n) {
            // Shouldn't happen if input_qty <= total_cost, but handle gracefully
            *vwap_out = book.total_cost / book.total_qty;
            return book.total_qty * fee_mult;
        }

        // Interpolate partial level
        double remaining_quote = input_qty - prev_cost;
        double price = book.prices[lvl];
        double partial_base = (price > 0.0) ? remaining_quote / price : 0.0;

        double total_base = prev_qty + partial_base;
        double total_cost = input_qty;  // We spent exactly input_qty quote

        *vwap_out = (total_base > 0.0) ? total_cost / total_base : 0.0;
        return total_base * fee_mult;

    } else {
        // =====================================================================
        // SELL: input is base currency, output is quote
        // Search cum_qty[] to find level where we've sold input_qty base
        // =====================================================================

        // Check if we have enough depth
        if (input_qty > book.total_qty) {
            // Use all available depth
            *vwap_out = book.total_cost / book.total_qty;  // VWAP = total_quote / total_base
            return book.total_cost * fee_mult;
        }

        // Binary search: find first level where cum_qty[i] >= input_qty
        uint32_t lvl = binary_search_cumulative(book.cum_qty, n, input_qty);

        double prev_qty = (lvl > 0) ? book.cum_qty[lvl - 1] : 0.0;
        double prev_cost = (lvl > 0) ? book.cum_cost[lvl - 1] : 0.0;

        if (lvl >= n) {
            // Shouldn't happen if input_qty <= total_qty, but handle gracefully
            *vwap_out = book.total_cost / book.total_qty;
            return book.total_cost * fee_mult;
        }

        // Interpolate partial level
        double remaining_base = input_qty - prev_qty;
        double price = book.prices[lvl];
        double partial_quote = remaining_base * price;

        double total_quote = prev_cost + partial_quote;
        double total_base = input_qty;  // We sold exactly input_qty base

        *vwap_out = (total_base > 0.0) ? total_quote / total_base : 0.0;
        return total_quote * fee_mult;
    }
}

// =============================================================================
// FORWARD DECLARATIONS
// =============================================================================

// Forward declaration for triangle_verify_inline
[[gnu::hot]]
inline int triangle_verify_with_books(
    const flat_ob::FlatOrderbook& asks1, const flat_ob::FlatOrderbook& bids1,
    const flat_ob::FlatOrderbook& asks2, const flat_ob::FlatOrderbook& bids2,
    const flat_ob::FlatOrderbook& asks3, const flat_ob::FlatOrderbook& bids3,
    int leg1_inv, int leg2_inv, int leg3_inv,
    double fee_bps,
    const TriangleInlineConfig& cfg,
    VerifiedTriangleSignal* out) noexcept;

// =============================================================================
// T3 TRIANGLE VERIFICATION (Main Entry Point)
// =============================================================================

/**
 * Verify triangle arbitrage opportunity using T3 fast path.
 *
 * Uses instrument_id cache + pre-computed FlatOrderbooks for O(1) access.
 * Cascades quantities through 3 legs with proper fee application.
 *
 * @param result        Engine result_t with route info and inverted flags
 * @param venue_stream  Venue stream for depth access
 * @param start_i       Start currency index (0-based)
 * @param mid_i         Mid currency index (0-based)
 * @param end_i         End currency index (0-based)
 * @param cfg           Verification configuration
 * @param out           Output verified signal
 * @return 1 if verified profitable, 0 if rejected
 */
[[gnu::hot]]
inline int triangle_verify_inline(
    const result_t* __restrict result,
    venue_stream_t* __restrict venue_stream,
    int start_i, int mid_i, int end_i,
    const TriangleInlineConfig& cfg,
    VerifiedTriangleSignal* out) noexcept
{
    if (!result || !venue_stream || !out) [[unlikely]]
        return 0;

    // Get adapter state for fast book access
    if (!venue_stream->get_adapter_state) [[unlikely]]
        return 0;

    auto* state = static_cast<adapter::CommonState*>(
        venue_stream->get_adapter_state(venue_stream));
    if (!state) [[unlikely]]
        return 0;

    // Get venue fee
    int venue_id = result->leg1_venue_id;
    double fee_bps = g_triangle_inline_ctx.fee_bps[venue_id];

    // Extract inverted flags
    int leg1_inv = result_leg1_inverted(result);
    int leg2_inv = result_leg2_inverted(result);
    int leg3_inv = result_leg3_inverted(result);

    // ==========================================================================
    // T2: Lookup instrument_ids from global cache (~5ns per lookup)
    // ==========================================================================
    // Cache stores (base_i, quote_i) from quote callbacks.
    // Try both orientations since we don't know which was quoted.

    int32_t id1 = venue::instrument_id_cache_lookup(venue_id, mid_i, start_i);
    if (id1 < 0) id1 = venue::instrument_id_cache_lookup(venue_id, start_i, mid_i);

    int32_t id2 = venue::instrument_id_cache_lookup(venue_id, end_i, mid_i);
    if (id2 < 0) id2 = venue::instrument_id_cache_lookup(venue_id, mid_i, end_i);

    int32_t id3 = venue::instrument_id_cache_lookup(venue_id, end_i, start_i);
    if (id3 < 0) id3 = venue::instrument_id_cache_lookup(venue_id, start_i, end_i);

    if (id1 < 0 || id2 < 0 || id3 < 0) [[unlikely]]
        return 0;  // Cache miss - fall back to slow path

    // ==========================================================================
    // T2: Read only required flat side for each leg (~10ns each)
    // ==========================================================================
    flat_ob::FlatOrderbook asks1, bids1;
    flat_ob::FlatOrderbook asks2, bids2;
    flat_ob::FlatOrderbook asks3, bids3;

    bool ok1 = leg1_inv ? state->get_flat_bids_fast(id1, bids1)
                        : state->get_flat_asks_fast(id1, asks1);
    bool ok2 = leg2_inv ? state->get_flat_bids_fast(id2, bids2)
                        : state->get_flat_asks_fast(id2, asks2);
    bool ok3 = leg3_inv ? state->get_flat_bids_fast(id3, bids3)
                        : state->get_flat_asks_fast(id3, asks3);

    if (!ok1 || !ok2 || !ok3) [[unlikely]]
        return 0;  // Book not available

    // ==========================================================================
    // T3: Cascaded Depth Verification (~30ns)
    // ==========================================================================
    return triangle_verify_with_books(
        asks1, bids1, asks2, bids2, asks3, bids3,
        leg1_inv, leg2_inv, leg3_inv,
        fee_bps, cfg, out);
}

/**
 * Verify triangle with pre-loaded FlatOrderbooks.
 * This is the core T3 algorithm called after books are obtained.
 *
 * @param asks1, bids1   FlatOrderbooks for leg 1 pair
 * @param asks2, bids2   FlatOrderbooks for leg 2 pair
 * @param asks3, bids3   FlatOrderbooks for leg 3 pair
 * @param leg1_inv       Leg 1 inverted flag
 * @param leg2_inv       Leg 2 inverted flag
 * @param leg3_inv       Leg 3 inverted flag
 * @param fee_bps        Fee in basis points (same for all legs, single venue)
 * @param cfg            Verification config
 * @param out            Output result
 * @return 1 if profitable, 0 if rejected
 */
[[gnu::hot]]
inline int triangle_verify_with_books(
    const flat_ob::FlatOrderbook& asks1, const flat_ob::FlatOrderbook& bids1,
    const flat_ob::FlatOrderbook& asks2, const flat_ob::FlatOrderbook& bids2,
    const flat_ob::FlatOrderbook& asks3, const flat_ob::FlatOrderbook& bids3,
    int leg1_inv, int leg2_inv, int leg3_inv,
    double fee_bps,
    const TriangleInlineConfig& cfg,
    VerifiedTriangleSignal* out) noexcept
{
    if (!out) return 0;

    out->verified = false;

    double fee_mult = 1.0 - fee_bps / BPS_SCALE;

    // Select which book to use for each leg based on inverted flag
    // inverted=0 (BUY): walk asks
    // inverted=1 (SELL): walk bids
    const flat_ob::FlatOrderbook& book1 = leg1_inv ? bids1 : asks1;
    const flat_ob::FlatOrderbook& book2 = leg2_inv ? bids2 : asks2;
    const flat_ob::FlatOrderbook& book3 = leg3_inv ? bids3 : asks3;

    // Check books are valid
    if (book1.n_levels == 0 || book2.n_levels == 0 || book3.n_levels == 0) {
        return 0;
    }

    // ==========================================================================
    // T3: Cascaded Depth Walk (~30ns)
    // ==========================================================================

    // Find optimal start quantity by iterating through L1 depth
    double best_start_qty = 0.0;
    double best_final_qty = 0.0;
    double best_edge_bps = params::risk::WORST_EDGE_SENTINEL;
    double best_vwap1 = 0.0, best_vwap2 = 0.0, best_vwap3 = 0.0;
    int best_limiting_leg = 0;

    // Iterate through quantity levels
    // Use cumulative quantities from leg1 as checkpoints
    for (uint32_t i = 0; i < book1.n_levels; ++i) {
        double start_qty;

        // Calculate start_qty based on leg1's cumulative depth
        if (leg1_inv == 0) {
            // BUY on leg1: start_qty is quote currency (what we spend)
            start_qty = book1.cum_cost[i];  // Total quote spent at level i
        } else {
            // SELL on leg1: start_qty is base currency (what we have)
            start_qty = book1.cum_qty[i];
        }

        if (start_qty < cfg.min_qty) continue;
        if (start_qty > cfg.max_qty) break;

        // Walk leg 1
        double vwap1 = 0.0;
        double mid_qty = walk_leg_fast(book1, start_qty, leg1_inv, fee_mult, &vwap1);
        if (mid_qty <= 0.0) break;

        // Walk leg 2
        double vwap2 = 0.0;
        double end_qty = walk_leg_fast(book2, mid_qty, leg2_inv, fee_mult, &vwap2);
        if (end_qty <= 0.0) {
            best_limiting_leg = 2;
            break;
        }

        // Walk leg 3
        double vwap3 = 0.0;
        double final_qty = walk_leg_fast(book3, end_qty, leg3_inv, fee_mult, &vwap3);
        if (final_qty <= 0.0) {
            best_limiting_leg = 3;
            break;
        }

        // Calculate edge
        double edge_bps = ((final_qty / start_qty) - 1.0) * BPS_SCALE;

        // Track best edge (even if below min_edge_bps)
        if (edge_bps > best_edge_bps) {
            best_start_qty = start_qty;
            best_final_qty = final_qty;
            best_edge_bps = edge_bps;
            best_vwap1 = vwap1;
            best_vwap2 = vwap2;
            best_vwap3 = vwap3;
            best_limiting_leg = 0;
        }
        if (edge_bps < cfg.min_edge_bps && best_start_qty > 0.0 &&
            best_edge_bps >= cfg.min_edge_bps) {
            // Edge fell below threshold after finding a qualifying edge.
            break;
        }
    }

    // ==========================================================================
    // T4: Edge Verification (~5ns)
    // ==========================================================================

    const bool verified = (best_start_qty >= cfg.min_qty) &&
                          (best_edge_bps >= cfg.min_edge_bps);

    // ==========================================================================
    // Build Verified Signal
    // ==========================================================================

    out->optimal_qty = best_start_qty;
    out->final_qty = best_final_qty;
    out->net_edge_bps = best_edge_bps;
    out->pnl = best_final_qty - best_start_qty;
    out->vwap_leg1 = best_vwap1;
    out->vwap_leg2 = best_vwap2;
    out->vwap_leg3 = best_vwap3;
    out->fee_bps = fee_bps;
    out->limiting_leg = best_limiting_leg;
    out->verified = verified;

    return verified ? 1 : 0;
}

// =============================================================================
// QUICK L3 CHECK (Ultra-fast screening)
// =============================================================================

/**
 * Ultra-fast L3 check using only top 3 levels.
 * Use for initial screening before full depth verification.
 * Target: ~20ns
 *
 * @return Estimated edge in bps (negative = not profitable at L3)
 */
[[gnu::hot, gnu::always_inline]]
inline double triangle_check_l3(
    const flat_ob::FlatOrderbook& book1,
    const flat_ob::FlatOrderbook& book2,
    const flat_ob::FlatOrderbook& book3,
    int leg1_inv, int leg2_inv, int leg3_inv,
    double fee_mult) noexcept
{
    const size_t L3 = params::strategies::triangle::L3_LEVEL_INDEX;  // Index 2 = level 3

    if (book1.n_levels < params::strategies::triangle::L3_MAX_LEVELS
        || book2.n_levels < params::strategies::triangle::L3_MAX_LEVELS
        || book3.n_levels < params::strategies::triangle::L3_MAX_LEVELS) {
        return params::risk::WORST_EDGE_SENTINEL;
    }

    // Use L3 VWAPs
    double vwap1 = book1.vwap_at_level(L3);
    double vwap2 = book2.vwap_at_level(L3);
    double vwap3 = book3.vwap_at_level(L3);

    if (vwap1 <= 0.0 || vwap2 <= 0.0 || vwap3 <= 0.0) {
        return params::risk::WORST_EDGE_SENTINEL;
    }

    // Calculate cascade (simplified, assumes standard direction)
    // Actual calculation depends on inverted flags
    double mult = 1.0;

    // Leg 1: start -> mid
    mult *= (leg1_inv ? vwap1 : (1.0 / vwap1)) * fee_mult;

    // Leg 2: mid -> end
    mult *= (leg2_inv ? vwap2 : (1.0 / vwap2)) * fee_mult;

    // Leg 3: end -> start
    mult *= (leg3_inv ? (1.0 / vwap3) : vwap3) * fee_mult;

    return (mult - 1.0) * BPS_SCALE;
}

/**
 * L3 Triangle Verification - Full result but limited to top 3 levels.
 *
 * Use this when L3 depth is sufficient for the trade size. Returns full
 * VerifiedTriangleSignal, enabling direct execution without full depth walk.
 *
 * Target: ~15-20ns (vs ~30ns for full depth walk)
 *
 * @return 1 if L3 is profitable and has sufficient qty, 0 otherwise
 */
[[gnu::hot, gnu::always_inline]]
inline int triangle_verify_l3(
    const flat_ob::FlatOrderbook& book1,
    const flat_ob::FlatOrderbook& book2,
    const flat_ob::FlatOrderbook& book3,
    int leg1_inv, int leg2_inv, int leg3_inv,
    double fee_bps,
    const TriangleInlineConfig& cfg,
    VerifiedTriangleSignal* out) noexcept
{
    if (!out) return 0;

    out->verified = false;

    // Check books have at least 1 level
    if (book1.n_levels == 0 || book2.n_levels == 0 || book3.n_levels == 0) {
        return 0;
    }

    double fee_mult = 1.0 - fee_bps / BPS_SCALE;

    // Limit iteration to L3 levels only
    const uint32_t max_levels = std::min(book1.n_levels, params::strategies::triangle::L3_MAX_LEVELS);

    double best_start_qty = 0.0;
    double best_final_qty = 0.0;
    double best_edge_bps = params::risk::WORST_EDGE_SENTINEL;
    double best_vwap1 = 0.0, best_vwap2 = 0.0, best_vwap3 = 0.0;
    int best_limiting_leg = 0;

    // Iterate through L3 quantity levels only
    for (uint32_t i = 0; i < max_levels; ++i) {
        double start_qty;

        // Calculate start_qty based on leg1's cumulative depth
        if (leg1_inv == 0) {
            start_qty = book1.cum_cost[i];
        } else {
            start_qty = book1.cum_qty[i];
        }

        if (start_qty < cfg.min_qty) continue;
        if (start_qty > cfg.max_qty) break;

        // Walk leg 1 (limited by L3 depth in book1)
        double vwap1 = 0.0;
        double mid_qty = walk_leg_fast(book1, start_qty, leg1_inv, fee_mult, &vwap1);
        if (mid_qty <= 0.0) break;

        // Walk leg 2
        double vwap2 = 0.0;
        double end_qty = walk_leg_fast(book2, mid_qty, leg2_inv, fee_mult, &vwap2);
        if (end_qty <= 0.0) {
            best_limiting_leg = 2;
            break;
        }

        // Walk leg 3
        double vwap3 = 0.0;
        double final_qty = walk_leg_fast(book3, end_qty, leg3_inv, fee_mult, &vwap3);
        if (final_qty <= 0.0) {
            best_limiting_leg = 3;
            break;
        }

        // Calculate edge
        double edge_bps = ((final_qty / start_qty) - 1.0) * BPS_SCALE;

        if (edge_bps > best_edge_bps) {
            best_start_qty = start_qty;
            best_final_qty = final_qty;
            best_edge_bps = edge_bps;
            best_vwap1 = vwap1;
            best_vwap2 = vwap2;
            best_vwap3 = vwap3;
            best_limiting_leg = 0;
        }

        // Early exit if edge dropped below threshold after finding good edge
        if (edge_bps < cfg.min_edge_bps && best_start_qty > 0.0 &&
            best_edge_bps >= cfg.min_edge_bps) {
            break;
        }
    }

    // Build verified signal
    const bool verified = (best_start_qty >= cfg.min_qty) &&
                          (best_edge_bps >= cfg.min_edge_bps);

    out->optimal_qty = best_start_qty;
    out->final_qty = best_final_qty;
    out->net_edge_bps = best_edge_bps;
    out->pnl = best_final_qty - best_start_qty;
    out->vwap_leg1 = best_vwap1;
    out->vwap_leg2 = best_vwap2;
    out->vwap_leg3 = best_vwap3;
    out->fee_bps = fee_bps;
    out->limiting_leg = best_limiting_leg;
    out->verified = verified;

    return verified ? 1 : 0;
}

// =============================================================================
// STATISTICS
// =============================================================================

struct TriangleInlineStats {
    std::atomic<uint64_t> verified{0};
    std::atomic<uint64_t> rejected_depth{0};
    std::atomic<uint64_t> rejected_edge{0};
    std::atomic<uint64_t> latency_sum_ns{0};
    std::atomic<uint64_t> latency_count{0};
};

inline TriangleInlineStats g_triangle_inline_stats;

}  // namespace strategies::triangle
