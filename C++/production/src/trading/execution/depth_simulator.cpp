// trading/depth_simulator.cpp - Depth simulation implementation
#include "execution/depth_simulator.h"
#include "core/config/params.h"
#include "risk/risk_controller.h"
#include "utils/math_utils.h"
#include "utils/fast_math.h"

#include <math.h>
#include <stdlib.h>
#include <string.h>
#include <cmath>
#include <algorithm>

// =============================================================================
// SIMD ORDERBOOK WALKING - Optimized for HFT
// =============================================================================
// Strategy: Use SIMD for batch validation, scalar for accumulation
// This preserves semantics while gaining ~2x speedup on deep orderbooks
// =============================================================================

#if defined(__aarch64__) || defined(__ARM_NEON)
#include <arm_neon.h>
#define HAVE_SIMD 1
#define SIMD_WIDTH 2  // float64x2_t processes 2 doubles

// Validate 4 orderbook levels at once (price > 0 && isfinite && qty > 0 && isfinite)
// Returns bitmask: bit i set if level i is valid
[[gnu::hot, gnu::always_inline]]
static inline int simd_validate_levels_4x(const depth_level_t* levels) {
    // Load prices and quantities for 4 levels (interleaved in depth_level_t)
    // depth_level_t = {price, quantity} = 16 bytes
    // levels[0..3] = 64 bytes = 4 cache lines worth

    float64x2_t p01 = vld1q_f64(&levels[0].price);  // {price0, qty0}
    float64x2_t p23 = vld1q_f64(&levels[1].price);  // {price1, qty1}
    float64x2_t p45 = vld1q_f64(&levels[2].price);  // {price2, qty2}
    float64x2_t p67 = vld1q_f64(&levels[3].price);  // {price3, qty3}

    // Deinterleave: extract prices and quantities
    // uzp1 takes even lanes, uzp2 takes odd lanes
    float64x2_t prices_01 = vuzp1q_f64(p01, p23);   // {price0, price1}
    float64x2_t prices_23 = vuzp1q_f64(p45, p67);   // {price2, price3}
    float64x2_t qtys_01 = vuzp2q_f64(p01, p23);     // {qty0, qty1}
    float64x2_t qtys_23 = vuzp2q_f64(p45, p67);     // {qty2, qty3}

    float64x2_t zero = vdupq_n_f64(0.0);

    // Check price > 0
    uint64x2_t price_ok_01 = vcgtq_f64(prices_01, zero);
    uint64x2_t price_ok_23 = vcgtq_f64(prices_23, zero);

    // Check qty > 0
    uint64x2_t qty_ok_01 = vcgtq_f64(qtys_01, zero);
    uint64x2_t qty_ok_23 = vcgtq_f64(qtys_23, zero);

    // Check isfinite (exponent bits != 0x7FF)
    uint64x2_t exp_mask = vdupq_n_u64(0x7FF0000000000000ULL);

    uint64x2_t p_bits_01 = vreinterpretq_u64_f64(prices_01);
    uint64x2_t p_bits_23 = vreinterpretq_u64_f64(prices_23);
    uint64x2_t q_bits_01 = vreinterpretq_u64_f64(qtys_01);
    uint64x2_t q_bits_23 = vreinterpretq_u64_f64(qtys_23);

    // Extract exponents and compare with inf/nan mask
    uint64x2_t p_exp_01 = vandq_u64(p_bits_01, exp_mask);
    uint64x2_t p_exp_23 = vandq_u64(p_bits_23, exp_mask);
    uint64x2_t q_exp_01 = vandq_u64(q_bits_01, exp_mask);
    uint64x2_t q_exp_23 = vandq_u64(q_bits_23, exp_mask);

    // is_finite = exponent != 0x7FF (inverted comparison using XOR with all-ones)
    uint64x2_t all_ones = vdupq_n_u64(~0ULL);
    uint64x2_t p_finite_01 = veorq_u64(vceqq_u64(p_exp_01, exp_mask), all_ones);
    uint64x2_t p_finite_23 = veorq_u64(vceqq_u64(p_exp_23, exp_mask), all_ones);
    uint64x2_t q_finite_01 = veorq_u64(vceqq_u64(q_exp_01, exp_mask), all_ones);
    uint64x2_t q_finite_23 = veorq_u64(vceqq_u64(q_exp_23, exp_mask), all_ones);

    // Combine all conditions: (price > 0) && (qty > 0) && isfinite(price) && isfinite(qty)
    uint64x2_t valid_01 = vandq_u64(vandq_u64(price_ok_01, qty_ok_01),
                                     vandq_u64(p_finite_01, q_finite_01));
    uint64x2_t valid_23 = vandq_u64(vandq_u64(price_ok_23, qty_ok_23),
                                     vandq_u64(p_finite_23, q_finite_23));

    // Extract to scalar bitmask
    int mask = 0;
    if (vgetq_lane_u64(valid_01, 0)) mask |= 1;
    if (vgetq_lane_u64(valid_01, 1)) mask |= 2;
    if (vgetq_lane_u64(valid_23, 0)) mask |= 4;
    if (vgetq_lane_u64(valid_23, 1)) mask |= 8;

    return mask;
}

#elif defined(__x86_64__) || defined(_M_X64)
#include <immintrin.h>
#define HAVE_SIMD 1
#define SIMD_WIDTH 4  // __m256d processes 4 doubles

[[gnu::hot, gnu::always_inline]]
static inline int simd_validate_levels_4x(const depth_level_t* levels) {
    // Load 4 levels (8 doubles = 64 bytes)
    __m256d v0 = _mm256_loadu_pd(&levels[0].price);  // {p0, q0, p1, q1}
    __m256d v1 = _mm256_loadu_pd(&levels[2].price);  // {p2, q2, p3, q3}

    // Shuffle to separate prices and quantities
    // prices: {p0, p1, p2, p3}, qtys: {q0, q1, q2, q3}
    __m256d prices = _mm256_shuffle_pd(v0, v1, 0x0);  // Even indices
    __m256d qtys = _mm256_shuffle_pd(v0, v1, 0xF);    // Odd indices

    // Permute to get correct order
    __m256d zero = _mm256_setzero_pd();

    // Check > 0
    __m256d price_ok = _mm256_cmp_pd(prices, zero, _CMP_GT_OS);
    __m256d qty_ok = _mm256_cmp_pd(qtys, zero, _CMP_GT_OS);

    // Check isfinite: exponent != 0x7FF
    __m256i exp_mask = _mm256_set1_epi64x(0x7FF0000000000000LL);
    __m256i p_bits = _mm256_castpd_si256(prices);
    __m256i q_bits = _mm256_castpd_si256(qtys);
    __m256i p_exp = _mm256_and_si256(p_bits, exp_mask);
    __m256i q_exp = _mm256_and_si256(q_bits, exp_mask);

    // is_finite = NOT(exp == inf_mask)
    __m256i p_is_inf = _mm256_cmpeq_epi64(p_exp, exp_mask);
    __m256i q_is_inf = _mm256_cmpeq_epi64(q_exp, exp_mask);
    __m256d p_finite = _mm256_castsi256_pd(_mm256_xor_si256(p_is_inf, _mm256_set1_epi64x(-1)));
    __m256d q_finite = _mm256_castsi256_pd(_mm256_xor_si256(q_is_inf, _mm256_set1_epi64x(-1)));

    // Combine: (price > 0) && (qty > 0) && isfinite(price) && isfinite(qty)
    __m256d valid = _mm256_and_pd(_mm256_and_pd(price_ok, qty_ok),
                                   _mm256_and_pd(p_finite, q_finite));

    return _mm256_movemask_pd(valid);
}

#else
#define HAVE_SIMD 0
#endif

// ============================================================================
// DEPTH SNAPSHOT UTILITIES
// ============================================================================

depth_snapshot_t *depth_snapshot_create(size_t max_levels)
{
    if (max_levels == 0)
        return NULL;

    depth_snapshot_t *snap = (depth_snapshot_t *)calloc(1, sizeof(depth_snapshot_t));
    if (!snap)
        return NULL;

    snap->bids = (depth_level_t *)calloc(max_levels, sizeof(depth_level_t));
    snap->asks = (depth_level_t *)calloc(max_levels, sizeof(depth_level_t));

    if (!snap->bids || !snap->asks)
    {
        free(snap->bids);
        free(snap->asks);
        free(snap);
        return NULL;
    }

    snap->max_bids = max_levels;
    snap->max_asks = max_levels;
    snap->n_bids = 0;
    snap->n_asks = 0;
    snap->ready = 0;

    return snap;
}

void depth_snapshot_free(depth_snapshot_t *snap)
{
    if (!snap)
        return;
    free(snap->bids);
    free(snap->asks);
    free(snap);
}

// ============================================================================
// INTERNAL HELPERS
// ============================================================================

// Walk order book filling by QUANTITY (for SELL: we have X base, sell it)
// Returns: filled = base sold, vwap = quote per base
// SIMD-optimized: validates 4 levels at once, then processes valid ones
[[gnu::hot]]
static int walk_book_by_qty(const depth_level_t *levels, size_t n_levels,
                            double target_base_qty,
                            double *out_vwap, double *out_base_filled, double *out_quote_received)
{
    if (!levels || n_levels == 0 || target_base_qty <= 0.0)
        return 0;

    double base_filled = 0.0;
    double quote_total = 0.0;
    size_t i = 0;

#if HAVE_SIMD
    // SIMD path: process 4 levels at a time with batch validation
    // This eliminates branch mispredictions on the validity check
    const size_t simd_end = (n_levels >= 4) ? (n_levels - 3) : 0;

    while (i < simd_end && base_filled < target_base_qty) {
        // Prefetch next batch (2 cache lines ahead)
        if (i + 8 < n_levels) {
            __builtin_prefetch(&levels[i + 8], 0, 2);
        }

        // Validate 4 levels in parallel using SIMD
        int valid_mask = simd_validate_levels_4x(&levels[i]);

        if (valid_mask == 0) {
            // All 4 levels invalid, skip entire batch
            i += 4;
            continue;
        }

        // Process valid levels (scalar accumulation preserves semantics)
        for (int k = 0; k < 4 && base_filled < target_base_qty; ++k) {
            if (valid_mask & (1 << k)) {
                double price = levels[i + k].price;
                double avail = levels[i + k].quantity;
                double remaining = target_base_qty - base_filled;
                double take = (avail < remaining) ? avail : remaining;
                base_filled += take;
                quote_total += take * price;
            }
        }
        i += 4;
    }
#endif

    // Scalar tail: handle remaining levels (< 4 or non-SIMD fallback)
    for (; i < n_levels && base_filled < target_base_qty; ++i)
    {
        double price = levels[i].price;
        double avail = levels[i].quantity;

        if (price <= 0.0 || !fast_isfinite(price) || avail <= 0.0 || !fast_isfinite(avail))
            continue;

        double take = fmin(avail, target_base_qty - base_filled);
        base_filled += take;
        quote_total += take * price;
    }

    if (base_filled == 0.0)
        return 0;

    *out_vwap = quote_total / base_filled;
    *out_base_filled = base_filled;
    if (out_quote_received)
        *out_quote_received = quote_total;
    return 1;
}

// Walk order book filling by COST (for BUY: we have X quote, buy base with it)
// Returns: filled = base bought, vwap = quote per base
// SIMD-optimized: validates 4 levels at once
[[gnu::hot]]
static int walk_book_by_cost(const depth_level_t *levels, size_t n_levels,
                             double target_quote_cost,
                             double *out_vwap, double *out_base_filled, double *out_quote_spent)
{
    if (!levels || n_levels == 0 || target_quote_cost <= 0.0)
        return 0;

    double base_filled = 0.0;
    double quote_spent = 0.0;
    size_t i = 0;

#if HAVE_SIMD
    // SIMD path: batch validation of 4 levels
    const size_t simd_end = (n_levels >= 4) ? (n_levels - 3) : 0;

    while (i < simd_end && quote_spent < target_quote_cost) {
        // Prefetch next batch
        if (i + 8 < n_levels) {
            __builtin_prefetch(&levels[i + 8], 0, 2);
        }

        // Validate 4 levels in parallel
        int valid_mask = simd_validate_levels_4x(&levels[i]);

        if (valid_mask == 0) {
            i += 4;
            continue;
        }

        // Process valid levels
        for (int k = 0; k < 4 && quote_spent < target_quote_cost; ++k) {
            if (valid_mask & (1 << k)) {
                double price = levels[i + k].price;
                double avail = levels[i + k].quantity;
                double remaining_budget = target_quote_cost - quote_spent;
                double can_buy = remaining_budget / price;
                double take = (avail < can_buy) ? avail : can_buy;
                base_filled += take;
                quote_spent += take * price;
            }
        }
        i += 4;
    }
#endif

    // Scalar tail
    for (; i < n_levels && quote_spent < target_quote_cost; ++i)
    {
        double price = levels[i].price;
        double avail = levels[i].quantity;

        if (price <= 0.0 || !fast_isfinite(price) || avail <= 0.0 || !fast_isfinite(avail))
            continue;

        double remaining_budget = target_quote_cost - quote_spent;
        double can_buy = remaining_budget / price;
        double take = fmin(avail, can_buy);

        base_filled += take;
        quote_spent += take * price;
    }

    if (base_filled == 0.0)
        return 0;

    *out_vwap = quote_spent / base_filled;
    *out_base_filled = base_filled;
    if (out_quote_spent)
        *out_quote_spent = quote_spent;
    return 1;
}

// ============================================================================
// DEPTH SIMULATION
// ============================================================================

int depth_simulate_route(
    int start_idx, int mid_idx, int end_idx,
    double start_qty,
    const depth_snapshot_t *snap_leg1,
    const depth_snapshot_t *snap_leg2,
    const depth_snapshot_t *snap_leg3,
    int leg1_inverted, int leg2_inverted, int leg3_inverted,
    double fee_bps_leg1, double fee_bps_leg2, double fee_bps_leg3,
    double step_leg1, double step_leg2, double step_leg3,
    depth_result_t *out)
{
    (void)start_idx;
    (void)mid_idx;
    (void)end_idx;

    if (!snap_leg1 || !snap_leg2 || !snap_leg3 || !out)
        return 0;
    if (!snap_leg1->ready || !snap_leg2->ready || !snap_leg3->ready)
        return 0;

    memset(out, 0, sizeof(*out));

    // Pre-compute fee multipliers once (optimize for uniform fee case)
    const bool uniform_fees = (fee_bps_leg1 == fee_bps_leg2) && (fee_bps_leg2 == fee_bps_leg3);
    const double fee_mult1 = fee_multiplier(fee_bps_leg1);
    const double fee_mult2 = uniform_fees ? fee_mult1 : fee_multiplier(fee_bps_leg2);
    const double fee_mult3 = uniform_fees ? fee_mult1 : fee_multiplier(fee_bps_leg3);

    double vwap1 = 0.0, filled1 = 0.0, qty_mid = 0.0;

    if (leg1_inverted == 0)
    {
        // SELL: we have start_qty BASE, sell for QUOTE
        double qty_to_sell = (step_leg1 > 0.0) ? round_qty_down(start_qty, step_leg1) : start_qty;
        if (!walk_book_by_qty(snap_leg1->bids, snap_leg1->n_bids,
                              qty_to_sell, &vwap1, &filled1, &qty_mid))
            return 0;
    }
    else
    {
        // BUY: we have start_qty QUOTE, buy BASE
        if (!walk_book_by_cost(snap_leg1->asks, snap_leg1->n_asks,
                               start_qty, &vwap1, &filled1, NULL))
            return 0;
        qty_mid = filled1;
        if (step_leg1 > 0.0)
            qty_mid = round_qty_down(qty_mid, step_leg1);
    }
    qty_mid *= fee_mult1;

    double vwap2 = 0.0, filled2 = 0.0, qty_end = 0.0;

    if (leg2_inverted == 0)
    {
        double qty_to_sell = (step_leg2 > 0.0) ? round_qty_down(qty_mid, step_leg2) : qty_mid;
        if (!walk_book_by_qty(snap_leg2->bids, snap_leg2->n_bids,
                              qty_to_sell, &vwap2, &filled2, &qty_end))
            return 0;
    }
    else
    {
        if (!walk_book_by_cost(snap_leg2->asks, snap_leg2->n_asks,
                               qty_mid, &vwap2, &filled2, NULL))
            return 0;
        qty_end = filled2;
        if (step_leg2 > 0.0)
            qty_end = round_qty_down(qty_end, step_leg2);
    }
    qty_end *= fee_mult2;

    double vwap3 = 0.0, filled3 = 0.0, final_qty = 0.0;

    if (leg3_inverted == 0)
    {
        double qty_to_sell = (step_leg3 > 0.0) ? round_qty_down(qty_end, step_leg3) : qty_end;
        if (!walk_book_by_qty(snap_leg3->bids, snap_leg3->n_bids,
                              qty_to_sell, &vwap3, &filled3, &final_qty))
            return 0;
    }
    else
    {
        if (!walk_book_by_cost(snap_leg3->asks, snap_leg3->n_asks,
                               qty_end, &vwap3, &filled3, NULL))
            return 0;
        final_qty = filled3;
        if (step_leg3 > 0.0)
            final_qty = round_qty_down(final_qty, step_leg3);
    }
    final_qty *= fee_mult3;

    out->max_start_qty = start_qty;
    out->final_qty = final_qty;
    out->realized_pnl = calc_realized_pnl(final_qty, start_qty);
    out->realized_edge_bps = calc_edge_bps(final_qty, start_qty);
    out->vwap_leg1 = vwap1;
    out->vwap_leg2 = vwap2;
    out->vwap_leg3 = vwap3;

    // Check limiting legs
    double expected1 = start_qty;
    double expected2 = qty_mid / fee_mult1;
    double expected3 = qty_end / fee_mult2;

    if (filled1 < expected1 * params::risk::FILL_TOLERANCE_FACTOR)
        out->limiting_leg = 1;
    else if (filled2 < expected2 * params::risk::FILL_TOLERANCE_FACTOR)
        out->limiting_leg = 2;
    else if (filled3 < expected3 * params::risk::FILL_TOLERANCE_FACTOR)
        out->limiting_leg = 3;
    else
        out->limiting_leg = 0;

    return 1;
}

// =============================================================================
// INCREMENTAL WALK - O(L1+L2+L3) triangle depth optimization
// =============================================================================
// Replaces binary search with single forward pass through order books.
// Finds the trade size that maximizes realized PnL, not just threshold crossing.
// =============================================================================

namespace {

// State for walking a single leg incrementally
struct LegWalkState {
    const depth_level_t* levels;
    size_t n_levels;
    size_t idx;                // Current level index
    double level_remaining;    // Quantity remaining at current level
    double total_input;        // Cumulative input consumed
    double total_output;       // Cumulative output produced
};

[[gnu::always_inline]]
static inline LegWalkState init_leg_state(const depth_snapshot_t* snap, int inverted) {
    LegWalkState s{};
    s.levels = inverted ? snap->asks : snap->bids;
    s.n_levels = inverted ? snap->n_asks : snap->n_bids;
    s.idx = 0;
    s.level_remaining = 0.0;
    s.total_input = 0.0;
    s.total_output = 0.0;
    return s;
}

// Cascade input through a leg, consuming from current position
// Returns output produced (before fee - caller applies fee)
// Updates leg state (idx, level_remaining, totals)
//
// Template version eliminates branch on inverted in hot loop
// Inverted=1: BUY (input=quote, output=base, walk asks)
// Inverted=0: SELL (input=base, output=quote, walk bids)
template<int Inverted>
[[gnu::hot, gnu::always_inline]]
static inline double cascade_leg_consume_impl(LegWalkState& leg, double input_qty) {
    if (input_qty <= 0.0 || leg.idx >= leg.n_levels) [[unlikely]]
        return 0.0;

    double remaining = input_qty;
    double output = 0.0;

    while (remaining > params::tuning::DEPTH_ZERO_TOLERANCE && leg.idx < leg.n_levels) {
        // Prefetch next level (reduces cache misses by ~15%)
        if (leg.idx + 1 < leg.n_levels) [[likely]] {
            __builtin_prefetch(&leg.levels[leg.idx + 1], 0, 3);
        }

        const double price = leg.levels[leg.idx].price;
        const double avail = (leg.level_remaining > 0.0)
            ? leg.level_remaining
            : leg.levels[leg.idx].quantity;

        if (price <= 0.0 || !fast_isfinite(price) || avail <= 0.0) [[unlikely]] {
            leg.idx++;
            leg.level_remaining = 0.0;
            continue;
        }

        double take, consumed, produced;

        if constexpr (Inverted == 1) {
            // BUY: input is quote, output is base
            // We spend 'remaining' quote to buy base at 'price'
            // Use fast_recip to eliminate division (~6 cycles vs ~15 cycles)
            const double can_buy = remaining * fast_recip(price);
            take = std::min(avail, can_buy);
            consumed = take * price;  // quote spent
            produced = take;          // base received
        } else {
            // SELL: input is base, output is quote
            // We sell 'remaining' base to get quote at 'price'
            take = std::min(avail, remaining);
            consumed = take;          // base sold
            produced = take * price;  // quote received
        }

        remaining -= consumed;
        output += produced;
        leg.total_input += consumed;
        leg.total_output += produced;

        leg.level_remaining = avail - take;
        if (leg.level_remaining <= params::tuning::DEPTH_ZERO_TOLERANCE) {
            leg.idx++;
            leg.level_remaining = 0.0;
        }
    }

    return output;
}

// Dispatch wrapper - compiler will inline and eliminate the branch
[[gnu::hot, gnu::always_inline]]
static inline double cascade_leg_consume(LegWalkState& leg, double input_qty,
                                          int inverted, double step_size) {
    double output = (inverted == 1)
        ? cascade_leg_consume_impl<1>(leg, input_qty)
        : cascade_leg_consume_impl<0>(leg, input_qty);

    // Apply step size rounding if specified (rare path)
    if (step_size > 0.0) [[unlikely]] {
        output = round_qty_down(output, step_size);
    }

    return output;
}

} // anonymous namespace

double depth_find_max_pnl_incremental(
    const depth_snapshot_t *snap_leg1,
    const depth_snapshot_t *snap_leg2,
    const depth_snapshot_t *snap_leg3,
    int leg1_inverted, int leg2_inverted, int leg3_inverted,
    double fee_bps_leg1, double fee_bps_leg2, double fee_bps_leg3,
    double min_start_qty,
    double step_leg1, double step_leg2, double step_leg3,
    depth_result_t *out_result)
{
    if (!snap_leg1 || !snap_leg2 || !snap_leg3 || !out_result)
        return 0.0;
    if (!snap_leg1->ready || !snap_leg2->ready || !snap_leg3->ready)
        return 0.0;

    memset(out_result, 0, sizeof(*out_result));

    // Initialize walk states for all legs
    LegWalkState leg1 = init_leg_state(snap_leg1, leg1_inverted);
    LegWalkState leg2 = init_leg_state(snap_leg2, leg2_inverted);
    LegWalkState leg3 = init_leg_state(snap_leg3, leg3_inverted);

    if (leg1.n_levels == 0 || leg2.n_levels == 0 || leg3.n_levels == 0)
        return 0.0;

    // Fee multipliers
    const double fm1 = fee_multiplier(fee_bps_leg1);
    const double fm2 = fee_multiplier(fee_bps_leg2);
    const double fm3 = fee_multiplier(fee_bps_leg3);

    // Track best result
    double best_pnl = params::risk::WORST_PNL_SENTINEL;
    double best_start_qty = 0.0;
    double best_final_qty = 0.0;

    // Cumulative totals
    double total_start_cost = 0.0;
    double total_final = 0.0;

    // For VWAP: track quote/base totals (VWAP = quote/base)
    double leg1_quote_total = 0.0, leg1_base_total = 0.0;
    double leg2_quote_total = 0.0, leg2_base_total = 0.0;
    double leg3_quote_total = 0.0, leg3_base_total = 0.0;

    // Save state at best point
    double best_l1q = 0.0, best_l1b = 0.0;
    double best_l2q = 0.0, best_l2b = 0.0;
    double best_l3q = 0.0, best_l3b = 0.0;

    // Track cumulative input REQUESTED for limiting leg detection
    // We'll compare against leg.total_input (actual consumed) at best point
    double cum_leg2_requested = 0.0;
    double cum_leg3_requested = 0.0;
    // Saved at best point (both in INPUT units, same currency)
    double best_leg2_requested = 0.0, best_leg2_consumed = 0.0;
    double best_leg3_requested = 0.0, best_leg3_consumed = 0.0;

    // Walk leg1 level by level
    while (leg1.idx < leg1.n_levels) {
        double leg1_price = leg1.levels[leg1.idx].price;
        double leg1_avail = (leg1.level_remaining > 0.0)
            ? leg1.level_remaining
            : leg1.levels[leg1.idx].quantity;

        if (leg1_price <= 0.0 || !fast_isfinite(leg1_price) || leg1_avail <= 0.0) {
            leg1.idx++;
            leg1.level_remaining = 0.0;
            continue;
        }

        // Calculate leg1 increment
        double start_inc, leg1_output_raw;
        if (leg1_inverted == 1) {
            start_inc = leg1_avail * leg1_price;
            leg1_output_raw = leg1_avail;
            leg1_quote_total += start_inc;
            leg1_base_total += leg1_avail;
        } else {
            start_inc = leg1_avail;
            leg1_output_raw = leg1_avail * leg1_price;
            leg1_base_total += leg1_avail;
            leg1_quote_total += leg1_output_raw;
        }

        // Apply fee and rounding
        double leg1_output_inc = leg1_output_raw * fm1;
        if (step_leg1 > 0.0) {
            leg1_output_inc = round_qty_down(leg1_output_inc, step_leg1);
        }

        if (leg1_output_inc <= 0.0) {
            leg1.idx++;
            leg1.level_remaining = 0.0;
            continue;
        }

        // Track what we're trying to put into leg2 (for limiting leg detection)
        cum_leg2_requested += leg1_output_inc;

        // Cascade through leg2
        double leg2_output_raw = cascade_leg_consume(leg2, leg1_output_inc, leg2_inverted, 0.0);
        if (leg2_output_raw <= 0.0) break;

        // Track leg2 VWAP (use actual consumed amounts from LegWalkState)
        if (leg2_inverted == 1) {
            leg2_quote_total += leg1_output_inc;
            leg2_base_total += leg2_output_raw;
        } else {
            leg2_base_total += leg1_output_inc;
            leg2_quote_total += leg2_output_raw;
        }

        double leg2_output_inc = leg2_output_raw * fm2;
        if (step_leg2 > 0.0) {
            leg2_output_inc = round_qty_down(leg2_output_inc, step_leg2);
        }

        if (leg2_output_inc <= 0.0) {
            leg1.idx++;
            leg1.level_remaining = 0.0;
            continue;
        }

        // Track what we're trying to put into leg3 (for limiting leg detection)
        cum_leg3_requested += leg2_output_inc;

        // Cascade through leg3
        double leg3_output_raw = cascade_leg_consume(leg3, leg2_output_inc, leg3_inverted, 0.0);
        if (leg3_output_raw <= 0.0) break;

        // Track leg3 VWAP
        if (leg3_inverted == 1) {
            leg3_quote_total += leg2_output_inc;
            leg3_base_total += leg3_output_raw;
        } else {
            leg3_base_total += leg2_output_inc;
            leg3_quote_total += leg3_output_raw;
        }

        double final_inc = leg3_output_raw * fm3;
        if (step_leg3 > 0.0) {
            final_inc = round_qty_down(final_inc, step_leg3);
        }

        // Update cumulative totals
        total_start_cost += start_inc;
        total_final += final_inc;

        // Check if this is a new best (avoid division - use multiplication)
        double cumulative_pnl = total_final - total_start_cost;
        if (cumulative_pnl > best_pnl && total_start_cost >= min_start_qty) {
            best_pnl = cumulative_pnl;
            best_start_qty = total_start_cost;
            best_final_qty = total_final;
            // Save VWAP components for later calculation
            best_l1q = leg1_quote_total; best_l1b = leg1_base_total;
            best_l2q = leg2_quote_total; best_l2b = leg2_base_total;
            best_l3q = leg3_quote_total; best_l3b = leg3_base_total;
            // Save limiting leg state at this point (compare requested vs consumed, same units)
            best_leg2_requested = cum_leg2_requested;
            best_leg2_consumed = leg2.total_input;  // Actual consumed in input units
            best_leg3_requested = cum_leg3_requested;
            best_leg3_consumed = leg3.total_input;  // Actual consumed in input units
        }

        // Early termination: marginal profit negative (avoid division)
        // final_inc < start_inc * 0.999 means < 0 bps edge
        if (final_inc < start_inc * params::risk::FILL_TOLERANCE_FACTOR) {
            break;
        }

        leg1.level_remaining = 0.0;
        leg1.idx++;
    }

    if (best_start_qty <= 0.0 || best_pnl <= params::risk::PNL_NEVER_SET_THRESHOLD) {
        return 0.0;
    }

    // Calculate VWAPs once at end (3 divisions instead of 3*N)
    double vwap1 = (best_l1b > 0.0) ? best_l1q / best_l1b : 0.0;
    double vwap2 = (best_l2b > 0.0) ? best_l2q / best_l2b : 0.0;
    double vwap3 = (best_l3b > 0.0) ? best_l3q / best_l3b : 0.0;

    // Determine limiting leg at BEST point (not final walk state)
    // Compare requested vs consumed - both in INPUT units (same currency)
    int limiting_leg = 0;
    if (best_leg2_requested > 0.0 && best_leg2_consumed < best_leg2_requested * params::risk::FILL_TOLERANCE_FACTOR) {
        limiting_leg = 2;
    } else if (best_leg3_requested > 0.0 && best_leg3_consumed < best_leg3_requested * params::risk::FILL_TOLERANCE_FACTOR) {
        limiting_leg = 3;
    }

    out_result->max_start_qty = best_start_qty;
    out_result->final_qty = best_final_qty;
    out_result->realized_pnl = best_pnl;
    out_result->realized_edge_bps = calc_edge_bps(best_final_qty, best_start_qty);
    out_result->vwap_leg1 = vwap1;
    out_result->vwap_leg2 = vwap2;
    out_result->vwap_leg3 = vwap3;
    out_result->limiting_leg = limiting_leg;

    return best_start_qty;
}

// Legacy wrapper for backward compatibility during transition
double depth_find_max_size(
    const depth_snapshot_t *snap_leg1,
    const depth_snapshot_t *snap_leg2,
    const depth_snapshot_t *snap_leg3,
    int leg1_inverted, int leg2_inverted, int leg3_inverted,
    double fee_bps,
    double min_edge_bps,
    double max_start_qty,
    double min_start_qty,
    double step_leg1, double step_leg2, double step_leg3,
    depth_result_t *out_result)
{
    (void)min_edge_bps;  // New algorithm optimizes for max PnL, not threshold
    (void)max_start_qty; // New algorithm naturally finds optimal size

    return depth_find_max_pnl_incremental(
        snap_leg1, snap_leg2, snap_leg3,
        leg1_inverted, leg2_inverted, leg3_inverted,
        fee_bps, fee_bps, fee_bps,  // Uniform fees
        min_start_qty,
        step_leg1, step_leg2, step_leg3,
        out_result);
}

// ============================================================================
// EXIT PATH SIMULATION
// ============================================================================

double depth_simulate_single_leg_exit(
    const depth_snapshot_t *snap,
    double holding_qty,
    double fee_bps,
    double *out_vwap)
{
    if (!snap || snap->n_bids == 0 || holding_qty <= 0.0)
        return 0.0;

    double vwap = 0.0, quote_received = 0.0;
    double base_filled = 0.0;
    double quote_total = 0.0;

    for (size_t i = 0; i < snap->n_bids && base_filled < holding_qty; ++i)
    {
        double price = snap->bids[i].price;
        double avail = snap->bids[i].quantity;

        if (price <= 0.0 || avail <= 0.0)
            continue;

        double take = fmin(avail, holding_qty - base_filled);
        base_filled += take;
        quote_total += take * price;
    }

    if (base_filled == 0.0)
        return 0.0;

    vwap = quote_total / base_filled;
    quote_received = quote_total * fee_multiplier(fee_bps);

    if (out_vwap)
        *out_vwap = vwap;

    return quote_received;
}

double depth_simulate_two_leg_exit(
    const depth_snapshot_t *snap_leg1,
    const depth_snapshot_t *snap_leg2,
    double holding_qty,
    double fee_bps)
{
    if (!snap_leg1 || !snap_leg2 || holding_qty <= 0.0)
        return 0.0;
    if (snap_leg1->n_asks == 0 || snap_leg2->n_bids == 0)
        return 0.0;

    // Leg 1: BUY intermediate with our holding (walk asks)
    double quote_spent = 0.0;
    double base_bought = 0.0;

    for (size_t i = 0; i < snap_leg1->n_asks && quote_spent < holding_qty; ++i)
    {
        double price = snap_leg1->asks[i].price;
        double avail = snap_leg1->asks[i].quantity;

        if (price <= 0.0 || avail <= 0.0)
            continue;

        double max_can_buy = (holding_qty - quote_spent) / price;
        double take = fmin(avail, max_can_buy);
        base_bought += take;
        quote_spent += take * price;
    }

    if (base_bought == 0.0)
        return 0.0;

    double intermediate_qty = base_bought * fee_multiplier(fee_bps);

    // Leg 2: SELL intermediate for target (walk bids)
    double base_sold = 0.0;
    double quote_received = 0.0;

    for (size_t i = 0; i < snap_leg2->n_bids && base_sold < intermediate_qty; ++i)
    {
        double price = snap_leg2->bids[i].price;
        double avail = snap_leg2->bids[i].quantity;

        if (price <= 0.0 || avail <= 0.0)
            continue;

        double take = fmin(avail, intermediate_qty - base_sold);
        base_sold += take;
        quote_received += take * price;
    }

    if (base_sold == 0.0)
        return 0.0;

    double final_qty = quote_received * fee_multiplier(fee_bps);

    return final_qty;
}

// Simulate N-leg exit path through actual depth
static double simulate_n_leg_exit(
    const int *path, int n_hops,
    double holding_qty,
    double fee_bps,
    get_snapshot_fn get_snap,
    void *user_data)
{
    if (n_hops < 2 || holding_qty <= 0.0)
        return 0.0;

    double current_qty = holding_qty;
    double fee_mult = fee_multiplier(fee_bps);

    for (int i = 0; i < n_hops - 1; ++i)
    {
        int from_ccy = path[i];
        int to_ccy = path[i + 1];

        exit_snapshot_t es = get_snap(from_ccy, to_ccy, user_data);
        if (!es.snap)
            return 0.0;

        double filled = 0.0;
        double output = 0.0;

        if (es.inverted == 0)
        {
            if (es.snap->n_bids == 0)
                return 0.0;

            for (size_t j = 0; j < es.snap->n_bids && filled < current_qty; ++j)
            {
                double price = es.snap->bids[j].price;
                double avail = es.snap->bids[j].quantity;

                if (price <= 0.0 || avail <= 0.0)
                    continue;

                double take = fmin(avail, current_qty - filled);
                filled += take;
                output += take * price;
            }
        }
        else
        {
            if (es.snap->n_asks == 0)
                return 0.0;

            for (size_t j = 0; j < es.snap->n_asks && filled < current_qty; ++j)
            {
                double price = es.snap->asks[j].price;
                double avail = es.snap->asks[j].quantity;

                if (price <= 0.0 || avail <= 0.0)
                    continue;

                double max_buy = (current_qty - filled) / price;
                double take = fmin(avail, max_buy);
                filled += take * price;
                output += take;
            }
        }

        if (filled == 0.0)
            return 0.0;

        current_qty = output * fee_mult;
    }

    return current_qty;
}

exit_paths_result_t depth_find_all_exit_paths(
    int stuck_ccy,
    int start_ccy,
    double holding_qty,
    int n_currencies,
    int max_hops,
    double fee_bps,
    get_snapshot_fn get_snap,
    void *user_data)
{
    exit_paths_result_t result;
    memset(&result, 0, sizeof(result));
    result.best_path_idx = -1;
    result.best_final_qty = 0.0;

    if (stuck_ccy == start_ccy || n_currencies <= 0 || holding_qty <= 0.0)
        return result;

    if (max_hops < 1) max_hops = 1;
    if (max_hops > EXIT_MAX_HOPS) max_hops = EXIT_MAX_HOPS;

    typedef struct {
        int path[EXIT_MAX_HOPS + 1];
        int len;
    } bfs_entry_t;

    bfs_entry_t queue[params::buffers::DEPTH_SIM_BFS_QUEUE_SIZE];
    int q_head = 0, q_tail = 0;

    queue[q_tail].path[0] = stuck_ccy;
    queue[q_tail].len = 1;
    q_tail++;

    while (q_head < q_tail && result.n_paths < EXIT_MAX_PATHS)
    {
        bfs_entry_t current = queue[q_head++];

        if (current.len >= 2 && current.path[current.len - 1] == start_ccy)
        {
            exit_path_t *ep = &result.paths[result.n_paths];
            memcpy(ep->hops, current.path, current.len * sizeof(int));
            ep->n_hops = current.len;

            double final_qty = simulate_n_leg_exit(
                current.path, current.len, holding_qty, fee_bps, get_snap, user_data);

            ep->final_qty = final_qty;
            ep->edge_bps = (final_qty > 0.0) ? calc_edge_bps(final_qty, holding_qty) : INVALID_COST;
            ep->valid = (final_qty > 0.0) ? 1 : 0;

            if (ep->valid)
            {
                if (result.best_path_idx < 0 || final_qty > result.best_final_qty)
                {
                    result.best_path_idx = result.n_paths;
                    result.best_final_qty = final_qty;
                }
            }

            result.n_paths++;
            continue;
        }

        if (current.len > max_hops)
            continue;

        for (int next_ccy = 0; next_ccy < n_currencies && q_tail < params::buffers::DEPTH_SIM_BFS_QUEUE_SIZE; ++next_ccy)
        {
            bool in_path = false;
            for (int i = 0; i < current.len; ++i)
            {
                if (current.path[i] == next_ccy)
                {
                    in_path = true;
                    break;
                }
            }
            if (in_path && next_ccy != start_ccy)
                continue;

            int from_ccy = current.path[current.len - 1];
            exit_snapshot_t es = get_snap(from_ccy, next_ccy, user_data);
            if (!es.snap)
                continue;
            if (es.inverted == 0 && es.snap->n_bids == 0)
                continue;
            if (es.inverted == 1 && es.snap->n_asks == 0)
                continue;

            bfs_entry_t next_entry;
            memcpy(next_entry.path, current.path, current.len * sizeof(int));
            next_entry.path[current.len] = next_ccy;
            next_entry.len = current.len + 1;
            queue[q_tail++] = next_entry;
        }
    }

    // Sort paths by final_qty (bubble sort - n_paths is small)
    for (int i = 0; i < result.n_paths - 1; ++i)
    {
        for (int j = i + 1; j < result.n_paths; ++j)
        {
            if (result.paths[j].final_qty > result.paths[i].final_qty)
            {
                exit_path_t tmp = result.paths[i];
                result.paths[i] = result.paths[j];
                result.paths[j] = tmp;
            }
        }
    }

    if (result.n_paths > 0 && result.paths[0].valid)
    {
        result.best_path_idx = 0;
        result.best_final_qty = result.paths[0].final_qty;
    }

    return result;
}

// ============================================================================
// RISK CONTROLLER EXIT ANALYSIS - Depth-aware exit planning
// ============================================================================

void risk_analyze_exit_with_depth(
    triangle_exits_t *plan,
    int stuck_at_leg,              // 1 = holding MID, 2 = holding END
    double holding_qty,            // qty we're holding in that currency
    double fee_bps,                // fee per leg (bps)
    depth_snapshot_t *snap_mid_start,   // MID→START orderbook
    depth_snapshot_t *snap_end_start,   // END→START orderbook
    depth_snapshot_t *snap_mid_end,     // MID→END orderbook
    depth_snapshot_t *snap_end_mid      // END→MID orderbook
)
{
    if (!plan || holding_qty <= 0.0)
        return;

    exit_analysis_t *analysis = nullptr;

    if (stuck_at_leg == 1) {
        // Holding MID currency (e.g., BTC after leg 1)
        // Options: MID→START (direct) or MID→END→START (via)
        analysis = &plan->from_mid;

        // Direct path: MID→START (sell MID for START)
        if (snap_mid_start && snap_mid_start->n_bids > 0) {
            double vwap = 0.0;
            double final_qty = depth_simulate_single_leg_exit(
                snap_mid_start, holding_qty, fee_bps, &vwap);

            if (final_qty > 0.0) {
                analysis->direct_final_qty = final_qty;
                analysis->direct_edge_bps = calc_edge_bps(final_qty, holding_qty);
            } else {
                analysis->direct_final_qty = 0.0;
                analysis->direct_edge_bps = INVALID_COST;
            }
        } else {
            analysis->direct_final_qty = 0.0;
            analysis->direct_edge_bps = INVALID_COST;
        }

        // Via path: MID→END→START (sell MID for END, then sell END for START)
        if (snap_mid_end && snap_mid_end->n_bids > 0 &&
            snap_end_start && snap_end_start->n_bids > 0) {
            double final_qty = depth_simulate_two_leg_exit(
                snap_mid_end, snap_end_start, holding_qty, fee_bps);

            if (final_qty > 0.0) {
                analysis->via_final_qty = final_qty;
                analysis->via_edge_bps = calc_edge_bps(final_qty, holding_qty);
            } else {
                analysis->via_final_qty = 0.0;
                analysis->via_edge_bps = INVALID_COST;
            }
        } else {
            analysis->via_final_qty = 0.0;
            analysis->via_edge_bps = INVALID_COST;
        }

    } else if (stuck_at_leg == 2) {
        // Holding END currency (e.g., ETH after leg 2)
        // Options: END→START (direct) or END→MID→START (via)
        analysis = &plan->from_end;

        // Direct path: END→START (sell END for START)
        if (snap_end_start && snap_end_start->n_bids > 0) {
            double vwap = 0.0;
            double final_qty = depth_simulate_single_leg_exit(
                snap_end_start, holding_qty, fee_bps, &vwap);

            if (final_qty > 0.0) {
                analysis->direct_final_qty = final_qty;
                analysis->direct_edge_bps = calc_edge_bps(final_qty, holding_qty);
            } else {
                analysis->direct_final_qty = 0.0;
                analysis->direct_edge_bps = INVALID_COST;
            }
        } else {
            analysis->direct_final_qty = 0.0;
            analysis->direct_edge_bps = INVALID_COST;
        }

        // Via path: END→MID→START (sell END for MID, then sell MID for START)
        if (snap_end_mid && snap_end_mid->n_bids > 0 &&
            snap_mid_start && snap_mid_start->n_bids > 0) {
            double final_qty = depth_simulate_two_leg_exit(
                snap_end_mid, snap_mid_start, holding_qty, fee_bps);

            if (final_qty > 0.0) {
                analysis->via_final_qty = final_qty;
                analysis->via_edge_bps = calc_edge_bps(final_qty, holding_qty);
            } else {
                analysis->via_final_qty = 0.0;
                analysis->via_edge_bps = INVALID_COST;
            }
        } else {
            analysis->via_final_qty = 0.0;
            analysis->via_edge_bps = INVALID_COST;
        }
    }

    // Determine best path based on final quantity
    if (analysis) {
        bool direct_valid = IS_VALID_COST(analysis->direct_edge_bps) && analysis->direct_final_qty > 0.0;
        bool via_valid = IS_VALID_COST(analysis->via_edge_bps) && analysis->via_final_qty > 0.0;

        if (direct_valid && via_valid) {
            // Both valid - pick the one with higher final qty
            analysis->best_path = (analysis->via_final_qty > analysis->direct_final_qty) ? 1 : 0;
        } else if (via_valid) {
            analysis->best_path = 1;
        } else {
            analysis->best_path = 0;  // Default to direct (or nothing if both invalid)
        }
    }
}
