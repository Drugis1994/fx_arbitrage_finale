#pragma once
/**
 * flat_orderbook.h - SIMD-Optimized Flat Orderbook for T3 Hot Path
 *
 * Design Goals:
 *   1. Cache-line aligned (64-byte) for L1 cache efficiency
 *   2. Contiguous arrays for SIMD loading (vld1q_f64 / _mm256_load_pd)
 *   3. Pre-computed cumulative depth for O(1) VWAP lookup
 *   4. Zero virtual calls - direct struct access
 *
 * Performance Target: T3 < 50ns (matching T2's 19ns order of magnitude)
 */

#include <cstddef>
#include <cstdint>
#include <algorithm>
#include <atomic>
#include "core/config/params.h"

#if defined(__aarch64__) || defined(__ARM_NEON)
    #include <arm_neon.h>
    #define FLAT_OB_SIMD_ARM 1
#elif defined(__x86_64__) || defined(_M_X64)
    #include <immintrin.h>
    #define FLAT_OB_SIMD_X86 1
#endif

namespace flat_ob {

// Maximum levels to track (power of 2 for alignment)
constexpr size_t MAX_LEVELS = params::buffers::FLAT_OB_MAX_LEVELS;

// =============================================================================
// FLAT ORDERBOOK STRUCTURE
// =============================================================================

/**
 * SIMD-friendly orderbook representation.
 * All arrays are contiguous for vectorized loading.
 * Pre-computed cumulative values eliminate per-signal computation.
 *
 * Memory layout (1024 bytes total, 64-byte aligned):
 *   [0-255]   prices[32]      - Price at each level
 *   [256-511] quantities[32]  - Quantity at each level
 *   [512-767] cum_qty[32]     - Cumulative quantity: sum(qty[0..i])
 *   [768-1023] cum_cost[32]   - Cumulative cost: sum(qty[j]*price[j], j=0..i)
 */
struct alignas(params::tuning::CACHE_LINE) FlatOrderbook {
    // === SIMD-loadable arrays (contiguous, 64-byte aligned) ===
    double prices[MAX_LEVELS];      // Price at level i
    double quantities[MAX_LEVELS];  // Quantity at level i
    double cum_qty[MAX_LEVELS];     // sum(qty[0..i]) - pre-computed
    double cum_cost[MAX_LEVELS];    // sum(qty[j]*price[j], j=0..i) - pre-computed

    // === Scalar metadata (fits in final cache line) ===
    double total_qty;       // Total available depth
    double total_cost;      // Total cost at max depth
    double best_price;      // L1 price for quick screen
    uint64_t ts_cycles;    // Timestamp (cycles)
    uint32_t n_levels;      // Number of valid levels
    uint32_t version;       // Atomic version for lock-free reads

    // === Methods ===

    /**
     * Update orderbook from raw levels and pre-compute cumulative values.
     * Called in adapter's on_depth_update() - O(L) but amortized over many signals.
     */
    template<typename LevelT>
    void update(const LevelT* levels, size_t n, uint64_t ts_in_cycles) {
        n_levels = static_cast<uint32_t>(std::min(n, MAX_LEVELS));
        this->ts_cycles = ts_in_cycles;

        double cum_q = 0.0;
        double cum_c = 0.0;

        // Single pass: copy and compute cumulative values
        for (uint32_t i = 0; i < n_levels; ++i) {
            double price = levels[i].price;
            double qty = levels[i].quantity;

            prices[i] = price;
            quantities[i] = qty;

            cum_q += qty;
            cum_c += qty * price;

            cum_qty[i] = cum_q;
            cum_cost[i] = cum_c;
        }

        total_qty = cum_q;
        total_cost = cum_c;
        best_price = (n_levels > 0) ? prices[0] : 0.0;

        // Memory fence + version bump for lock-free readers
        std::atomic_thread_fence(std::memory_order_release);
        ++version;
    }

    /**
     * O(1) VWAP lookup at cumulative quantity level i.
     * Uses pre-computed values - no iteration needed.
     */
    [[gnu::always_inline]]
    inline double vwap_at_level(size_t i) const {
        if (i >= n_levels || cum_qty[i] <= 0.0) return 0.0;
        return cum_cost[i] / cum_qty[i];
    }
};

// =============================================================================
// PAIR ARB FLAT STATE
// =============================================================================

/**
 * Pre-computed state for a single trading pair across venues.
 * Stored in adapter layer, updated on each depth update.
 */
struct alignas(params::tuning::CACHE_LINE) PairArbFlatState {
    FlatOrderbook asks;     // Buy side (we pay these prices)
    FlatOrderbook bids;     // Sell side (we receive these prices)
    uint32_t pair_id;       // Pair index
    uint32_t venue_id;      // Venue index
    double fee_bps;         // Venue fee in basis points
    bool valid;             // True if both sides have data
};

// =============================================================================
// SIMD PAIR ARB VERIFICATION
// =============================================================================

struct FastPairArbConfig {
    double min_spread_bps;
    double buy_fee_bps;
    double sell_fee_bps;
    double min_qty;

    // Pre-computed fee multipliers (call init() after setting fees)
    double buy_fee_mult{1.0};
    double sell_fee_mult{1.0};
    double combined_fee_mult{1.0};

    // Initialize fee multipliers - call after setting buy_fee_bps and sell_fee_bps
    void init() {
        buy_fee_mult = 1.0 - buy_fee_bps / params::tuning::BPS_SCALE;
        sell_fee_mult = 1.0 - sell_fee_bps / params::tuning::BPS_SCALE;
        combined_fee_mult = buy_fee_mult * sell_fee_mult;
    }
};

struct FastPairArbResult {
    double optimal_qty;
    double buy_vwap;
    double sell_vwap;
    double net_spread_bps;
    double pnl;
    bool profitable;
};

/**
 * SIMD-optimized pair arb verification.
 * Direct struct access - no virtual calls.
 *
 * Algorithm:
 *   1. L1 Quick Screen (single branch)
 *   2. SIMD evaluation of 4 quantity levels at once
 *   3. Branchless mask-based selection
 *
 * Target: < 50ns
 */
#if defined(FLAT_OB_SIMD_ARM)

[[gnu::hot, gnu::flatten]]
inline FastPairArbResult verify_pair_arb_simd(
    const FlatOrderbook* buy_asks,
    const FlatOrderbook* sell_bids,
    const FastPairArbConfig& cfg)
{
    FastPairArbResult result{};

    // === L1 QUICK SCREEN (only allowed branch) ===
    if (buy_asks->n_levels == 0 || sell_bids->n_levels == 0) {
        return result;
    }

    double l1_buy = buy_asks->best_price;
    double l1_sell = sell_bids->best_price;
    // EXACT fee formula: (sell/buy * combined_fee_mult - 1) * 10000
    double l1_spread = ((l1_sell / l1_buy) * cfg.combined_fee_mult - 1.0) * params::tuning::BPS_SCALE;

    if (l1_spread < cfg.min_spread_bps) {
        return result;  // L1 not profitable - early exit
    }

    // === SIMD EVALUATION ===
    // Use pre-computed fee multipliers from config
    const double buy_fee_mult = cfg.buy_fee_mult;
    const double sell_fee_mult = cfg.sell_fee_mult;

    // Find optimal quantity using SIMD
    double best_qty = 0.0;
    double best_buy_vwap = 0.0;
    double best_sell_vwap = 0.0;
    double best_net_bps = 0.0;

    // Process 4 levels at a time with NEON
    const size_t n_buy = buy_asks->n_levels;
    const size_t n_sell = sell_bids->n_levels;
    const double max_sell_input = sell_bids->total_qty / buy_fee_mult;

    // Scalar constants for SIMD
    float64x2_t v_one = vdupq_n_f64(1.0);
    float64x2_t v_10000 = vdupq_n_f64(params::tuning::BPS_SCALE);
    float64x2_t v_combined_fee_mult = vdupq_n_f64(cfg.combined_fee_mult);
    float64x2_t v_buy_fee_mult = vdupq_n_f64(buy_fee_mult);

    size_t i = 0;
    for (; i + 1 < n_buy; i += 2) {
        // Load 2 buy quantities and costs
        float64x2_t v_buy_qty = vld1q_f64(&buy_asks->cum_qty[i]);
        float64x2_t v_buy_cost = vld1q_f64(&buy_asks->cum_cost[i]);

        // Check if within max quantity
        double qty0 = vgetq_lane_f64(v_buy_qty, 0);
        double qty1 = vgetq_lane_f64(v_buy_qty, 1);
        if (qty0 > max_sell_input) break;

        // Calculate buy VWAP: cost / qty
        float64x2_t v_buy_vwap = vdivq_f64(v_buy_cost, v_buy_qty);

        // Calculate sell quantity after fees
        float64x2_t v_sell_qty = vmulq_f64(v_buy_qty, v_buy_fee_mult);

        // Lookup sell VWAP (scalar for now - could optimize with gather)
        double sell_qty0 = vgetq_lane_f64(v_sell_qty, 0);
        double sell_qty1 = vgetq_lane_f64(v_sell_qty, 1);

        // Binary search for sell VWAP (O(log L) per lane)
        double sell_vwap0 = 0.0, sell_vwap1 = 0.0;

        // Lane 0
        if (sell_qty0 <= sell_bids->total_qty) {
            size_t lvl = 0;
            while (lvl < n_sell && sell_bids->cum_qty[lvl] < sell_qty0) ++lvl;
            if (lvl < n_sell) {
                double prev_qty = (lvl > 0) ? sell_bids->cum_qty[lvl - 1] : 0.0;
                double prev_cost = (lvl > 0) ? sell_bids->cum_cost[lvl - 1] : 0.0;
                double partial = sell_qty0 - prev_qty;
                sell_vwap0 = (prev_cost + partial * sell_bids->prices[lvl]) / sell_qty0;
            }
        }

        // Lane 1
        if (qty1 <= max_sell_input && sell_qty1 <= sell_bids->total_qty) {
            size_t lvl = 0;
            while (lvl < n_sell && sell_bids->cum_qty[lvl] < sell_qty1) ++lvl;
            if (lvl < n_sell) {
                double prev_qty = (lvl > 0) ? sell_bids->cum_qty[lvl - 1] : 0.0;
                double prev_cost = (lvl > 0) ? sell_bids->cum_cost[lvl - 1] : 0.0;
                double partial = sell_qty1 - prev_qty;
                sell_vwap1 = (prev_cost + partial * sell_bids->prices[lvl]) / sell_qty1;
            }
        }

        float64x2_t v_sell_vwap = {sell_vwap0, sell_vwap1};

        // EXACT fee formula: (sell/buy * combined_fee_mult - 1) * 10000
        float64x2_t v_ratio = vdivq_f64(v_sell_vwap, v_buy_vwap);
        float64x2_t v_adjusted = vmulq_f64(v_ratio, v_combined_fee_mult);
        float64x2_t v_net = vmulq_f64(vsubq_f64(v_adjusted, v_one), v_10000);

        // Branchless: check if profitable and update best
        // Lane 0
        double net0 = vgetq_lane_f64(v_net, 0);
        if (net0 >= cfg.min_spread_bps && qty0 >= cfg.min_qty) {
            best_qty = qty0;
            best_buy_vwap = vgetq_lane_f64(v_buy_vwap, 0);
            best_sell_vwap = sell_vwap0;
            best_net_bps = net0;
        } else if (qty0 >= cfg.min_qty) {
            break;  // Spread went negative
        }

        // Lane 1
        double net1 = vgetq_lane_f64(v_net, 1);
        if (net1 >= cfg.min_spread_bps && qty1 >= cfg.min_qty && qty1 <= max_sell_input) {
            best_qty = qty1;
            best_buy_vwap = vgetq_lane_f64(v_buy_vwap, 1);
            best_sell_vwap = sell_vwap1;
            best_net_bps = net1;
        } else if (qty1 >= cfg.min_qty && qty1 <= max_sell_input) {
            break;  // Spread went negative
        }
    }

    // Handle remaining levels (scalar)
    for (; i < n_buy && buy_asks->cum_qty[i] < cfg.min_qty; ++i) {
    }
    for (; i < n_buy; ++i) {
        double qty = buy_asks->cum_qty[i];
        if (qty > max_sell_input) break;

        double buy_vwap = buy_asks->cum_cost[i] / qty;
        double sell_qty = qty * buy_fee_mult;

        if (sell_qty > sell_bids->total_qty) break;

        // Find sell VWAP
        size_t lvl = 0;
        while (lvl < n_sell && sell_bids->cum_qty[lvl] < sell_qty) ++lvl;
        if (lvl >= n_sell) break;

        double prev_qty = (lvl > 0) ? sell_bids->cum_qty[lvl - 1] : 0.0;
        double prev_cost = (lvl > 0) ? sell_bids->cum_cost[lvl - 1] : 0.0;
        double partial = sell_qty - prev_qty;
        double sell_vwap = (prev_cost + partial * sell_bids->prices[lvl]) / sell_qty;

        // EXACT fee formula: (sell/buy * combined_fee_mult - 1) * 10000
        double net_bps = ((sell_vwap / buy_vwap) * cfg.combined_fee_mult - 1.0) * params::tuning::BPS_SCALE;

        if (net_bps >= cfg.min_spread_bps) {
            best_qty = qty;
            best_buy_vwap = buy_vwap;
            best_sell_vwap = sell_vwap;
            best_net_bps = net_bps;
        } else {
            break;
        }
    }

    if (best_qty < cfg.min_qty) {
        return result;
    }

    // Calculate PnL
    double sell_qty = best_qty * buy_fee_mult;
    double buy_cost = best_qty * best_buy_vwap;
    double sell_proceeds = sell_qty * best_sell_vwap * sell_fee_mult;

    result.optimal_qty = best_qty;
    result.buy_vwap = best_buy_vwap;
    result.sell_vwap = best_sell_vwap;
    result.net_spread_bps = best_net_bps;
    result.pnl = sell_proceeds - buy_cost;
    result.profitable = true;

    return result;
}

#else  // x86 or scalar fallback

[[gnu::hot, gnu::flatten]]
inline FastPairArbResult verify_pair_arb_simd(
    const FlatOrderbook* buy_asks,
    const FlatOrderbook* sell_bids,
    const FastPairArbConfig& cfg)
{
    FastPairArbResult result{};

    // L1 Quick Screen
    if (buy_asks->n_levels == 0 || sell_bids->n_levels == 0) {
        return result;
    }

    double l1_buy = buy_asks->best_price;
    double l1_sell = sell_bids->best_price;
    // EXACT fee formula: (sell/buy * combined_fee_mult - 1) * 10000
    double l1_spread = ((l1_sell / l1_buy) * cfg.combined_fee_mult - 1.0) * params::tuning::BPS_SCALE;

    if (l1_spread < cfg.min_spread_bps) {
        return result;
    }

    // Use pre-computed fee multipliers from config
    const double buy_fee_mult = cfg.buy_fee_mult;
    const double sell_fee_mult = cfg.sell_fee_mult;
    double max_sell_input = sell_bids->total_qty / buy_fee_mult;

    double best_qty = 0.0;
    double best_buy_vwap = 0.0;
    double best_sell_vwap = 0.0;
    double best_net_bps = 0.0;

    const size_t n_buy = buy_asks->n_levels;
    const size_t n_sell = sell_bids->n_levels;

    for (size_t i = 0; i < n_buy; ++i) {
        double qty = buy_asks->cum_qty[i];
        if (qty > max_sell_input) break;
        if (qty < cfg.min_qty) continue;

        double buy_vwap = buy_asks->cum_cost[i] / qty;
        double sell_qty = qty * buy_fee_mult;

        if (sell_qty > sell_bids->total_qty) break;

        // Binary search for sell level
        size_t lvl = 0;
        while (lvl < n_sell && sell_bids->cum_qty[lvl] < sell_qty) ++lvl;
        if (lvl >= n_sell) break;

        double prev_qty = (lvl > 0) ? sell_bids->cum_qty[lvl - 1] : 0.0;
        double prev_cost = (lvl > 0) ? sell_bids->cum_cost[lvl - 1] : 0.0;
        double partial = sell_qty - prev_qty;
        double sell_vwap = (prev_cost + partial * sell_bids->prices[lvl]) / sell_qty;

        // EXACT fee formula: (sell/buy * combined_fee_mult - 1) * 10000
        double net_bps = ((sell_vwap / buy_vwap) * cfg.combined_fee_mult - 1.0) * params::tuning::BPS_SCALE;

        if (net_bps >= cfg.min_spread_bps) {
            best_qty = qty;
            best_buy_vwap = buy_vwap;
            best_sell_vwap = sell_vwap;
            best_net_bps = net_bps;
        } else {
            break;
        }
    }

    if (best_qty < cfg.min_qty) {
        return result;
    }

    double sell_qty = best_qty * buy_fee_mult;
    double buy_cost = best_qty * best_buy_vwap;
    double sell_proceeds = sell_qty * best_sell_vwap * sell_fee_mult;

    result.optimal_qty = best_qty;
    result.buy_vwap = best_buy_vwap;
    result.sell_vwap = best_sell_vwap;
    result.net_spread_bps = best_net_bps;
    result.pnl = sell_proceeds - buy_cost;
    result.profitable = true;

    return result;
}

#endif

// =============================================================================
// ULTRA-FAST L3 CHECK (Branchless)
// =============================================================================

/**
 * Ultra-fast L3 check using only top 3 levels.
 * Completely branchless after initial validation.
 * Target: ~20ns
 */
[[gnu::hot, gnu::always_inline]]
inline FastPairArbResult verify_pair_arb_l3_simd(
    const FlatOrderbook* buy_asks,
    const FlatOrderbook* sell_bids,
    const FastPairArbConfig& cfg)
{
    FastPairArbResult result{};

    // Quick validation (only branches)
    if (buy_asks->n_levels < params::strategies::pair_arb::L3_MAX_LEVELS ||
        sell_bids->n_levels < params::strategies::pair_arb::L3_MAX_LEVELS) {
        return result;
    }

    // Use pre-computed fee multipliers from config
    const double buy_fee_mult = cfg.buy_fee_mult;
    const double sell_fee_mult = cfg.sell_fee_mult;

    // Use L3 quantities
    constexpr size_t L3 = params::strategies::pair_arb::L3_LEVEL_INDEX;
    double buy_qty = buy_asks->cum_qty[L3];
    double sell_input = sell_bids->cum_qty[L3];

    // Min of both sides
    double qty = (buy_qty < sell_input / buy_fee_mult) ? buy_qty : sell_input / buy_fee_mult;

    // Branchless min_qty check using conditional select
    double qty_valid = (qty >= cfg.min_qty) ? qty : 0.0;

    if (qty_valid == 0.0) return result;

    // VWAPs from pre-computed arrays
    double buy_vwap = buy_asks->cum_cost[L3] / buy_asks->cum_qty[L3];
    double sell_qty = qty_valid * buy_fee_mult;

    // Find sell VWAP at L3 (direct lookup since we know level)
    double sell_vwap = sell_bids->cum_cost[L3] / sell_bids->cum_qty[L3];

    // EXACT fee formula: (sell/buy * combined_fee_mult - 1) * 10000
    double net_bps = ((sell_vwap / buy_vwap) * cfg.combined_fee_mult - 1.0) * params::tuning::BPS_SCALE;

    // Branchless profitable check
    double profitable_mask = (net_bps >= cfg.min_spread_bps) ? 1.0 : 0.0;

    result.optimal_qty = qty_valid * profitable_mask;
    result.buy_vwap = buy_vwap;
    result.sell_vwap = sell_vwap;
    result.net_spread_bps = net_bps;
    result.pnl = (sell_qty * sell_vwap * sell_fee_mult - qty_valid * buy_vwap) * profitable_mask;
    result.profitable = (profitable_mask > 0.0);

    return result;
}

}  // namespace flat_ob
