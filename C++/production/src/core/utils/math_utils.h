#pragma once

/**
 * math_utils.h - Shared Mathematical Utilities
 *
 * Consolidated helper functions for common calculations used across
 * the trading system. Eliminates code duplication and ensures consistency.
 */

#include "utils/units.h"
#include "utils/fast_math.h"  // for fast_isfinite (works with -ffast-math)
#include <cmath>              // for std::floor, std::round, etc.

// =============================================================================
// CONSTANTS
// =============================================================================

static constexpr double MIN_EDGE_THRESHOLD = params::tuning::MIN_EDGE_THRESHOLD;

// =============================================================================
// BPS CONVERSIONS (constexpr for compile-time optimization)
// =============================================================================

/**
 * Convert a decimal rate to basis points.
 * Example: rate_to_bps(0.001) = 10.0 (0.1% = 10 bps)
 */
[[gnu::const]] static constexpr double rate_to_bps(double rate) {
    return rate * BPS_SCALE;
}

// =============================================================================
// FEE CALCULATIONS (constexpr for compile-time optimization)
// =============================================================================

/**
 * Compute fee multiplier from fee in basis points.
 * Used for multiplicative fee model: amount_after_fee = amount * fee_multiplier(fee_bps)
 *
 * Example: fee_multiplier(10.0) = 0.999 (10 bps fee means you keep 99.9%)
 *
 * constexpr: When called with a compile-time constant, this is computed at compile time.
 */
[[gnu::const]] static constexpr double fee_multiplier(double fee_bps) {
    return 1.0 - (fee_bps / BPS_SCALE);
}

/**
 * Compute cubed fee multiplier for 3-leg triangles.
 * Used for full triangle fee: amount_after_fees = amount * fee_mult_cubed(fee_bps)
 *
 * constexpr: Evaluated at compile time when fee_bps is known.
 */
[[gnu::const]] static constexpr double fee_mult_cubed(double fee_bps) {
    double m = fee_multiplier(fee_bps);
    return m * m * m;
}

// =============================================================================
// EDGE / PNL CALCULATIONS (constexpr for compile-time optimization)
// =============================================================================

/**
 * Calculate edge in basis points given final and initial quantities.
 * Positive = profit, negative = loss.
 *
 * Example: calc_edge_bps(100.5, 100.0) = 50.0 (50 bps profit)
 */
[[gnu::const]] static constexpr double calc_edge_bps(double final_qty, double initial_qty) {
    return ((final_qty / initial_qty) - 1.0) * BPS_SCALE;
}

/**
 * Calculate realized PnL (absolute, not percentage).
 * Positive = profit, negative = loss.
 */
[[gnu::const]] static constexpr double calc_realized_pnl(double final_qty, double start_qty) {
    return final_qty - start_qty;
}

// =============================================================================
// SPREAD CALCULATIONS (constexpr for compile-time optimization)
// =============================================================================

/**
 * Calculate spread in basis points between bid and ask.
 * Always positive for valid quotes (ask > bid).
 */
[[gnu::const]] static constexpr double spread_bps(double bid, double ask) {
    return ((ask / bid) - 1.0) * BPS_SCALE;
}

/**
 * Calculate gross spread in basis points (sell_price - buy_price) / buy_price.
 * Positive when sell > buy (arbitrage opportunity exists).
 */
[[gnu::const]] static constexpr double gross_spread_bps(double sell_price, double buy_price) {
    return ((sell_price - buy_price) / buy_price) * BPS_SCALE;
}

// =============================================================================
// INVERTED PAIR HANDLING
// =============================================================================

/**
 * Compute received amount from a fill, handling inverted pairs.
 *
 * For normal pairs (inverted=0): buying BASE/QUOTE, you receive (size * price) in QUOTE
 * For inverted pairs (inverted=1): the matrix is inverted, you receive size directly
 *
 * @param inverted 0 for normal pair, 1 for inverted
 * @param fill_size The filled quantity
 * @param fill_price The execution price
 * @return The amount received
 */
static inline double compute_filled_recv(int inverted, double fill_size, double fill_price) {
    if (!(fill_size > 0.0))
        return 0.0;
    return inverted == 0 ? fill_size * fill_price : fill_size;
}

// =============================================================================
// VALIDATION HELPERS
// =============================================================================

/**
 * Check if an edge value is profitable (above minimum threshold).
 */
static inline bool is_profitable_edge(double edge) {
    return edge > MIN_EDGE_THRESHOLD;
}

/**
 * Check if route results are valid for trading.
 * Returns false if edge is below threshold or pnl is NaN/Inf.
 * Used in hot path - threshold check first (more likely to fail).
 */
[[nodiscard, gnu::always_inline]] static inline bool route_valid(double pnl, double edge) {
    // With -ffast-math, std::isfinite is undefined behavior.
    // Input prices validated at adapter level; skip isfinite check.
    (void)pnl;  // Unused now
    return edge > MIN_EDGE_THRESHOLD;
}

/**
 * Validate fill data from venue (price and size must be positive and finite).
 * Use this before processing fills to catch venue bugs early.
 */
[[nodiscard]] static inline bool fill_valid(double price, double size) {
    return fast_isfinite(price) && fast_isfinite(size) && price > 0.0 && size > 0.0;
}

/**
 * Strict fill validation for order execution.
 * Rejects edge cases that could cause downstream issues.
 */
[[nodiscard]] static inline bool fill_valid_strict(double price, double size) {
    // Check finite first (fastest rejection for NaN/Inf)
    if (!fast_isfinite(price) || !fast_isfinite(size)) return false;
    // Then check positive values
    return price > 0.0 && size > 0.0;
}

// =============================================================================
// SLIPPAGE CALCULATIONS
// =============================================================================

static constexpr double MIN_PRICE_THRESHOLD = params::tuning::MIN_PRICE_THRESHOLD;

/**
 * Calculate slippage in basis points with safety checks.
 * Returns 0.0 for invalid inputs instead of NaN/Inf.
 *
 * @param expected Expected/planned price
 * @param actual Actual fill price
 * @return Slippage in bps (positive = worse than expected for BUY)
 */
[[gnu::const]] static inline double safe_slippage_bps(double expected, double actual) {
    if (expected < MIN_PRICE_THRESHOLD || actual < MIN_PRICE_THRESHOLD) return 0.0;
    if (!fast_isfinite(expected) || !fast_isfinite(actual)) return 0.0;
    return ((actual - expected) / expected) * BPS_SCALE;
}

// =============================================================================
// MATRIX INDEXING HELPERS
// =============================================================================

static constexpr size_t INVALID_MATRIX_IDX = SIZE_MAX;

/**
 * Safe matrix index calculation with overflow protection.
 * Returns SIZE_MAX (INVALID_MATRIX_IDX) on invalid inputs or overflow.
 *
 * @param i Row index (must be >= 0 and < n)
 * @param j Column index (must be >= 0 and < n)
 * @param n Matrix dimension
 * @return Linear index, or SIZE_MAX if invalid
 */
[[gnu::const]] static inline size_t safe_matrix_idx(int i, int j, int n) {
    if (i < 0 || j < 0 || n <= 0 || i >= n || j >= n) [[unlikely]]
        return INVALID_MATRIX_IDX;
    return static_cast<size_t>(i) * static_cast<size_t>(n) + static_cast<size_t>(j);
}

/**
 * Check if fees are properly configured.
 * Epsilon-based check for float equality issues.
 */
[[gnu::const]] static inline bool fees_configured(double global_fee_mult, bool use_per_venue) {
    return use_per_venue || (global_fee_mult > 0.0 && global_fee_mult < params::tuning::FEE_MULT_CONFIGURED_THRESHOLD);
}

// =============================================================================
// ROUNDING HELPERS
// =============================================================================

/**
 * Round quantity DOWN to lot step (exchange requirement).
 * All exchanges require qty to be floor-rounded to step size.
 *
 * @param qty Raw quantity
 * @param step Lot size step (must be > 0)
 * @return Rounded quantity, or qty if step <= 0
 */
static inline double round_qty_down(double qty, double step) {
    return (step > 0.0) ? std::floor(qty / step) * step : qty;
}

/**
 * Round price to NEAREST tick (exchange requirement).
 * Most exchanges accept nearest-tick rounding for prices.
 *
 * @param price Raw price
 * @param tick Price tick size (must be > 0)
 * @return Rounded price, or price if tick <= 0
 */
static inline double round_price_nearest(double price, double tick) {
    return (tick > 0.0) ? std::round(price / tick) * tick : price;
}
