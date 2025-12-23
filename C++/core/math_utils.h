#pragma once

/**
 * math_utils.h - Shared Mathematical Utilities
 *
 * Consolidated helper functions for common calculations used across
 * the trading system. Eliminates code duplication and ensures consistency.
 */

#include "units.h"
#include <cmath>  // for std::isfinite

// =============================================================================
// CONSTANTS
// =============================================================================

#ifdef __cplusplus
static constexpr double MIN_EDGE_THRESHOLD = 1e-9;
#else
#define MIN_EDGE_THRESHOLD 1e-9
#endif

// =============================================================================
// BPS CONVERSIONS
// =============================================================================

/**
 * Convert basis points to a decimal rate.
 * Example: bps_to_rate(10.0) = 0.001 (10 bps = 0.1%)
 */
static inline double bps_to_rate(double bps_value) {
    return bps_value / BPS_SCALE;
}

/**
 * Convert a decimal rate to basis points.
 * Example: rate_to_bps(0.001) = 10.0 (0.1% = 10 bps)
 */
static inline double rate_to_bps(double rate) {
    return rate * BPS_SCALE;
}

// =============================================================================
// FEE CALCULATIONS
// =============================================================================

/**
 * Compute fee multiplier from fee in basis points.
 * Used for multiplicative fee model: amount_after_fee = amount * fee_multiplier(fee_bps)
 *
 * Example: fee_multiplier(10.0) = 0.999 (10 bps fee means you keep 99.9%)
 */
static inline double fee_multiplier(double fee_bps) {
    return 1.0 - (fee_bps / BPS_SCALE);
}

/**
 * Compute combined fee multiplier for multiple legs.
 * fee_multiplier_3x(f1, f2, f3) = fee_multiplier(f1) * fee_multiplier(f2) * fee_multiplier(f3)
 */
[[maybe_unused]]
static inline double fee_multiplier_3x(double fee_bps_1, double fee_bps_2, double fee_bps_3) {
    return fee_multiplier(fee_bps_1) * fee_multiplier(fee_bps_2) * fee_multiplier(fee_bps_3);
}

// =============================================================================
// EDGE / PNL CALCULATIONS
// =============================================================================

/**
 * Calculate edge in basis points given final and initial quantities.
 * Positive = profit, negative = loss.
 *
 * Example: calc_edge_bps(100.5, 100.0) = 50.0 (50 bps profit)
 */
static inline double calc_edge_bps(double final_qty, double initial_qty) {
    return ((final_qty / initial_qty) - 1.0) * BPS_SCALE;
}

/**
 * Calculate realized PnL (absolute, not percentage).
 * Positive = profit, negative = loss.
 */
static inline double calc_realized_pnl(double final_qty, double start_qty) {
    return final_qty - start_qty;
}

// =============================================================================
// SPREAD CALCULATIONS
// =============================================================================

/**
 * Calculate spread in basis points between bid and ask.
 * Always positive for valid quotes (ask > bid).
 */
static inline double spread_bps(double bid, double ask) {
    return ((ask / bid) - 1.0) * BPS_SCALE;
}

/**
 * Calculate gross spread in basis points (sell_price - buy_price) / buy_price.
 * Positive when sell > buy (arbitrage opportunity exists).
 */
static inline double gross_spread_bps(double sell_price, double buy_price) {
    return ((sell_price - buy_price) / buy_price) * BPS_SCALE;
}

/**
 * Calculate slippage in basis points: how much actual deviates from expected.
 * Positive = worse than expected, negative = better than expected.
 */
static inline double slippage_bps(double expected_price, double actual_price) {
    return ((actual_price / expected_price) - 1.0) * BPS_SCALE;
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

/**
 * Determine trade side and quantity for an inverted pair.
 *
 * @param inverted 0 for normal pair, 1 for inverted
 * @param bid Current bid price
 * @param ask Current ask price
 * @param amount Amount to trade (in base currency terms)
 * @param out_is_buy Output: 1 if buy order, 0 if sell order
 * @param out_qty Output: Order quantity
 * @param out_price Output: Limit price to use
 */
static inline void get_trade_params(int inverted, double bid, double ask, double amount,
                                    int *out_is_buy, double *out_qty, double *out_price) {
    if (inverted == 0) {
        // Normal pair: sell base, receive quote
        *out_is_buy = 0;
        *out_qty = amount;
        *out_price = bid;
    } else {
        // Inverted pair: buy base (which is really selling in exchange terms)
        *out_is_buy = 1;
        *out_qty = amount / ask;
        *out_price = ask;
    }
}

// =============================================================================
// VALIDATION HELPERS
// =============================================================================

/**
 * Check if all three prices in a triangle are valid (positive).
 */
static inline bool prices_valid_3x(double p1, double p2, double p3) {
    return p1 > 0.0 && p2 > 0.0 && p3 > 0.0;
}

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
[[nodiscard]] static inline bool route_valid(double pnl, double edge) {
    return (edge > MIN_EDGE_THRESHOLD) && std::isfinite(pnl);
}

// =============================================================================
// TRIANGLE CALCULATIONS
// =============================================================================

/**
 * Calculate triangle arbitrage final value.
 * final = start_qty * p1 * p2 * p3 * fee_multiplier
 */
[[maybe_unused]]
static inline double calc_triangle_final(double start_qty, double p1, double p2, double p3,
                                         double tri_fee_mult) {
    return start_qty * p1 * p2 * p3 * tri_fee_mult;
}

/**
 * Calculate triangle edge directly from prices and fees.
 * Returns edge as a decimal (not bps).
 */
[[maybe_unused]]
static inline double calc_triangle_edge(double p1, double p2, double p3, double tri_fee_mult) {
    return (p1 * p2 * p3 * tri_fee_mult) - 1.0;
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
