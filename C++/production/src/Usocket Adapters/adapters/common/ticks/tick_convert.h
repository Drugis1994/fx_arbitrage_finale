#pragma once
// =============================================================================
// Tick Conversion - FP-Robust Price to Tick Conversion
// =============================================================================
//
// CRITICAL: Raw floor/ceil on double has edge cases!
// price * tick_recip can be 123.00000000002 and floor gives wrong tick.
//
// This module provides epsilon-protected conversion that handles:
//   - FP noise from multiplication
//   - Side-correct rounding (floor for bids, ceil for asks)
//   - Consistent behavior across venues
//
// Usage:
//   int64_t bid_tick = tick::bid_to_tick(price, tick_recip);
//   int64_t ask_tick = tick::ask_to_tick(price, tick_recip);
//   double price_out = tick::to_price(tick, tick_size);

#include <cmath>
#include <cstdint>
#include "core/config/params.h"

namespace tick {

// =============================================================================
// EPSILON PROTECTION (from params.h)
// =============================================================================
// Epsilon = 0.5 means we tolerate up to half a tick of FP noise.
// This is safe because:
//   - Valid prices are always exact multiples of tick_size
//   - FP noise from multiplication is << 0.5 ticks
//   - We're rounding to nearest valid tick anyway
constexpr double TICK_EPSILON = params::tuning::TICK_EPSILON;

// =============================================================================
// SIDE-CORRECT CONVERSION (price -> tick)
// =============================================================================

// Bid: floor with epsilon tolerance
// "You can't bid higher than the tick grid allows"
// Example: price=100.019, tick_size=0.01, tick_recip=100
//   raw = 100.019 * 100 = 10001.9 (or 10001.900000001 due to FP)
//   floor(10001.9 + 0.5) = floor(10002.4) = 10002
//   But wait - that's wrong! We want 10001.
//
// CORRECTION: For bids we want floor, so we should NOT add epsilon.
// The epsilon is to handle cases like 10002.0000001 -> 10002
// So we add a SMALL epsilon, not 0.5
constexpr double FP_EPSILON = params::tuning::FP_EPSILON;

[[gnu::always_inline]]
inline int64_t bid_to_tick(double price, double tick_recip) noexcept {
    // Floor: round down to nearest tick
    // Add tiny epsilon to handle 99.999999999 -> 100
    double raw = price * tick_recip;
    return static_cast<int64_t>(std::floor(raw + FP_EPSILON));
}

// Ask: ceil with epsilon tolerance
// "You can't ask lower than the tick grid allows"
[[gnu::always_inline]]
inline int64_t ask_to_tick(double price, double tick_recip) noexcept {
    // Ceil: round up to nearest tick
    // Subtract tiny epsilon to handle 100.000000001 -> 100
    double raw = price * tick_recip;
    return static_cast<int64_t>(std::ceil(raw - FP_EPSILON));
}

// =============================================================================
// GENERIC CONVERSION (use when side doesn't matter)
// =============================================================================

// Round to nearest tick (standard rounding)
[[gnu::always_inline]]
inline int64_t to_tick(double price, double tick_recip) noexcept {
    double raw = price * tick_recip;
    return static_cast<int64_t>(std::round(raw));
}

// =============================================================================
// REVERSE CONVERSION (tick -> price)
// =============================================================================

[[gnu::always_inline]]
inline double to_price(int64_t tick, double tick_size) noexcept {
    return static_cast<double>(tick) * tick_size;
}

// =============================================================================
// SPREAD CALCULATION IN TICKS
// =============================================================================

// Spread between best bid and ask in ticks
// Positive = normal market, zero = locked, negative = crossed
[[gnu::always_inline]]
inline int64_t spread_ticks(int64_t bid_tick, int64_t ask_tick) noexcept {
    return ask_tick - bid_tick;
}

// Check if spread is valid (not crossed)
[[gnu::always_inline]]
inline bool is_valid_spread(int64_t bid_tick, int64_t ask_tick) noexcept {
    return ask_tick > bid_tick;  // Strictly greater = valid market
}

// =============================================================================
// UTILITY: Pre-compute reciprocal
// =============================================================================

// Compute 1/tick_size with maximum precision
// Call once per instrument, cache the result
inline double compute_tick_recip(double tick_size) noexcept {
    return 1.0 / tick_size;
}

}  // namespace tick
