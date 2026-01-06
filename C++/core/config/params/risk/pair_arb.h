#pragma once

namespace params {

// =============================================================================
// RISK - Pair arb parameters
// =============================================================================

namespace risk {
    // Pair Arb Execution Defaults
    constexpr double PAIR_MIN_EDGE_BPS           = 3.0;    // Minimum edge for pair arb
    constexpr double PAIR_MAX_SLIP_BPS           = 50.0;   // Max slippage for pair arb
    constexpr double PAIR_MAX_NOTIONAL_USD       = 1000.0; // Max per-leg pair arb size
    constexpr double PAIR_MAX_EDGE_SANITY_BPS    = 100.0;  // Sanity check: reject edges > this
    constexpr double PAIR_MIN_NOTIONAL_USD       = 10.0;   // Minimum viable pair arb size; LEGACY / UNUSED
    constexpr double PAIR_BALANCE_BUFFER         = 0.01;   // 1% balance buffer for pair arb
    constexpr double PAIR_DEPTH_BALANCE_BUFFER   = 0.02;   // 2% balance buffer for depth verification
    constexpr double PAIR_MIN_QTY                = 0.0001; // Min quantity for pair arb inline verification
    constexpr double PAIR_DEFAULT_QTY            = 1.0;    // Default base qty for pair arb sizing

    // Pair arb executor defaults
    constexpr double PAIR_ARB_MAX_IMBALANCE_RATIO    = 0.3;     // Max imbalance ratio before unwind

    // Pair arb depth verification pre-flight thresholds
    constexpr double PAIR_DEPTH_MIN_QTY              = 0.01;    // Skip if best level qty < this
    constexpr double PAIR_DEPTH_MIN_TOTAL            = 0.1;     // Skip if sum(top 3 levels) < this
}

// =============================================================================
// STRATEGIES - Pair arb
// =============================================================================

namespace strategies {
    namespace pair_arb {
        constexpr int PAIR_HASH_PROBE_LIMIT = 8;   // Max linear probes when looking up sparse pair hash
        constexpr int UNROLLED_VENUE_COUNT = 4;    // Specialized scan path venue count
        constexpr size_t L3_LEVEL_INDEX = 2;       // Index for level 3 in zero-based depth array
        constexpr uint32_t L3_MAX_LEVELS = 3;      // Number of depth levels to consider for L3 shortcuts
    }
}

} // namespace params
