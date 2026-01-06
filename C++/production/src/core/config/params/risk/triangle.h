#pragma once

#include <cstddef>
#include <cstdint>

namespace params {

// =============================================================================
// RISK - Triangle parameters
// =============================================================================

namespace risk {
    // Triangle Sequential Execution Defaults
    constexpr double TRI_MIN_EDGE_BPS            = 5.0;    // Minimum edge for triangle
    constexpr double TRI_TARGET_NOTIONAL_USD     = 1000.0; // Target triangle size
    constexpr double TRI_MIN_NOTIONAL_USD        = 10.0;   // Minimum viable triangle
    constexpr double TRI_MAX_EDGE_BPS            = 500.0;  // Sanity check threshold
    constexpr double TRI_MAX_SLIP_BPS            = 30.0;   // Max slippage for triangle
    constexpr double TRI_BALANCE_BUFFER          = 0.02;   // 2% balance buffer for triangle

    // Burst executor fill thresholds
    constexpr double BURST_HIGH_FILL_THRESHOLD   = 0.95;    // 95% fill = considered filled; LEGACY / UNUSED (async/burst only)
    constexpr double BURST_LOW_FILL_THRESHOLD    = 0.1;     // 10% fill = partial fill threshold; LEGACY / UNUSED (async/burst only)
    constexpr double FILL_NEAR_COMPLETE_THRESHOLD= 0.99;    // 99% fill = treat as complete
    constexpr double BURST_IMBALANCE_THRESHOLD   = 0.1;     // 10% imbalance triggers unwind; LEGACY / UNUSED (async/burst only)
    constexpr double BURST_DEFAULT_MIN_FILL_RATIO= 0.5;     // 50% minimum acceptable fill; LEGACY / UNUSED (async/burst only)
    constexpr double BURST_DEFAULT_EXIT_SLIP_BPS = 50.0;    // Max exit slippage tolerance; LEGACY / UNUSED (async/burst only)
    constexpr int    BURST_UNWIND_TIMEOUT_DIVISOR= 5;       // UNWIND_ORDER_TIMEOUT_NS / 5 for burst unwind; LEGACY / UNUSED (async/burst only)
    constexpr int    BURST_IMBALANCE_RATIO_MULT  = 3;       // BURST_IMBALANCE_THRESHOLD * 3 for max imbalance; LEGACY / UNUSED (async/burst only)

    // Burst executor partial fill threshold (for FAILED status)
    constexpr double BURST_MIN_PARTIAL_FILL      = 0.3;     // <30% total fill = FAILED; LEGACY / UNUSED (async/burst only)
}

// =============================================================================
// STRATEGIES - Triangle
// =============================================================================

namespace strategies {
    namespace triangle {
        constexpr size_t L3_LEVEL_INDEX = 2;     // Index for level 3 in zero-based depth array
        constexpr uint32_t L3_MAX_LEVELS = 3;    // Number of depth levels to consider for L3 shortcuts
    }
}

} // namespace params
