#pragma once

#include <cstdint>

namespace params {

// =============================================================================
// RISK - Unwind parameters
// =============================================================================

namespace risk {
    // Unwind execution slippage tolerances (basis points)
    constexpr double UNWIND_SLIPPAGE_LOW_BPS     = 10.0;    // Conservative slippage for LOW urgency; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_SLIPPAGE_NORMAL_BPS  = 25.0;    // Normal urgency slippage; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_SLIPPAGE_HIGH_BPS    = 50.0;    // High urgency slippage; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_SLIPPAGE_CRITICAL_BPS= 0.0;     // No limit for CRITICAL (accept any); LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_SPREAD_THRESHOLD_BPS = 50.0;    // Spread threshold for unwind; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_ADVERSE_MOVE_BPS     = 30.0;    // Adverse move threshold; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_TOLERANCE_BPS        = 10.0;    // Tolerance for price verification; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_SLICE_THRESHOLD_PCT  = 10.0;    // % of top-of-book for slicing; LEGACY / UNUSED (async/burst only)
    constexpr int    MAX_UNWIND_SLICES           = 4;       // Maximum number of slices (different from UNWIND_MAX_SLICES macro); LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_ADVERSE_CRITICAL_BPS = 100.0;   // Adverse move for CRITICAL urgency; LEGACY / UNUSED
    constexpr double UNWIND_ADVERSE_CRITICAL_MULTIPLIER = 2.0; // MAX_EDGE_BPS multiplier threshold; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_ADVERSE_LOW_BPS      = 5.0;     // Adverse move threshold for LOW urgency; LEGACY / UNUSED (async/burst only)
    constexpr uint64_t UNWIND_LOW_ELAPSED_NS     = 100'000'000ULL;   // 100ms for LOW urgency; LEGACY / UNUSED (async/burst only)
    constexpr uint64_t UNWIND_BUSY_WAIT_NS       = 100'000ULL;       // 100μs busy wait; LEGACY / UNUSED (async/burst only)

    // Unwind tolerance multipliers by urgency (for calculate_limit_price)
    constexpr double UNWIND_TOLERANCE_LOW            = 0.5;     // LOW urgency: 50% of spread; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_TOLERANCE_NORMAL         = 1.0;     // NORMAL: 100% of spread; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_TOLERANCE_HIGH           = 2.0;     // HIGH: 200% of spread; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_TOLERANCE_CRITICAL       = 5.0;     // CRITICAL: 500% of spread; LEGACY / UNUSED (async/burst only)

    // Unwind/slicing thresholds
    constexpr double UNWIND_FEE_APPROXIMATION        = 0.9999;  // 1 bps fee approximation (1 - 0.01%); LEGACY / UNUSED (async/burst only)
    constexpr double FILL_TOLERANCE_FACTOR           = 0.999;   // 10 bps fill tolerance (1 - 0.1%); LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_EXEC_COST_DEFAULT_BPS    = 5.0;     // Default execution cost estimate; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_EXEC_COST_COMPLETE_BPS   = 3.0;     // Execution cost for complete cycle; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_SLICE_TOLERANCE_BASE     = 1.0;     // Base tolerance multiplier for slicing; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_SLICE_TOLERANCE_INCREMENT= 0.5;     // Tolerance increment per slice; LEGACY / UNUSED (async/burst only)
    constexpr double UNWIND_RESIDUAL_THRESHOLD       = 0.001;   // Remaining qty < this treated as zero; LEGACY / UNUSED (async/burst only)

    // Unwind cost estimation factor
    constexpr double UNWIND_COST_ESTIMATE_FACTOR     = 0.001;   // 0.1% rough cost estimate; LEGACY / UNUSED (async/burst only)
}

} // namespace params
