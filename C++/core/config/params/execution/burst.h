#pragma once

namespace params {

// =============================================================================
// EXECUTION - Burst
// =============================================================================

namespace apps {
    // Sync-only trading mode (hard disables async/burst paths)
    constexpr bool   ENABLE_BURST_EXECUTION   = false;

    // Burst/unwind behavior toggles
    constexpr int    BURST_USE_MARKET_EXIT   = 0;      // Use IOC/market exits when true; LEGACY / UNUSED (async/burst only)
    constexpr int    BURST_ENABLE_PARTIAL_UNWIND = 1;  // Allow partial unwind when true; LEGACY / UNUSED (async/burst only)
    constexpr int    BURST_LOG_ALL_BURSTS    = 0;      // Log all bursts when true; LEGACY / UNUSED (async/burst only)
    constexpr int    UNWIND_ENABLE_COMPLETE_CYCLE = 1; // Finish triangle on unwind when true; LEGACY / UNUSED (async/burst only)
    constexpr int    UNWIND_ENABLE_BEST_PATH = 0;      // Enable BFS path search when true; LEGACY / UNUSED (async/burst only)
    constexpr int    UNWIND_PREFER_REVERSE_PATH = 1;   // Prefer direct reversal when true; LEGACY / UNUSED (async/burst only)
}

} // namespace params
