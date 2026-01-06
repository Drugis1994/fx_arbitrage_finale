#pragma once

namespace params {

// =============================================================================
// EXECUTION - Burst
// =============================================================================
// NOTE: Sync-only build (Run.cpp static_assert) => burst params are DEAD here.

namespace apps {
    // Sync-only trading mode (hard disables async/burst paths)
    constexpr bool   ENABLE_BURST_EXECUTION   = false;  // DEAD in sync-only build

    // Burst/unwind behavior toggles
    constexpr int    BURST_USE_MARKET_EXIT   = 0;      // DEAD in sync-only build (async/burst only)
    constexpr int    BURST_ENABLE_PARTIAL_UNWIND = 1;  // DEAD in sync-only build (async/burst only)
    constexpr int    BURST_LOG_ALL_BURSTS    = 0;      // DEAD in sync-only build (async/burst only)
    constexpr int    UNWIND_ENABLE_COMPLETE_CYCLE = 1; // DEAD in sync-only build (async/burst only)
    constexpr int    UNWIND_ENABLE_BEST_PATH = 0;      // DEAD in sync-only build (async/burst only)
    constexpr int    UNWIND_PREFER_REVERSE_PATH = 1;   // DEAD in sync-only build (async/burst only)
}

} // namespace params
