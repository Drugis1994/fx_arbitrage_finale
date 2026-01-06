#pragma once

namespace params {

// =============================================================================
// EXECUTION - CPU pinning
// =============================================================================

namespace apps {
    // Burst executor CPU pinning
    constexpr int    BURST_SENDER_CORE       = 2;      // Order sender core; LEGACY / UNUSED
    constexpr int    BURST_RECONCILER_CORE   = 3;      // Fill reconciler core; LEGACY / UNUSED
    constexpr int    BURST_SENDER_CORE_DEFAULT = -1;   // Default: no pinning; LEGACY / UNUSED (async/burst only)
    constexpr int    BURST_RECONCILER_CORE_DEFAULT = -1; // Default: no pinning; LEGACY / UNUSED (async/burst only)

    // Pair arb executor CPU pinning
    constexpr int    PAIR_ARB_SENDER_CORE_DEFAULT = -1;   // Default: no pinning
    constexpr int    PAIR_ARB_RECONCILER_CORE_DEFAULT = -1; // Default: no pinning

    // Unwind executor CPU pinning
    constexpr int    UNWIND_EXECUTOR_CORE_DEFAULT = -1;  // Default: no pinning; LEGACY / UNUSED (async/burst only)
}

} // namespace params
