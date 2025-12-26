#pragma once
#include <stdint.h>

#ifdef __cplusplus
extern "C"
{
#endif

    /**
     * Tick data structure for price updates.
     *
     * IMPORTANT: ts_ns clock source requirements for stale detection:
     * - For oldest_leg_age_ns in result_t to be meaningful, ts_ns MUST use
     *   the same clock source as ticks_now_ns() (local monotonic TSC time).
     * - If adapters use exchange timestamps, stale detection will not work
     *   correctly (clock skew between exchange and local system).
     *
     * Recommended: Use ticks_now_ns() at tick ingest time, not exchange ts.
     */
    typedef struct tick_t
    {
        int i_1b;           // 1-based currency index i
        int j_1b;           // 1-based currency index j
        int venue_id;       // Exchange/venue identifier
        double bid;         // Best bid price
        double ask;         // Best ask price
        uint64_t ts_ns;     // Timestamp in nanoseconds (use ticks_now_ns() for stale detection)
    } tick_t;

#ifdef __cplusplus
}  // extern "C"

// C++ inline version - avoids function call overhead (~10-20ns savings)
// Uses timer::mono_ns() directly via TSC for minimal latency
#include "utils/timer.h"

[[gnu::always_inline]] inline uint64_t ticks_now_ns() {
    return timer::mono_ns();
}

#else
    // C declaration for external linkage (fallback, rarely used)
    uint64_t ticks_now_ns(void);
#endif
