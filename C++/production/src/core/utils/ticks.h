#pragma once
#include <stdint.h>

#ifdef __cplusplus
extern "C"
{
#endif

    typedef uint64_t tick_time_t;

    /**
     * Tick data structure for price updates.
     *
     * IMPORTANT: ts_cycles stores local monotonic cycles (TSC/CNTVCT), not wall time.
     * - For oldest_leg_age_* fields in result_t to be meaningful, ts_cycles MUST use
     *   the same clock source as ticks_now_cycles() (local monotonic cycles).
     * - If adapters use exchange timestamps here, stale detection will break
     *   (clock skew between exchange and local system).
     *
     * Recommended: Use ticks_now_cycles() at tick ingest time, not exchange ts.
     */
    typedef struct tick_t
    {
        int i_1b;           // 1-based currency index i
        int j_1b;           // 1-based currency index j
        int venue_id;       // Exchange/venue identifier
        double bid;         // Best bid price
        double ask;         // Best ask price
        tick_time_t ts_cycles; // Timestamp in cycles (TSC/CNTVCT)
    } tick_t;

#ifdef __cplusplus
}  // extern "C"

// C++ inline version - cycle-based timestamps for hot path
#include "utils/timer.h"

[[gnu::always_inline]] inline tick_time_t ticks_now_cycles() {
    return timer::mono_cycles();
}

[[gnu::always_inline]] inline uint64_t ticks_cycles_to_ns(tick_time_t cycles) {
    return tsc_to_ns_fast(cycles);
}

[[gnu::always_inline]] inline uint64_t ticks_cycles_to_ms(tick_time_t cycles) {
    return ticks_cycles_to_ns(cycles) / params::timing::NS_PER_MS;
}

[[gnu::always_inline]] inline double ticks_cycles_to_ms_f(tick_time_t cycles) {
    return static_cast<double>(ticks_cycles_to_ns(cycles)) / params::timing::NS_TO_MS_DIVISOR;
}

[[gnu::always_inline]] inline tick_time_t ticks_ns_to_cycles(uint64_t ns) {
    return ns_to_tsc(ns);
}

[[gnu::always_inline]] inline tick_time_t ticks_ms_to_cycles(uint64_t ms) {
    return ns_to_tsc(ms * params::timing::NS_PER_MS);
}

[[gnu::always_inline]] inline uint64_t ticks_now_ns() {
    return tsc_to_ns(ticks_now_cycles());
}

#else
    // C declaration for external linkage (fallback, rarely used)
    uint64_t ticks_now_ns(void);
#endif
