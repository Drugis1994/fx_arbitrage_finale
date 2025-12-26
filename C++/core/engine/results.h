#pragma once
#include <stdint.h>

#ifdef __cplusplus
extern "C"
{
#endif

    // Engine intra-venue triangle result
    // Cache-line aligned for optimal ring buffer access and SIMD stores
    typedef struct alignas(64) result_t
    {
        int route_id;
        int mid_i; // 1-based index
        int end_i; // 1-based index
        int leg1_venue_id; // start -> mid
        int leg2_venue_id; // mid -> end
        int leg3_venue_id; // end -> start
        int leg1_inverted; // 1 if price used inverse leg
        int leg2_inverted;
        int leg3_inverted;
        double final_base;
        double edge; // (final/start) - 1
        double pnl;
        double pct; // pnl/start * 100
        uint64_t leg1_ts_ns;
        uint64_t leg2_ts_ns;
        uint64_t leg3_ts_ns;
        uint64_t ts_ns;
        uint64_t snap_tick_ts_ns;
        uint64_t ingest_to_decision_ns;
        uint64_t oldest_leg_age_ns;  // Age of oldest leg relative to eval time (ns)
                                     // NOTE: Only meaningful if tick ts_ns uses local time (ticks_now_ns())
                                     // Trading bot should filter: if oldest_leg_age_ns > threshold, skip trade
        int executable; // 1 if all legs executable without synthetic inverses
    } result_t;

#ifdef __cplusplus
}
#endif
