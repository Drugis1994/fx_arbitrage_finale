#pragma once
#include <stdint.h>
#include "config/params.h"
#include "utils/ticks.h"

#ifdef __cplusplus
extern "C"
{
#endif

    // Engine intra-venue triangle result
    // Compact cache-line aligned structure for optimal ring buffer access
    //
    // Removed fields (can be computed if needed):
    // - pct: edge * 100.0
    // - final_base: start_qty * (1 + edge)
    // - leg*_ts_cycles: only needed for oldest_leg_age_cycles (computed at emit time)
    // - snap_tick_ts_cycles: only needed for ingest_to_decision_cycles (computed at emit time)
    //
    // Flags layout (bit 0 = LSB):
    //   bit 0: leg1_inverted
    //   bit 1: leg2_inverted
    //   bit 2: leg3_inverted
    //   bit 3: executable
    //   bits 4-7: reserved
    typedef struct alignas(params::tuning::RESULT_ALIGNMENT) result_t
    {
        // Hot data: filtering and sorting (24 bytes)
        double pnl;                    // 8 bytes
        double edge;                   // 8 bytes - (final/start) - 1
        tick_time_t ts_cycles;         // 8 bytes - evaluation timestamp (cycles)

        // Latency tracking (16 bytes)
        tick_time_t ingest_to_decision_cycles; // 8 bytes - snap_tick to eval time (cycles)
        tick_time_t oldest_leg_age_cycles;     // 8 bytes - age of oldest leg (cycles)
                                       // NOTE: Only meaningful if tick ts_cycles uses local cycles
                                       // Trading bot should filter: if > threshold, skip trade

        // Route identification (8 bytes)
        uint16_t route_id;             // 2 bytes - route index (1-based)
        uint8_t mid_i;                 // 1 byte - mid asset index (1-based)
        uint8_t end_i;                 // 1 byte - end asset index (1-based)
        uint8_t leg1_venue_id;         // 1 byte - start -> mid venue
        uint8_t leg2_venue_id;         // 1 byte - mid -> end venue
        uint8_t leg3_venue_id;         // 1 byte - end -> start venue
        uint8_t ingest_venue_id;       // 1 byte - venue id for ingest tick (0xFF = unknown)
        uint8_t flags;                 // 1 byte - packed inverted/executable flags

        // Padding to 64 bytes
        uint8_t _padding[15];          // 15 bytes
    } result_t;

    // Static assertion to verify size
    #ifdef __cplusplus
    static_assert(sizeof(result_t) == 64, "result_t must be exactly 64 bytes");
    #endif

    // Flag access helpers
    #define RESULT_FLAG_LEG1_INV    (1 << 0)
    #define RESULT_FLAG_LEG2_INV    (1 << 1)
    #define RESULT_FLAG_LEG3_INV    (1 << 2)
    #define RESULT_FLAG_EXECUTABLE  (1 << 3)

    static inline int result_leg1_inverted(const result_t *r) {
        return (r->flags & RESULT_FLAG_LEG1_INV) ? 1 : 0;
    }
    static inline int result_leg2_inverted(const result_t *r) {
        return (r->flags & RESULT_FLAG_LEG2_INV) ? 1 : 0;
    }
    static inline int result_leg3_inverted(const result_t *r) {
        return (r->flags & RESULT_FLAG_LEG3_INV) ? 1 : 0;
    }
    static inline int result_executable(const result_t *r) {
        return (r->flags & RESULT_FLAG_EXECUTABLE) ? 1 : 0;
    }

#ifdef __cplusplus
}
#endif
