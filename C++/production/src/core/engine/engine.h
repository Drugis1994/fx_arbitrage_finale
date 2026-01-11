#pragma once
#include <stdint.h>
#include <stddef.h>
#include <stdbool.h>
#include "utils/ticks.h"
#include "engine/results.h"
#include "config/params.h"

#ifdef __cplusplus
extern "C"
{
#endif

    typedef struct engine_t engine_t;

    // Constructor for triangular arbitrage
    engine_t *engine_create_tri(int n_ccy, int start_i_1b,
                                const int *mid_end_rowmajor, int n_routes,
                                int one_based);

    // Lifecycle
    void engine_destroy(engine_t *e);

    // Thread control
    int engine_start(engine_t *e);
    void engine_stop(engine_t *e);

    // Feed ticks to the engine (async path).
    // THREADING: SINGLE-PRODUCER only. The underlying SPSC ring buffer
    // requires that only ONE thread calls engine_push_tick at any time.
    // Multiple producers will cause data corruption.
    // Returns: 1 on success, 0 if queue is full (tick dropped)
    int engine_push_tick(engine_t *e, int i_1b, int j_1b, int venue_id, double bid, double ask, uint64_t ts_ns);

    // Pop results (non-blocking): returns 1 if popped, else 0
    // THREADING: SINGLE-CONSUMER only. The underlying SPSC ring buffer
    // requires that only ONE thread calls engine_pop_result at any time.
    int engine_pop_result(engine_t *e, result_t *out);

    // Push results to queue (for sync mode integration with trading_bot_step)
    // Returns number of results successfully queued
    size_t engine_push_results(engine_t *e, const result_t *results, size_t n);

    typedef struct engine_stats_t
    {
        uint64_t ticks_received;
        uint64_t ticks_dropped;
        uint64_t results_emitted;
        uint64_t results_dropped;
        uint64_t tick_ring_highwater;
        uint64_t result_ring_highwater;
        uint64_t venue_rejections;     // Ticks rejected due to venue mismatch (single-venue mode)
        uint64_t stale_ticks_seen;     // Results where data exceeded stale threshold
        uint64_t routes_checked;       // Total routes evaluated (checked), includes non-profitable
    } engine_stats_t;

    // Read telemetry counters (lock-free snapshots).
    void engine_get_stats(engine_t *e, engine_stats_t *out);

    // Set producer spin limit (default: 256).
    // Lower values reduce latency but increase drops under load.
    // Set to 0 to use default (256).
    void engine_set_producer_spin_limit(int spins);

    // ============================================================
    // DYNAMIC FEE CONFIGURATION
    // ============================================================
    // Max venues supported for per-venue fees
    constexpr int ENGINE_MAX_VENUES = params::buffers::MAX_VENUES;

    // Set per-venue fee multiplier (preferred for multi-venue setups)
    // venue_id: venue identifier (0 to ENGINE_MAX_VENUES-1)
    // fee_bps: fee in basis points per leg for this venue
    // The engine stores: fee_mult_by_venue[venue_id] = (1 - fee_bps/10000)
    // During evaluation: total_fee = fee[leg1] * fee[leg2] * fee[leg3]
    void engine_set_fee_bps_for_venue(engine_t *e, int venue_id, double fee_bps);

    // ============================================================
    // VENUE SAFETY CONTROLS
    // ============================================================
    // Set single-venue enforcement mode (default: OFF)
    // When enabled, ticks from non-matching venues are hard-rejected.
    // Use stats.venue_rejections to monitor rejected tick count.
    // venue_id: the only venue_id allowed when enabled is true
    // enabled: true to enable, false to disable
    void engine_set_single_venue_mode(engine_t *e, int venue_id, bool enabled);

    // Set stale data threshold in nanoseconds (default: 1ms = 1000000ns)
    // Results with any leg older than this are counted in stats.stale_ticks_seen
    void engine_set_stale_threshold_ns(engine_t *e, uint64_t threshold_ns);

    // ============================================================
    // SYNCHRONOUS (INLINE) EVALUATION API - Sub-microsecond latency
    // ============================================================
    // Evaluates affected routes IMMEDIATELY without engine thread.
    // Returns results directly to caller, bypassing all queues.
    //
    // Use case: When sub-1μs latency is critical and you can
    // dedicate a single thread to tick processing.
    //
    // i_1b, j_1b: 1-based currency indices for the tick
    // bid, ask: price quotes
    // ts_ns: optional timestamp (0 to use current time)
    // out: pre-allocated result buffer
    // cap: capacity of result buffer
    // out_n: number of results written
    //
    // Returns: 1 on success, 0 on failure
    // ============================================================
    int engine_eval_tick_sync(engine_t *e, int i_1b, int j_1b, int venue_id,
                              double bid, double ask, uint64_t ts_ns,
                              result_t *out, size_t cap, size_t *out_n);

#ifdef __cplusplus
}
#endif
