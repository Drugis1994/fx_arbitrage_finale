// apps/loop/statistics.h - Statistics collection and route tracking
#pragma once

#include <atomic>
#include <array>
#include <vector>
#include <cstdint>
#include "../types.h"
#include "config/params.h"

// Forward declaration
struct runtime_ctx;

namespace stats {

// =============================================================================
// Global Counters (extern - defined in statistics.cpp)
// =============================================================================

// Sync evaluation counters
extern std::atomic<uint64_t> g_sync_eval_count;
extern std::atomic<uint64_t> g_opportunities_found;
extern std::atomic<uint64_t> g_positive_opportunities;
extern std::atomic<uint64_t> g_opportunities_raw;
extern std::atomic<uint64_t> g_opportunities_dropped;

// Latency tracking
// Latency (eval): t0 (just before runtime_push_tick_sync_by_indices) -> after runtime_push_tick_sync_by_indices.
// - Same thread (quote callback thread), TSC-based time; overhead-adjusted (2x tsc_overhead).
// - Measures tick-to-decision time inside the engine (excludes WS receive/parse).
extern std::atomic<uint64_t> g_latency_sum_ns;
extern std::atomic<uint64_t> g_latency_count;
// Separate cache lines for min/max to avoid false sharing (alignas on definition in .cpp)
extern std::atomic<uint64_t> g_latency_max_ns;
extern std::atomic<uint64_t> g_latency_min_ns;
extern std::atomic<uint64_t> g_latency_buckets[params::tuning::LATENCY_BUCKET_COUNT];

// End-to-end latency (dispatch -> eval): now_ns in on_quote() - ts_local (captured
// immediately before invoking cb_quote in adapter thread).
// - Same thread, TSC-based time; overhead-adjusted (2x tsc_overhead).
// - Not wire-to-eval; parse is already complete.
extern std::atomic<uint64_t> g_e2e_latency_sum_ns;
extern std::atomic<uint64_t> g_e2e_latency_count;
extern std::atomic<uint64_t> g_e2e_latency_max_ns;
extern std::atomic<uint64_t> g_e2e_latency_min_ns;
extern std::atomic<uint64_t> g_e2e_latency_buckets[params::tuning::LATENCY_BUCKET_COUNT];

// =============================================================================
// Exact latency windows (raw samples, no histogram buckets)
// =============================================================================

enum class LatencyMetricId : uint8_t {
    RxToParsed = 0,
    ParsedToEval = 1,
    ParsedToSignal = 2,
    RxToSignal = 3
};

struct LatencyWindowStats {
    uint64_t count{0};
    uint64_t dropped{0};
    uint64_t min_ns{0};
    uint64_t max_ns{0};
    uint64_t p50_ns{0};
    uint64_t p90_ns{0};
    uint64_t p99_ns{0};
    uint64_t p999_ns{0};
    double avg_ns{0.0};
};

struct LatencyRing {
    static constexpr size_t kCapacity = params::tuning::LATENCY_SAMPLE_WINDOW;
    std::atomic<uint64_t> write_pos{0};
    std::array<std::atomic<uint64_t>, kCapacity> samples{};

    LatencyRing() {
        for (auto& slot : samples) {
            slot.store(0, std::memory_order_relaxed);
        }
    }

    inline void push(uint64_t value_ns) {
        const uint64_t pos = write_pos.fetch_add(1, std::memory_order_relaxed);
        samples[pos % kCapacity].store(value_ns, std::memory_order_relaxed);
    }
};

extern LatencyRing g_latency_rx_to_parsed;
extern LatencyRing g_latency_parsed_to_eval;
extern LatencyRing g_latency_parsed_to_signal;
extern LatencyRing g_latency_rx_to_signal;

LatencyWindowStats latency_window_stats(LatencyMetricId id);
LatencyWindowStats compute_latency_stats_from_samples(const uint64_t* samples, size_t count);
void reset_latency_windows_for_test();

inline void record_rx_to_parsed_ns(uint64_t ns) {
    g_latency_rx_to_parsed.push(ns);
}
inline void record_parsed_to_eval_ns(uint64_t ns) {
    g_latency_parsed_to_eval.push(ns);
}
inline void record_parsed_to_signal_ns(uint64_t ns) {
    g_latency_parsed_to_signal.push(ns);
}
inline void record_rx_to_signal_ns(uint64_t ns) {
    g_latency_rx_to_signal.push(ns);
}

// Main loop timing
extern std::atomic<uint64_t> g_loop_count;
extern std::atomic<uint64_t> g_loop_total_ns;
extern std::atomic<uint64_t> g_loop_poll_ns;
extern std::atomic<uint64_t> g_loop_coordinator_ns;
extern std::atomic<uint64_t> g_loop_pair_arb_ns;
extern std::atomic<uint64_t> g_loop_max_ns;
extern std::atomic<uint64_t> g_loop_active_count;

// Edge and filter counters
extern std::atomic<uint64_t> g_edge_buckets[EDGE_BUCKETS];
extern std::atomic<uint64_t> g_results_filtered_stale;
extern std::atomic<uint64_t> g_results_filtered_edge;
extern std::atomic<uint64_t> g_results_filtered_nan;
extern std::atomic<uint64_t> g_results_stale_per_venue[MAX_VENUE_STATS];

// Quote counters
extern std::atomic<uint64_t> g_quotes_received;
extern std::atomic<uint64_t> g_quotes_per_venue[MAX_VENUE_STATS];
extern std::atomic<uint64_t> g_quotes_invalid_indices;

// quote_age = now_ns (stats thread) - last_valid_quote_ts (set in on_quote for
// indices_valid quotes with bid/ask > 0). Uses the same global TSC time base.
// Cross-thread reads assume invariant TSC; metrics self-test invalidates on drift.
extern std::atomic<uint64_t> g_last_quote_time[MAX_VENUE_STATS];

// IO context heartbeat (uSockets loop timer)
// - Incremented in WsClientAsync heartbeat timer (IO thread) at fixed interval.
// - age = now_ns (stats thread) - last_heartbeat_ns; liveness indicator only.
// - Cross-thread reads assume invariant TSC; metrics self-test invalidates on drift.
extern std::atomic<uint64_t> g_ioc_heartbeat;
extern std::atomic<uint64_t> g_ioc_last_heartbeat_ns;

// Metrics validity (set by metrics self-test)
extern std::atomic<bool> g_metrics_valid;
extern std::atomic<bool> g_metrics_selftest_ran;
void metrics_set_valid();
void metrics_set_invalid(const char* reason);
const char* metrics_invalid_reason();
void metrics_set_warmup_seconds(uint64_t seconds);
bool metrics_warmup_complete();
inline bool metrics_valid() {
    return g_metrics_valid.load(std::memory_order_relaxed);
}

// Pair arb counter
extern std::atomic<uint64_t> g_pair_arb_found;

// T3 Fast Path metrics
extern std::atomic<uint64_t> g_t3_signals_verified;      // Signals that passed SIMD verification
extern std::atomic<uint64_t> g_t3_signals_rejected;      // Signals rejected by SIMD verification
extern std::atomic<uint64_t> g_t3_queue_latency_sum_ns;  // Sum of queue-to-verify latencies
extern std::atomic<uint64_t> g_t3_queue_latency_count;   // Count for averaging
extern std::atomic<uint64_t> g_t3_queue_latency_max_ns;  // Max queue latency observed
extern std::atomic<uint64_t> g_t3_verify_latency_sum_ns; // Sum of SIMD verify latencies
extern std::atomic<uint64_t> g_t3_verify_latency_count;  // Count for averaging
extern std::atomic<uint64_t> g_t3_queue_depth_max;       // Max queue depth observed

// Route stats
extern int g_venue_index_by_id[MAX_VENUE_STATS];
extern std::vector<VenueRouteStats> g_route_stats_by_venue;

// =============================================================================
// Functions
// =============================================================================

// Get bucket index for edge in bps
// Thresholds from params::apps::EDGE_BUCKET_THRESHOLDS: [0, 1, 5, 10, 25, 50, 100, 500]
// Bucket 0: edge < 0, 1: 0-1, 2: 1-5, 3: 5-10, 4: 10-25, 5: 25-50, 6: 50-100, 7: 100-500, 8: >= 500
inline int edge_bucket_idx(double edge_bps) {
    if (edge_bps < params::apps::EDGE_BUCKET_THRESHOLDS[0]) return 0;  // negative edge
    if (edge_bps < params::apps::EDGE_BUCKET_THRESHOLDS[1]) return 1;  // 0-1 bps
    if (edge_bps < params::apps::EDGE_BUCKET_THRESHOLDS[2]) return 2;  // 1-5 bps
    if (edge_bps < params::apps::EDGE_BUCKET_THRESHOLDS[3]) return 3;  // 5-10 bps
    if (edge_bps < params::apps::EDGE_BUCKET_THRESHOLDS[4]) return 4;  // 10-25 bps
    if (edge_bps < params::apps::EDGE_BUCKET_THRESHOLDS[5]) return 5;  // 25-50 bps
    if (edge_bps < params::apps::EDGE_BUCKET_THRESHOLDS[6]) return 6;  // 50-100 bps
    if (edge_bps < params::apps::EDGE_BUCKET_THRESHOLDS[7]) return 7;  // 100-500 bps
    return 8;  // >= 500 bps
}

// Get venue stats index for venue_id
int venue_stats_index(int venue_id);

// Initialize route stats for venues
void init_route_stats(runtime_ctx* ctx, const std::vector<VenueCtx>& venues);

// Capture current snapshot of all stats
StageSnapshot capture_stage_snapshot();

// Log delta between two snapshots
void log_stage_delta(const StageSnapshot& start, const StageSnapshot& end,
                     const std::vector<VenueCtx>& venues, int stage_idx, int max_stages);

}  // namespace stats
