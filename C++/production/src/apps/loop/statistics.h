// apps/loop/statistics.h - Statistics collection and route tracking
#pragma once

#include <atomic>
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

// Latency tracking (cycles)
extern std::atomic<uint64_t> g_latency_sum_cycles;
extern std::atomic<uint64_t> g_latency_count;
// Separate cache lines for min/max to avoid false sharing (alignas on definition in .cpp)
extern std::atomic<uint64_t> g_latency_max_cycles;
extern std::atomic<uint64_t> g_latency_min_cycles;
extern std::atomic<uint64_t> g_latency_buckets[params::tuning::LATENCY_BUCKET_COUNT];
// Ingest-to-decision tracking (cycles)
extern std::atomic<uint64_t> g_ingest_to_decision_sum_cycles;
extern std::atomic<uint64_t> g_ingest_to_decision_count;
extern std::atomic<uint64_t> g_ingest_to_decision_max_cycles;
extern std::atomic<uint64_t> g_ingest_to_decision_min_cycles;
extern std::atomic<uint64_t> g_ingest_to_decision_buckets[params::tuning::LATENCY_BUCKET_COUNT];
extern std::atomic<uint64_t> g_ingest_to_decision_sum_cycles_by_venue[MAX_VENUE_STATS];
extern std::atomic<uint64_t> g_ingest_to_decision_count_by_venue[MAX_VENUE_STATS];
extern std::atomic<uint64_t> g_ingest_to_decision_min_cycles_by_venue[MAX_VENUE_STATS];
extern std::atomic<uint64_t> g_ingest_to_decision_max_cycles_by_venue[MAX_VENUE_STATS];

// Main loop timing (cycles)
extern std::atomic<uint64_t> g_loop_count;
extern std::atomic<uint64_t> g_loop_total_cycles;
extern std::atomic<uint64_t> g_loop_poll_cycles;
extern std::atomic<uint64_t> g_loop_coordinator_cycles;
extern std::atomic<uint64_t> g_loop_pair_arb_cycles;
extern std::atomic<uint64_t> g_loop_max_cycles;
extern std::atomic<uint64_t> g_loop_active_count;

// Edge and filter counters
extern std::atomic<uint64_t> g_edge_buckets[EDGE_BUCKETS];
extern std::atomic<uint64_t> g_results_filtered_stale;
extern std::atomic<uint64_t> g_results_filtered_edge;
extern std::atomic<uint64_t> g_results_filtered_nan;
extern std::atomic<uint64_t> g_results_stale_per_venue[MAX_VENUE_STATS];

// Quote counters (last quote times in cycles)
extern std::atomic<uint64_t> g_quotes_received;
extern std::atomic<uint64_t> g_quotes_per_venue[MAX_VENUE_STATS];
extern std::atomic<uint64_t> g_quotes_invalid_indices;
extern std::atomic<uint64_t> g_last_quote_time[MAX_VENUE_STATS];

// IO context heartbeat (cycles)
extern std::atomic<uint64_t> g_ioc_heartbeat;
extern std::atomic<uint64_t> g_ioc_last_heartbeat_cycles;

// Pair arb counter
extern std::atomic<uint64_t> g_pair_arb_found;

// T3 Fast Path metrics
extern std::atomic<uint64_t> g_t3_signals_verified;      // Signals that passed SIMD verification
extern std::atomic<uint64_t> g_t3_signals_rejected;      // Signals rejected by SIMD verification
extern std::atomic<uint64_t> g_t3_queue_latency_sum_cycles;  // Sum of queue-to-verify latencies (cycles)
extern std::atomic<uint64_t> g_t3_queue_latency_count;   // Count for averaging
extern std::atomic<uint64_t> g_t3_queue_latency_max_cycles;  // Max queue latency observed (cycles)
extern std::atomic<uint64_t> g_t3_verify_latency_sum_cycles; // Sum of SIMD verify latencies (cycles)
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
