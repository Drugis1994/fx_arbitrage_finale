#pragma once
/**
 * RTT (Round-Trip Time) Histogram for Order Execution
 *
 * Lock-free histogram for tracking order execution latency.
 * Provides percentile calculations (p50, p90, p99) without locks.
 *
 * Bucket thresholds: <1ms, <2ms, <5ms, <10ms, <25ms, <50ms, <100ms, <500ms, >=500ms
 */

#include <atomic>
#include <cstdint>
#include <algorithm>  // std::lower_bound
#include "config/params.h"

// Cache line size for padding (from params.h)
static constexpr size_t RTT_CACHE_LINE = params::tuning::CACHE_LINE;

namespace execution {

// =============================================================================
// RTT Histogram Constants (sourced from params.h)
// =============================================================================

static constexpr size_t RTT_BUCKET_COUNT = params::buffers::RTT_BUCKET_COUNT;
// Use params thresholds directly (must match RTT_BUCKET_COUNT)
static_assert(sizeof(params::tuning::RTT_BUCKET_THRESHOLDS_MS) / sizeof(params::tuning::RTT_BUCKET_THRESHOLDS_MS[0]) == RTT_BUCKET_COUNT,
              "RTT_BUCKET_COUNT must match RTT_BUCKET_THRESHOLDS_MS size");

// =============================================================================
// RTT Histogram Storage (lock-free, cache-line aligned)
// =============================================================================

// Each bucket on own cache line to prevent false sharing between threads
struct alignas(RTT_CACHE_LINE) RttBucket {
    std::atomic<uint64_t> count{0};
};

inline RttBucket g_rtt_buckets[RTT_BUCKET_COUNT];
alignas(RTT_CACHE_LINE) inline std::atomic<uint64_t> g_rtt_sum_us{0};
alignas(RTT_CACHE_LINE) inline std::atomic<uint64_t> g_rtt_count{0};
alignas(RTT_CACHE_LINE) inline std::atomic<double> g_rtt_max_ms{0.0};
alignas(RTT_CACHE_LINE) inline std::atomic<double> g_rtt_last_us{0.0};

// =============================================================================
// RTT Recording
// =============================================================================

/**
 * Record an RTT sample to the histogram.
 * Lock-free, safe to call from any thread.
 *
 * @param rtt_ms  Round-trip time in milliseconds
 */
[[gnu::hot, gnu::always_inline]]
inline void rtt_record_sample(double rtt_ms) {
    // Find bucket using binary search (O(log n) vs O(n) linear scan)
    // For 9 buckets: max 4 comparisons vs up to 8
    const double* it = std::lower_bound(
        params::tuning::RTT_BUCKET_THRESHOLDS_MS,
        params::tuning::RTT_BUCKET_THRESHOLDS_MS + RTT_BUCKET_COUNT,
        rtt_ms
    );
    int bucket = static_cast<int>(it - params::tuning::RTT_BUCKET_THRESHOLDS_MS);
    if (bucket >= (int)RTT_BUCKET_COUNT) bucket = RTT_BUCKET_COUNT - 1;

    g_rtt_buckets[bucket].count.fetch_add(1, std::memory_order_relaxed);
    g_rtt_sum_us.fetch_add(static_cast<uint64_t>(rtt_ms * params::timing::US_PER_MS), std::memory_order_relaxed);
    g_rtt_count.fetch_add(1, std::memory_order_relaxed);
    g_rtt_last_us.store(rtt_ms * params::timing::US_PER_MS, std::memory_order_relaxed);

    // Update max (lock-free)
    double old_max = g_rtt_max_ms.load(std::memory_order_relaxed);
    while (rtt_ms > old_max) {
        if (g_rtt_max_ms.compare_exchange_weak(old_max, rtt_ms, std::memory_order_relaxed)) break;
    }
}

// =============================================================================
// RTT Statistics
// =============================================================================

struct RttStats {
    uint64_t buckets[RTT_BUCKET_COUNT];
    uint64_t total_count;
    double avg_us;
    double last_us;
    double p50_ms;
    double p90_ms;
    double p99_ms;
    double max_ms;
};

/**
 * Get current RTT statistics with percentile calculations.
 * Lock-free, safe to call from any thread.
 *
 * @return  Current RTT statistics
 */
inline RttStats rtt_get_stats() noexcept {
    RttStats s = {};

    s.total_count = g_rtt_count.load(std::memory_order_relaxed);
    s.max_ms = g_rtt_max_ms.load(std::memory_order_relaxed);
    s.last_us = g_rtt_last_us.load(std::memory_order_relaxed);

    // Load bucket counts
    uint64_t total = 0;
    for (size_t i = 0; i < RTT_BUCKET_COUNT; ++i) {
        s.buckets[i] = g_rtt_buckets[i].count.load(std::memory_order_relaxed);
        total += s.buckets[i];
    }

    // Calculate average
    if (s.total_count > 0) {
        uint64_t sum_us = g_rtt_sum_us.load(std::memory_order_relaxed);
        s.avg_us = static_cast<double>(sum_us) / static_cast<double>(s.total_count);
    }

    // Calculate percentiles from histogram
    if (total > 0) {
        uint64_t p50_target = total * params::tuning::PERCENTILE_P50 / params::tuning::PERCENTILE_P100;
        uint64_t p90_target = total * params::tuning::PERCENTILE_P90 / params::tuning::PERCENTILE_P100;
        uint64_t p99_target = total * params::tuning::PERCENTILE_P99 / params::tuning::PERCENTILE_P100;

        uint64_t cumsum = 0;
        for (size_t i = 0; i < RTT_BUCKET_COUNT; ++i) {
            cumsum += s.buckets[i];
            double threshold = params::tuning::RTT_BUCKET_THRESHOLDS_MS[i];

            if (s.p50_ms == 0.0 && cumsum >= p50_target) {
                s.p50_ms = threshold;
            }
            if (s.p90_ms == 0.0 && cumsum >= p90_target) {
                s.p90_ms = threshold;
            }
            if (s.p99_ms == 0.0 && cumsum >= p99_target) {
                s.p99_ms = threshold;
            }
        }
    }

    return s;
}

/**
 * Reset all RTT statistics.
 * Not lock-free - should only be called when no orders are in flight.
 */
inline void rtt_reset() noexcept {
    for (size_t i = 0; i < RTT_BUCKET_COUNT; ++i) {
        g_rtt_buckets[i].count.store(0, std::memory_order_relaxed);
    }
    g_rtt_sum_us.store(0, std::memory_order_relaxed);
    g_rtt_count.store(0, std::memory_order_relaxed);
    g_rtt_max_ms.store(0.0, std::memory_order_relaxed);
    g_rtt_last_us.store(0.0, std::memory_order_relaxed);
}

} // namespace execution
