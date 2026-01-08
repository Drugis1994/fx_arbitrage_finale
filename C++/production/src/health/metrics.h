#pragma once
/**
 * metrics.h - Prometheus-Compatible Metrics for HFT System
 *
 * Provides lock-free, cache-line aligned metrics for hot path instrumentation.
 * All operations use relaxed atomics (~1ns overhead).
 *
 * Metric Types:
 *   - Counters: Monotonically increasing values (quotes, orders, errors)
 *   - Gauges: Current values that can go up/down (active orders, connections)
 *   - Histograms: Distribution of values (latency buckets)
 *
 * Thread Safety:
 *   - All metric updates are lock-free and thread-safe
 *   - Reading metrics for export is also thread-safe (eventual consistency)
 *
 * Usage:
 *   metrics_inc_quotes(venue_id);           // Hot path: ~1ns
 *   metrics_record_tick_latency(latency);   // Hot path: ~1ns
 *   metrics_set_active_orders(3);           // Gauge update
 */

#include "utils/cache_line_atomic.h"
#include "core/config/params.h"
#include <stdint.h>
#include <stddef.h>

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// CONSTANTS
// NOTE: These should align with params:: (C API cannot use constexpr)
// =============================================================================

#define METRICS_MAX_VENUES params::health::MAX_METRICS_VENUES
#define METRICS_LATENCY_BUCKETS params::tuning::LATENCY_BUCKET_COUNT

// =============================================================================
// METRIC STRUCTURES (Cache-Line Aligned)
// =============================================================================

// Global counters (monotonically increasing)
typedef struct metrics_counters {
    CacheLineAtomic<uint64_t> quotes_received;
    CacheLineAtomic<uint64_t> ticks_processed;
    CacheLineAtomic<uint64_t> opportunities_found;
    CacheLineAtomic<uint64_t> opportunities_executed;
    CacheLineAtomic<uint64_t> orders_sent;
    CacheLineAtomic<uint64_t> orders_filled;
    CacheLineAtomic<uint64_t> orders_partial;
    CacheLineAtomic<uint64_t> orders_rejected;
    CacheLineAtomic<uint64_t> orders_timeout;
    CacheLineAtomic<uint64_t> orders_canceled;
    CacheLineAtomic<uint64_t> circuit_breaker_trips;
    CacheLineAtomic<uint64_t> wal_entries_logged;
    CacheLineAtomic<uint64_t> wal_entries_dropped;
    CacheLineAtomic<uint64_t> order_event_dropped_total;
    CacheLineAtomic<uint64_t> runtime_poll_results_dropped;
    CacheLineAtomic<uint64_t> result_age_dropped;
    CacheLineAtomic<uint64_t> signal_staleness_dropped;
} metrics_counters_t;

// Global gauges (current values)
typedef struct metrics_gauges {
    CacheLineAtomic<int64_t> active_orders;
    CacheLineAtomic<int64_t> active_triangles;
    CacheLineAtomic<int64_t> connected_venues;
    CacheLineAtomic<int64_t> realized_pnl_cents;    // P&L * 100 (fixed-point)
    CacheLineAtomic<int64_t> daily_pnl_cents;       // Daily P&L * 100
    CacheLineAtomic<int64_t> uptime_seconds;
} metrics_gauges_t;

// Latency histogram (bucketed distribution)
typedef struct metrics_histogram {
    CacheLineAtomic<uint64_t> buckets[METRICS_LATENCY_BUCKETS];
    CacheLineAtomic<uint64_t> sum_ns;
    CacheLineAtomic<uint64_t> count;
    CacheLineAtomic<uint64_t> min_ns;
    CacheLineAtomic<uint64_t> max_ns;
} metrics_histogram_t;

// Per-venue metrics
typedef struct metrics_venue {
    CacheLineAtomic<uint64_t> quotes_received;
    CacheLineAtomic<uint64_t> orders_sent;
    CacheLineAtomic<uint64_t> orders_filled;
    CacheLineAtomic<uint64_t> orders_rejected;
    CacheLineAtomic<uint64_t> order_event_dropped;
    CacheLineAtomic<int64_t> connected;            // 0 or 1
    CacheLineAtomic<uint64_t> last_quote_cycles;   // local cycles
    CacheLineAtomic<uint64_t> reconnect_count;
} metrics_venue_t;

// =============================================================================
// GLOBAL METRICS ACCESS
// =============================================================================

// Get global metrics singletons
metrics_counters_t* metrics_counters(void);
metrics_gauges_t* metrics_gauges(void);
metrics_histogram_t* metrics_tick_latency(void);
metrics_histogram_t* metrics_order_latency(void);
metrics_venue_t* metrics_venue(int venue_id);

// =============================================================================
// HOT PATH API (Inline for Zero Overhead)
// =============================================================================

// Initialize metrics (call once at startup)
void metrics_init(void);

// Reset all metrics to zero
void metrics_reset(void);

#ifdef __cplusplus
}
#endif

// =============================================================================
// C++ INLINE IMPLEMENTATIONS
// =============================================================================

#ifdef __cplusplus

#include <algorithm>

namespace metrics {

namespace detail {
inline uint64_t latency_bucket_threshold(int bucket) {
    if (bucket < params::tuning::LATENCY_BUCKET_COUNT - 1) {
        return params::tuning::LATENCY_BUCKET_THRESHOLDS_NS[bucket];
    }
    return UINT64_MAX;
}
} // namespace detail

// ---------------------------------------------------------------------------
// Counter Increments (~1ns each)
// ---------------------------------------------------------------------------

inline void inc_quotes() {
    metrics_counters()->quotes_received.fetch_add(1, std::memory_order_relaxed);
}

inline void inc_quotes_venue(int venue_id) {
    if (venue_id >= 0 && venue_id < METRICS_MAX_VENUES) {
        metrics_venue(venue_id)->quotes_received.fetch_add(1, std::memory_order_relaxed);
    }
    metrics_counters()->quotes_received.fetch_add(1, std::memory_order_relaxed);
}

inline void inc_ticks() {
    metrics_counters()->ticks_processed.fetch_add(1, std::memory_order_relaxed);
}

inline void inc_opportunities() {
    metrics_counters()->opportunities_found.fetch_add(1, std::memory_order_relaxed);
}

inline void inc_executions() {
    metrics_counters()->opportunities_executed.fetch_add(1, std::memory_order_relaxed);
}

inline void inc_orders_sent(int venue_id = -1) {
    metrics_counters()->orders_sent.fetch_add(1, std::memory_order_relaxed);
    if (venue_id >= 0 && venue_id < METRICS_MAX_VENUES) {
        metrics_venue(venue_id)->orders_sent.fetch_add(1, std::memory_order_relaxed);
    }
}

inline void inc_orders_filled(int venue_id = -1) {
    metrics_counters()->orders_filled.fetch_add(1, std::memory_order_relaxed);
    if (venue_id >= 0 && venue_id < METRICS_MAX_VENUES) {
        metrics_venue(venue_id)->orders_filled.fetch_add(1, std::memory_order_relaxed);
    }
}

inline void inc_orders_partial() {
    metrics_counters()->orders_partial.fetch_add(1, std::memory_order_relaxed);
}

inline void inc_orders_rejected(int venue_id = -1) {
    metrics_counters()->orders_rejected.fetch_add(1, std::memory_order_relaxed);
    if (venue_id >= 0 && venue_id < METRICS_MAX_VENUES) {
        metrics_venue(venue_id)->orders_rejected.fetch_add(1, std::memory_order_relaxed);
    }
}

inline void inc_orders_timeout() {
    metrics_counters()->orders_timeout.fetch_add(1, std::memory_order_relaxed);
}

inline void inc_orders_canceled() {
    metrics_counters()->orders_canceled.fetch_add(1, std::memory_order_relaxed);
}

inline void inc_circuit_breaker() {
    metrics_counters()->circuit_breaker_trips.fetch_add(1, std::memory_order_relaxed);
}

inline void inc_wal_logged() {
    metrics_counters()->wal_entries_logged.fetch_add(1, std::memory_order_relaxed);
}

inline void inc_wal_dropped() {
    metrics_counters()->wal_entries_dropped.fetch_add(1, std::memory_order_relaxed);
}

inline void inc_order_event_dropped(int venue_id = -1) {
    metrics_counters()->order_event_dropped_total.fetch_add(1, std::memory_order_relaxed);
    if (venue_id >= 0 && venue_id < METRICS_MAX_VENUES) {
        metrics_venue(venue_id)->order_event_dropped.fetch_add(1, std::memory_order_relaxed);
    }
}

inline void add_runtime_poll_results_dropped(uint64_t n) {
    if (n == 0) return;
    metrics_counters()->runtime_poll_results_dropped.fetch_add(n, std::memory_order_relaxed);
}

inline void inc_result_age_dropped() {
    metrics_counters()->result_age_dropped.fetch_add(1, std::memory_order_relaxed);
}

inline void inc_signal_staleness_dropped() {
    metrics_counters()->signal_staleness_dropped.fetch_add(1, std::memory_order_relaxed);
}

// ---------------------------------------------------------------------------
// Gauge Updates
// ---------------------------------------------------------------------------

inline void set_active_orders(int64_t n) {
    metrics_gauges()->active_orders.store(n, std::memory_order_relaxed);
}

inline void add_active_orders(int64_t delta) {
    metrics_gauges()->active_orders.fetch_add(delta, std::memory_order_relaxed);
}

inline void set_active_triangles(int64_t n) {
    metrics_gauges()->active_triangles.store(n, std::memory_order_relaxed);
}

inline void set_connected_venues(int64_t n) {
    metrics_gauges()->connected_venues.store(n, std::memory_order_relaxed);
}

inline void set_venue_connected(int venue_id, bool connected) {
    if (venue_id >= 0 && venue_id < METRICS_MAX_VENUES) {
        metrics_venue(venue_id)->connected.store(connected ? 1 : 0, std::memory_order_relaxed);
    }
}

inline void set_realized_pnl(double pnl) {
    metrics_gauges()->realized_pnl_cents.store(
        static_cast<int64_t>(pnl * params::health::PNL_CENTS_SCALE), std::memory_order_relaxed);
}

inline void set_daily_pnl(double pnl) {
    metrics_gauges()->daily_pnl_cents.store(
        static_cast<int64_t>(pnl * params::health::PNL_CENTS_SCALE), std::memory_order_relaxed);
}

inline void set_uptime(int64_t seconds) {
    metrics_gauges()->uptime_seconds.store(seconds, std::memory_order_relaxed);
}

// ---------------------------------------------------------------------------
// Histogram Recording (~2-3ns)
// ---------------------------------------------------------------------------

inline void record_histogram(metrics_histogram_t* hist, uint64_t value_ns) {
    // Find bucket
    int bucket = 0;
    for (; bucket < METRICS_LATENCY_BUCKETS - 1; bucket++) {
        if (value_ns <= params::tuning::LATENCY_BUCKET_THRESHOLDS_NS[bucket]) break;
    }
    hist->buckets[bucket].fetch_add(1, std::memory_order_relaxed);

    // Update sum and count
    hist->sum_ns.fetch_add(value_ns, std::memory_order_relaxed);
    hist->count.fetch_add(1, std::memory_order_relaxed);

    // Update min (compare-exchange loop)
    uint64_t old_min = hist->min_ns.load(std::memory_order_relaxed);
    while (value_ns < old_min) {
        if (hist->min_ns.value.compare_exchange_weak(old_min, value_ns,
                std::memory_order_relaxed, std::memory_order_relaxed)) {
            break;
        }
    }

    // Update max (compare-exchange loop)
    uint64_t old_max = hist->max_ns.load(std::memory_order_relaxed);
    while (value_ns > old_max) {
        if (hist->max_ns.value.compare_exchange_weak(old_max, value_ns,
                std::memory_order_relaxed, std::memory_order_relaxed)) {
            break;
        }
    }
}

inline void record_tick_latency(uint64_t latency_ns) {
    record_histogram(metrics_tick_latency(), latency_ns);
}

inline void record_order_latency(uint64_t latency_ns) {
    record_histogram(metrics_order_latency(), latency_ns);
}

// ---------------------------------------------------------------------------
// Venue-Specific Updates
// ---------------------------------------------------------------------------

inline void update_venue_quote_cycles(int venue_id, uint64_t timestamp_cycles) {
    if (venue_id >= 0 && venue_id < METRICS_MAX_VENUES) {
        metrics_venue(venue_id)->last_quote_cycles.store(timestamp_cycles, std::memory_order_relaxed);
    }
}

inline void inc_venue_reconnect(int venue_id) {
    if (venue_id >= 0 && venue_id < METRICS_MAX_VENUES) {
        metrics_venue(venue_id)->reconnect_count.fetch_add(1, std::memory_order_relaxed);
    }
}

// ---------------------------------------------------------------------------
// Computed Values (for export)
// ---------------------------------------------------------------------------

inline double avg_tick_latency_ns() {
    auto* h = metrics_tick_latency();
    uint64_t count = h->count.load(std::memory_order_relaxed);
    if (count == 0) return 0.0;
    uint64_t sum = h->sum_ns.load(std::memory_order_relaxed);
    return static_cast<double>(sum) / static_cast<double>(count);
}

inline double avg_order_latency_us() {
    auto* h = metrics_order_latency();
    uint64_t count = h->count.load(std::memory_order_relaxed);
    if (count == 0) return 0.0;
    uint64_t sum = h->sum_ns.load(std::memory_order_relaxed);
    return static_cast<double>(sum) / static_cast<double>(count) / params::timing::NS_TO_US_DIVISOR;
}

// Get estimated percentile from histogram
inline uint64_t histogram_percentile(const metrics_histogram_t* hist, double percentile) {
    uint64_t total = hist->count.load(std::memory_order_relaxed);
    if (total == 0) return 0;

    uint64_t target = static_cast<uint64_t>(total * percentile);
    uint64_t cumulative = 0;

    for (int i = 0; i < METRICS_LATENCY_BUCKETS; i++) {
        cumulative += hist->buckets[i].load(std::memory_order_relaxed);
        if (cumulative >= target) {
            return detail::latency_bucket_threshold(i);
        }
    }
    return hist->max_ns.load(std::memory_order_relaxed);
}

} // namespace metrics

// C-compatible inline functions
extern "C" {

static inline void metrics_inc_quotes(int venue_id) {
    metrics::inc_quotes_venue(venue_id);
}

static inline void metrics_record_tick_latency(uint64_t latency_ns) {
    metrics::record_tick_latency(latency_ns);
}

static inline void metrics_record_order_latency(uint64_t latency_ns) {
    metrics::record_order_latency(latency_ns);
}

}

#endif // __cplusplus
