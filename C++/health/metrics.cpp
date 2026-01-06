/**
 * metrics.cpp - Global Metrics Singleton Implementation
 */

#include "metrics.h"
#include "utils/logger.h"
#include <cstring>
#include <cstdio>

// =============================================================================
// GLOBAL METRICS STORAGE
// =============================================================================

// Static storage for metrics (cache-line aligned)
static metrics_counters_t g_counters;
static metrics_gauges_t g_gauges;
static metrics_histogram_t g_tick_latency;
static metrics_histogram_t g_order_latency;
static metrics_venue_t g_venues[METRICS_MAX_VENUES];

// Initialization flag
static bool g_initialized = false;

// =============================================================================
// PUBLIC API
// =============================================================================

metrics_counters_t* metrics_counters(void) {
    return &g_counters;
}

metrics_gauges_t* metrics_gauges(void) {
    return &g_gauges;
}

metrics_histogram_t* metrics_tick_latency(void) {
    return &g_tick_latency;
}

metrics_histogram_t* metrics_order_latency(void) {
    return &g_order_latency;
}

metrics_venue_t* metrics_venue(int venue_id) {
    if (venue_id < 0 || venue_id >= METRICS_MAX_VENUES) {
        return &g_venues[0];  // Return first venue as fallback
    }
    return &g_venues[venue_id];
}

void metrics_init(void) {
    TRACE_ONCE("health.metrics_init");
    if (g_initialized) return;

    // Zero out all metrics
    memset(&g_counters, 0, sizeof(g_counters));
    memset(&g_gauges, 0, sizeof(g_gauges));
    memset(&g_tick_latency, 0, sizeof(g_tick_latency));
    memset(&g_order_latency, 0, sizeof(g_order_latency));
    memset(g_venues, 0, sizeof(g_venues));

    // Initialize min values to max (so first value becomes min)
    g_tick_latency.min_ns.store(UINT64_MAX, std::memory_order_relaxed);
    g_order_latency.min_ns.store(UINT64_MAX, std::memory_order_relaxed);

    g_initialized = true;
    fprintf(stderr, "[metrics] Initialized\n");
}

void metrics_reset(void) {
    // Reset counters
    g_counters.quotes_received.store(0, std::memory_order_relaxed);
    g_counters.ticks_processed.store(0, std::memory_order_relaxed);
    g_counters.opportunities_found.store(0, std::memory_order_relaxed);
    g_counters.opportunities_executed.store(0, std::memory_order_relaxed);
    g_counters.orders_sent.store(0, std::memory_order_relaxed);
    g_counters.orders_filled.store(0, std::memory_order_relaxed);
    g_counters.orders_partial.store(0, std::memory_order_relaxed);
    g_counters.orders_rejected.store(0, std::memory_order_relaxed);
    g_counters.orders_timeout.store(0, std::memory_order_relaxed);
    g_counters.orders_canceled.store(0, std::memory_order_relaxed);
    g_counters.circuit_breaker_trips.store(0, std::memory_order_relaxed);
    g_counters.wal_entries_logged.store(0, std::memory_order_relaxed);
    g_counters.wal_entries_dropped.store(0, std::memory_order_relaxed);
    g_counters.order_event_dropped_total.store(0, std::memory_order_relaxed);
    g_counters.runtime_poll_results_dropped.store(0, std::memory_order_relaxed);
    g_counters.result_age_dropped.store(0, std::memory_order_relaxed);
    g_counters.signal_staleness_dropped.store(0, std::memory_order_relaxed);

    // Reset gauges
    g_gauges.active_orders.store(0, std::memory_order_relaxed);
    g_gauges.active_triangles.store(0, std::memory_order_relaxed);
    g_gauges.connected_venues.store(0, std::memory_order_relaxed);
    g_gauges.realized_pnl_cents.store(0, std::memory_order_relaxed);
    g_gauges.daily_pnl_cents.store(0, std::memory_order_relaxed);
    g_gauges.uptime_seconds.store(0, std::memory_order_relaxed);

    // Reset histograms
    for (int i = 0; i < METRICS_LATENCY_BUCKETS; i++) {
        g_tick_latency.buckets[i].store(0, std::memory_order_relaxed);
        g_order_latency.buckets[i].store(0, std::memory_order_relaxed);
    }
    g_tick_latency.sum_ns.store(0, std::memory_order_relaxed);
    g_tick_latency.count.store(0, std::memory_order_relaxed);
    g_tick_latency.min_ns.store(UINT64_MAX, std::memory_order_relaxed);
    g_tick_latency.max_ns.store(0, std::memory_order_relaxed);

    g_order_latency.sum_ns.store(0, std::memory_order_relaxed);
    g_order_latency.count.store(0, std::memory_order_relaxed);
    g_order_latency.min_ns.store(UINT64_MAX, std::memory_order_relaxed);
    g_order_latency.max_ns.store(0, std::memory_order_relaxed);

    // Reset venue metrics
    for (int i = 0; i < METRICS_MAX_VENUES; i++) {
        g_venues[i].quotes_received.store(0, std::memory_order_relaxed);
        g_venues[i].orders_sent.store(0, std::memory_order_relaxed);
        g_venues[i].orders_filled.store(0, std::memory_order_relaxed);
        g_venues[i].orders_rejected.store(0, std::memory_order_relaxed);
        g_venues[i].order_event_dropped.store(0, std::memory_order_relaxed);
        g_venues[i].connected.store(0, std::memory_order_relaxed);
        g_venues[i].last_quote_ns.store(0, std::memory_order_relaxed);
        g_venues[i].reconnect_count.store(0, std::memory_order_relaxed);
    }

    fprintf(stderr, "[metrics] Reset\n");
}
