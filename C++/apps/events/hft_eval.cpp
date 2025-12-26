// apps/events/hft_eval.cpp - Hot-path event callbacks implementation
#include "hft_eval.h"
#include "../loop/statistics.h"
#include "../types.h"
#include "runtime/runtime.h"
#include "utils/ticks.h"
#include "core/utils/timer.h"
#include "balance_cache.h"
#include "inventory_ledger.h"
#include "health/health_check.h"
#include "health/metrics.h"
#include <cmath>
#include <cstdio>

namespace hft_eval {

// =============================================================================
// Configuration Variables
// =============================================================================

bool g_use_sync_eval = true;
double g_max_edge_bps = 0.0;
uint64_t g_max_route_age_ns = 0;

// =============================================================================
// Health Infrastructure (set by Run.cpp)
// =============================================================================

health::HealthChecker* g_health_checker = nullptr;
health::MetricsExporter* g_metrics_exporter = nullptr;

// =============================================================================
// Internal State (set via set_runtime_ctx)
// =============================================================================

static runtime_ctx* g_ctx = nullptr;

void set_runtime_ctx(runtime_ctx* ctx) {
    g_ctx = ctx;
}

runtime_ctx* get_runtime_ctx() {
    return g_ctx;
}

// =============================================================================
// Utility
// =============================================================================

static inline uint64_t now_ns() {
    return timer::mono_ns();
}

// =============================================================================
// Event Callbacks
// =============================================================================

void on_quote(const venue_quote_t* quote, void* user) {
    (void)user;
    if (!g_ctx || !quote) return;

    using namespace stats;

    g_quotes_received.fetch_add(1, std::memory_order_relaxed);

    // Track per-venue
    if (quote->venue_id >= 0 && quote->venue_id < MAX_VENUE_STATS) {
        g_quotes_per_venue[quote->venue_id].fetch_add(1, std::memory_order_relaxed);
        g_last_quote_time[quote->venue_id].store(now_ns(), std::memory_order_relaxed);
    }

    // Health checker: record quote for freshness tracking (~1ns)
    if (g_health_checker) {
        g_health_checker->record_quote(quote->venue_id);
    }
    // Metrics: increment per-venue quote counter
    metrics::inc_quotes_venue(quote->venue_id);

    // Skip quotes without resolved indices (should never happen after connect)
    if (!quote->indices_valid) {
        g_quotes_invalid_indices.fetch_add(1, std::memory_order_relaxed);
        return;
    }

    uint64_t t0 = now_ns();

    if (g_use_sync_eval) {
        // ============================================================
        // SYNC PATH: ~23ns tick-to-decision (zero-string optimized)
        // ============================================================
        result_t results[64];
        size_t n_results = 0;

        // Zero-string path: pre-resolved indices, no strcmp
        runtime_push_tick_sync_by_indices(g_ctx,
            quote->i0, quote->j0,
            quote->venue_id, quote->bid, quote->ask,
            quote->ts_local, results, 64, &n_results);

        // Measure eval latency (~5ns overhead)
        uint64_t lat_ns = now_ns() - t0;
        g_latency_sum_ns.fetch_add(lat_ns, std::memory_order_relaxed);
        g_latency_count.fetch_add(1, std::memory_order_relaxed);

        // Update min (lock-free)
        uint64_t old_min = g_latency_min_ns.load(std::memory_order_relaxed);
        while (lat_ns < old_min) {
            if (g_latency_min_ns.compare_exchange_weak(old_min, lat_ns, std::memory_order_relaxed)) break;
        }
        // Update max (lock-free)
        uint64_t old_max = g_latency_max_ns.load(std::memory_order_relaxed);
        while (lat_ns > old_max) {
            if (g_latency_max_ns.compare_exchange_weak(old_max, lat_ns, std::memory_order_relaxed)) break;
        }
        // Bucket: <50ns, <100ns, <250ns, <500ns, <1us, <5us, <10us, >=10us
        int bucket = (lat_ns < 50) ? 0 : (lat_ns < 100) ? 1 : (lat_ns < 250) ? 2 :
                     (lat_ns < 500) ? 3 : (lat_ns < 1000) ? 4 : (lat_ns < 5000) ? 5 :
                     (lat_ns < 10000) ? 6 : 7;
        g_latency_buckets[bucket].fetch_add(1, std::memory_order_relaxed);

        g_sync_eval_count.fetch_add(1, std::memory_order_relaxed);

        // Process any arbitrage opportunities found
        // Queue results so trading_bot_step() can pick them up via runtime_poll()
        if (n_results > 0) {
            g_opportunities_raw.fetch_add(n_results, std::memory_order_relaxed);

            size_t write_idx = 0;
            uint64_t dropped_stale = 0;
            uint64_t dropped_edge = 0;
            uint64_t dropped_nan = 0;
            for (size_t i = 0; i < n_results; ++i) {
                const result_t& r = results[i];
                double edge_bps = r.edge * BPS_SCALE;
                if (!std::isfinite(edge_bps) || !std::isfinite(r.pnl)) [[unlikely]] {
                    ++dropped_nan;
                    continue;
                }
                if (g_max_edge_bps > 0.0 && edge_bps > g_max_edge_bps) [[unlikely]] {
                    ++dropped_edge;
                    continue;
                }
                if (g_max_route_age_ns > 0 && r.oldest_leg_age_ns > g_max_route_age_ns) [[unlikely]] {
                    ++dropped_stale;
                    if (r.leg1_venue_id >= 0 && r.leg1_venue_id < MAX_VENUE_STATS) {
                        g_results_stale_per_venue[r.leg1_venue_id].fetch_add(1, std::memory_order_relaxed);
                    }
                    continue;
                }
                results[write_idx++] = r;
                int edge_bucket = edge_bucket_idx(edge_bps);
                g_edge_buckets[edge_bucket].fetch_add(1, std::memory_order_relaxed);
            }
            if (dropped_stale) g_results_filtered_stale.fetch_add(dropped_stale, std::memory_order_relaxed);
            if (dropped_edge) g_results_filtered_edge.fetch_add(dropped_edge, std::memory_order_relaxed);
            if (dropped_nan) g_results_filtered_nan.fetch_add(dropped_nan, std::memory_order_relaxed);
            uint64_t dropped_total = dropped_stale + dropped_edge + dropped_nan;
            if (dropped_total) g_opportunities_dropped.fetch_add(dropped_total, std::memory_order_relaxed);

            n_results = write_idx;
            if (n_results == 0) {
                return;
            }

            g_opportunities_found.fetch_add(n_results, std::memory_order_relaxed);

            // Update per-route stats (always - atomics are ~1ns each)
            for (size_t i = 0; i < n_results; ++i) {
                const result_t& r = results[i];
                int route_id = r.route_id;

                // Count positive opportunities globally
                if (r.edge > 0) {
                    g_positive_opportunities.fetch_add(1, std::memory_order_relaxed);
                }

                // Per-venue per-route stats (bounds-checked)
                int v_idx = venue_stats_index(r.leg1_venue_id);
                if (v_idx >= 0 && (size_t)v_idx < g_route_stats_by_venue.size()) {
                    auto& vstats = g_route_stats_by_venue[v_idx];
                    if (route_id >= 0 && (size_t)route_id < vstats.stats_len && vstats.stats) {
                        RouteStats& rs = vstats.stats[route_id];
                        rs.evals.fetch_add(1, std::memory_order_relaxed);

                        if (r.edge > 0) {
                            rs.positive.fetch_add(1, std::memory_order_relaxed);

                            // Update best edge if better (lock-free max)
                            int64_t edge_x1e8 = (int64_t)(r.edge * 1e8);
                            int64_t old_best = rs.best_edge_x1e8.load(std::memory_order_relaxed);
                            while (edge_x1e8 > old_best) {
                                if (rs.best_edge_x1e8.compare_exchange_weak(
                                        old_best, edge_x1e8, std::memory_order_relaxed)) {
                                    break;
                                }
                            }

                            // Store last PnL (just overwrite - latest is fine)
                            rs.last_pnl_x100.store((int64_t)(r.pnl * 100), std::memory_order_relaxed);
                        }
                    }
                }
            }

            // HOT PATH LOGGING: Only print if enabled (disabled in production)
            // Printing is a latency bomb: libc locks, syscalls, terminal blocking
            if constexpr (HOT_PATH_LOGGING) {
                // Deduplication for triangle arb printing
                static int last_tri_route_id = -1;
                static double last_tri_edge = 0.0;
                static uint64_t last_tri_print_ns = 0;
                const uint64_t tri_print_cooldown_ns = 500000000ULL;  // 500ms cooldown

                for (size_t i = 0; i < n_results; ++i) {
                    const result_t& r = results[i];
                    double edge_bps = r.edge * BPS_SCALE;

                    const char* start_ccy = "???";
                    int v_idx = venue_stats_index(r.leg1_venue_id);
                    if (v_idx >= 0 && (size_t)v_idx < g_route_stats_by_venue.size()) {
                        const std::string& s = g_route_stats_by_venue[v_idx].start_ccy;
                        if (!s.empty())
                            start_ccy = s.c_str();
                    }

                    const char* mid_ccy = runtime_ccy_at(g_ctx, r.mid_i - 1);
                    const char* end_ccy = runtime_ccy_at(g_ctx, r.end_i - 1);
                    if (!mid_ccy) mid_ccy = "???";
                    if (!end_ccy) end_ccy = "???";

                    if (edge_bps > 0) {
                        uint64_t now_print = t0;
                        bool cooldown_expired = (now_print - last_tri_print_ns) > tri_print_cooldown_ns;
                        bool is_different = (r.route_id != last_tri_route_id) ||
                                            (fabs(edge_bps - last_tri_edge) > 5.0);

                        if (cooldown_expired && (is_different || last_tri_route_id == -1)) {
                            const char* exec_flag = r.executable ? "+" : "?";
                            bool cross_venue = (r.leg1_venue_id != r.leg2_venue_id || r.leg2_venue_id != r.leg3_venue_id);
                            fprintf(stderr, "%s TRI: r%d %s->%s->%s->%s v%d->v%d->v%d | edge=%+.2f bps | pnl=$%.2f%s\n",
                                    exec_flag, r.route_id,
                                    start_ccy, mid_ccy, end_ccy, start_ccy,
                                    r.leg1_venue_id, r.leg2_venue_id, r.leg3_venue_id,
                                    edge_bps, r.pnl,
                                    cross_venue ? " [CROSS-VENUE]" : "");
                            last_tri_route_id = r.route_id;
                            last_tri_edge = edge_bps;
                            last_tri_print_ns = now_print;
                        }
                    }
                }
            }

            // Queue for arb_coordinator_step() -> trading_bot_step() -> execute_triangle()
            runtime_queue_results(g_ctx, results, n_results);
        }
    } else {
        // ============================================================
        // ASYNC PATH: Uses indices for zero-string performance
        // ============================================================
        runtime_push_tick_by_indices(g_ctx,
            quote->i0, quote->j0,
            quote->venue_id, quote->bid, quote->ask,
            quote->ts_local);

        // Measure tick processing latency (same as sync path)
        uint64_t lat_ns = now_ns() - t0;
        g_latency_sum_ns.fetch_add(lat_ns, std::memory_order_relaxed);
        g_latency_count.fetch_add(1, std::memory_order_relaxed);

        // Update min (lock-free)
        uint64_t old_min = g_latency_min_ns.load(std::memory_order_relaxed);
        while (lat_ns < old_min) {
            if (g_latency_min_ns.compare_exchange_weak(old_min, lat_ns, std::memory_order_relaxed)) break;
        }
        // Update max (lock-free)
        uint64_t old_max = g_latency_max_ns.load(std::memory_order_relaxed);
        while (lat_ns > old_max) {
            if (g_latency_max_ns.compare_exchange_weak(old_max, lat_ns, std::memory_order_relaxed)) break;
        }
        // Bucket: <50ns, <100ns, <250ns, <500ns, <1us, <5us, <10us, >=10us
        int bucket = (lat_ns < 50) ? 0 : (lat_ns < 100) ? 1 : (lat_ns < 250) ? 2 :
                     (lat_ns < 500) ? 3 : (lat_ns < 1000) ? 4 : (lat_ns < 5000) ? 5 :
                     (lat_ns < 10000) ? 6 : 7;
        g_latency_buckets[bucket].fetch_add(1, std::memory_order_relaxed);
    }
}

void on_balance(const venue_balance_t* bal, void* user) {
    (void)user;
    if (!bal) return;
    uint64_t ts = bal->ts_local ? bal->ts_local : ticks_now_ns();
    balance_cache_update(bal->venue_id, bal->currency, bal->free, bal->locked, ts);
    double total = bal->total > 0.0 ? bal->total : (bal->free + bal->locked);
    inventory_ledger_on_balance(bal->venue_id, bal->currency, total, ts);
}

void on_error(int venue_id, const char* msg, void* user) {
    (void)user;
    fprintf(stderr, "Warning: venue %d error: %s\n", venue_id, msg);
}

void on_status(int venue_id, venue_conn_status_t status, void* user) {
    (void)user;
    const char* status_str = "unknown";
    bool connected = false;
    switch (status) {
        case VENUE_DISCONNECTED: status_str = "disconnected"; connected = false; break;
        case VENUE_CONNECTING: status_str = "connecting"; connected = false; break;
        case VENUE_CONNECTED: status_str = "connected"; connected = true; break;
        case VENUE_RECONNECTING: status_str = "reconnecting"; connected = false; break;
        case VENUE_ERROR: status_str = "error"; connected = false; break;
    }
    fprintf(stderr, "Venue %d status: %s\n", venue_id, status_str);

    // Update health checker (~1ns atomic store)
    if (g_health_checker) {
        g_health_checker->set_venue_connected(venue_id, connected);
    }
    // Update metrics gauge
    metrics::set_venue_connected(venue_id, connected);
}

}  // namespace hft_eval
