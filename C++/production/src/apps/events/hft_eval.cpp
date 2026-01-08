// apps/events/hft_eval.cpp - Hot-path event callbacks implementation
#include "hft_eval.h"
#include "../loop/statistics.h"
#include "../types.h"
#include "runtime/runtime.h"
#include "utils/ticks.h"
#include "utils/fast_math.h"  // fast_isfinite (works with -ffast-math)
#include "core/utils/timer.h"
#include "core/config/params.h"
#include "balance_cache.h"
#include "inventory_ledger.h"
#include "health/health_check.h"
#include "health/metrics.h"
#include "pair_arb/pair_eval.h"  // T3 Fast Path: pair_arb_cache_on_tick
#include "trading/bot/tri_audit.h"
#include "venue_id_mapper.h"
#include "apps/init/venue_supervisor.h"
#include "utils/logger.h"
#include <array>
#include <cassert>
#include <cstdio>

namespace hft_eval {

// =============================================================================
// Configuration Variables
// =============================================================================

bool g_use_sync_eval = true;
double g_max_edge_bps = 0.0;
uint64_t g_max_route_age_cycles = 0;  // cycles (tsc)

// =============================================================================
// Health Infrastructure (set by Run.cpp)
// =============================================================================

health::HealthChecker* g_health_checker = nullptr;
health::MetricsExporter* g_metrics_exporter = nullptr;

// =============================================================================
// Internal State (set via set_runtime_ctx)
// =============================================================================

static runtime_ctx* g_ctx = nullptr;
static venue_supervisor::VenueSupervisor* g_venue_supervisor = nullptr;

void set_runtime_ctx(runtime_ctx* ctx) {
    g_ctx = ctx;
}

runtime_ctx* get_runtime_ctx() {
    return g_ctx;
}

void set_venue_supervisor(venue_supervisor::VenueSupervisor* supervisor) {
    g_venue_supervisor = supervisor;
}

uint64_t venue_ready_mask() {
    return g_venue_supervisor ? g_venue_supervisor->ready_mask() : 0;
}

bool venue_all_connected() {
    return g_venue_supervisor ? g_venue_supervisor->all_connected() : false;
}

bool venue_status_snapshot(int venue_id, venue_supervisor::VenueStatusSnapshot* out) {
    return g_venue_supervisor ? g_venue_supervisor->snapshot(venue_id, out) : false;
}

// =============================================================================
// Pair Arb T3 Fast Path State
// =============================================================================

bool g_pair_arb_enabled = false;
static strategies::pair_arb::PairArbCache* g_pair_arb_cache = nullptr;

void set_pair_arb_cache(strategies::pair_arb::PairArbCache* cache) {
    g_pair_arb_cache = cache;
}

strategies::pair_arb::PairArbCache* get_pair_arb_cache() {
    return g_pair_arb_cache;
}

// =============================================================================
// Utility
// =============================================================================

[[gnu::always_inline]] inline bool normalize_quote_timestamps(venue_quote_t& q) {
    uint64_t local_cycles = q.ts_local_cycles;
    if (local_cycles == 0) {
        local_cycles = ticks_now_cycles();
    }
    if (local_cycles == 0) {
        return false;
    }
    q.ts_local_cycles = local_cycles;
    // Force cycles-only invariant; exchange timestamps are normalized in hot path.
    q.ts_exchange_cycles = local_cycles;
    return true;
}

// =============================================================================
// Event Callbacks
// =============================================================================

// =============================================================================
// P1 OPTIMIZATION: Thread-Local Batching for Hot Path Atomics
// =============================================================================
// CAS loops and per-venue atomics cause memory bus contention on 8+ cores.
// Batch updates in thread-local storage, flush every 64 ticks (~0.2ns amortized).

namespace {
    constexpr uint64_t TL_FLUSH_MASK = params::tuning::STATS_SAMPLE_MASK;  // Flush every 64 ticks

    // Thread-local latency tracking (P1.1: eliminates CAS loop contention)
    struct alignas(params::tuning::CACHE_LINE) TLLatencyStats {
        uint64_t min_cycles = UINT64_MAX;
        uint64_t max_cycles = 0;
        uint64_t sum_cycles = 0;
        uint64_t count = 0;
        uint64_t buckets[params::tuning::LATENCY_BUCKET_COUNT] = {};
    };

    struct alignas(params::tuning::CACHE_LINE) TLIngestDecisionStats {
        uint64_t min_cycles = UINT64_MAX;
        uint64_t max_cycles = 0;
        uint64_t sum_cycles = 0;
        uint64_t count = 0;
        uint64_t buckets[params::tuning::LATENCY_BUCKET_COUNT] = {};
        uint64_t sum_cycles_by_venue[MAX_VENUE_STATS] = {};
        uint64_t count_by_venue[MAX_VENUE_STATS] = {};
        uint64_t min_cycles_by_venue[MAX_VENUE_STATS] = {};
        uint64_t max_cycles_by_venue[MAX_VENUE_STATS] = {};
    };

    // Thread-local per-venue stats (P1.2: eliminates per-venue atomics)
    struct alignas(params::tuning::CACHE_LINE) TLVenueStats {
        uint64_t quotes_received = 0;
        uint64_t quotes_per_venue[MAX_VENUE_STATS] = {};
    };

    thread_local TLLatencyStats tl_latency{};
    thread_local TLIngestDecisionStats tl_ingest_to_decision{};
    thread_local TLVenueStats tl_venue{};
    thread_local uint64_t tl_tick_counter = 0;

    // Flush thread-local latency to globals (called every 64 ticks)
    [[gnu::noinline]]
    void flush_latency_stats() {
        using namespace stats;
        if (tl_latency.count > 0) {
            g_latency_sum_cycles.fetch_add(tl_latency.sum_cycles, std::memory_order_relaxed);
            g_latency_count.fetch_add(tl_latency.count, std::memory_order_relaxed);

            // Min (single-attempt CAS - OK if it fails, another thread updated)
            uint64_t old_min = g_latency_min_cycles.load(std::memory_order_relaxed);
            if (tl_latency.min_cycles < old_min) {
                g_latency_min_cycles.compare_exchange_strong(old_min, tl_latency.min_cycles,
                    std::memory_order_relaxed, std::memory_order_relaxed);
            }

            // Max (single-attempt CAS - OK if it fails, another thread updated)
            uint64_t old_max = g_latency_max_cycles.load(std::memory_order_relaxed);
            if (tl_latency.max_cycles > old_max) {
                g_latency_max_cycles.compare_exchange_strong(old_max, tl_latency.max_cycles,
                    std::memory_order_relaxed, std::memory_order_relaxed);
            }

            // Buckets
            for (int b = 0; b < params::tuning::LATENCY_BUCKET_COUNT; ++b) {
                if (tl_latency.buckets[b] > 0) {
                    g_latency_buckets[b].fetch_add(tl_latency.buckets[b], std::memory_order_relaxed);
                }
            }

            // Reset
            tl_latency = TLLatencyStats{};
        }
    }

    [[gnu::noinline]]
    void flush_ingest_to_decision_stats() {
        using namespace stats;
        if (tl_ingest_to_decision.count > 0) {
            g_ingest_to_decision_sum_cycles.fetch_add(tl_ingest_to_decision.sum_cycles, std::memory_order_relaxed);
            g_ingest_to_decision_count.fetch_add(tl_ingest_to_decision.count, std::memory_order_relaxed);

            uint64_t old_min = g_ingest_to_decision_min_cycles.load(std::memory_order_relaxed);
            if (tl_ingest_to_decision.min_cycles < old_min) {
                g_ingest_to_decision_min_cycles.compare_exchange_strong(
                    old_min, tl_ingest_to_decision.min_cycles,
                    std::memory_order_relaxed, std::memory_order_relaxed);
            }

            uint64_t old_max = g_ingest_to_decision_max_cycles.load(std::memory_order_relaxed);
            if (tl_ingest_to_decision.max_cycles > old_max) {
                g_ingest_to_decision_max_cycles.compare_exchange_strong(
                    old_max, tl_ingest_to_decision.max_cycles,
                    std::memory_order_relaxed, std::memory_order_relaxed);
            }

            for (int b = 0; b < params::tuning::LATENCY_BUCKET_COUNT; ++b) {
                if (tl_ingest_to_decision.buckets[b] > 0) {
                    g_ingest_to_decision_buckets[b].fetch_add(
                        tl_ingest_to_decision.buckets[b], std::memory_order_relaxed);
                }
            }

            for (int v = 0; v < MAX_VENUE_STATS; ++v) {
                uint64_t v_count = tl_ingest_to_decision.count_by_venue[v];
                if (v_count == 0) {
                    continue;
                }
                g_ingest_to_decision_sum_cycles_by_venue[v].fetch_add(
                    tl_ingest_to_decision.sum_cycles_by_venue[v], std::memory_order_relaxed);
                g_ingest_to_decision_count_by_venue[v].fetch_add(v_count, std::memory_order_relaxed);

                uint64_t v_min = tl_ingest_to_decision.min_cycles_by_venue[v];
                uint64_t old_min = g_ingest_to_decision_min_cycles_by_venue[v].load(std::memory_order_relaxed);
                if (old_min == 0 || v_min < old_min) {
                    g_ingest_to_decision_min_cycles_by_venue[v].compare_exchange_strong(
                        old_min, v_min, std::memory_order_relaxed, std::memory_order_relaxed);
                }

                uint64_t v_max = tl_ingest_to_decision.max_cycles_by_venue[v];
                uint64_t old_max = g_ingest_to_decision_max_cycles_by_venue[v].load(std::memory_order_relaxed);
                if (v_max > old_max) {
                    g_ingest_to_decision_max_cycles_by_venue[v].compare_exchange_strong(
                        old_max, v_max, std::memory_order_relaxed, std::memory_order_relaxed);
                }
            }

            tl_ingest_to_decision = TLIngestDecisionStats{};
        }
    }

    // Flush thread-local venue stats to globals (called every 64 ticks)
    [[gnu::noinline]]
    void flush_venue_stats() {
        using namespace stats;
        if (tl_venue.quotes_received > 0) {
            g_quotes_received.fetch_add(tl_venue.quotes_received, std::memory_order_relaxed);
            for (int v = 0; v < MAX_VENUE_STATS; ++v) {
                if (tl_venue.quotes_per_venue[v] > 0) {
                    g_quotes_per_venue[v].fetch_add(tl_venue.quotes_per_venue[v], std::memory_order_relaxed);
                }
            }
            tl_venue = TLVenueStats{};
        }
    }

    // Update thread-local latency (inline hot path)
    // Bucket thresholds match params::tuning::LATENCY_BUCKET_THRESHOLDS_NS[] (converted to cycles once)
    // Inline for hot path performance - see params.h for threshold documentation
    [[gnu::always_inline]]
    inline void record_latency(uint64_t lat_cycles) {
        tl_latency.sum_cycles += lat_cycles;
        tl_latency.count++;
        if (lat_cycles < tl_latency.min_cycles) tl_latency.min_cycles = lat_cycles;
        if (lat_cycles > tl_latency.max_cycles) tl_latency.max_cycles = lat_cycles;

        // Bucket: <50ns, <100ns, <250ns, <500ns, <1µs, <5µs, <1ms, >=1ms
        // Thresholds defined in params::tuning::LATENCY_BUCKET_THRESHOLDS_NS
        static const std::array<uint64_t, params::tuning::LATENCY_BUCKET_COUNT - 1> buckets = []() {
            std::array<uint64_t, params::tuning::LATENCY_BUCKET_COUNT - 1> out{};
            for (size_t i = 0; i < out.size(); ++i) {
                out[i] = ticks_ns_to_cycles(params::tuning::LATENCY_BUCKET_THRESHOLDS_NS[i]);
            }
            return out;
        }();
        int bucket = (lat_cycles < buckets[0]) ? 0 :
                     (lat_cycles < buckets[1]) ? 1 :
                     (lat_cycles < buckets[2]) ? 2 :
                     (lat_cycles < buckets[3]) ? 3 :
                     (lat_cycles < buckets[4]) ? 4 :
                     (lat_cycles < buckets[5]) ? 5 :
                     (lat_cycles < buckets[6]) ? 6
                     : (params::tuning::LATENCY_BUCKET_COUNT - 1);
        tl_latency.buckets[bucket]++;
    }

    [[gnu::always_inline]]
    inline void record_ingest_to_decision(uint64_t cycles, int venue_id) {
        tl_ingest_to_decision.sum_cycles += cycles;
        tl_ingest_to_decision.count++;
        if (cycles < tl_ingest_to_decision.min_cycles) tl_ingest_to_decision.min_cycles = cycles;
        if (cycles > tl_ingest_to_decision.max_cycles) tl_ingest_to_decision.max_cycles = cycles;

        if (venue_id >= 0 && venue_id < MAX_VENUE_STATS) {
            uint64_t &v_count = tl_ingest_to_decision.count_by_venue[venue_id];
            v_count++;
            tl_ingest_to_decision.sum_cycles_by_venue[venue_id] += cycles;
            if (v_count == 1 || cycles < tl_ingest_to_decision.min_cycles_by_venue[venue_id]) {
                tl_ingest_to_decision.min_cycles_by_venue[venue_id] = cycles;
            }
            if (cycles > tl_ingest_to_decision.max_cycles_by_venue[venue_id]) {
                tl_ingest_to_decision.max_cycles_by_venue[venue_id] = cycles;
            }
        }

        static const std::array<uint64_t, params::tuning::LATENCY_BUCKET_COUNT - 1> buckets = []() {
            std::array<uint64_t, params::tuning::LATENCY_BUCKET_COUNT - 1> out{};
            for (size_t i = 0; i < out.size(); ++i) {
                out[i] = ticks_ns_to_cycles(params::tuning::LATENCY_BUCKET_THRESHOLDS_NS[i]);
            }
            return out;
        }();
        int bucket = (cycles < buckets[0]) ? 0 :
                     (cycles < buckets[1]) ? 1 :
                     (cycles < buckets[2]) ? 2 :
                     (cycles < buckets[3]) ? 3 :
                     (cycles < buckets[4]) ? 4 :
                     (cycles < buckets[5]) ? 5 :
                     (cycles < buckets[6]) ? 6
                     : (params::tuning::LATENCY_BUCKET_COUNT - 1);
        tl_ingest_to_decision.buckets[bucket]++;
    }
}

void on_quote(const venue_quote_t* quote, void* user) {
    (void)user;
    if (!g_ctx || !quote) return;

    auto* mutable_quote = const_cast<venue_quote_t*>(quote);
    if (!normalize_quote_timestamps(*mutable_quote)) {
        return;
    }
#ifndef NDEBUG
    assert(mutable_quote->ts_local_cycles != 0 && mutable_quote->ts_exchange_cycles != 0);
    assert(mutable_quote->ts_exchange_cycles == mutable_quote->ts_local_cycles);
#endif

    if (quote->bid <= 0.0 || quote->ask <= 0.0) return;
    if (g_venue_supervisor) {
        g_venue_supervisor->on_quote(*mutable_quote);
    }

    using namespace stats;

    const uint64_t now = mutable_quote->ts_local_cycles;
    if (tri_audit_should_block_ingest(now)) {
        return;
    }

    // P1.2: Batch per-venue stats in thread-local storage
    ++tl_venue.quotes_received;
    if (quote->venue_id >= 0 && quote->venue_id < MAX_VENUE_STATS) {
        ++tl_venue.quotes_per_venue[quote->venue_id];
        g_last_quote_time[quote->venue_id].store(now, std::memory_order_relaxed);
    }

    // Periodic flush every 64 ticks
    ++tl_tick_counter;
    if ((tl_tick_counter & TL_FLUSH_MASK) == 0) [[unlikely]] {
        flush_venue_stats();
    }

    // Health checker: record quote for freshness tracking (~1ns)
    if (g_health_checker) {
        int health_id = order_handler::VenueIdMapper::instance().to_health_id(quote->venue_id);
        if (health_id != order_handler::VENUE_ID_INVALID) {
            g_health_checker->record_quote(health_id);
        }
    }
    // Metrics: increment per-venue quote counter (order_bus IDs)
    int metrics_id = order_handler::VenueIdMapper::instance().to_order_bus_id(quote->venue_id);
    if (metrics_id != order_handler::VENUE_ID_INVALID) {
        metrics::inc_quotes_venue(metrics_id);
        metrics::update_venue_quote_cycles(metrics_id, now);
    } else {
        metrics::inc_quotes();
    }

    // Skip quotes without resolved indices (should never happen after connect)
    if (!quote->indices_valid) {
        g_quotes_invalid_indices.fetch_add(1, std::memory_order_relaxed);
        return;
    }

    runtime_audit_update_quote(g_ctx, quote);

    const uint64_t t0 = now;

    // ========================================================================
    // T3 PAIR ARB FAST PATH: ~31ns tick-to-signal (parallel to triangle arb)
    // ========================================================================
    // Event-driven pair arb detection with O(1) instrument_id for depth lookup.
    // Signals are queued and verified by pair_arb_verify_step() in main loop.
    if (g_pair_arb_enabled && g_pair_arb_cache) [[likely]] {
        strategies::pair_arb::pair_arb_cache_on_tick(
            g_pair_arb_cache,
            quote->i0, quote->j0,
            quote->venue_id,
            quote->bid, quote->ask,
            quote->ts_local_cycles,
            quote->instrument_id);  // T3: enables O(1) depth lookup
    }

    // Sync-only: async eval path is disabled by design.
    if (!g_use_sync_eval) [[unlikely]] {
        return;
    }

    // ============================================================
    // SYNC PATH: ~23ns tick-to-decision (zero-string optimized)
    // ============================================================
    result_t results[params::buffers::SYNC_RESULTS_MAX];
    size_t n_results = 0;

    // Zero-string path: pre-resolved indices, no strcmp
    runtime_push_tick_sync_by_indices(g_ctx,
        quote->i0, quote->j0,
        quote->venue_id, quote->bid, quote->ask,
        quote->ts_local_cycles, results, params::buffers::SYNC_RESULTS_MAX, &n_results);

    // P1.1: Measure eval latency using batched thread-local tracking
    // Eliminates CAS contention: ~0.2ns amortized vs ~10ns per CAS loop
    uint64_t lat_cycles = ticks_now_cycles() - t0;
    record_latency(lat_cycles);
    record_ingest_to_decision(lat_cycles, quote->venue_id);

    // Periodic flush of latency stats (every 64 ticks)
    if ((tl_tick_counter & TL_FLUSH_MASK) == 0) [[unlikely]] {
        flush_latency_stats();
        flush_ingest_to_decision_stats();
    }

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
            if (!fast_isfinite(edge_bps) || !fast_isfinite(r.pnl)) [[unlikely]] {
                ++dropped_nan;
                continue;
            }
            if (g_max_edge_bps > 0.0 && edge_bps > g_max_edge_bps) [[unlikely]] {
                ++dropped_edge;
                continue;
            }
            if (g_max_route_age_cycles > 0 && r.oldest_leg_age_cycles > g_max_route_age_cycles) [[unlikely]] {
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
                        int64_t edge_x1e8 = (int64_t)(r.edge * params::tuning::X1E8_SCALE);
                        int64_t old_best = rs.best_edge_x1e8.load(std::memory_order_relaxed);
                        while (edge_x1e8 > old_best) {
                            if (rs.best_edge_x1e8.compare_exchange_weak(
                                    old_best, edge_x1e8, std::memory_order_relaxed)) {
                                break;
                            }
                        }

                        // Store last PnL (just overwrite - latest is fine)
                        rs.last_pnl_x100.store((int64_t)(r.pnl * params::tuning::X100_SCALE),
                                               std::memory_order_relaxed);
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
            static uint64_t last_tri_print_cycles = 0;
            static const uint64_t tri_print_cooldown_cycles =
                ticks_ns_to_cycles(params::timing::TRI_ARB_LOG_COOLDOWN_NS);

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
                    bool cooldown_expired = (now_print - last_tri_print_cycles) > tri_print_cooldown_cycles;
                    bool is_different = (r.route_id != last_tri_route_id) ||
                                        (fabs(edge_bps - last_tri_edge) > params::apps::TRI_PRINT_EDGE_DELTA_BPS);

                    if (cooldown_expired && (is_different || last_tri_route_id == -1)) {
                        const char* exec_flag = result_executable(&r) ? "+" : "?";
                        bool cross_venue = (r.leg1_venue_id != r.leg2_venue_id || r.leg2_venue_id != r.leg3_venue_id);
                        fprintf(stderr, "%s TRI: r%d %s->%s->%s->%s v%d->v%d->v%d | edge=%+.2f bps | pnl=$%.2f%s\n",
                                exec_flag, r.route_id,
                                start_ccy, mid_ccy, end_ccy, start_ccy,
                                r.leg1_venue_id, r.leg2_venue_id, r.leg3_venue_id,
                                edge_bps, r.pnl,
                                cross_venue ? " [CROSS-VENUE]" : "");
                        last_tri_route_id = r.route_id;
                        last_tri_edge = edge_bps;
                        last_tri_print_cycles = now_print;
                    }
                }
            }
        }

        // Queue for arb_coordinator_step() -> trading_bot_step() -> execute_triangle()
        runtime_queue_results(g_ctx, results, n_results);
    }
}

void on_balance(const venue_balance_t* bal, void* user) {
    (void)user;
    if (!bal) return;
    uint64_t ts = static_cast<uint64_t>(bal->ts_local_cycles);
    if (ts == 0)
        return;
    balance_cache_update(bal->venue_id, bal->currency, bal->free, bal->locked, ts);
    double total = bal->total > 0.0 ? bal->total : (bal->free + bal->locked);
    inventory_ledger_on_balance(bal->venue_id, bal->currency, total, ts);
}

void on_depth(const venue_depth_t* depth, void* user) {
    (void)user;
    if (!depth || !g_venue_supervisor) return;
    g_venue_supervisor->on_depth(*depth);
}

void on_error(int venue_id, const char* msg, void* user) {
    (void)user;
    if (g_venue_supervisor) {
        g_venue_supervisor->on_error(venue_id);
    }
    log_warn("hft_eval", "venue_error", "venue=%d msg=%s", venue_id, msg ? msg : "");
}

void on_status(int venue_id, venue_conn_status_t status, void* user) {
    (void)user;
    if (g_venue_supervisor) {
        g_venue_supervisor->on_status(venue_id, status);
    }
    const char* status_str = "unknown";
    bool connected = false;
    switch (status) {
        case VENUE_DISCONNECTED: status_str = "disconnected"; connected = false; break;
        case VENUE_CONNECTING: status_str = "connecting"; connected = false; break;
        case VENUE_CONNECTED: status_str = "connected"; connected = true; break;
        case VENUE_RECONNECTING: status_str = "reconnecting"; connected = false; break;
        case VENUE_ERROR: status_str = "error"; connected = false; break;
    }
    log_info("hft_eval", "venue_status", "venue=%d status=%s", venue_id, status_str);

    int health_id = order_handler::VenueIdMapper::instance().to_health_id(venue_id);
    int metrics_id = order_handler::VenueIdMapper::instance().to_order_bus_id(venue_id);

    // Update health checker (~1ns atomic store)
    if (g_health_checker && health_id != order_handler::VENUE_ID_INVALID) {
        g_health_checker->set_venue_connected(health_id, connected);
    }
    // Update metrics gauge (order_bus IDs)
    if (metrics_id != order_handler::VENUE_ID_INVALID) {
        metrics::set_venue_connected(metrics_id, connected);
    }
}

}  // namespace hft_eval
