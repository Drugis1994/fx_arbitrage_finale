// apps/loop/statistics.cpp - Statistics collection implementation
#include "statistics.h"
#include "runtime/runtime.h"
#include "engine/routes.h"
#include "core/utils/timer.h"
#include "core/config/params.h"
#include <cstdio>
#include <algorithm>
#include <cmath>

namespace stats {

// =============================================================================
// Global Counter Definitions
// =============================================================================

std::atomic<uint64_t> g_sync_eval_count{0};
std::atomic<uint64_t> g_opportunities_found{0};
std::atomic<uint64_t> g_positive_opportunities{0};
std::atomic<uint64_t> g_opportunities_raw{0};
std::atomic<uint64_t> g_opportunities_dropped{0};

std::atomic<uint64_t> g_latency_sum_ns{0};
std::atomic<uint64_t> g_latency_count{0};
// Separate cache lines for min/max to avoid false sharing under contention
alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> g_latency_max_ns{0};
alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> g_latency_min_ns{UINT64_MAX};
std::atomic<uint64_t> g_latency_buckets[params::tuning::LATENCY_BUCKET_COUNT] = {};

std::atomic<uint64_t> g_e2e_latency_sum_ns{0};
std::atomic<uint64_t> g_e2e_latency_count{0};
alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> g_e2e_latency_max_ns{0};
alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> g_e2e_latency_min_ns{UINT64_MAX};
std::atomic<uint64_t> g_e2e_latency_buckets[params::tuning::LATENCY_BUCKET_COUNT] = {};

LatencyRing g_latency_rx_to_parsed{};
LatencyRing g_latency_parsed_to_eval{};
LatencyRing g_latency_parsed_to_signal{};
LatencyRing g_latency_rx_to_signal{};

std::atomic<uint64_t> g_loop_count{0};
std::atomic<uint64_t> g_loop_total_ns{0};
std::atomic<uint64_t> g_loop_poll_ns{0};
std::atomic<uint64_t> g_loop_coordinator_ns{0};
std::atomic<uint64_t> g_loop_pair_arb_ns{0};
std::atomic<uint64_t> g_loop_max_ns{0};
std::atomic<uint64_t> g_loop_active_count{0};

std::atomic<uint64_t> g_edge_buckets[EDGE_BUCKETS] = {};
std::atomic<uint64_t> g_results_filtered_stale{0};
std::atomic<uint64_t> g_results_filtered_edge{0};
std::atomic<uint64_t> g_results_filtered_nan{0};
std::atomic<uint64_t> g_results_stale_per_venue[MAX_VENUE_STATS] = {};

std::atomic<uint64_t> g_quotes_received{0};
std::atomic<uint64_t> g_quotes_per_venue[MAX_VENUE_STATS] = {};
std::atomic<uint64_t> g_quotes_invalid_indices{0};
std::atomic<uint64_t> g_last_quote_time[MAX_VENUE_STATS] = {};

std::atomic<uint64_t> g_ioc_heartbeat{0};
std::atomic<uint64_t> g_ioc_last_heartbeat_ns{0};

std::atomic<uint64_t> g_pair_arb_found{0};

std::atomic<bool> g_metrics_valid{true};
std::atomic<bool> g_metrics_selftest_ran{false};
static char g_metrics_invalid_reason[128] = "";
static std::atomic_flag g_metrics_invalid_logged = ATOMIC_FLAG_INIT;
static std::atomic<uint64_t> g_metrics_warmup_until_tsc{0};

// T3 Fast Path metrics
std::atomic<uint64_t> g_t3_signals_verified{0};
std::atomic<uint64_t> g_t3_signals_rejected{0};
std::atomic<uint64_t> g_t3_queue_latency_sum_ns{0};
std::atomic<uint64_t> g_t3_queue_latency_count{0};
std::atomic<uint64_t> g_t3_queue_latency_max_ns{0};
std::atomic<uint64_t> g_t3_verify_latency_sum_ns{0};
std::atomic<uint64_t> g_t3_verify_latency_count{0};
std::atomic<uint64_t> g_t3_queue_depth_max{0};

int g_venue_index_by_id[MAX_VENUE_STATS];
std::vector<VenueRouteStats> g_route_stats_by_venue;

// =============================================================================
// Exact latency window helpers
// =============================================================================

static inline size_t percentile_index(size_t count, double p) {
    if (count == 0) return 0;
    const double rank = std::ceil(p * static_cast<double>(count));
    size_t idx = static_cast<size_t>(rank);
    if (idx == 0) return 0;
    if (idx > count) idx = count;
    return idx - 1;
}

LatencyWindowStats compute_latency_stats_from_samples(const uint64_t* samples, size_t count) {
    LatencyWindowStats out{};
    out.count = count;
    if (count == 0 || !samples) return out;

    std::vector<uint64_t> vals;
    vals.reserve(count);
    __uint128_t sum = 0;
    uint64_t min_v = UINT64_MAX;
    uint64_t max_v = 0;
    for (size_t i = 0; i < count; ++i) {
        const uint64_t v = samples[i];
        vals.push_back(v);
        sum += v;
        if (v < min_v) min_v = v;
        if (v > max_v) max_v = v;
    }
    std::sort(vals.begin(), vals.end());

    out.min_ns = (min_v == UINT64_MAX) ? 0 : min_v;
    out.max_ns = max_v;
    out.avg_ns = static_cast<double>(sum) / static_cast<double>(count);

    out.p50_ns = vals[percentile_index(count, 0.50)];
    out.p90_ns = vals[percentile_index(count, 0.90)];
    out.p99_ns = vals[percentile_index(count, 0.99)];
    out.p999_ns = vals[percentile_index(count, 0.999)];
    return out;
}

LatencyWindowStats latency_window_stats(LatencyMetricId id) {
    const LatencyRing* ring = nullptr;
    switch (id) {
        case LatencyMetricId::RxToParsed: ring = &g_latency_rx_to_parsed; break;
        case LatencyMetricId::ParsedToEval: ring = &g_latency_parsed_to_eval; break;
        case LatencyMetricId::ParsedToSignal: ring = &g_latency_parsed_to_signal; break;
        case LatencyMetricId::RxToSignal: ring = &g_latency_rx_to_signal; break;
        default: return {};
    }
    const uint64_t end = ring->write_pos.load(std::memory_order_relaxed);
    const uint64_t count = end < LatencyRing::kCapacity ? end : LatencyRing::kCapacity;
    LatencyWindowStats out{};
    out.count = count;
    out.dropped = end > LatencyRing::kCapacity ? (end - LatencyRing::kCapacity) : 0;
    if (count == 0) return out;

    std::vector<uint64_t> samples;
    samples.reserve(static_cast<size_t>(count));
    const uint64_t start = end - count;
    for (uint64_t i = start; i < end; ++i) {
        const size_t idx = static_cast<size_t>(i % LatencyRing::kCapacity);
        samples.push_back(ring->samples[idx].load(std::memory_order_relaxed));
    }

    out = compute_latency_stats_from_samples(samples.data(), samples.size());
    out.count = count;
    out.dropped = end > LatencyRing::kCapacity ? (end - LatencyRing::kCapacity) : 0;
    return out;
}

void reset_latency_windows_for_test() {
    g_latency_rx_to_parsed.write_pos.store(0, std::memory_order_relaxed);
    g_latency_parsed_to_eval.write_pos.store(0, std::memory_order_relaxed);
    g_latency_parsed_to_signal.write_pos.store(0, std::memory_order_relaxed);
    g_latency_rx_to_signal.write_pos.store(0, std::memory_order_relaxed);
}

// =============================================================================
// Helper Functions
// =============================================================================

static int find_ccy_index(runtime_ctx* ctx, const char* ccy) {
    if (!ctx || !ccy) return -1;
    int n = runtime_ccy_count(ctx);
    for (int i = 0; i < n; ++i) {
        const char* c = runtime_ccy_at(ctx, i);
        if (c && strcmp(c, ccy) == 0) return i;
    }
    return -1;
}

// =============================================================================
// Statistics Functions
// =============================================================================

int venue_stats_index(int venue_id) {
    if (venue_id >= 0 && venue_id < MAX_VENUE_STATS) {
        int idx = g_venue_index_by_id[venue_id];
        if (idx >= 0) return idx;
    }
    for (size_t i = 0; i < g_route_stats_by_venue.size(); ++i) {
        if (g_route_stats_by_venue[i].venue_id == venue_id)
            return static_cast<int>(i);
    }
    return -1;
}

void init_route_stats(runtime_ctx* ctx, const std::vector<VenueCtx>& venues) {
    g_route_stats_by_venue.clear();
    g_route_stats_by_venue.reserve(venues.size());
    for (int i = 0; i < MAX_VENUE_STATS; ++i) {
        g_venue_index_by_id[i] = -1;
    }

    const int n_ccy = runtime_ccy_count(ctx);
    std::vector<const char*> ccys;
    ccys.reserve((size_t)n_ccy);
    for (int i = 0; i < n_ccy; ++i) {
        ccys.push_back(runtime_ccy_at(ctx, i));
    }

    for (const auto& v : venues) {
        VenueRouteStats vstats;
        vstats.venue_id = v.id;
        vstats.venue_name = v.name;
        vstats.start_ccy = v.start_ccy;

        int start_idx = find_ccy_index(ctx, v.start_ccy.c_str());
        if (start_idx < 0) {
            fprintf(stderr, "⚠️  start_ccy '%s' not in universe for venue %s\n",
                    v.start_ccy.c_str(), v.name.c_str());
            g_route_stats_by_venue.push_back(std::move(vstats));
            continue;
        }

        std::vector<const char*> syms;
        syms.reserve(v.instruments.size());
        for (const auto& s : v.instruments)
            syms.push_back(s.c_str());

        int* mid_end = nullptr;
        int n_routes = build_tri_routes(syms.data(), (int)syms.size(),
                                        ccys.data(), n_ccy, start_idx, &mid_end);
        if (n_routes < 0) {
            fprintf(stderr, "⚠️  failed to build routes for venue %s\n", v.name.c_str());
            g_route_stats_by_venue.push_back(std::move(vstats));
            continue;
        }

        vstats.total_routes = n_routes;
        if (n_routes > 0 && mid_end) {
            vstats.route_mid_end.assign(mid_end, mid_end + (size_t)n_routes * 2);
        }
        int count = std::min(n_routes, (int)MAX_ROUTE_STATS);
        vstats.stats_len = (size_t)count;
        if (count > 0) {
            vstats.stats = std::make_unique<RouteStats[]>((size_t)count);
        }
        vstats.names.resize((size_t)count);
        for (int r = 0; r < count; ++r) {
            int mid_i0 = mid_end[2 * r];
            int end_i0 = mid_end[2 * r + 1];
            const char* mid_ccy = runtime_ccy_at(ctx, mid_i0);
            const char* end_ccy = runtime_ccy_at(ctx, end_i0);
            if (!mid_ccy) mid_ccy = "???";
            if (!end_ccy) end_ccy = "???";

            char buf[params::buffers::TEMP_FORMAT_BUFFER];
            snprintf(buf, sizeof(buf), "%s→%s→%s→%s",
                     v.start_ccy.c_str(), mid_ccy, end_ccy, v.start_ccy.c_str());
            vstats.names[r] = buf;
        }
        if (mid_end) free(mid_end);

        g_route_stats_by_venue.push_back(std::move(vstats));
        int idx = (int)g_route_stats_by_venue.size() - 1;
        if (v.id >= 0 && v.id < MAX_VENUE_STATS)
            g_venue_index_by_id[v.id] = idx;
    }
}

void metrics_set_valid() {
    g_metrics_valid.store(true, std::memory_order_relaxed);
    g_metrics_selftest_ran.store(true, std::memory_order_relaxed);
    g_metrics_invalid_reason[0] = '\0';
}

void metrics_set_invalid(const char* reason) {
    g_metrics_valid.store(false, std::memory_order_relaxed);
    g_metrics_selftest_ran.store(true, std::memory_order_relaxed);
    if (reason && *reason) {
        std::snprintf(g_metrics_invalid_reason, sizeof(g_metrics_invalid_reason), "%s", reason);
    } else {
        g_metrics_invalid_reason[0] = '\0';
    }
    if (!g_metrics_invalid_logged.test_and_set()) {
        if (reason && *reason) {
            std::fprintf(stderr, "ERROR metrics_invalid: %s\n", reason);
        } else {
            std::fprintf(stderr, "ERROR metrics_invalid: unknown\n");
        }
    }
}

const char* metrics_invalid_reason() {
    return g_metrics_invalid_reason;
}

void metrics_set_warmup_seconds(uint64_t seconds) {
    if (seconds == 0 || !tsc_available()) {
        g_metrics_warmup_until_tsc.store(0, std::memory_order_relaxed);
        return;
    }
    const uint64_t freq_hz = tsc_frequency_hz();
    if (freq_hz == 0) {
        g_metrics_warmup_until_tsc.store(0, std::memory_order_relaxed);
        return;
    }
    const uint64_t now = tsc_cycles();
    const __uint128_t cycles = static_cast<__uint128_t>(seconds) * freq_hz;
    const uint64_t add = cycles > UINT64_MAX ? UINT64_MAX : static_cast<uint64_t>(cycles);
    const uint64_t until = (UINT64_MAX - now < add) ? UINT64_MAX : (now + add);
    g_metrics_warmup_until_tsc.store(until, std::memory_order_relaxed);
}

bool metrics_warmup_complete() {
    const uint64_t until = g_metrics_warmup_until_tsc.load(std::memory_order_relaxed);
    if (until == 0) return true;
    const uint64_t now = tsc_cycles();
    if (now >= until) {
        g_metrics_warmup_until_tsc.store(0, std::memory_order_relaxed);
        return true;
    }
    return false;
}

StageSnapshot capture_stage_snapshot() {
    StageSnapshot snap{};
    snap.ts_ns = timer::mono_ns();
    snap.quotes_total = g_quotes_received.load(std::memory_order_relaxed);
    snap.opps_raw = g_opportunities_raw.load(std::memory_order_relaxed);
    snap.opps_filtered = g_opportunities_found.load(std::memory_order_relaxed);
    snap.opps_dropped = g_opportunities_dropped.load(std::memory_order_relaxed);
    snap.drop_stale = g_results_filtered_stale.load(std::memory_order_relaxed);
    snap.drop_edge = g_results_filtered_edge.load(std::memory_order_relaxed);
    snap.drop_nan = g_results_filtered_nan.load(std::memory_order_relaxed);
    for (int i = 0; i < MAX_VENUE_STATS; ++i) {
        snap.quotes_per_venue[i] = g_quotes_per_venue[i].load(std::memory_order_relaxed);
        snap.stale_per_venue[i] = g_results_stale_per_venue[i].load(std::memory_order_relaxed);
    }
    for (int b = 0; b < EDGE_BUCKETS; ++b) {
        snap.edge_buckets[b] = g_edge_buckets[b].load(std::memory_order_relaxed);
    }
    return snap;
}

void log_stage_delta(const StageSnapshot& start, const StageSnapshot& end,
                     const std::vector<VenueCtx>& venues, int stage_idx, int max_stages) {
    uint64_t delta_ns = (end.ts_ns > start.ts_ns) ? (end.ts_ns - start.ts_ns) : 0;
    double secs = delta_ns > 0 ? (double)delta_ns / params::timing::NS_TO_SEC_DIVISOR : 0.0;
    uint64_t quotes = end.quotes_total - start.quotes_total;
    uint64_t opps_raw = end.opps_raw - start.opps_raw;
    uint64_t opps_filtered = end.opps_filtered - start.opps_filtered;
    uint64_t opps_dropped = end.opps_dropped - start.opps_dropped;
    uint64_t drop_stale = end.drop_stale - start.drop_stale;
    uint64_t drop_edge = end.drop_edge - start.drop_edge;
    uint64_t drop_nan = end.drop_nan - start.drop_nan;

    fprintf(stderr, "\n📊 Stage %d/%d summary (%.1fs): quotes=%llu opps=%llu (raw=%llu drop=%llu)\n",
            stage_idx, max_stages, secs,
            (unsigned long long)quotes,
            (unsigned long long)opps_filtered,
            (unsigned long long)opps_raw,
            (unsigned long long)opps_dropped);
    fprintf(stderr, "   filters: stale=%llu edge=%llu nan=%llu\n",
            (unsigned long long)drop_stale,
            (unsigned long long)drop_edge,
            (unsigned long long)drop_nan);
    if (secs > 0.0) {
        fprintf(stderr, "   per-venue quote rates: ");
        bool first = true;
        for (size_t i = 0; i < venues.size() && i < (size_t)stage_idx; ++i) {
            const auto& v = venues[i];
            if (v.id < 0 || v.id >= MAX_VENUE_STATS) continue;
            uint64_t v_quotes = end.quotes_per_venue[v.id] - start.quotes_per_venue[v.id];
            uint64_t v_stale = end.stale_per_venue[v.id] - start.stale_per_venue[v.id];
            if (!first) fprintf(stderr, " ");
            fprintf(stderr, "%s=%.1f/s stale=%llu",
                    v.name.c_str(),
                    (double)v_quotes / secs,
                    (unsigned long long)v_stale);
            first = false;
        }
        fprintf(stderr, "\n");
    }

    uint64_t edge_buckets_delta[EDGE_BUCKETS];
    for (int b = 0; b < EDGE_BUCKETS; ++b) {
        edge_buckets_delta[b] = end.edge_buckets[b] - start.edge_buckets[b];
    }
    fprintf(stderr, "   edge buckets (bps): <0=%llu 0-1=%llu 1-5=%llu 5-10=%llu 10-25=%llu 25-50=%llu 50-100=%llu 100-500=%llu >=500=%llu\n",
            (unsigned long long)edge_buckets_delta[0],
            (unsigned long long)edge_buckets_delta[1],
            (unsigned long long)edge_buckets_delta[2],
            (unsigned long long)edge_buckets_delta[3],
            (unsigned long long)edge_buckets_delta[4],
            (unsigned long long)edge_buckets_delta[5],
            (unsigned long long)edge_buckets_delta[6],
            (unsigned long long)edge_buckets_delta[7],
            (unsigned long long)edge_buckets_delta[8]);
}

}  // namespace stats
