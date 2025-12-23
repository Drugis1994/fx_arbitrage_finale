#include "engine.h"
#include "matrix.h"
#include "ringbuffer.h"
#include "routes.h"
#include "seqlock.h"
#include "cpu_affinity.h"
#include "simd_engine.h"
#include "cache_line_atomic.h"
#include "units.h"
#include "fast_math.h"    // Fast reciprocal - eliminates fdiv
#include "math_utils.h"   // Shared math utilities

#include <atomic>
#include <chrono>
#include <cmath>
#include <cstdlib>
#include <cstring>
#include <thread>
#include <vector>
#include <algorithm>

using namespace std::chrono_literals;

// Producer spin limit: can be tuned at runtime without data race
static std::atomic<int> g_producer_spin_limit{256};

void engine_set_producer_spin_limit(int spins) {
    g_producer_spin_limit.store((spins > 0) ? spins : 256, std::memory_order_relaxed);
}

// Ring buffer capacities (must be power of 2 for bitmask optimization).
// At 42ns/tick processing, 8192 slots = ~340μs buffer for tick bursts.
// Increase if engine_stats.ticks_dropped > 0 under production load.
// Memory: tick_rb ≈ 320KB, result_rb ≈ 1.2MB per engine instance.
constexpr size_t TICK_RB_CAP = 8192;
constexpr size_t RESULT_RB_CAP = 8192;
using tick_rb_t = spsc_ring<tick_t, TICK_RB_CAP>;
using result_rb_t = spsc_ring<result_t, RESULT_RB_CAP>;

static inline size_t rb_occupancy(const tick_rb_t &rb) {
    size_t h = rb.head(), t = rb.tail();
    return (h + TICK_RB_CAP - t) % TICK_RB_CAP;
}

static inline size_t rb_occupancy(const result_rb_t &rb) {
    size_t h = rb.head(), t = rb.tail();
    return (h + RESULT_RB_CAP - t) % RESULT_RB_CAP;
}

struct engine_t {
    int n_ccy;
    int start0;

    matrix_t mat;
    routes_t routes;
    seqlock_t matrix_lock;

    // === HOT PATH: Tight price arrays (cache-friendly) ===
    double *ask_recip;   // 1/ask values - flat n*n array
    double *bid_direct;  // bid values - flat n*n array

    // === HOT PATH: Pre-computed row pointers (eliminates multiply in hot loop) ===
    // ask_rows[i] = ask_recip + i * n_ccy (for O(1) row access)
    // bid_rows[i] = bid_direct + i * n_ccy
    double **ask_rows;
    double **bid_rows;

    // === COLD PATH: Metadata for result building ===
    struct alignas(32) price_cell_t {
        uint64_t ts_ns;
        int venue_id;
        uint8_t inverted;
        uint8_t _pad[7];
    };

    price_cell_t *cells;

    std::atomic<bool> running;
    std::thread thread;

    std::atomic<uint64_t> tick_seq;
    uint64_t snapshot_seq;
    uint64_t snapshot_ts_ns;
    uint64_t snapshot_tick_seq;
    uint64_t snapshot_tick_ts_ns;
    uint64_t last_tick_ts_ns;

    tick_rb_t tick_rb;
    result_rb_t result_rb;

    // Stats: cache-line padded atomics to prevent false sharing between cores
    CacheLineAtomic<uint64_t> ticks_received{0};
    CacheLineAtomic<uint64_t> ticks_dropped{0};
    CacheLineAtomic<uint64_t> results_emitted{0};
    CacheLineAtomic<uint64_t> results_dropped{0};
    CacheLineAtomic<uint64_t> tick_rb_highwater{0};
    CacheLineAtomic<uint64_t> result_rb_highwater{0};
    CacheLineAtomic<uint64_t> venue_rejections{0};    // Ticks rejected due to venue mismatch
    CacheLineAtomic<uint64_t> stale_ticks_seen{0};    // Results with stale data detected

    double start_qty;
    double start_qty_recip;
    double fee_mult;  // Legacy global fee (used if per-venue not set)
    double fee_mult_by_venue[ENGINE_MAX_VENUES];  // Per-venue leg fee: (1 - fee/10000)
    double fee_mult_cubed[ENGINE_MAX_VENUES];     // Pre-computed fee³ for intra-venue triangles
    bool use_per_venue_fees;  // True if any per-venue fee is set

    // Single-venue enforcement mode (safety checklist requirement #5, #6)
    bool single_venue_mode;           // Single-venue enforcement enabled (default: OFF)
    int single_venue_id;              // Required venue_id when mode is ON

    // Stale data detection (safety checklist requirement #3)
    uint64_t stale_threshold_ns;      // Max acceptable data age (default: 1ms = 1000000ns)

    // Flattened pair_to_routes for cache-friendly lookup (replaces vector<vector<int>>)
    // pair_to_routes_flat: all route IDs in contiguous memory
    // pair_to_routes_offset: offset[pair_idx] = start index in flat array
    //                        offset[pair_idx+1] - offset[pair_idx] = count
    std::vector<int> pair_to_routes_flat;
    std::vector<int> pair_to_routes_offset;  // size = n_pairs + 1
    bool use_affected_routes;
    bool eval_all_next;

    std::vector<int> scratch_route_ids;
    std::vector<uint8_t> scratch_route_seen;
};

static void build_pair_to_routes_index(engine_t *e) {
    if (e->routes.kind != ROUTES_KIND_TRI) {
        e->use_affected_routes = false;
        return;
    }

    const int n = e->n_ccy;
    const size_t n_pairs = static_cast<size_t>(n) * static_cast<size_t>(n);

    // Phase 1: Build temporary nested structure (same logic as before)
    std::vector<std::vector<int>> temp(n_pairs);

    const int start0 = e->start0;
    for (int k = 0; k < e->routes.n_routes; k++) {
        int mid0 = e->routes.pairs[k].mid0;
        int end0 = e->routes.pairs[k].end0;

        temp[static_cast<size_t>(start0) * n + mid0].push_back(k);
        temp[static_cast<size_t>(mid0) * n + start0].push_back(k);
        temp[static_cast<size_t>(mid0) * n + end0].push_back(k);
        temp[static_cast<size_t>(end0) * n + mid0].push_back(k);
        temp[static_cast<size_t>(end0) * n + start0].push_back(k);
        temp[static_cast<size_t>(start0) * n + end0].push_back(k);
    }

    // Phase 2: Sort, deduplicate, and count total size
    size_t total_entries = 0;
    for (auto& vec : temp) {
        std::sort(vec.begin(), vec.end());
        vec.erase(std::unique(vec.begin(), vec.end()), vec.end());
        total_entries += vec.size();
    }

    // Phase 3: Build flattened structure
    e->pair_to_routes_flat.clear();
    e->pair_to_routes_flat.reserve(total_entries);
    e->pair_to_routes_offset.clear();
    e->pair_to_routes_offset.reserve(n_pairs + 1);

    for (size_t i = 0; i < n_pairs; i++) {
        e->pair_to_routes_offset.push_back(static_cast<int>(e->pair_to_routes_flat.size()));
        for (int rid : temp[i]) {
            e->pair_to_routes_flat.push_back(rid);
        }
    }
    e->pair_to_routes_offset.push_back(static_cast<int>(e->pair_to_routes_flat.size()));

    e->use_affected_routes = true;
    e->eval_all_next = true;
    e->scratch_route_ids.reserve(e->routes.n_routes);
    e->scratch_route_seen.resize(e->routes.n_routes, 0);
}

// Leg data for triangle evaluation
struct leg_view {
    double price{0.0};
    int venue_id{0};
    uint64_t ts_ns{0};
    int inverted{0};
};

// Helper to build result_t from leg data
static inline void build_result(result_t *r, engine_t *e, int route_id, int mid0, int end0,
                                const leg_view &l1, const leg_view &l2, const leg_view &l3,
                                double fin, double edge, double pnl, uint64_t ts) {
    r->route_id = route_id;
    r->mid_i = mid0 + 1;
    r->end_i = end0 + 1;
    r->leg1_venue_id = l1.venue_id;
    r->leg2_venue_id = l2.venue_id;
    r->leg3_venue_id = l3.venue_id;
    r->leg1_inverted = l1.inverted;
    r->leg2_inverted = l2.inverted;
    r->leg3_inverted = l3.inverted;
    r->final_base = fin;
    r->edge = edge;
    r->pnl = pnl;
    r->pct = edge * 100.0;  // edge = pnl * start_qty_recip (already computed)
    r->leg1_ts_ns = l1.ts_ns;
    r->leg2_ts_ns = l2.ts_ns;
    r->leg3_ts_ns = l3.ts_ns;
    r->ts_ns = ts;
    r->snap_tick_ts_ns = e->snapshot_tick_ts_ns;
    r->ingest_to_decision_ns = (ts >= r->snap_tick_ts_ns) ? (ts - r->snap_tick_ts_ns) : 0;

    // Stale detection: compute age of oldest leg relative to eval time
    // NOTE: Only meaningful if leg timestamps use same clock source as ts
    // Trading bot should filter based on this if ts_ns is local ingest time
    uint64_t oldest_ts = std::min({l1.ts_ns, l2.ts_ns, l3.ts_ns});
    r->oldest_leg_age_ns = (ts >= oldest_ts) ? (ts - oldest_ts) : 0;

    // Increment stale counter if threshold exceeded (for monitoring)
    if (r->oldest_leg_age_ns > e->stale_threshold_ns) {
        e->stale_ticks_seen.fetch_add(1, std::memory_order_relaxed);
    }

    r->executable = 1;
}

static inline bool emit_result(engine_t *e, const result_t &r) {
    if (e->result_rb.push(r)) {
        e->results_emitted.fetch_add(1, std::memory_order_relaxed);
        // CAS update for highwater (safe with multiple writers)
        size_t occ = rb_occupancy(e->result_rb);
        uint64_t prev = e->result_rb_highwater.load(std::memory_order_relaxed);
        while (occ > prev) {
            if (e->result_rb_highwater.compare_exchange_weak(prev, occ,
                    std::memory_order_relaxed, std::memory_order_relaxed)) break;
        }
        return true;
    }
    e->results_dropped.fetch_add(1, std::memory_order_relaxed);
    return false;
}

// =============================================================================
// FAST PATH: Direct tight array access (cache-friendly, ~6ns/tick target)
// =============================================================================

// Fast price lookup using pre-computed row pointers (no multiply)
static inline double fast_ask(const engine_t *e, int a0, int b0) {
    return e->ask_rows[a0][b0];  // Pre-computed 1/ask
}

static inline double fast_bid(const engine_t *e, int a0, int b0) {
    return e->bid_rows[a0][b0];
}

// Fast venue lookup - only venue_id, no other metadata
static inline int fast_get_venue(const engine_t *e, int a0, int b0) {
    size_t idx = (size_t)a0 * e->n_ccy + b0;
    const auto& cell = e->cells[idx];
    if (cell.inverted) [[unlikely]] {
        size_t src_idx = (size_t)b0 * e->n_ccy + a0;
        return e->cells[src_idx].venue_id;
    }
    return cell.venue_id;
}

// Compute fee multiplier for intra-venue triangle (v1 == v2 == v3 already verified by caller)
// Uses pre-computed fee³ - single array lookup instead of 3 lookups + 2 multiplies
static inline double compute_tri_fee_mult(const engine_t *e, int v1, int /*v2*/, int /*v3*/) {
    if (!e->use_per_venue_fees) {
        return e->fee_mult;  // Legacy: use global fee
    }
    // Bounds check (should never trigger with valid venue_ids)
    if (v1 < 0 || v1 >= ENGINE_MAX_VENUES) [[unlikely]] {
        return e->fee_mult;  // Fallback to global
    }
    return e->fee_mult_cubed[v1];  // Pre-computed fee³
}

// Metadata lookup - only called for profitable routes (cold path)
static inline void get_leg_meta(const engine_t *e, int a0, int b0, leg_view *out) {
    size_t idx = (size_t)a0 * e->n_ccy + b0;
    const auto& cell = e->cells[idx];
    out->venue_id = cell.venue_id;
    out->ts_ns = cell.ts_ns;
    out->inverted = cell.inverted;
    if (cell.inverted) [[unlikely]] {
        size_t src_idx = (size_t)b0 * e->n_ccy + a0;
        const auto& src = e->cells[src_idx];
        out->venue_id = src.venue_id;
        out->ts_ns = src.ts_ns;
    }
}

// Update matrix cell with tick data - consolidates duplicate pattern from 3 locations
// Uses fast_recip for ask/bid reciprocals (~6 cycles vs 15-20 for division)
static inline void update_matrix_cell(engine_t *e, int i0, int j0, int venue_id,
                                      double bid, double ask, uint64_t ts_ns) {
    const int n = e->n_ccy;
    size_t idx = (size_t)i0 * n + j0;
    size_t idx_inv = (size_t)j0 * n + i0;

    e->mat.BID[idx] = bid;
    e->mat.ASK[idx] = ask;

    auto& cell = e->cells[idx];
    cell.venue_id = venue_id;
    cell.ts_ns = ts_ns;
    cell.inverted = 0;

    // Copy full provenance to inverted cell for safety (checklist requirement #1, #4)
    // This ensures both cells have consistent venue_id/ts_ns even if read concurrently
    auto& cell_inv = e->cells[idx_inv];
    cell_inv.venue_id = venue_id;
    cell_inv.ts_ns = ts_ns;
    cell_inv.inverted = 1;

    if (ask > 0.0) {
        e->ask_recip[idx] = fast_recip(ask);
        e->ask_recip[idx_inv] = ask;
    }
    if (bid > 0.0) {
        e->bid_direct[idx] = bid;
        e->bid_direct[idx_inv] = fast_recip(bid);
    }
}

// Hot path: evaluated on every tick, processes 150+ routes in <1us
__attribute__((hot, flatten))
static void eval_all_routes(engine_t *e) {
    // Skip if no fee configured (neither global nor per-venue)
    if (e->fee_mult == 0.0 && !e->use_per_venue_fees) return;
    if (e->routes.kind != ROUTES_KIND_TRI) return;

    const int R = e->routes.n_routes;
    const int n = e->n_ccy;
    const int start0 = e->start0;
    const double start_qty = e->start_qty;
    const double start_qty_recip = e->start_qty_recip;
    const uint64_t ts = ticks_now_ns();

    // Prefetch threshold: when working set exceeds L1 cache (192KB)
    // Working set = n² × 40 bytes (bid_direct + ask_recip + cells)
    // Threshold: n² × 40 > 192KB → n > 70
    const bool use_price_prefetch = (n > 70);

    // Pre-computed row pointers (eliminates multiply per access)
    double **ask_rows = e->ask_rows;
    double **bid_rows = e->bid_rows;
    const double *ask_row_start = ask_rows[start0];

    int k = 0;

    // SIMD: process 4 routes at a time - FAST PATH (prices + venues)
    alignas(32) double prices1[4], prices2[4], prices3[4];
    alignas(32) double fees[4];  // Per-lane fee multipliers
    alignas(32) double fin[4], edge[4], pnl[4];
    int batch_venues[4];  // Store venue_id for cold path

    for (; k + 3 < R; k += 4) {
        // Prefetch next batch of route pairs to hide memory latency
        if (k + 7 < R) {
            __builtin_prefetch(&e->routes.pairs[k + 4], 0, 3);

            // Prefetch price data for next batch when working set > L1
            // Only beneficial when n > 70 (arrays don't fit in L1)
            if (use_price_prefetch) {
                int next_mid0 = e->routes.pairs[k + 4].mid0;
                int next_end0 = e->routes.pairs[k + 4].end0;
                __builtin_prefetch(&ask_rows[next_mid0][next_end0], 0, 3);
                __builtin_prefetch(&bid_rows[next_end0][start0], 0, 3);
            }
        }

        int valid_mask = 0;
        int batch_mid0[4], batch_end0[4];

        // FAST: Direct price reads using pre-computed row pointers
        for (int u = 0; u < 4; ++u) {
            int kk = k + u;
            int mid0 = e->routes.pairs[kk].mid0;
            int end0 = e->routes.pairs[kk].end0;
            batch_mid0[u] = mid0;
            batch_end0[u] = end0;

            // O(1) row access via pre-computed pointers (no multiply)
            double p1 = ask_row_start[mid0];
            double p2 = ask_rows[mid0][end0];
            double p3 = bid_rows[end0][start0];

            if (p1 > 0.0 && p2 > 0.0 && p3 > 0.0) [[likely]] {
                // Venue lookup for per-venue fees
                int v1 = fast_get_venue(e, start0, mid0);
                int v2 = fast_get_venue(e, mid0, end0);
                int v3 = fast_get_venue(e, end0, start0);

                // Skip cross-venue triangles (intra-venue only)
                if (v1 != v2 || v2 != v3) {
                    prices1[u] = prices2[u] = prices3[u] = 1.0;
                    fees[u] = 1.0;
                    continue;
                }

                prices1[u] = p1;
                prices2[u] = p2;
                prices3[u] = p3;
                fees[u] = compute_tri_fee_mult(e, v1, v2, v3);
                batch_venues[u] = v1;
                valid_mask |= (1 << u);
            } else {
                prices1[u] = prices2[u] = prices3[u] = 1.0;
                fees[u] = 1.0;
            }
        }

        if (valid_mask == 0) continue;

        // SIMD compute with per-lane fees
        int simd_valid = simd_tri_simulate_4x(start_qty, start_qty_recip, fees,
                                               prices1, prices2, prices3, fin, edge, pnl);

        // COLD PATH: Only for profitable routes - lookup metadata
        for (int u = 0; u < 4; ++u) {
            if ((valid_mask & (1 << u)) && (simd_valid & (1 << u)) && edge[u] > MIN_EDGE_THRESHOLD) {
                int mid0 = batch_mid0[u];
                int end0 = batch_end0[u];

                // Metadata lookup (only for winners)
                leg_view l1{}, l2{}, l3{};
                l1.price = prices1[u];
                l2.price = prices2[u];
                l3.price = prices3[u];
                get_leg_meta(e, start0, mid0, &l1);
                get_leg_meta(e, mid0, end0, &l2);
                get_leg_meta(e, end0, start0, &l3);

                result_t r;
                build_result(&r, e, k + u + 1, mid0, end0, l1, l2, l3, fin[u], edge[u], pnl[u], ts);
                emit_result(e, r);
            }
        }
    }

    // Scalar remainder - also uses fast path
    for (; k < R; ++k) {
        int mid0 = e->routes.pairs[k].mid0;
        int end0 = e->routes.pairs[k].end0;

        double p1 = fast_ask(e, start0, mid0);
        double p2 = fast_ask(e, mid0, end0);
        double p3 = fast_bid(e, end0, start0);

        if (!(p1 > 0.0) || !(p2 > 0.0) || !(p3 > 0.0)) continue;

        // Per-venue fees: get venue_ids early and compute correct fee multiplier
        int v1 = fast_get_venue(e, start0, mid0);
        int v2 = fast_get_venue(e, mid0, end0);
        int v3 = fast_get_venue(e, end0, start0);

        // Require same venue for intra-venue triangles
        if (v1 != v2 || v2 != v3) [[unlikely]] continue;

        double tri_fee = compute_tri_fee_mult(e, v1, v2, v3);
        double fin_val = start_qty * p1 * p2 * p3 * tri_fee;
        double pnl_val = fin_val - start_qty;
        // edge = pnl / start_qty, using multiplication by pre-computed reciprocal
        // (~10-15% faster than division in hot path)
        double edge_val = pnl_val * start_qty_recip;

        if (!route_valid(pnl_val, edge_val)) [[unlikely]] continue;

        // Metadata lookup only for profitable routes
        leg_view l1{}, l2{}, l3{};
        l1.price = p1; l2.price = p2; l3.price = p3;
        get_leg_meta(e, start0, mid0, &l1);
        get_leg_meta(e, mid0, end0, &l2);
        get_leg_meta(e, end0, start0, &l3);

        result_t r;
        build_result(&r, e, k + 1, mid0, end0, l1, l2, l3, fin_val, edge_val, pnl_val, ts);
        emit_result(e, r);
    }
}

// Hot path: evaluates subset of routes affected by a tick
__attribute__((hot))
static void eval_affected_routes(engine_t *e, const std::vector<int>& affected_pairs) {
    // Skip if no fee configured (neither global nor per-venue)
    if (e->fee_mult == 0.0 && !e->use_per_venue_fees) return;
    if (e->routes.kind != ROUTES_KIND_TRI) {
        eval_all_routes(e);
        return;
    }

    auto& route_ids = e->scratch_route_ids;
    auto& seen = e->scratch_route_seen;
    route_ids.clear();

    const int n_pairs = static_cast<int>(e->pair_to_routes_offset.size()) - 1;
    for (int pair_idx : affected_pairs) {
        if (pair_idx >= 0 && pair_idx < n_pairs) {
            const int start = e->pair_to_routes_offset[pair_idx];
            const int end = e->pair_to_routes_offset[pair_idx + 1];
            for (int i = start; i < end; i++) {
                int rid = e->pair_to_routes_flat[i];
                if (!seen[rid]) {
                    seen[rid] = 1;
                    route_ids.push_back(rid);
                }
            }
        }
    }

    for (int rid : route_ids) seen[rid] = 0;
    if (route_ids.empty()) return;

    const int n = e->n_ccy;
    const int start0 = e->start0;
    const double start_qty = e->start_qty;
    const double start_qty_recip = e->start_qty_recip;
    const uint64_t ts = ticks_now_ns();
    const int n_routes = static_cast<int>(route_ids.size());
    int k_idx = 0;

    // Prefetch threshold: when working set exceeds L1 cache (192KB)
    // Working set = n² × 40 bytes → threshold n > 70
    const bool use_price_prefetch = (n > 70);

    // FAST PATH: prices + venues for per-venue fees
    alignas(32) double prices1[4], prices2[4], prices3[4];
    alignas(32) double fees[4];  // Per-lane fee multipliers
    alignas(32) double out_fin[4], out_edge[4], out_pnl[4];
    int batch_k[4], batch_mid0[4], batch_end0[4];

    // Pre-computed row pointers (local for hot loop)
    double **ask_rows = e->ask_rows;
    double **bid_rows = e->bid_rows;

    for (; k_idx + 3 < n_routes; k_idx += 4) {
        // Prefetch price data for next batch when working set > L1
        if (use_price_prefetch && k_idx + 7 < n_routes) {
            int next_k = route_ids[k_idx + 4];
            if (next_k >= 0 && next_k < e->routes.n_routes) {
                int next_mid0 = e->routes.pairs[next_k].mid0;
                int next_end0 = e->routes.pairs[next_k].end0;
                __builtin_prefetch(&ask_rows[next_mid0][next_end0], 0, 3);
                __builtin_prefetch(&bid_rows[next_end0][start0], 0, 3);
            }
        }

        int valid_mask = 0;

        // FAST: Direct price reads + venue lookup for per-venue fees
        for (int u = 0; u < 4; u++) {
            int k = route_ids[k_idx + u];
            batch_k[u] = k;

            if (k < 0 || k >= e->routes.n_routes) {
                prices1[u] = prices2[u] = prices3[u] = 1.0;
                fees[u] = 1.0;
                continue;
            }

            int mid0 = e->routes.pairs[k].mid0;
            int end0 = e->routes.pairs[k].end0;
            batch_mid0[u] = mid0;
            batch_end0[u] = end0;

            double p1 = fast_ask(e, start0, mid0);
            double p2 = fast_ask(e, mid0, end0);
            double p3 = fast_bid(e, end0, start0);

            if (p1 > 0.0 && p2 > 0.0 && p3 > 0.0) [[likely]] {
                // Venue lookup for per-venue fees
                int v1 = fast_get_venue(e, start0, mid0);
                int v2 = fast_get_venue(e, mid0, end0);
                int v3 = fast_get_venue(e, end0, start0);

                // Skip cross-venue triangles (intra-venue only)
                if (v1 != v2 || v2 != v3) {
                    prices1[u] = prices2[u] = prices3[u] = 1.0;
                    fees[u] = 1.0;
                    continue;
                }

                prices1[u] = p1;
                prices2[u] = p2;
                prices3[u] = p3;
                fees[u] = compute_tri_fee_mult(e, v1, v2, v3);
                valid_mask |= (1 << u);
            } else {
                prices1[u] = prices2[u] = prices3[u] = 1.0;
                fees[u] = 1.0;
            }
        }

        if (valid_mask == 0) continue;

        // SIMD compute with per-lane fees
        int simd_valid = simd_tri_simulate_4x(start_qty, start_qty_recip, fees,
                                               prices1, prices2, prices3, out_fin, out_edge, out_pnl);

        // COLD PATH: metadata lookup only for profitable routes
        for (int u = 0; u < 4; u++) {
            if ((valid_mask & (1 << u)) && (simd_valid & (1 << u)) && out_edge[u] > MIN_EDGE_THRESHOLD) {
                int mid0 = batch_mid0[u];
                int end0 = batch_end0[u];

                leg_view l1{}, l2{}, l3{};
                l1.price = prices1[u];
                l2.price = prices2[u];
                l3.price = prices3[u];
                get_leg_meta(e, start0, mid0, &l1);
                get_leg_meta(e, mid0, end0, &l2);
                get_leg_meta(e, end0, start0, &l3);

                result_t r;
                build_result(&r, e, batch_k[u] + 1, mid0, end0, l1, l2, l3, out_fin[u], out_edge[u], out_pnl[u], ts);
                emit_result(e, r);
            }
        }
    }

    // Scalar remainder - fast path with per-venue fees
    for (; k_idx < n_routes; k_idx++) {
        int k = route_ids[k_idx];
        if (k < 0 || k >= e->routes.n_routes) continue;

        int mid0 = e->routes.pairs[k].mid0;
        int end0 = e->routes.pairs[k].end0;

        double p1 = fast_ask(e, start0, mid0);
        double p2 = fast_ask(e, mid0, end0);
        double p3 = fast_bid(e, end0, start0);

        if (!(p1 > 0.0) || !(p2 > 0.0) || !(p3 > 0.0)) continue;

        // Per-venue fees: get venue_ids early and compute correct fee multiplier
        int v1 = fast_get_venue(e, start0, mid0);
        int v2 = fast_get_venue(e, mid0, end0);
        int v3 = fast_get_venue(e, end0, start0);

        // Require same venue for intra-venue triangles
        if (v1 != v2 || v2 != v3) [[unlikely]] continue;

        double tri_fee = compute_tri_fee_mult(e, v1, v2, v3);
        double fin = start_qty * p1 * p2 * p3 * tri_fee;
        double pnl_val = fin - start_qty;
        // edge = pnl / start_qty, using multiplication by pre-computed reciprocal
        double edge_val = pnl_val * start_qty_recip;

        if (!route_valid(pnl_val, edge_val)) [[unlikely]] continue;

        // Metadata lookup only for profitable routes
        leg_view l1{}, l2{}, l3{};
        l1.price = p1; l2.price = p2; l3.price = p3;
        get_leg_meta(e, start0, mid0, &l1);
        get_leg_meta(e, mid0, end0, &l2);
        get_leg_meta(e, end0, start0, &l3);

        result_t r;
        build_result(&r, e, k + 1, mid0, end0, l1, l2, l3, fin, edge_val, pnl_val, ts);
        emit_result(e, r);
    }
}

static void engine_thread_main(engine_t *e) {
    cpu_topology_t *topo = cpu_topology_get_global();
    if (topo && cpu_pinning_supported()) {
        int cpu = cpu_recommend_for_role(topo, 1);
        if (cpu >= 0) cpu_pin_thread(cpu);
    }

    std::vector<int> affected_pairs;
    affected_pairs.reserve(128);

    while (e->running.load(std::memory_order_acquire)) {
        tick_t t;
        if (!e->tick_rb.pop(t)) {
#if defined(__x86_64__) || defined(_M_X64)
            _mm_pause();
#elif defined(__aarch64__) || defined(__ARM_NEON)
            __asm__ __volatile__("yield" ::: "memory");
#endif
            continue;
        }

        affected_pairs.clear();
        seqlock_write_begin(&e->matrix_lock);

        // Single-venue mode: hard-reject ticks from non-matching venues (safety checklist #6)
        if (e->single_venue_mode && t.venue_id != e->single_venue_id) [[unlikely]] {
            e->venue_rejections.fetch_add(1, std::memory_order_relaxed);
        } else {
            int i0 = t.i_1b - 1;
            int j0 = t.j_1b - 1;
            e->last_tick_ts_ns = t.ts_ns;
            update_matrix_cell(e, i0, j0, t.venue_id, t.bid, t.ask, t.ts_ns);

            if (e->use_affected_routes) {
                affected_pairs.push_back(i0 * e->n_ccy + j0);
            }
        }

        while (e->tick_rb.pop(t)) {
            // Single-venue mode: hard-reject ticks from non-matching venues
            if (e->single_venue_mode && t.venue_id != e->single_venue_id) [[unlikely]] {
                e->venue_rejections.fetch_add(1, std::memory_order_relaxed);
                continue;
            }

            int i0 = t.i_1b - 1;
            int j0 = t.j_1b - 1;
            e->last_tick_ts_ns = t.ts_ns;
            update_matrix_cell(e, i0, j0, t.venue_id, t.bid, t.ask, t.ts_ns);

            if (e->use_affected_routes) {
                affected_pairs.push_back(i0 * e->n_ccy + j0);
            }
        }

        seqlock_write_end(&e->matrix_lock);

        e->snapshot_seq++;
        e->snapshot_tick_seq = e->tick_seq.load(std::memory_order_acquire);
        e->snapshot_ts_ns = ticks_now_ns();
        e->snapshot_tick_ts_ns = e->last_tick_ts_ns;

        size_t pair_threshold = static_cast<size_t>(e->n_ccy) * static_cast<size_t>(e->n_ccy) / 2;
        bool too_many_pairs = affected_pairs.size() > pair_threshold;

        if (e->use_affected_routes && !e->eval_all_next && !too_many_pairs && !affected_pairs.empty()) {
            eval_affected_routes(e, affected_pairs);
        } else {
            eval_all_routes(e);
            e->eval_all_next = false;
        }
    }
}

// ---------- Public API ----------
static engine_t *engine_alloc_common(int n_ccy, int start_i_1b) {
    if (n_ccy <= 1 || start_i_1b < 1 || start_i_1b > n_ccy)
        return nullptr;

    engine_t *e = static_cast<engine_t *>(std::calloc(1, sizeof(engine_t)));
    if (!e) return nullptr;

    new (&e->matrix_lock) seqlock_t();

    e->n_ccy = n_ccy;
    e->start0 = start_i_1b - 1;
    e->start_qty = 5000.0;
    e->start_qty_recip = 1.0 / e->start_qty;
    e->fee_mult = 0.0;
    e->use_per_venue_fees = false;
    // Initialize per-venue fees to 1.0 (no fee) - will be set via engine_set_fee_bps_for_venue
    for (int i = 0; i < ENGINE_MAX_VENUES; ++i) {
        e->fee_mult_by_venue[i] = 1.0;
        e->fee_mult_cubed[i] = 1.0;  // 1.0³ = 1.0
    }

    // Single-venue mode OFF by default (safety checklist requirement #5)
    e->single_venue_mode = false;
    e->single_venue_id = -1;

    // Stale threshold: 1ms default (safety checklist requirement #3)
    e->stale_threshold_ns = 1000000;

    if (!matrix_init(&e->mat, n_ccy)) {
        std::free(e);
        return nullptr;
    }

    size_t NN = static_cast<size_t>(n_ccy) * static_cast<size_t>(n_ccy);

    // === HOT PATH: Tight price arrays (64-byte aligned for cache lines) ===
    // Note: aligned_alloc requires size to be a multiple of alignment
    size_t price_arr_size = NN * sizeof(double);
    size_t price_arr_aligned = (price_arr_size + 63) & ~size_t(63);  // Round up to 64-byte multiple
    e->ask_recip = static_cast<double *>(std::aligned_alloc(64, price_arr_aligned));
    e->bid_direct = static_cast<double *>(std::aligned_alloc(64, price_arr_aligned));

    // === COLD PATH: Metadata for result building ===
    size_t cells_size = NN * sizeof(engine_t::price_cell_t);
    size_t cells_aligned = (cells_size + 31) & ~size_t(31);  // Round up to 32-byte multiple
    e->cells = static_cast<engine_t::price_cell_t *>(std::aligned_alloc(32, cells_aligned));

    if (!e->ask_recip || !e->bid_direct || !e->cells) {
        std::free(e->ask_recip);
        std::free(e->bid_direct);
        std::free(e->cells);
        matrix_free(&e->mat);
        std::free(e);
        return nullptr;
    }

    // Zero-initialize all arrays
    std::memset(e->ask_recip, 0, NN * sizeof(double));
    std::memset(e->bid_direct, 0, NN * sizeof(double));
    std::memset(e->cells, 0, NN * sizeof(engine_t::price_cell_t));

    // === HOT PATH: Pre-computed row pointers (eliminates multiply in hot loop) ===
    e->ask_rows = static_cast<double **>(std::malloc(n_ccy * sizeof(double *)));
    e->bid_rows = static_cast<double **>(std::malloc(n_ccy * sizeof(double *)));
    if (!e->ask_rows || !e->bid_rows) {
        std::free(e->ask_rows);
        std::free(e->bid_rows);
        std::free(e->ask_recip);
        std::free(e->bid_direct);
        std::free(e->cells);
        matrix_free(&e->mat);
        std::free(e);
        return nullptr;
    }
    for (int i = 0; i < n_ccy; ++i) {
        e->ask_rows[i] = e->ask_recip + static_cast<size_t>(i) * n_ccy;
        e->bid_rows[i] = e->bid_direct + static_cast<size_t>(i) * n_ccy;
    }

    new (&e->pair_to_routes_flat) std::vector<int>();
    new (&e->pair_to_routes_offset) std::vector<int>();
    new (&e->scratch_route_ids) std::vector<int>();
    new (&e->scratch_route_seen) std::vector<uint8_t>();
    e->use_affected_routes = false;
    e->eval_all_next = true;
    e->running.store(false, std::memory_order_relaxed);

    return e;
}

extern "C" {

engine_t *engine_create_tri(int n_ccy, int start_i_1b, const int *mid_end_rowmajor, int n_routes, int one_based) {
    engine_t *e = engine_alloc_common(n_ccy, start_i_1b);
    if (!e) return nullptr;

    if (!routes_init_tri(&e->routes, mid_end_rowmajor, n_routes, one_based)) {
        engine_destroy(e);
        return nullptr;
    }

    // Sort routes by (mid0, end0) for cache locality optimization.
    // Routes with same mid0 access same row in ask_recip matrix,
    // reducing cache misses during triangle evaluation.
    std::sort(e->routes.pairs,
              e->routes.pairs + e->routes.n_routes,
              [](const route_pair_t& a, const route_pair_t& b) {
                  if (a.mid0 != b.mid0) return a.mid0 < b.mid0;
                  return a.end0 < b.end0;
              });

    build_pair_to_routes_index(e);
    return e;
}

void engine_destroy(engine_t *e) {
    if (!e) return;
    engine_stop(e);
    routes_free(&e->routes);
    e->matrix_lock.~seqlock_t();
    e->pair_to_routes_flat.~vector();
    e->pair_to_routes_offset.~vector();
    e->scratch_route_ids.~vector();
    e->scratch_route_seen.~vector();
    std::free(e->ask_rows);
    std::free(e->bid_rows);
    std::free(e->ask_recip);
    std::free(e->bid_direct);
    std::free(e->cells);
    matrix_free(&e->mat);
    std::free(e);
}

int engine_start(engine_t *e) {
    if (!e) return 0;
    bool expected = false;
    if (!e->running.compare_exchange_strong(expected, true, std::memory_order_acq_rel))
        return 1;
    try {
        e->thread = std::thread(engine_thread_main, e);
    } catch (...) {
        e->running.store(false, std::memory_order_release);
        return 0;
    }
    return 1;
}

void engine_stop(engine_t *e) {
    if (!e) return;
    if (e->running.exchange(false, std::memory_order_acq_rel)) {
        if (e->thread.joinable()) e->thread.join();
    }
}

int engine_push_tick(engine_t *e, int i_1b, int j_1b, int venue_id, double bid, double ask, uint64_t ts_ns) {
    if (!e) return 0;

    tick_t t;
    t.i_1b = i_1b;
    t.j_1b = j_1b;
    t.venue_id = venue_id;
    t.bid = bid;
    t.ask = ask;
    t.ts_ns = ts_ns;

    bool ok = e->tick_rb.push(t);
    if (!ok) {
        // Use atomic spin limit (can be tuned at runtime)
        const int spin_limit = g_producer_spin_limit.load(std::memory_order_relaxed);
        int spins = 0;
        while (!ok && spins < spin_limit) {
#if defined(__x86_64__) || defined(_M_X64)
            _mm_pause();
#elif defined(__aarch64__) || defined(__ARM_NEON)
            __asm__ __volatile__("yield" ::: "memory");
#endif
            ok = e->tick_rb.push(t);
            ++spins;
        }
    }
    if (ok) {
        e->tick_seq.fetch_add(1, std::memory_order_acq_rel);
        e->ticks_received.fetch_add(1, std::memory_order_relaxed);
        // CAS update for highwater (safe with multiple producers)
        size_t occ = rb_occupancy(e->tick_rb);
        uint64_t prev = e->tick_rb_highwater.load(std::memory_order_relaxed);
        while (occ > prev) {
            if (e->tick_rb_highwater.compare_exchange_weak(prev, occ,
                    std::memory_order_relaxed, std::memory_order_relaxed)) break;
        }
    } else {
        // DROP (NO OS yield - freshness > completeness)
        e->ticks_dropped.fetch_add(1, std::memory_order_relaxed);
    }
    return ok ? 1 : 0;
}

int engine_pop_result(engine_t *e, result_t *out) {
    if (!e || !out) return 0;
    result_t r;
    if (!e->result_rb.pop(r)) return 0;
    *out = r;
    return 1;
}

size_t engine_push_results(engine_t *e, const result_t *results, size_t n) {
    if (!e || !results || n == 0) return 0;
    size_t pushed = 0;
    for (size_t i = 0; i < n; ++i) {
        if (e->result_rb.push(results[i])) {
            ++pushed;
            e->results_emitted.fetch_add(1, std::memory_order_relaxed);
        } else {
            e->results_dropped.fetch_add(1, std::memory_order_relaxed);
        }
    }
    return pushed;
}

void engine_get_stats(engine_t *e, engine_stats_t *out) {
    if (!e || !out) return;
    out->ticks_received = e->ticks_received.load(std::memory_order_relaxed);
    out->ticks_dropped = e->ticks_dropped.load(std::memory_order_relaxed);
    out->results_emitted = e->results_emitted.load(std::memory_order_relaxed);
    out->results_dropped = e->results_dropped.load(std::memory_order_relaxed);
    out->tick_ring_highwater = e->tick_rb_highwater.load(std::memory_order_relaxed);
    out->result_ring_highwater = e->result_rb_highwater.load(std::memory_order_relaxed);
    out->venue_rejections = e->venue_rejections.load(std::memory_order_relaxed);
    out->stale_ticks_seen = e->stale_ticks_seen.load(std::memory_order_relaxed);
}

void engine_set_fee_bps(engine_t *e, double fee_bps) {
    if (!e) return;
    double leg_mult = fee_multiplier(fee_bps);
    e->fee_mult = leg_mult * leg_mult * leg_mult;
}

void engine_set_fee_bps_for_venue(engine_t *e, int venue_id, double fee_bps) {
    if (!e) return;
    if (venue_id < 0 || venue_id >= ENGINE_MAX_VENUES) return;
    double leg_mult = fee_multiplier(fee_bps);
    e->fee_mult_by_venue[venue_id] = leg_mult;
    e->fee_mult_cubed[venue_id] = leg_mult * leg_mult * leg_mult;  // Pre-compute fee³
    e->use_per_venue_fees = true;
}

void engine_set_single_venue_mode(engine_t *e, int venue_id, bool enabled) {
    if (!e) return;
    e->single_venue_mode = enabled;
    e->single_venue_id = enabled ? venue_id : -1;
}

void engine_set_stale_threshold_ns(engine_t *e, uint64_t threshold_ns) {
    if (!e) return;
    e->stale_threshold_ns = threshold_ns;
}

int engine_eval_tick_sync(engine_t *e, int i_1b, int j_1b, int venue_id,
                          double bid, double ask, uint64_t ts_ns,
                          result_t *out, size_t cap, size_t *out_n) {
    if (!e || !out || !out_n || cap == 0) return 0;
    if (i_1b < 1 || i_1b > e->n_ccy || j_1b < 1 || j_1b > e->n_ccy) return 0;
    // SAFETY: Reject sync calls if async engine thread is running (data race prevention)
    if (e->running.load(std::memory_order_acquire)) return 0;
    // Allow evaluation if per-venue fees are set (even if global fee_mult is 0)
    if (e->fee_mult == 0.0 && !e->use_per_venue_fees) { *out_n = 0; return 1; }

    // Single-venue mode: hard-reject ticks from non-matching venues (safety checklist #6)
    if (e->single_venue_mode && venue_id != e->single_venue_id) {
        e->venue_rejections.fetch_add(1, std::memory_order_relaxed);
        *out_n = 0;
        return 1;  // Return success but no results (tick was intentionally rejected)
    }

    *out_n = 0;
    const uint64_t now_ts = ts_ns ? ts_ns : ticks_now_ns();

    int i0 = i_1b - 1, j0 = j_1b - 1;
    update_matrix_cell(e, i0, j0, venue_id, bid, ask, now_ts);

    e->snapshot_seq++;
    e->snapshot_ts_ns = now_ts;
    e->snapshot_tick_ts_ns = now_ts;

    if (e->routes.kind != ROUTES_KIND_TRI || !e->use_affected_routes) return 1;

    const int pair_idx = i0 * e->n_ccy + j0;
    const int n_pairs = static_cast<int>(e->pair_to_routes_offset.size()) - 1;
    if (pair_idx < 0 || pair_idx >= n_pairs) return 1;

    const int route_start = e->pair_to_routes_offset[pair_idx];
    const int route_end = e->pair_to_routes_offset[pair_idx + 1];
    const int n_routes = route_end - route_start;
    if (n_routes == 0) return 1;

    const int start0 = e->start0;
    const double start_qty = e->start_qty;
    const double start_qty_recip = e->start_qty_recip;
    const uint64_t eval_ts = ticks_now_ns();
    size_t n_written = 0;
    int k_idx = 0;

    // FAST PATH: prices + venues for per-venue fees
    alignas(32) double prices1[4], prices2[4], prices3[4];
    alignas(32) double fees[4];  // Per-lane fee multipliers
    alignas(32) double out_fin[4], out_edge[4], out_pnl[4];
    int batch_k[4], batch_mid0[4], batch_end0[4];

    for (; k_idx + 3 < n_routes && n_written + 4 <= cap; k_idx += 4) {
        int valid_mask = 0;

        // FAST: Direct price reads + venue lookup for per-venue fees
        for (int u = 0; u < 4; u++) {
            int k = e->pair_to_routes_flat[route_start + k_idx + u];
            batch_k[u] = k;
            if (k < 0 || k >= e->routes.n_routes) {
                prices1[u] = prices2[u] = prices3[u] = 1.0;
                fees[u] = 1.0;
                continue;
            }
            int mid0 = e->routes.pairs[k].mid0;
            int end0 = e->routes.pairs[k].end0;
            batch_mid0[u] = mid0;
            batch_end0[u] = end0;

            double p1 = fast_ask(e, start0, mid0);
            double p2 = fast_ask(e, mid0, end0);
            double p3 = fast_bid(e, end0, start0);

            if (p1 > 0.0 && p2 > 0.0 && p3 > 0.0) [[likely]] {
                // Venue lookup for per-venue fees
                int v1 = fast_get_venue(e, start0, mid0);
                int v2 = fast_get_venue(e, mid0, end0);
                int v3 = fast_get_venue(e, end0, start0);

                // Skip cross-venue triangles (intra-venue only)
                if (v1 != v2 || v2 != v3) {
                    prices1[u] = prices2[u] = prices3[u] = 1.0;
                    fees[u] = 1.0;
                    continue;
                }

                prices1[u] = p1;
                prices2[u] = p2;
                prices3[u] = p3;
                fees[u] = compute_tri_fee_mult(e, v1, v2, v3);
                valid_mask |= (1 << u);
            } else {
                prices1[u] = prices2[u] = prices3[u] = 1.0;
                fees[u] = 1.0;
            }
        }

        if (valid_mask == 0) continue;

        // SIMD compute with per-lane fees
        int simd_valid = simd_tri_simulate_4x(start_qty, start_qty_recip, fees,
                                               prices1, prices2, prices3, out_fin, out_edge, out_pnl);

        // COLD PATH: metadata lookup only for profitable routes
        for (int u = 0; u < 4 && n_written < cap; u++) {
            if ((valid_mask & (1 << u)) && (simd_valid & (1 << u)) && out_edge[u] > MIN_EDGE_THRESHOLD) {
                int mid0 = batch_mid0[u];
                int end0 = batch_end0[u];

                leg_view l1{}, l2{}, l3{};
                l1.price = prices1[u];
                l2.price = prices2[u];
                l3.price = prices3[u];
                get_leg_meta(e, start0, mid0, &l1);
                get_leg_meta(e, mid0, end0, &l2);
                get_leg_meta(e, end0, start0, &l3);

                build_result(&out[n_written], e, batch_k[u] + 1, mid0, end0, l1, l2, l3,
                             out_fin[u], out_edge[u], out_pnl[u], eval_ts);
                n_written++;
            }
        }
    }

    // Scalar remainder - fast path with per-venue fees
    for (; k_idx < n_routes && n_written < cap; k_idx++) {
        int k = e->pair_to_routes_flat[route_start + k_idx];
        if (k < 0 || k >= e->routes.n_routes) continue;

        int mid0 = e->routes.pairs[k].mid0;
        int end0 = e->routes.pairs[k].end0;

        double p1 = fast_ask(e, start0, mid0);
        double p2 = fast_ask(e, mid0, end0);
        double p3 = fast_bid(e, end0, start0);

        if (!(p1 > 0.0) || !(p2 > 0.0) || !(p3 > 0.0)) continue;

        // Per-venue fees: get venue_ids early and compute correct fee multiplier
        int v1 = fast_get_venue(e, start0, mid0);
        int v2 = fast_get_venue(e, mid0, end0);
        int v3 = fast_get_venue(e, end0, start0);

        // Require same venue for intra-venue triangles
        if (v1 != v2 || v2 != v3) [[unlikely]] continue;

        double tri_fee = compute_tri_fee_mult(e, v1, v2, v3);
        double fin = start_qty * p1 * p2 * p3 * tri_fee;
        double pnl_val = fin - start_qty;
        // edge = pnl / start_qty, using multiplication by pre-computed reciprocal
        double edge_val = pnl_val * start_qty_recip;

        if (!route_valid(pnl_val, edge_val)) [[unlikely]] continue;

        // Metadata lookup only for profitable routes
        leg_view l1{}, l2{}, l3{};
        l1.price = p1; l2.price = p2; l3.price = p3;
        get_leg_meta(e, start0, mid0, &l1);
        get_leg_meta(e, mid0, end0, &l2);
        get_leg_meta(e, end0, start0, &l3);

        build_result(&out[n_written], e, k + 1, mid0, end0, l1, l2, l3, fin, edge_val, pnl_val, eval_ts);
        n_written++;
    }

    *out_n = n_written;
    e->ticks_received.fetch_add(1, std::memory_order_relaxed);
    e->results_emitted.fetch_add(n_written, std::memory_order_relaxed);
    return 1;
}

} // extern "C"
