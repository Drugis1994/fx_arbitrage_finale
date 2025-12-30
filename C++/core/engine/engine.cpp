// Engine - Triangular arbitrage evaluation engine
// This file has been modularized. Components are in:
// - engine_internal.h : Internal types and struct definitions
// - engine_eval.cpp   : Hot path evaluation functions

#include "engine/engine_internal.h"
#include "cpu_affinity.h"
#include "utils/huge_pages.h"

#include <algorithm>
#include <chrono>
#include <cstdio>
#include <exception>

#if defined(__x86_64__) || defined(_M_X64)
#include <immintrin.h>
#endif

using namespace std::chrono_literals;

// Producer spin limit: can be tuned at runtime without data race
CacheLineAtomic<int> g_producer_spin_limit{256};

void engine_set_producer_spin_limit(int spins) {
    g_producer_spin_limit.store((spins > 0) ? spins : 256, std::memory_order_relaxed);
}

// =============================================================================
// Pair-to-Routes Index Building
// =============================================================================

void build_pair_to_routes_index(engine_t *e) {
    if (e->routes.kind != ROUTES_KIND_TRI) {
        e->use_affected_routes = false;
        return;
    }

    const int n = e->n_ccy;
    const size_t n_pairs = static_cast<size_t>(n) * static_cast<size_t>(n);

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

    size_t total_entries = 0;
    for (auto& vec : temp) {
        std::sort(vec.begin(), vec.end());
        vec.erase(std::unique(vec.begin(), vec.end()), vec.end());
        total_entries += vec.size();
    }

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
}

// =============================================================================
// Engine Thread Main Loop
// =============================================================================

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

        affected_pairs.resize(0);  // Optimization: preserve capacity
        bool any_price_changed = false;

        // Optimization: Prefetch seqlock cache line before acquiring
        __builtin_prefetch(&e->matrix_lock, 1, 3);  // Write intent, L1 cache
        seqlock_write_begin(&e->matrix_lock);

        if (e->single_venue_mode && t.venue_id != e->single_venue_id) [[unlikely]] {
            e->venue_rejections.fetch_add(1, std::memory_order_relaxed);
        } else {
            int i0 = t.i_1b - 1;
            int j0 = t.j_1b - 1;
            e->last_tick_ts_ns = t.ts_ns;
            if (update_matrix_cell(e, i0, j0, t.venue_id, t.bid, t.ask, t.ts_ns)) {
                any_price_changed = true;
                if (e->use_affected_routes) {
                    affected_pairs.push_back(i0 * e->n_ccy + j0);
                }
            }
        }

        while (e->tick_rb.pop(t)) {
            if (e->single_venue_mode && t.venue_id != e->single_venue_id) [[unlikely]] {
                e->venue_rejections.fetch_add(1, std::memory_order_relaxed);
                continue;
            }

            int i0 = t.i_1b - 1;
            int j0 = t.j_1b - 1;
            e->last_tick_ts_ns = t.ts_ns;
            if (update_matrix_cell(e, i0, j0, t.venue_id, t.bid, t.ask, t.ts_ns)) {
                any_price_changed = true;
                if (e->use_affected_routes) {
                    affected_pairs.push_back(i0 * e->n_ccy + j0);
                }
            }
        }

        seqlock_write_end(&e->matrix_lock);

        if (!any_price_changed && !e->eval_all_next) [[unlikely]] {
            continue;
        }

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

// =============================================================================
// Engine Allocation
// =============================================================================

engine_t *engine_alloc_common(int n_ccy, int start_i_1b) {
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

    for (int i = 0; i < ENGINE_MAX_VENUES; ++i) {
        e->fee_mult_by_venue[i] = 1.0;
        e->fee_mult_cubed[i] = 1.0;
    }

    e->single_venue_mode = false;
    e->single_venue_id = -1;
    e->stale_threshold_ns = 1000000;

    if (!matrix_init(&e->mat, n_ccy)) {
        std::free(e);
        return nullptr;
    }

    size_t NN = static_cast<size_t>(n_ccy) * static_cast<size_t>(n_ccy);

    e->price_arr_size = NN * sizeof(double);
    e->ask_recip = static_cast<double *>(huge_alloc(e->price_arr_size, 64));
    e->bid_direct = static_cast<double *>(huge_alloc(e->price_arr_size, 64));
    e->prev_ask_recip = static_cast<double *>(huge_alloc(e->price_arr_size, 64));
    e->prev_bid_direct = static_cast<double *>(huge_alloc(e->price_arr_size, 64));

    e->venue_arr_size = NN * sizeof(int);
    e->venue_ids = static_cast<int *>(huge_alloc(e->venue_arr_size, 64));

    e->cells_arr_size = NN * sizeof(engine_t::price_cell_t);
    e->cells = static_cast<engine_t::price_cell_t *>(huge_alloc(e->cells_arr_size, 32));

    if (!e->ask_recip || !e->bid_direct || !e->prev_ask_recip || !e->prev_bid_direct ||
        !e->venue_ids || !e->cells) {
        huge_free(e->ask_recip, e->price_arr_size);
        huge_free(e->bid_direct, e->price_arr_size);
        huge_free(e->prev_ask_recip, e->price_arr_size);
        huge_free(e->prev_bid_direct, e->price_arr_size);
        huge_free(e->venue_ids, e->venue_arr_size);
        huge_free(e->cells, e->cells_arr_size);
        matrix_free(&e->mat);
        std::free(e);
        return nullptr;
    }

    std::memset(e->ask_recip, 0, e->price_arr_size);
    std::memset(e->bid_direct, 0, e->price_arr_size);
    std::memset(e->prev_ask_recip, 0, e->price_arr_size);
    std::memset(e->prev_bid_direct, 0, e->price_arr_size);
    std::memset(e->venue_ids, 0, e->venue_arr_size);
    std::memset(e->cells, 0, e->cells_arr_size);

    e->ask_rows = static_cast<double **>(std::malloc(n_ccy * sizeof(double *)));
    e->bid_rows = static_cast<double **>(std::malloc(n_ccy * sizeof(double *)));
    if (!e->ask_rows || !e->bid_rows) {
        std::free(e->ask_rows);
        std::free(e->bid_rows);
        std::free(e->ask_recip);
        std::free(e->bid_direct);
        std::free(e->prev_ask_recip);
        std::free(e->prev_bid_direct);
        std::free(e->venue_ids);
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

    // Pre-allocate vectors to avoid hot path allocations
    e->pair_to_routes_flat.reserve(4096);     // Pairs × avg routes per pair
    e->pair_to_routes_offset.reserve(1024);   // One offset per pair
    e->scratch_route_ids.reserve(1024);       // Typical max routes

    e->use_affected_routes = false;
    e->eval_all_next = true;
    e->running.store(false, std::memory_order_relaxed);

    return e;
}

// =============================================================================
// Public API
// =============================================================================

extern "C" {

engine_t *engine_create_tri(int n_ccy, int start_i_1b, const int *mid_end_rowmajor, int n_routes, int one_based) {
    engine_t *e = engine_alloc_common(n_ccy, start_i_1b);
    if (!e) return nullptr;

    if (!routes_init_tri(&e->routes, mid_end_rowmajor, n_routes, one_based)) {
        engine_destroy(e);
        return nullptr;
    }

    std::sort(e->routes.pairs,
              e->routes.pairs + e->routes.n_routes,
              [](const route_pair_t& a, const route_pair_t& b) {
                  if (a.mid0 != b.mid0) return a.mid0 < b.mid0;
                  if (a.end0 != b.end0) return a.end0 < b.end0;
                  int span_a = (a.mid0 > a.end0) ? (a.mid0 - a.end0) : (a.end0 - a.mid0);
                  int span_b = (b.mid0 > b.end0) ? (b.mid0 - b.end0) : (b.end0 - b.mid0);
                  return span_a < span_b;
              });

    build_pair_to_routes_index(e);
    return e;
}

void engine_destroy(engine_t *e) {
    if (!e) [[unlikely]] return;
    engine_stop(e);
    routes_free(&e->routes);
    e->matrix_lock.~seqlock_t();
    e->pair_to_routes_flat.~vector();
    e->pair_to_routes_offset.~vector();
    e->scratch_route_ids.~vector();
    std::free(e->ask_rows);
    std::free(e->bid_rows);
    huge_free(e->ask_recip, e->price_arr_size);
    huge_free(e->bid_direct, e->price_arr_size);
    huge_free(e->prev_ask_recip, e->price_arr_size);
    huge_free(e->prev_bid_direct, e->price_arr_size);
    huge_free(e->venue_ids, e->venue_arr_size);
    huge_free(e->cells, e->cells_arr_size);
    matrix_free(&e->mat);
    std::free(e);
}

int engine_start(engine_t *e) {
    if (!e) [[unlikely]] return 0;
    bool expected = false;
    if (!e->running.compare_exchange_strong(expected, true, std::memory_order_acq_rel))
        return 1;
    try {
        e->thread = std::thread(engine_thread_main, e);
    } catch (const std::exception& ex) {
        fprintf(stderr, "engine_start: thread creation failed: %s\n", ex.what());
        e->running.store(false, std::memory_order_release);
        return 0;
    } catch (...) {
        fprintf(stderr, "engine_start: thread creation failed: unknown exception\n");
        e->running.store(false, std::memory_order_release);
        return 0;
    }
    return 1;
}

void engine_stop(engine_t *e) {
    if (!e) [[unlikely]] return;
    if (e->running.exchange(false, std::memory_order_acq_rel)) {
        if (e->thread.joinable()) e->thread.join();
    }
}

int engine_push_tick(engine_t *e, int i_1b, int j_1b, int venue_id, double bid, double ask, uint64_t ts_ns) {
    if (!e) [[unlikely]] return 0;

    tick_t t;
    t.i_1b = i_1b;
    t.j_1b = j_1b;
    t.venue_id = venue_id;
    t.bid = bid;
    t.ask = ask;
    t.ts_ns = ts_ns;

    bool ok = e->tick_rb.push(t);
    if (!ok) {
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
        // Optimization: Use return value from fetch_add to avoid redundant load
        uint64_t old_seq = e->tick_seq.fetch_add(1, std::memory_order_release);
        e->ticks_received.fetch_add(1, std::memory_order_relaxed);
        // Optimization: Only update highwater every 64 ticks to reduce atomic contention
        uint64_t seq = old_seq + 1;
        if ((seq & 63) == 0) [[unlikely]] {
            size_t occ = rb_occupancy(e->tick_rb);
            uint64_t prev = e->tick_rb_highwater.load(std::memory_order_relaxed);
            if (occ > prev) {
                e->tick_rb_highwater.compare_exchange_weak(prev, occ,
                        std::memory_order_relaxed, std::memory_order_relaxed);
            }
        }
    } else {
        e->ticks_dropped.fetch_add(1, std::memory_order_relaxed);
    }
    return ok ? 1 : 0;
}

int engine_pop_result(engine_t *e, result_t *out) {
    if (!e || !out) [[unlikely]] return 0;
    result_t r;
    if (!e->result_rb.pop(r)) return 0;
    *out = r;
    return 1;
}

size_t engine_push_results(engine_t *e, const result_t *results, size_t n) {
    if (!e || !results || n == 0) [[unlikely]] return 0;
    size_t pushed = 0;
    size_t dropped = 0;
    for (size_t i = 0; i < n; ++i) {
        if (e->result_rb.push(results[i])) {
            ++pushed;
        } else {
            ++dropped;
        }
    }
    // Optimization: Batch atomic updates instead of per-result
    if (pushed > 0)
        e->results_emitted.fetch_add(pushed, std::memory_order_relaxed);
    if (dropped > 0)
        e->results_dropped.fetch_add(dropped, std::memory_order_relaxed);
    return pushed;
}

void engine_get_stats(engine_t *e, engine_stats_t *out) {
    if (!e || !out) [[unlikely]] return;
    out->ticks_received = e->ticks_received.load(std::memory_order_relaxed);
    out->ticks_dropped = e->ticks_dropped.load(std::memory_order_relaxed);
    out->results_emitted = e->results_emitted.load(std::memory_order_relaxed);
    out->results_dropped = e->results_dropped.load(std::memory_order_relaxed);
    out->tick_ring_highwater = e->tick_rb_highwater.load(std::memory_order_relaxed);
    out->result_ring_highwater = e->result_rb_highwater.load(std::memory_order_relaxed);
    out->venue_rejections = e->venue_rejections.load(std::memory_order_relaxed);
    out->stale_ticks_seen = e->stale_ticks_seen.load(std::memory_order_relaxed);
}

void engine_set_fee_bps_for_venue(engine_t *e, int venue_id, double fee_bps) {
    if (!e) [[unlikely]] return;
    if (venue_id < 0 || venue_id >= ENGINE_MAX_VENUES) return;
    double leg_mult = fee_multiplier(fee_bps);
    e->fee_mult_by_venue[venue_id] = leg_mult;
    e->fee_mult_cubed[venue_id] = leg_mult * leg_mult * leg_mult;
    e->use_per_venue_fees = true;
}

void engine_set_single_venue_mode(engine_t *e, int venue_id, bool enabled) {
    if (!e) [[unlikely]] return;
    e->single_venue_mode = enabled;
    e->single_venue_id = enabled ? venue_id : -1;
}

void engine_set_stale_threshold_ns(engine_t *e, uint64_t threshold_ns) {
    if (!e) [[unlikely]] return;
    e->stale_threshold_ns = threshold_ns;
}

int engine_eval_tick_sync(engine_t *e, int i_1b, int j_1b, int venue_id,
                          double bid, double ask, uint64_t ts_ns,
                          result_t *out, size_t cap, size_t *out_n) {
    if (!e || !out || !out_n || cap == 0) [[unlikely]] return 0;
    if (i_1b < 1 || i_1b > e->n_ccy || j_1b < 1 || j_1b > e->n_ccy) return 0;
    if (e->running.load(std::memory_order_acquire)) return 0;
    if (e->fee_mult == 0.0 && !e->use_per_venue_fees) { *out_n = 0; return 0; }

    if (e->single_venue_mode && venue_id != e->single_venue_id) {
        e->venue_rejections.fetch_add(1, std::memory_order_relaxed);
        *out_n = 0;
        return 1;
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

    for (int k_idx = 0; k_idx < n_routes && n_written < cap; k_idx++) {
        int k = e->pair_to_routes_flat[route_start + k_idx];
        if (k < 0 || k >= e->routes.n_routes) [[unlikely]] continue;

        int mid0 = e->routes.pairs[k].mid0;
        int end0 = e->routes.pairs[k].end0;

        double p1 = fast_ask(e, start0, mid0);
        double p2 = fast_ask(e, mid0, end0);
        double p3 = fast_bid(e, end0, start0);

        if (!(p1 > 0.0) || !(p2 > 0.0) || !(p3 > 0.0)) continue;

        int v1 = fast_get_venue(e, start0, mid0);
        int v2 = fast_get_venue(e, mid0, end0);
        int v3 = fast_get_venue(e, end0, start0);

        if (v1 != v2 || v2 != v3) [[unlikely]] continue;

        double tri_fee = compute_tri_fee_mult(e, v1, v2, v3);
        double fin = start_qty * p1 * p2 * p3 * tri_fee;
        double pnl_val = fin - start_qty;
        double edge_val = pnl_val * start_qty_recip;

        if (!route_valid(pnl_val, edge_val)) [[unlikely]] continue;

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
