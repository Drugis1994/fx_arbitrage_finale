// Engine Lifecycle - Cold path initialization, creation, and destruction
// HOT PATH is in core/engine/engine.cpp (tick processing, thread main)
// This file contains setup/teardown code that runs once per engine instance

#include "engine/engine_internal.h"
#include "cpu_affinity.h"
#include "utils/huge_pages.h"
#include "utils/units.h"
#include "numa_allocator.h"
#include "core/config/params.h"

#include <algorithm>
#include <cstdio>

// =============================================================================
// Producer Spin Limit (tunable at runtime)
// =============================================================================

CacheLineAtomic<int> g_producer_spin_limit{params::tuning::PRODUCER_SPIN_LIMIT};

void engine_set_producer_spin_limit(int spins) {
    g_producer_spin_limit.store((spins > 0) ? spins : params::tuning::PRODUCER_SPIN_LIMIT, std::memory_order_relaxed);
}

// =============================================================================
// Pair-to-Routes Index Building (called once during creation)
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
// Engine Memory Allocation (NUMA/huge pages)
// =============================================================================

engine_t *engine_alloc_common(int n_ccy, int start_i_1b) {
    if (n_ccy <= 1 || start_i_1b < 1 || start_i_1b > n_ccy)
        return nullptr;

    engine_t *e = static_cast<engine_t *>(std::calloc(1, sizeof(engine_t)));
    if (!e) return nullptr;

    new (&e->matrix_lock) seqlock_t();

    e->n_ccy = n_ccy;
    e->start0 = start_i_1b - 1;
    e->start_qty = params::risk::START_QTY_DEFAULT;
    e->start_qty_recip = 1.0 / e->start_qty;
    e->fee_mult = 0.0;
    e->use_per_venue_fees = false;

    for (int i = 0; i < ENGINE_MAX_VENUES; ++i) {
        e->fee_mult_by_venue[i] = 1.0;
        e->fee_mult_cubed[i] = 1.0;
    }

    e->single_venue_mode = false;
    e->single_venue_id = -1;
    e->snapshot_tick_venue_id = -1;
    e->last_tick_venue_id = -1;
    e->stale_threshold_cycles = ticks_ns_to_cycles(params::timing::ENGINE_STALE_THRESHOLD_NS);

    size_t NN = static_cast<size_t>(n_ccy) * static_cast<size_t>(n_ccy);

    e->price_arr_size = NN * sizeof(double);
    e->venue_arr_size = NN * sizeof(int);
    e->cells_arr_size = NN * sizeof(engine_t::price_cell_t);

    // NUMA-local allocation for price matrices (2x latency on multi-socket)
    numa_init();
    e->use_numa_alloc = numa_available();

    if (e->use_numa_alloc) {
        e->ask_recip = static_cast<double *>(numa_alloc_local(e->price_arr_size));
        e->bid_direct = static_cast<double *>(numa_alloc_local(e->price_arr_size));
        e->prev_ask_recip = static_cast<double *>(numa_alloc_local(e->price_arr_size));
        e->prev_bid_direct = static_cast<double *>(numa_alloc_local(e->price_arr_size));
        e->venue_ids = static_cast<int *>(numa_alloc_local(e->venue_arr_size));
        e->cells = static_cast<engine_t::price_cell_t *>(numa_alloc_local(e->cells_arr_size));
    } else {
        e->ask_recip = static_cast<double *>(huge_alloc(e->price_arr_size));
        e->bid_direct = static_cast<double *>(huge_alloc(e->price_arr_size));
        e->prev_ask_recip = static_cast<double *>(huge_alloc(e->price_arr_size));
        e->prev_bid_direct = static_cast<double *>(huge_alloc(e->price_arr_size));
        e->venue_ids = static_cast<int *>(huge_alloc(e->venue_arr_size));
        e->cells = static_cast<engine_t::price_cell_t *>(huge_alloc(e->cells_arr_size));
    }

    if (!e->ask_recip || !e->bid_direct || !e->prev_ask_recip || !e->prev_bid_direct ||
        !e->venue_ids || !e->cells) {
        if (e->use_numa_alloc) {
            numa_free(e->ask_recip, e->price_arr_size);
            numa_free(e->bid_direct, e->price_arr_size);
            numa_free(e->prev_ask_recip, e->price_arr_size);
            numa_free(e->prev_bid_direct, e->price_arr_size);
            numa_free(e->venue_ids, e->venue_arr_size);
            numa_free(e->cells, e->cells_arr_size);
        } else {
            huge_free(e->ask_recip, e->price_arr_size);
            huge_free(e->bid_direct, e->price_arr_size);
            huge_free(e->prev_ask_recip, e->price_arr_size);
            huge_free(e->prev_bid_direct, e->price_arr_size);
            huge_free(e->venue_ids, e->venue_arr_size);
            huge_free(e->cells, e->cells_arr_size);
        }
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
        if (e->use_numa_alloc) {
            numa_free(e->ask_recip, e->price_arr_size);
            numa_free(e->bid_direct, e->price_arr_size);
            numa_free(e->prev_ask_recip, e->price_arr_size);
            numa_free(e->prev_bid_direct, e->price_arr_size);
            numa_free(e->venue_ids, e->venue_arr_size);
            numa_free(e->cells, e->cells_arr_size);
        } else {
            huge_free(e->ask_recip, e->price_arr_size);
            huge_free(e->bid_direct, e->price_arr_size);
            huge_free(e->prev_ask_recip, e->price_arr_size);
            huge_free(e->prev_bid_direct, e->price_arr_size);
            huge_free(e->venue_ids, e->venue_arr_size);
            huge_free(e->cells, e->cells_arr_size);
        }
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

    e->pair_to_routes_flat.reserve(MAX_BITMAP_ROUTES);
    e->pair_to_routes_offset.reserve(params::buffers::RESERVE_PAIR_ROUTES);
    e->scratch_route_ids.reserve(MAX_BITMAP_ROUTES);  // Match max routes to avoid reallocation

    e->use_affected_routes = false;
    e->eval_all_next = true;
    e->running.store(false, std::memory_order_relaxed);

    auto stats = huge_get_stats();
    if (stats.total_allocated > 0) {
        fprintf(stderr, "[Engine] Memory: %zu KB total", stats.total_allocated / 1024);
        if (stats.huge_page_bytes > 0)
            fprintf(stderr, ", %zu KB huge pages", stats.huge_page_bytes / 1024);
        if (stats.thp_advised_bytes > 0)
            fprintf(stderr, ", %zu KB THP", stats.thp_advised_bytes / 1024);
        if (stats.mlock_bytes > 0)
            fprintf(stderr, ", %zu KB mlock'd", stats.mlock_bytes / 1024);
        fprintf(stderr, "\n");
    }

    return e;
}

// =============================================================================
// Public API - Creation and Destruction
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
    if (e->use_numa_alloc) {
        numa_free(e->ask_recip, e->price_arr_size);
        numa_free(e->bid_direct, e->price_arr_size);
        numa_free(e->prev_ask_recip, e->price_arr_size);
        numa_free(e->prev_bid_direct, e->price_arr_size);
        numa_free(e->venue_ids, e->venue_arr_size);
        numa_free(e->cells, e->cells_arr_size);
    } else {
        huge_free(e->ask_recip, e->price_arr_size);
        huge_free(e->bid_direct, e->price_arr_size);
        huge_free(e->prev_ask_recip, e->price_arr_size);
        huge_free(e->prev_bid_direct, e->price_arr_size);
        huge_free(e->venue_ids, e->venue_arr_size);
        huge_free(e->cells, e->cells_arr_size);
    }
    std::free(e);
}

void engine_get_stats(engine_t *e, engine_stats_t *out) {
    if (!e || !out) [[unlikely]] return;
    out->ticks_received = e->ticks_received;
    out->ticks_dropped = e->ticks_dropped;
    out->results_emitted = e->results_emitted;
    out->results_dropped = e->results_dropped;
    out->tick_ring_highwater = e->tick_rb_highwater;
    out->result_ring_highwater = e->result_rb_highwater;
    out->venue_rejections = e->venue_rejections;
    out->stale_ticks_seen = e->stale_ticks_seen;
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

void engine_set_stale_threshold_cycles(engine_t *e, tick_time_t threshold_cycles) {
    if (!e) [[unlikely]] return;
    e->stale_threshold_cycles = threshold_cycles;
}

// Synchronous evaluation for benchmarks and single-threaded use
int engine_eval_tick_sync(engine_t *e, int i_1b, int j_1b, int venue_id,
                          double bid, double ask, tick_time_t ts_cycles,
                          result_t *out, size_t cap, size_t *out_n) {
    if (!e || !out || !out_n || cap == 0) [[unlikely]] return 0;
    if (i_1b < 1 || i_1b > e->n_ccy || j_1b < 1 || j_1b > e->n_ccy) return 0;
    if (e->running.load(std::memory_order_acquire)) return 0;
    if (e->fee_mult == 0.0 && !e->use_per_venue_fees) { *out_n = 0; return 0; }

    if (e->single_venue_mode && venue_id != e->single_venue_id) {
        ++e->venue_rejections;
        *out_n = 0;
        return 1;
    }

    *out_n = 0;
    if (ts_cycles == 0) [[unlikely]] {
        return 0;
    }
    const tick_time_t ingest_cycles = ts_cycles;

    int i0 = i_1b - 1, j0 = j_1b - 1;
    bool changed = update_matrix_cell(e, i0, j0, venue_id, bid, ask, ingest_cycles);
    ++e->ticks_received;

    if (!changed && !e->eval_all_next) [[unlikely]] {
        return 1;
    }

    e->snapshot_seq++;
    const tick_time_t decision_cycles = ticks_now_cycles();
    e->snapshot_ts_cycles = decision_cycles;
    e->snapshot_tick_ts_cycles = ingest_cycles;
    e->snapshot_tick_venue_id = venue_id;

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
    const uint64_t eval_ts = decision_cycles;
    size_t n_written = 0;

    for (int k_idx = 0; k_idx < n_routes && n_written < cap; k_idx++) {
        int k = e->pair_to_routes_flat[route_start + k_idx];
        if (k < 0 || k >= e->routes.n_routes) [[unlikely]] continue;

        int mid0 = e->routes.pairs[k].mid0;
        int end0 = e->routes.pairs[k].end0;

        double p1 = fast_ask(e, start0, mid0);
        double p2 = fast_ask(e, mid0, end0);
        double p3 = fast_bid(e, end0, start0);

        const bool prices_ok = (p1 > 0.0) & (p2 > 0.0) & (p3 > 0.0);

        int v1 = fast_get_venue(e, start0, mid0);
        int v2 = fast_get_venue(e, mid0, end0);
        int v3 = fast_get_venue(e, end0, start0);

        const bool venue_ok = (v1 == v2) & (v2 == v3);
        if (!(prices_ok & venue_ok)) [[unlikely]] continue;

        double tri_fee = compute_tri_fee_mult(e, v1, v2, v3);
        double product = p1 * p2 * p3 * tri_fee;
        double edge_val = product - 1.0;
        double pnl_val = start_qty * edge_val;

        if (!route_valid(pnl_val, edge_val)) [[unlikely]] continue;

        leg_view l1{}, l2{}, l3{};
        l1.price = p1; l2.price = p2; l3.price = p3;
        get_leg_meta(e, start0, mid0, &l1);
        get_leg_meta(e, mid0, end0, &l2);
        get_leg_meta(e, end0, start0, &l3);

        build_result(&out[n_written], e, k + 1, mid0, end0, l1, l2, l3, edge_val, pnl_val, eval_ts);
        n_written++;
    }

    *out_n = n_written;
    e->eval_all_next = false;
    e->results_emitted += n_written;
    return 1;
}

} // extern "C"
