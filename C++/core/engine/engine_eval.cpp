// Engine evaluation functions - Hot path triangle evaluation
// Extracted from engine.cpp for better organization

#include "engine/engine_internal.h"
#include "engine/simd_engine.h"

// Thread-local bitmap definition
thread_local RouteBitmap g_route_bitmap;

// =============================================================================
// Metadata and Result Building (cold path)
// =============================================================================

void get_leg_meta(const engine_t *e, int a0, int b0, leg_view *out) {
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

void build_result(result_t *r, engine_t *e, int route_id, int mid0, int end0,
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
    r->pct = edge * 100.0;
    r->leg1_ts_ns = l1.ts_ns;
    r->leg2_ts_ns = l2.ts_ns;
    r->leg3_ts_ns = l3.ts_ns;
    r->ts_ns = ts;
    r->snap_tick_ts_ns = e->snapshot_tick_ts_ns;
    r->ingest_to_decision_ns = sat_sub_u64(ts, r->snap_tick_ts_ns);

    uint64_t oldest_ts = min3_u64(l1.ts_ns, l2.ts_ns, l3.ts_ns);
    r->oldest_leg_age_ns = sat_sub_u64(ts, oldest_ts);

    if (r->oldest_leg_age_ns > e->stale_threshold_ns) {
        e->stale_ticks_seen.fetch_add(1, std::memory_order_relaxed);
    }

    r->executable = 1;
}

bool emit_result(engine_t *e, const result_t &r) {
    if (e->result_rb.push(r)) {
        // Optimization: Batch atomic updates - only sample highwater every 32 results
        uint64_t count = e->results_emitted.fetch_add(1, std::memory_order_relaxed);
        if ((count & 31) == 0) [[unlikely]] {
            size_t occ = rb_occupancy(e->result_rb);
            uint64_t prev = e->result_rb_highwater.load(std::memory_order_relaxed);
            if (occ > prev) {
                e->result_rb_highwater.compare_exchange_weak(prev, occ,
                        std::memory_order_relaxed, std::memory_order_relaxed);
            }
        }
        return true;
    }
    e->results_dropped.fetch_add(1, std::memory_order_relaxed);
    return false;
}

// =============================================================================
// Matrix Cell Update
// =============================================================================

bool update_matrix_cell(engine_t *e, int i0, int j0, int venue_id,
                        double bid, double ask, uint64_t ts_ns) {
    const int n = e->n_ccy;
    size_t idx = (size_t)i0 * n + j0;
    size_t idx_inv = (size_t)j0 * n + i0;

    bool changed = false;
    if (bid > 0.0) {
        if (price_changed(e->prev_bid_direct[idx], bid)) {
            changed = true;
            e->prev_bid_direct[idx] = bid;
        }
    }
    if (ask > 0.0) {
        if (price_changed(e->prev_ask_recip[idx_inv], ask)) {
            changed = true;
            e->prev_ask_recip[idx_inv] = ask;
        }
    }

    e->mat.BID[idx] = bid;
    e->mat.ASK[idx] = ask;

    e->venue_ids[idx] = venue_id;
    e->venue_ids[idx_inv] = venue_id;

    auto& cell = e->cells[idx];
    cell.venue_id = venue_id;
    cell.ts_ns = ts_ns;
    cell.inverted = 0;

    auto& cell_inv = e->cells[idx_inv];
    cell_inv.venue_id = venue_id;
    cell_inv.ts_ns = ts_ns;
    cell_inv.inverted = 1;

    if (bid > 0.0) {
        e->ask_recip[idx] = bid;
        e->bid_direct[idx] = bid;
    }
    if (ask > 0.0) {
        e->ask_recip[idx_inv] = ask;
        e->bid_direct[idx_inv] = ask;
    }

    return changed;
}

// =============================================================================
// Hot Path: Evaluate All Routes
// =============================================================================

__attribute__((hot, flatten))
void eval_all_routes(engine_t *e) {
    if (e->fee_mult == 0.0 && !e->use_per_venue_fees) return;
    if (e->routes.kind != ROUTES_KIND_TRI) return;

    const int R = e->routes.n_routes;
    const int n = e->n_ccy;
    const int start0 = e->start0;
    const double start_qty = e->start_qty;
    const double start_qty_recip = e->start_qty_recip;
    const uint64_t ts = ticks_now_ns();

    constexpr int PREFETCH_L1_THRESHOLD = 50;
    constexpr int PREFETCH_L2_THRESHOLD = 100;
    const int prefetch_mode = (n < PREFETCH_L1_THRESHOLD) ? 0 :
                              (n < PREFETCH_L2_THRESHOLD) ? 1 : 2;

    double **ask_rows = e->ask_rows;
    double **bid_rows = e->bid_rows;
    const double *ask_row_start = ask_rows[start0];

    int k = 0;

    alignas(32) double prices1[4], prices2[4], prices3[4];
    alignas(32) double fees[4];
    alignas(32) double fin[4], edge[4], pnl[4];
    int batch_venues[4];

    const int *venue_ids = e->venue_ids;

    for (; k + 3 < R; k += 4) {
        if (prefetch_mode > 0 && k + 7 < R) {
            __builtin_prefetch(&e->routes.pairs[k + 4], 0, 3);
            int next_mid0 = e->routes.pairs[k + 4].mid0;
            int next_end0 = e->routes.pairs[k + 4].end0;
            __builtin_prefetch(&ask_rows[next_mid0][next_end0], 0, 2);
            __builtin_prefetch(&bid_rows[next_end0][start0], 0, 2);
            __builtin_prefetch(&venue_ids[(size_t)start0 * n + next_mid0], 0, 2);
            __builtin_prefetch(&venue_ids[(size_t)next_mid0 * n + next_end0], 0, 2);

            if (prefetch_mode == 2 && k + 11 < R) {
                __builtin_prefetch(&e->routes.pairs[k + 8], 0, 1);
                int deep_mid0 = e->routes.pairs[k + 8].mid0;
                int deep_end0 = e->routes.pairs[k + 8].end0;
                __builtin_prefetch(&ask_rows[deep_mid0][deep_end0], 0, 0);
                __builtin_prefetch(&bid_rows[deep_end0][start0], 0, 0);
            }
        }

        int valid_mask = 0;
        int batch_mid0[4], batch_end0[4];

        for (int u = 0; u < 4; ++u) {
            int kk = k + u;
            int mid0 = e->routes.pairs[kk].mid0;
            int end0 = e->routes.pairs[kk].end0;
            batch_mid0[u] = mid0;
            batch_end0[u] = end0;

            double p1 = ask_row_start[mid0];
            double p2 = ask_rows[mid0][end0];
            double p3 = bid_rows[end0][start0];

            if (p1 > 0.0 && p2 > 0.0 && p3 > 0.0) [[likely]] {
                int v1 = fast_get_venue(e, start0, mid0);
                int v2 = fast_get_venue(e, mid0, end0);
                int v3 = fast_get_venue(e, end0, start0);

                if (v1 != v2 || v2 != v3) [[unlikely]] {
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

        int simd_valid = simd_tri_simulate_4x(start_qty, start_qty_recip, fees,
                                               prices1, prices2, prices3, fin, edge, pnl);

        for (int u = 0; u < 4; ++u) {
            if ((valid_mask & (1 << u)) && (simd_valid & (1 << u)) && edge[u] > MIN_EDGE_THRESHOLD) {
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
                build_result(&r, e, k + u + 1, mid0, end0, l1, l2, l3, fin[u], edge[u], pnl[u], ts);
                emit_result(e, r);
            }
        }
    }

    // Scalar remainder
    for (; k < R; ++k) {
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
        double fin_val = start_qty * p1 * p2 * p3 * tri_fee;
        double pnl_val = fin_val - start_qty;
        double edge_val = pnl_val * start_qty_recip;

        if (!route_valid(pnl_val, edge_val)) [[unlikely]] continue;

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

// =============================================================================
// Hot Path: Evaluate Affected Routes Only
// =============================================================================

__attribute__((hot))
void eval_affected_routes(engine_t *e, const std::vector<int>& affected_pairs) {
    if (e->fee_mult == 0.0 && !e->use_per_venue_fees) return;
    if (e->routes.kind != ROUTES_KIND_TRI) {
        eval_all_routes(e);
        return;
    }

    auto& route_ids = e->scratch_route_ids;
    route_ids.resize(0);  // Optimization: resize(0) preserves capacity, clear() may deallocate

    g_route_bitmap.clear();

    const int n_pairs = static_cast<int>(e->pair_to_routes_offset.size()) - 1;
    for (int pair_idx : affected_pairs) {
        if (pair_idx >= 0 && pair_idx < n_pairs) {
            const int start = e->pair_to_routes_offset[pair_idx];
            const int end = e->pair_to_routes_offset[pair_idx + 1];
            for (int i = start; i < end; i++) {
                int rid = e->pair_to_routes_flat[i];
                if (g_route_bitmap.test_and_set(rid)) {
                    route_ids.push_back(rid);
                }
            }
        }
    }

    if (route_ids.empty()) return;

    const int n = e->n_ccy;
    const int start0 = e->start0;
    const double start_qty = e->start_qty;
    const double start_qty_recip = e->start_qty_recip;
    const uint64_t ts = ticks_now_ns();
    const int n_routes = static_cast<int>(route_ids.size());
    int k_idx = 0;

    constexpr int PREFETCH_L1_THRESHOLD = 50;
    constexpr int PREFETCH_L2_THRESHOLD = 100;
    const int prefetch_mode = (n < PREFETCH_L1_THRESHOLD) ? 0 :
                              (n < PREFETCH_L2_THRESHOLD) ? 1 : 2;

    alignas(32) double prices1[4], prices2[4], prices3[4];
    alignas(32) double fees[4];
    alignas(32) double out_fin[4], out_edge[4], out_pnl[4];
    int batch_k[4], batch_mid0[4], batch_end0[4];

    double **ask_rows = e->ask_rows;
    double **bid_rows = e->bid_rows;

    for (; k_idx + 3 < n_routes; k_idx += 4) {
        if (prefetch_mode > 0 && k_idx + 7 < n_routes) {
            int next_k = route_ids[k_idx + 4];
            if (next_k >= 0 && next_k < e->routes.n_routes) {
                int next_mid0 = e->routes.pairs[next_k].mid0;
                int next_end0 = e->routes.pairs[next_k].end0;
                __builtin_prefetch(&ask_rows[next_mid0][next_end0], 0, 2);
                __builtin_prefetch(&bid_rows[next_end0][start0], 0, 2);

                if (prefetch_mode == 2 && k_idx + 11 < n_routes) {
                    int deep_k = route_ids[k_idx + 8];
                    if (deep_k >= 0 && deep_k < e->routes.n_routes) {
                        int deep_mid0 = e->routes.pairs[deep_k].mid0;
                        int deep_end0 = e->routes.pairs[deep_k].end0;
                        __builtin_prefetch(&ask_rows[deep_mid0][deep_end0], 0, 0);
                        __builtin_prefetch(&bid_rows[deep_end0][start0], 0, 0);
                    }
                }
            }
        }

        int valid_mask = 0;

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
                int v1 = fast_get_venue(e, start0, mid0);
                int v2 = fast_get_venue(e, mid0, end0);
                int v3 = fast_get_venue(e, end0, start0);

                if (v1 != v2 || v2 != v3) [[unlikely]] {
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

        int simd_valid = simd_tri_simulate_4x(start_qty, start_qty_recip, fees,
                                               prices1, prices2, prices3, out_fin, out_edge, out_pnl);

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

    // Scalar remainder
    for (; k_idx < n_routes; k_idx++) {
        int k = route_ids[k_idx];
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

        result_t r;
        build_result(&r, e, k + 1, mid0, end0, l1, l2, l3, fin, edge_val, pnl_val, ts);
        emit_result(e, r);
    }
}
