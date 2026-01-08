// Engine evaluation functions - Hot path triangle evaluation
// Extracted from engine.cpp for better organization

#include "engine/engine_internal.h"
#include "engine/simd_engine.h"
#include "config/params.h"

// Thread-local bitmap definition
thread_local RouteBitmap g_route_bitmap;

// =============================================================================
// Metadata and Result Building (cold path)
// =============================================================================

void get_leg_meta(const engine_t *e, int a0, int b0, leg_view *out) {
    size_t idx = (size_t)a0 * e->n_ccy + b0;
    const auto& cell = e->cells[idx];
    out->venue_id = cell.venue_id;
    out->ts_cycles = cell.ts_cycles;
    out->inverted = cell.inverted;
    if (cell.inverted) [[unlikely]] {
        size_t src_idx = (size_t)b0 * e->n_ccy + a0;
        const auto& src = e->cells[src_idx];
        out->venue_id = src.venue_id;
        out->ts_cycles = src.ts_cycles;
    }
}

void build_result(result_t *r, engine_t *e, int route_id, int mid0, int end0,
                  const leg_view &l1, const leg_view &l2, const leg_view &l3,
                  double edge, double pnl, tick_time_t ts_cycles) {
    // Hot data
    r->pnl = pnl;
    r->edge = edge;
    r->ts_cycles = ts_cycles;

    // Latency tracking - compute before storing (source timestamps not stored)
    r->ingest_to_decision_cycles = sat_sub_u64(ts_cycles, e->snapshot_tick_ts_cycles);
    tick_time_t oldest_ts_cycles = min3_u64(l1.ts_cycles, l2.ts_cycles, l3.ts_cycles);
    r->oldest_leg_age_cycles = sat_sub_u64(ts_cycles, oldest_ts_cycles);

    // Route identification (use smaller types)
    r->route_id = static_cast<uint16_t>(route_id);
    r->mid_i = static_cast<uint8_t>(mid0 + 1);
    r->end_i = static_cast<uint8_t>(end0 + 1);
    r->leg1_venue_id = static_cast<uint8_t>(l1.venue_id);
    r->leg2_venue_id = static_cast<uint8_t>(l2.venue_id);
    r->leg3_venue_id = static_cast<uint8_t>(l3.venue_id);
    int ingest_venue_id = e->snapshot_tick_venue_id;
    if (ingest_venue_id >= 0 && ingest_venue_id <= UINT8_MAX) {
        r->ingest_venue_id = static_cast<uint8_t>(ingest_venue_id);
    } else {
        r->ingest_venue_id = 0xFF;
    }

    // Pack flags into single byte
    r->flags = (l1.inverted ? RESULT_FLAG_LEG1_INV : 0)
             | (l2.inverted ? RESULT_FLAG_LEG2_INV : 0)
             | (l3.inverted ? RESULT_FLAG_LEG3_INV : 0)
             | RESULT_FLAG_EXECUTABLE;

    // Track stale ticks (non-atomic - single writer)
    if (r->oldest_leg_age_cycles > e->stale_threshold_cycles) {
        ++e->stale_ticks_seen;
    }
    // Note: fin (final_base) can be computed as start_qty * (1 + edge) if needed
}

bool emit_result(engine_t *e, const result_t &r) {
    if (e->result_rb.push(r)) {
        // Optimization: Only sample highwater every 32 results
        uint64_t count = ++e->results_emitted;
        if ((count & params::tuning::RESULT_HIGHWATER_MASK) == 0) [[unlikely]] {
            size_t occ = rb_occupancy(e->result_rb);
            if (occ > e->result_rb_highwater) {
                e->result_rb_highwater = occ;
            }
        }
        return true;
    }
    ++e->results_dropped;
    return false;
}

// =============================================================================
// Matrix Cell Update
// =============================================================================

bool update_matrix_cell(engine_t *e, int i0, int j0, int venue_id,
                        double bid, double ask, tick_time_t ts_cycles) {
    const int n = e->n_ccy;
    size_t idx = (size_t)i0 * n + j0;
    size_t idx_inv = (size_t)j0 * n + i0;

    bool changed = false;

    // === HOT PATH: Update prices in tight arrays ===
    // NOTE: mat.BID/mat.ASK removed - was redundant storage (14KB saved for N=30)
    if (bid > 0.0) {
        if (price_changed(e->prev_bid_direct[idx], bid)) {
            changed = true;
            e->prev_bid_direct[idx] = bid;
        }
        e->ask_recip[idx] = bid;
        e->bid_direct[idx] = bid;
    }
    if (ask > 0.0) {
        if (price_changed(e->prev_ask_recip[idx_inv], ask)) {
            changed = true;
            e->prev_ask_recip[idx_inv] = ask;
        }
        e->ask_recip[idx_inv] = ask;
        e->bid_direct[idx_inv] = ask;
    }

    // === HOT PATH: Venue IDs for intra-venue checks ===
    e->venue_ids[idx] = venue_id;
    e->venue_ids[idx_inv] = venue_id;

    // === LAZY METADATA: Only update cells when price changed ===
    // Saves 32 bytes/tick write when prices unchanged (epsilon filter)
    if (changed) {
        auto& cell = e->cells[idx];
        cell.venue_id = venue_id;
        cell.ts_cycles = ts_cycles;
        cell.inverted = 0;

        auto& cell_inv = e->cells[idx_inv];
        cell_inv.venue_id = venue_id;
        cell_inv.ts_cycles = ts_cycles;
        cell_inv.inverted = 1;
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
    const tick_time_t ts_cycles = ticks_now_cycles();

    const int prefetch_mode = (n < params::tuning::PREFETCH_L1_THRESHOLD) ? 0 :
                              (n < params::tuning::PREFETCH_L2_THRESHOLD) ? 1 : 2;

    double **ask_rows = e->ask_rows;
    double **bid_rows = e->bid_rows;
    const double *ask_row_start = ask_rows[start0];

    int k = 0;

    // 64-byte alignment for Apple Silicon L1 cache line (128-byte L2)
    // Use [8] arrays for 8x SIMD batching
    alignas(params::tuning::CACHE_LINE) double prices1[8], prices2[8], prices3[8];
    alignas(params::tuning::CACHE_LINE) double fees[8];
    alignas(params::tuning::CACHE_LINE) double edge[8], pnl[8];  // fin removed - not needed with optimized math
    int batch_venues[8];
    int batch_mid0[8], batch_end0[8];

    const int *venue_ids = e->venue_ids;

    // =========================================================================
    // 8x SIMD Loop: Process 8 triangles per iteration for better ILP
    // Apple Silicon has 3-4 cycle fmul latency; 8x interleaving hides it
    // =========================================================================
    for (; k + 7 < R; k += 8) {
        // Prefetch for next batch (k+16 ahead for 8x batches)
        if (prefetch_mode > 0 && k + params::tuning::PREFETCH_DEPTH_8X < R) {
            __builtin_prefetch(&e->routes.pairs[k + params::tuning::PREFETCH_8X_DISTANCE], 0, 3);
            int next_mid0 = e->routes.pairs[k + params::tuning::PREFETCH_8X_DISTANCE].mid0;
            int next_end0 = e->routes.pairs[k + params::tuning::PREFETCH_8X_DISTANCE].end0;
            __builtin_prefetch(&ask_rows[next_mid0][next_end0], 0, 2);
            __builtin_prefetch(&bid_rows[next_end0][start0], 0, 2);
        }

        int valid_mask = 0;

        // Phase 1: Gather all 8 prices
        for (int u = 0; u < 8; ++u) {
            int kk = k + u;
            int mid0 = e->routes.pairs[kk].mid0;
            int end0 = e->routes.pairs[kk].end0;
            batch_mid0[u] = mid0;
            batch_end0[u] = end0;
            prices1[u] = ask_row_start[mid0];
            prices2[u] = ask_rows[mid0][end0];
            prices3[u] = bid_rows[end0][start0];
        }

        // Phase 2: Branchless price validation
        for (int u = 0; u < 8; ++u) {
            bool price_ok = (prices1[u] > 0.0) & (prices2[u] > 0.0) & (prices3[u] > 0.0);
            valid_mask |= (price_ok << u);
        }

        if (valid_mask == 0) [[unlikely]] continue;

        // Phase 3: Venue validation and fee computation
        for (int u = 0; u < 8; ++u) {
            if (!(valid_mask & (1 << u))) {
                fees[u] = 1.0;
                continue;
            }
            int mid0 = batch_mid0[u];
            int end0 = batch_end0[u];
            int v1 = fast_get_venue(e, start0, mid0);
            int v2 = fast_get_venue(e, mid0, end0);
            int v3 = fast_get_venue(e, end0, start0);

            bool venue_ok = (v1 == v2) & (v2 == v3);
            if (venue_ok) [[likely]] {
                fees[u] = compute_tri_fee_mult(e, v1, v2, v3);
                batch_venues[u] = v1;
            } else {
                valid_mask &= ~(1 << u);
                prices1[u] = prices2[u] = prices3[u] = 1.0;
                fees[u] = 1.0;
            }
        }

        if (valid_mask == 0) continue;

        // Use 8x SIMD for better ILP (hides multiply latency)
        // Optimized math: product = p1*p2*p3*fee; edge = product-1; pnl = start*edge
        int simd_valid = simd_tri_simulate_8x(start_qty, fees,
                                               prices1, prices2, prices3, edge, pnl);

        for (int u = 0; u < 8; ++u) {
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
                build_result(&r, e, k + u + 1, mid0, end0, l1, l2, l3, edge[u], pnl[u], ts_cycles);
                emit_result(e, r);
            }
        }
    }

    // =========================================================================
    // 4x SIMD Loop: Handle remainder when 4-7 routes left
    // =========================================================================
    for (; k + 3 < R; k += 4) {
        // Increased prefetch depth for Apple Silicon (4-6 cycle load latency)
        if (prefetch_mode > 0 && k + params::tuning::PREFETCH_DEPTH_1 < R) {
            __builtin_prefetch(&e->routes.pairs[k + params::tuning::PREFETCH_ROUTE_OFFSET_NEAR], 0, 3);
            int next_mid0 = e->routes.pairs[k + params::tuning::PREFETCH_ROUTE_OFFSET_NEAR].mid0;
            int next_end0 = e->routes.pairs[k + params::tuning::PREFETCH_ROUTE_OFFSET_NEAR].end0;
            __builtin_prefetch(&ask_rows[next_mid0][next_end0], 0, 2);
            __builtin_prefetch(&bid_rows[next_end0][start0], 0, 2);
            __builtin_prefetch(&venue_ids[(size_t)start0 * n + next_mid0], 0, 2);
            __builtin_prefetch(&venue_ids[(size_t)next_mid0 * n + next_end0], 0, 2);

            if (prefetch_mode == 2 && k + params::tuning::PREFETCH_DEPTH_2 < R) {
                __builtin_prefetch(&e->routes.pairs[k + params::tuning::PREFETCH_ROUTE_OFFSET_FAR], 0, 1);
                int deep_mid0 = e->routes.pairs[k + params::tuning::PREFETCH_ROUTE_OFFSET_FAR].mid0;
                int deep_end0 = e->routes.pairs[k + params::tuning::PREFETCH_ROUTE_OFFSET_FAR].end0;
                __builtin_prefetch(&ask_rows[deep_mid0][deep_end0], 0, 0);
                __builtin_prefetch(&bid_rows[deep_end0][start0], 0, 0);
            }
        }

        int valid_mask = 0;
        int batch_mid0[4], batch_end0[4];

        // Phase 1: Gather all prices unconditionally (cache-friendly sequential access)
        for (int u = 0; u < 4; ++u) {
            int kk = k + u;
            int mid0 = e->routes.pairs[kk].mid0;
            int end0 = e->routes.pairs[kk].end0;
            batch_mid0[u] = mid0;
            batch_end0[u] = end0;
            prices1[u] = ask_row_start[mid0];
            prices2[u] = ask_rows[mid0][end0];
            prices3[u] = bid_rows[end0][start0];
        }

        // Phase 2: Branchless price validation (bitwise AND - no short-circuit)
        for (int u = 0; u < 4; ++u) {
            // Branchless: evaluate all conditions, combine with bitwise AND
            bool price_ok = (prices1[u] > 0.0) & (prices2[u] > 0.0) & (prices3[u] > 0.0);
            valid_mask |= (price_ok << u);
        }

        // Early exit only if ALL prices invalid
        if (valid_mask == 0) [[unlikely]] continue;

        // Phase 3: Venue validation and fee computation (only for price-valid triangles)
        for (int u = 0; u < 4; ++u) {
            if (!(valid_mask & (1 << u))) {
                fees[u] = 1.0;
                continue;
            }
            int mid0 = batch_mid0[u];
            int end0 = batch_end0[u];
            int v1 = fast_get_venue(e, start0, mid0);
            int v2 = fast_get_venue(e, mid0, end0);
            int v3 = fast_get_venue(e, end0, start0);

            // Branchless venue check: use bitwise AND
            bool venue_ok = (v1 == v2) & (v2 == v3);
            if (venue_ok) [[likely]] {
                fees[u] = compute_tri_fee_mult(e, v1, v2, v3);
                batch_venues[u] = v1;
            } else {
                valid_mask &= ~(1 << u);
                prices1[u] = prices2[u] = prices3[u] = 1.0;
                fees[u] = 1.0;
            }
        }

        if (valid_mask == 0) continue;

        int simd_valid = simd_tri_simulate_4x(start_qty, fees,
                                               prices1, prices2, prices3, edge, pnl);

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
                build_result(&r, e, k + u + 1, mid0, end0, l1, l2, l3, edge[u], pnl[u], ts_cycles);
                emit_result(e, r);
            }
        }
    }

    // Scalar remainder - optimized math: product = p1*p2*p3*fee; edge = product-1
    for (; k < R; ++k) {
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

        result_t r;
        build_result(&r, e, k + 1, mid0, end0, l1, l2, l3, edge_val, pnl_val, ts_cycles);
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
    const tick_time_t ts_cycles = ticks_now_cycles();
    const int n_routes = static_cast<int>(route_ids.size());
    int k_idx = 0;

    const int prefetch_mode = (n < params::tuning::PREFETCH_L1_THRESHOLD) ? 0 :
                              (n < params::tuning::PREFETCH_L2_THRESHOLD) ? 1 : 2;

    // 64-byte alignment for Apple Silicon L1 cache line (128-byte L2)
    alignas(params::tuning::CACHE_LINE) double prices1[4], prices2[4], prices3[4];
    alignas(params::tuning::CACHE_LINE) double fees[4];
    alignas(params::tuning::CACHE_LINE) double out_edge[4], out_pnl[4];  // out_fin removed - not needed
    int batch_k[4], batch_mid0[4], batch_end0[4];

    double **ask_rows = e->ask_rows;
    double **bid_rows = e->bid_rows;

    for (; k_idx + 3 < n_routes; k_idx += 4) {
        // Increased prefetch depth for Apple Silicon (4-6 cycle load latency)
        if (prefetch_mode > 0 && k_idx + params::tuning::PREFETCH_DEPTH_1 < n_routes) {
            int next_k = route_ids[k_idx + params::tuning::PREFETCH_ROUTE_OFFSET_NEAR];
            if (next_k >= 0 && next_k < e->routes.n_routes) {
                int next_mid0 = e->routes.pairs[next_k].mid0;
                int next_end0 = e->routes.pairs[next_k].end0;
                __builtin_prefetch(&ask_rows[next_mid0][next_end0], 0, 2);
                __builtin_prefetch(&bid_rows[next_end0][start0], 0, 2);

                if (prefetch_mode == 2 && k_idx + params::tuning::PREFETCH_DEPTH_2 < n_routes) {
                    int deep_k = route_ids[k_idx + params::tuning::PREFETCH_ROUTE_OFFSET_FAR];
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

        // Phase 1: Gather all route info and prices
        for (int u = 0; u < 4; u++) {
            int k = route_ids[k_idx + u];
            batch_k[u] = k;

            if (k < 0 || k >= e->routes.n_routes) {
                prices1[u] = prices2[u] = prices3[u] = 1.0;
                batch_mid0[u] = batch_end0[u] = 0;
                continue;
            }

            int mid0 = e->routes.pairs[k].mid0;
            int end0 = e->routes.pairs[k].end0;
            batch_mid0[u] = mid0;
            batch_end0[u] = end0;
            prices1[u] = fast_ask(e, start0, mid0);
            prices2[u] = fast_ask(e, mid0, end0);
            prices3[u] = fast_bid(e, end0, start0);
        }

        // Phase 2: Branchless price validation
        for (int u = 0; u < 4; u++) {
            int k = batch_k[u];
            if (k < 0 || k >= e->routes.n_routes) continue;
            bool price_ok = (prices1[u] > 0.0) & (prices2[u] > 0.0) & (prices3[u] > 0.0);
            valid_mask |= (price_ok << u);
        }

        if (valid_mask == 0) [[unlikely]] continue;

        // Phase 3: Venue validation and fee computation
        for (int u = 0; u < 4; u++) {
            if (!(valid_mask & (1 << u))) {
                fees[u] = 1.0;
                continue;
            }
            int mid0 = batch_mid0[u];
            int end0 = batch_end0[u];
            int v1 = fast_get_venue(e, start0, mid0);
            int v2 = fast_get_venue(e, mid0, end0);
            int v3 = fast_get_venue(e, end0, start0);

            bool venue_ok = (v1 == v2) & (v2 == v3);
            if (venue_ok) [[likely]] {
                fees[u] = compute_tri_fee_mult(e, v1, v2, v3);
            } else {
                valid_mask &= ~(1 << u);
                prices1[u] = prices2[u] = prices3[u] = 1.0;
                fees[u] = 1.0;
            }
        }

        if (valid_mask == 0) continue;

        int simd_valid = simd_tri_simulate_4x(start_qty, fees,
                                               prices1, prices2, prices3, out_edge, out_pnl);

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
                build_result(&r, e, batch_k[u] + 1, mid0, end0, l1, l2, l3, out_edge[u], out_pnl[u], ts_cycles);
                emit_result(e, r);
            }
        }
    }

    // Scalar remainder - optimized math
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
        double product = p1 * p2 * p3 * tri_fee;
        double edge_val = product - 1.0;
        double pnl_val = start_qty * edge_val;

        if (!route_valid(pnl_val, edge_val)) [[unlikely]] continue;

        leg_view l1{}, l2{}, l3{};
        l1.price = p1; l2.price = p2; l3.price = p3;
        get_leg_meta(e, start0, mid0, &l1);
        get_leg_meta(e, mid0, end0, &l2);
        get_leg_meta(e, end0, start0, &l3);

        result_t r;
        build_result(&r, e, k + 1, mid0, end0, l1, l2, l3, edge_val, pnl_val, ts_cycles);
        emit_result(e, r);
    }
}
