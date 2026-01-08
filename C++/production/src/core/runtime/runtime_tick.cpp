// Runtime tick processing - Hot path tick ingest and evaluation
// Extracted from runtime.cpp for better organization

#include "runtime/runtime_internal.h"

// =============================================================================
// Internal Tick Application (hot path)
// =============================================================================

void runtime_apply_tick_by_indices(runtime_ctx *ctx, int venue_id,
                                    int i0, int j0,
                                    double bid, double ask,
                                    tick_time_t ingress_ts_cycles) {
    // SEAL INVARIANT: After runtime_start(), all maps are immutable
    assert(ctx->phase.load(std::memory_order_relaxed) == runtime_ctx::Phase::RUNNING &&
           "apply_tick called before runtime_start() - seal invariant violated");

    // Validate external data: reject invalid prices early
    if (!is_valid_price(bid) || !is_valid_price(ask)) [[unlikely]] {
        ctx->ingest_dropped.fetch_add(1, std::memory_order_relaxed);
        return;
    }

    // Normalize to matrix convention
    double bid_ab = bid;
    double ask_a_per_b = fast_recip(ask);

    // Update global matrix with correct seqlock ordering
    if (ctx->use_global_engine) {
        bool did_update = false;
        ctx->mat_version.fetch_add(1, std::memory_order_acquire);
        if (runtime_should_update(&ctx->mat, ctx->prov, i0, j0, bid_ab, ask_a_per_b, ingress_ts_cycles)) {
            runtime_update_pair_with_inverse(&ctx->mat, ctx->prov, i0, j0, venue_id, ingress_ts_cycles,
                                              bid_ab, ask_a_per_b, ask);
            did_update = true;
        }
        ctx->mat_version.fetch_add(1, std::memory_order_release);

        if (did_update) [[likely]] {
            if (!engine_push_tick(ctx->eng, i0 + 1, j0 + 1, venue_id, bid_ab, ask_a_per_b, ingress_ts_cycles))
                ctx->ingest_dropped.fetch_add(1, std::memory_order_relaxed);
        }
    }

    // Per-venue book maintenance
    if (venue_id >= 0) [[likely]] {
        auto *book = const_cast<runtime_ctx::venue_book*>(runtime_find_book(ctx, venue_id));
        if (book) [[likely]] {
            bool book_updated = false;
            book->version.fetch_add(1, std::memory_order_acquire);
            if (runtime_should_update(&book->mat, book->prov, i0, j0, bid_ab, ask_a_per_b, ingress_ts_cycles)) {
                runtime_update_pair_with_inverse(&book->mat, book->prov, i0, j0, venue_id, ingress_ts_cycles,
                                                  bid_ab, ask_a_per_b, ask);
                book_updated = true;
            }
            book->version.fetch_add(1, std::memory_order_release);

            if (book_updated && book->eng) {
                if (!engine_push_tick(book->eng, i0 + 1, j0 + 1, venue_id, bid_ab, ask_a_per_b, ingress_ts_cycles))
                    ctx->ingest_dropped.fetch_add(1, std::memory_order_relaxed);
            }
        } else {
            // Unknown venue - count only (no I/O in hot path)
            ctx->unknown_venue_drops.fetch_add(1, std::memory_order_relaxed);
        }
    }
}

// =============================================================================
// Public Tick Push API
// =============================================================================

int runtime_push_tick_by_indices(runtime_ctx *ctx,
                                  int i0, int j0,
                                  int venue_id,
                                  double bid, double ask,
                                  tick_time_t ts_cycles) {
    if (!ctx) [[unlikely]] {
        return 0;
    }

    const int n = ctx->n_ccy;
    if (i0 < 0 || i0 >= n || j0 < 0 || j0 >= n) [[unlikely]] {
        return 0;
    }

    if (i0 == j0) [[unlikely]] {
        return 0;
    }

    if (!fast_isfinite(bid) || !fast_isfinite(ask)) [[unlikely]] {
        return 0;
    }

    if (!(bid > 0.0) || !(ask > 0.0)) [[unlikely]] {
        return 0;
    }
    if (bid > ask) [[unlikely]] {
        return 0;
    }

    if (ts_cycles == 0) [[unlikely]] {
        ctx->ingest_dropped.fetch_add(1, std::memory_order_relaxed);
        return 0;
    }
    tick_time_t ingress_ts_cycles = ts_cycles;
    runtime_apply_tick_by_indices(ctx, venue_id, i0, j0, bid, ask, ingress_ts_cycles);
    return 1;
}

int runtime_push_full(runtime_ctx *ctx, const double *BID, const double *ASK, tick_time_t ts_cycles) {
    if (!ctx || !BID || !ASK)
        return 0;
    int n = ctx->n_ccy;
    if (ts_cycles == 0) [[unlikely]] {
        return 0;
    }

    for (int i = 0; i < n; ++i) {
        for (int j = 0; j < n; ++j) {
            double b = BID[(size_t)i * (size_t)n + (size_t)j];
            double a = ASK[(size_t)i * (size_t)n + (size_t)j];
            if (fast_isfinite(b) && fast_isfinite(a) && b > 0.0 && a > 0.0) {
                engine_push_tick(ctx->eng, i + 1, j + 1, /*venue_id=*/-1, b, a, ts_cycles);
            }
        }
    }
    return 1;
}

// =============================================================================
// Synchronous Evaluation API
// =============================================================================

int runtime_push_tick_sync_by_indices(runtime_ctx *ctx,
                                       int i0, int j0,
                                       int venue_id,
                                       double bid, double ask,
                                       tick_time_t ts_cycles,
                                       result_t *out, size_t cap,
                                       size_t *out_n) {
    if (!ctx || !out || !out_n || cap == 0) [[unlikely]]
        return 0;

    assert(ctx->phase.load(std::memory_order_relaxed) == runtime_ctx::Phase::RUNNING &&
           "push_tick_sync called before runtime_start()");

    const int n = ctx->n_ccy;
    if (i0 < 0 || i0 >= n || j0 < 0 || j0 >= n) [[unlikely]]
        return 0;

    if (i0 == j0) [[unlikely]]
        return 0;

    if (!(bid > 0.0) || !(ask > 0.0) || !fast_isfinite(bid) || !fast_isfinite(ask)) [[unlikely]]
        return 0;

    if (bid > ask) [[unlikely]]
        return 0;

    *out_n = 0;

    double bid_ab = bid;
    double ask_a_per_b = fast_recip(ask);

    if (ts_cycles == 0) [[unlikely]] {
        return 0;
    }
    tick_time_t ingress_ts_cycles = ts_cycles;

    // Optimization: Cache book lookup to avoid duplicate hash lookups
    runtime_ctx::venue_book *cached_book = nullptr;
    if (venue_id >= 0) {
        cached_book = const_cast<runtime_ctx::venue_book*>(runtime_find_book(ctx, venue_id));
        if (cached_book) {
            cached_book->version.fetch_add(1, std::memory_order_acquire);
            runtime_update_pair_with_inverse(&cached_book->mat, cached_book->prov, i0, j0, venue_id, ingress_ts_cycles,
                                              bid_ab, ask_a_per_b, ask);
            cached_book->version.fetch_add(1, std::memory_order_release);
        } else {
            ctx->unknown_venue_drops.fetch_add(1, std::memory_order_relaxed);
        }
    }

    engine_t *eng = nullptr;
    if (ctx->use_global_engine) {
        eng = ctx->eng;
    } else if (cached_book) {
        eng = cached_book->eng;  // Reuse cached book pointer
    }

    if (!eng) {
        *out_n = 0;
        return 1;
    }

    int rc = engine_eval_tick_sync(eng, i0 + 1, j0 + 1, venue_id,
                                   bid_ab, ask_a_per_b, ingress_ts_cycles,
                                   out, cap, out_n);
    if (rc && *out_n > 0) {
        // Filter out cross-venue triangular routes
        size_t write_idx = 0;
        for (size_t i = 0; i < *out_n; ++i) {
            const result_t &r = out[i];
            if (r.leg1_venue_id == r.leg2_venue_id && r.leg2_venue_id == r.leg3_venue_id) {
                if (write_idx != i)
                    out[write_idx] = out[i];
                write_idx++;
            }
        }
        *out_n = write_idx;
    }
    return rc;
}

size_t runtime_queue_results(runtime_ctx *ctx, const result_t *results, size_t n) {
    if (!ctx || !results || n == 0)
        return 0;
    if (ctx->use_global_engine)
        return engine_push_results(ctx->eng, results, n);

    size_t pushed = 0;
    for (size_t i = 0; i < n; ++i) {
        int venue_id = results[i].leg1_venue_id;
        const auto *book = runtime_find_book(ctx, venue_id);
        if (!book || !book->eng)
            continue;
        pushed += engine_push_results(book->eng, &results[i], 1);
    }
    return pushed;
}
