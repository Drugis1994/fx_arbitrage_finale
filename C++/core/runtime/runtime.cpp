// Runtime - Main lifecycle and API implementation
// This file has been modularized. Components are in:
// - runtime_internal.h   : Internal types and struct definitions
// - runtime_helpers.cpp  : Memory management and pair/currency operations
// - runtime_tick.cpp     : Hot path tick processing and sync evaluation

#include "runtime/runtime_internal.h"

// Forward declarations for seal-pattern API
int runtime_seal_venues(runtime_ctx *ctx);
int runtime_register_venue(runtime_ctx *ctx, int venue_id);

// =============================================================================
// Runtime Creation
// =============================================================================

runtime_ctx *runtime_create(const char **instruments, int n_instruments, const char *start_ccy) {
    if (!instruments || n_instruments <= 0 || !start_ccy)
        return NULL;

    runtime_ctx *ctx = new (std::nothrow) runtime_ctx();
    if (!ctx)
        return NULL;

    ctx->n_ccy = runtime_build_ccy_universe(instruments, n_instruments, &ctx->ccys);
    if (ctx->n_ccy <= 1 || !ctx->ccys) {
        fprintf(stderr, "runtime_create: build_ccy_universe failed (n_ccy=%d)\n", ctx->n_ccy);
        runtime_destroy(ctx);
        return NULL;
    }

    ctx->start_i0 = runtime_find_start_idx(ctx->ccys, ctx->n_ccy, start_ccy);
    if (ctx->start_i0 < 0) {
        fprintf(stderr, "runtime_create: start_ccy '%s' not found in universe (n_ccy=%d)\n", start_ccy, ctx->n_ccy);
        runtime_destroy(ctx);
        return NULL;
    }

    ctx->pairs = runtime_build_pair_index(instruments, n_instruments, ctx->ccys, ctx->n_ccy, &ctx->n_pairs);
    if (!ctx->pairs || ctx->n_pairs <= 0) {
        fprintf(stderr, "runtime_create: build_pair_index failed (n_pairs=%d)\n", ctx->n_pairs);
        runtime_destroy(ctx);
        return NULL;
    }

    // Build hash map for O(1) pair lookup
    ctx->pair_index_map.reserve((size_t)ctx->n_pairs);
    for (int i = 0; i < ctx->n_pairs; ++i) {
        if (ctx->pairs[i].pair_slash)
            ctx->pair_index_map[ctx->pairs[i].pair_slash] = i;
    }

    // Build hash map for O(1) currency name → index lookup
    ctx->currency_index_map.reserve((size_t)ctx->n_ccy);
    for (int i = 0; i < ctx->n_ccy; ++i) {
        if (ctx->ccys[i])
            ctx->currency_index_map[ctx->ccys[i]] = i;
    }

    // Build O(1) index lookup table (64-byte aligned for cache efficiency)
    size_t idx_cells = (size_t)ctx->n_ccy * (size_t)ctx->n_ccy;
    size_t idx_size = idx_cells * sizeof(int);
    size_t idx_aligned = (idx_size + 63) & ~size_t(63);
    ctx->pair_by_indices = (int *)std::aligned_alloc(64, idx_aligned);
    if (ctx->pair_by_indices) {
        for (size_t k = 0; k < idx_cells; ++k) ctx->pair_by_indices[k] = -1;
        for (int i = 0; i < ctx->n_pairs; ++i) {
            const auto &p = ctx->pairs[i];
            if (p.streamed) {
                size_t idx = (size_t)p.i0 * ctx->n_ccy + p.j0;
                ctx->pair_by_indices[idx] = i;
            }
        }
    }

    if (!matrix_init(&ctx->mat, ctx->n_ccy)) {
        fprintf(stderr, "runtime_create: matrix_init failed (n_ccy=%d)\n", ctx->n_ccy);
        runtime_destroy(ctx);
        return NULL;
    }

    size_t cells = (size_t)ctx->n_ccy * (size_t)ctx->n_ccy;
    ctx->prov = (struct provenance_entry *)calloc(cells, sizeof(struct provenance_entry));
    if (!ctx->prov) {
        fprintf(stderr, "runtime_create: prov alloc failed\n");
        runtime_destroy(ctx);
        return NULL;
    }

    // Build routes and engine
    char **pair_slash = (char **)calloc((size_t)n_instruments, sizeof(char *));
    if (!pair_slash) {
        runtime_destroy(ctx);
        return NULL;
    }
    for (int i = 0; i < n_instruments; ++i) {
        char buf[64];
        runtime_normalize_pair(instruments[i], buf, sizeof(buf));
        pair_slash[i] = runtime_dupstr(buf);
        if (!pair_slash[i]) {
            for (int j = 0; j < i; ++j)
                free(pair_slash[j]);
            free(pair_slash);
            runtime_destroy(ctx);
            return NULL;
        }
    }

    int *mid_end = NULL;
    int n_routes = build_tri_routes((const char **)pair_slash, n_instruments, (const char **)ctx->ccys, ctx->n_ccy, ctx->start_i0, &mid_end);

    for (int i = 0; i < n_instruments; ++i)
        free(pair_slash[i]);
    free(pair_slash);

    if (n_routes <= 0 || !mid_end) {
        fprintf(stderr, "runtime_create: build_tri_routes returned %d (mid_end=%p)\n", n_routes, (void *)mid_end);
        runtime_destroy(ctx);
        return NULL;
    }

    ctx->n_routes = n_routes;
    size_t routes_size = (size_t)n_routes * 2 * sizeof(int);
    size_t routes_aligned = (routes_size + 63) & ~size_t(63);
    ctx->routes_mid_end = (int *)std::aligned_alloc(64, routes_aligned);
    if (!ctx->routes_mid_end) {
        free(mid_end);
        runtime_destroy(ctx);
        return NULL;
    }
    memcpy(ctx->routes_mid_end, mid_end, (size_t)n_routes * 2 * sizeof(int));

    ctx->eng = engine_create_tri(ctx->n_ccy, ctx->start_i0 + 1, mid_end, n_routes, /*one_based=*/0);
    free(mid_end);
    if (!ctx->eng) {
        runtime_destroy(ctx);
        return NULL;
    }

    // Pre-populate normalized_cache for all known pairs before seal
    ctx->normalized_cache.reserve((size_t)ctx->n_pairs * 2);
    for (int i = 0; i < ctx->n_pairs; ++i) {
        if (ctx->pairs[i].pair_slash) {
            ctx->normalized_cache[ctx->pairs[i].pair_slash] = ctx->pairs[i].pair_slash;
        }
    }
    for (int i = 0; i < n_instruments; ++i) {
        char buf[64];
        runtime_normalize_pair(instruments[i], buf, sizeof(buf));
        if (ctx->normalized_cache.find(instruments[i]) == ctx->normalized_cache.end()) {
            ctx->normalized_cache[instruments[i]] = buf;
        }
    }

    return ctx;
}

// =============================================================================
// Runtime Lifecycle
// =============================================================================

int runtime_start(runtime_ctx *ctx) {
    if (!ctx || !ctx->eng)
        return 0;

    runtime_seal_venues(ctx);

    if (ctx->use_global_engine) {
        if (!engine_start(ctx->eng))
            return 0;
    }

    for (auto &bp : ctx->venue_books) {
        if (bp && bp->eng && !engine_start(bp->eng)) {
            if (ctx->use_global_engine)
                engine_stop(ctx->eng);
            return 0;
        }
    }
    return 1;
}

void runtime_stop(runtime_ctx *ctx) {
    if (!ctx || !ctx->eng)
        return;
    engine_stop(ctx->eng);
    for (auto &bp : ctx->venue_books) {
        if (bp && bp->eng)
            engine_stop(bp->eng);
    }
}

void runtime_destroy(runtime_ctx *ctx) {
    if (!ctx)
        return;
    if (ctx->eng) {
        engine_stop(ctx->eng);
        engine_destroy(ctx->eng);
    }
    matrix_free(&ctx->mat);
    runtime_free_prov(ctx->prov);
    runtime_free_venue_books(ctx->venue_books);
    if (ctx->routes_mid_end)
        free(ctx->routes_mid_end);
    if (ctx->pair_by_indices)
        free(ctx->pair_by_indices);
    runtime_free_pairs(ctx->pairs, ctx->n_pairs);
    runtime_free_ccys(ctx->ccys, ctx->n_ccy);
    delete ctx;
}

// =============================================================================
// Pair Resolution API
// =============================================================================

int runtime_resolve_pair(runtime_ctx *ctx, const char *sym, resolved_pair_t *out) {
    if (!ctx || !sym || !out) {
        return 0;
    }

    out->i0 = -1;
    out->j0 = -1;
    out->pair_idx = -1;
    out->valid = 0;

    const char* pair_slash = runtime_normalize_pair_cached(ctx, sym);
    if (!pair_slash) {
        return 0;
    }

    int idx = runtime_find_pair_fast(ctx, pair_slash);
    if (idx < 0) {
        return 0;
    }

    out->i0 = ctx->pairs[idx].i0;
    out->j0 = ctx->pairs[idx].j0;
    out->pair_idx = idx;
    out->valid = 1;

    return 1;
}

int runtime_has_pair(const runtime_ctx *ctx, const char *pair_slash) {
    return runtime_find_pair_fast(ctx, pair_slash) >= 0;
}

// =============================================================================
// Polling API
// =============================================================================

int runtime_poll(runtime_ctx *ctx, result_t *out, size_t cap, size_t *out_n) {
    if (!ctx || !out || cap == 0 || !out_n)
        return 0;

    // Double-buffered engine cache for lock-free polling
    if (ctx->engines_dirty.load(std::memory_order_acquire)) {
        int inactive = 1 - ctx->active_cache.load(std::memory_order_relaxed);
        auto& inactive_cache = ctx->engine_caches[inactive];

        inactive_cache.engines.clear();
        inactive_cache.engines.reserve(1 + ctx->venue_books.size());
        if (ctx->use_global_engine && ctx->eng)
            inactive_cache.engines.push_back(ctx->eng);
        for (auto &bp : ctx->venue_books) {
            if (bp && bp->eng)
                inactive_cache.engines.push_back(bp->eng);
        }
        inactive_cache.version.fetch_add(1, std::memory_order_relaxed);

        ctx->active_cache.store(inactive, std::memory_order_release);
        ctx->engines_dirty.store(false, std::memory_order_release);
    }

    int active = ctx->active_cache.load(std::memory_order_acquire);
    const auto& engines = ctx->engine_caches[active].engines;

    size_t n = 0;
    result_t r;

    for (auto *eng : engines) {
        if (!eng)
            continue;

        while (n < cap && engine_pop_result(eng, &r)) {
            if (result_executable(&r)) {
                if (r.leg1_venue_id != r.leg2_venue_id || r.leg2_venue_id != r.leg3_venue_id) {
                    continue;
                }
                out[n++] = r;
            }
        }
    }

    *out_n = n;
    return 1;
}

// =============================================================================
// Query/Accessor Functions
// =============================================================================

int runtime_route_count(const runtime_ctx *ctx) {
    return ctx ? ctx->n_routes : 0;
}

int runtime_route_at(const runtime_ctx *ctx, int route_id, int *mid_i0, int *end_i0) {
    if (!ctx || route_id < 0 || route_id >= ctx->n_routes)
        return 0;
    if (!ctx->routes_mid_end)
        return 0;

    if (mid_i0) *mid_i0 = ctx->routes_mid_end[route_id * 2];
    if (end_i0) *end_i0 = ctx->routes_mid_end[route_id * 2 + 1];
    return 1;
}

int runtime_ccy_count(const runtime_ctx *ctx) {
    return ctx ? ctx->n_ccy : 0;
}

const char *runtime_ccy_at(const runtime_ctx *ctx, int idx0) {
    if (!ctx || idx0 < 0 || idx0 >= ctx->n_ccy)
        return NULL;
    return ctx->ccys[idx0];
}

int runtime_get_ccy_index(const runtime_ctx *ctx, const char *ccy) {
    return runtime_find_ccy_index(ctx, ccy);
}

engine_t *runtime_engine(const runtime_ctx *ctx) {
    return ctx ? ctx->eng : NULL;
}

int runtime_start_index(const runtime_ctx *ctx) {
    return ctx ? ctx->start_i0 : -1;
}

int runtime_uses_global_engine(const runtime_ctx *ctx) {
    return ctx ? ctx->use_global_engine : 0;
}

int runtime_find_streamed_pair(const runtime_ctx *ctx, int from_idx, int to_idx, char *out_instr, size_t out_sz, int *out_inverted) {
    if (!ctx || !out_instr || out_sz == 0)
        return 0;
    if (from_idx < 0 || to_idx < 0 || from_idx >= ctx->n_ccy || to_idx >= ctx->n_ccy)
        return 0;

    int direct_idx = -1;
    int inverse_idx = -1;

    if (ctx->pair_by_indices) [[likely]] {
        direct_idx = ctx->pair_by_indices[(size_t)from_idx * ctx->n_ccy + to_idx];
        if (direct_idx < 0) {
            inverse_idx = ctx->pair_by_indices[(size_t)to_idx * ctx->n_ccy + from_idx];
        }
    } else {
        for (int i = 0; i < ctx->n_pairs; ++i) {
            const struct pair_idx_entry *p = &ctx->pairs[i];
            if (!p->streamed) continue;
            if (p->i0 == from_idx && p->j0 == to_idx) { direct_idx = i; break; }
            if (p->i0 == to_idx && p->j0 == from_idx) { inverse_idx = i; }
        }
    }

    int use_idx = direct_idx >= 0 ? direct_idx : inverse_idx;
    if (use_idx < 0)
        return 0;

    int inverted = direct_idx >= 0 ? 0 : 1;
    const char *slash = ctx->pairs[use_idx].pair_slash;
    if (!slash)
        return 0;

    size_t w = 0;
    for (const char *p = slash; *p && w + 1 < out_sz; ++p) {
        out_instr[w++] = (*p == '/') ? '_' : *p;
    }
    out_instr[w] = '\0';

    if (out_inverted)
        *out_inverted = inverted;
    return 1;
}

// =============================================================================
// Venue Book Functions
// =============================================================================

int runtime_venue_book_count(const runtime_ctx *ctx) {
    return ctx ? (int)ctx->venue_books.size() : 0;
}

int runtime_venue_best(const runtime_ctx *ctx, int venue_id, int from_idx, int to_idx,
                       double *bid, double *ask, uint64_t *ts_ns) {
    if (!ctx || from_idx < 0 || to_idx < 0 || from_idx >= ctx->n_ccy || to_idx >= ctx->n_ccy) [[unlikely]]
        return 0;
    const auto *b = runtime_find_book(ctx, venue_id);
    if (!b) [[unlikely]]
        return 0;

    constexpr int MAX_SPINS = 10000;

    for (int spins = 0; spins < MAX_SPINS; ++spins) {
        uint64_t v1 = b->version.load(std::memory_order_acquire);
        if (v1 & 1) [[unlikely]] {
            #if defined(__x86_64__) || defined(_M_X64)
                _mm_pause();
            #elif defined(__aarch64__)
                __asm__ __volatile__("yield" ::: "memory");
            #endif
            continue;
        }

        size_t k = matrix_idx(&b->mat, from_idx, to_idx);
        double bval = b->mat.BID[k];
        double aval = b->mat.ASK[k];
        uint64_t t = b->prov ? b->prov[k].ts_ns : 0;

        uint64_t v2 = b->version.load(std::memory_order_acquire);

        if (v1 == v2 && !(v2 & 1)) [[likely]] {
            if (!(bval > 0.0) || !(aval > 0.0)) [[unlikely]]
                return 0;
            if (bid)
                *bid = bval;
            if (ask)
                *ask = aval;
            if (ts_ns)
                *ts_ns = t;
            return 1;
        }
    }

    return 0;
}

void runtime_engine_stats(const runtime_ctx *ctx, engine_stats_t *out) {
    if (!ctx || !out)
        return;
    if (ctx->use_global_engine) {
        engine_get_stats(ctx->eng, out);
        return;
    }

    memset(out, 0, sizeof(*out));
    engine_stats_t tmp{};
    for (const auto &bp : ctx->venue_books) {
        if (!bp || !bp->eng)
            continue;
        engine_get_stats(bp->eng, &tmp);
        out->ticks_received += tmp.ticks_received;
        out->ticks_dropped += tmp.ticks_dropped;
        out->results_emitted += tmp.results_emitted;
        out->results_dropped += tmp.results_dropped;
        if (tmp.tick_ring_highwater > out->tick_ring_highwater)
            out->tick_ring_highwater = tmp.tick_ring_highwater;
        if (tmp.result_ring_highwater > out->result_ring_highwater)
            out->result_ring_highwater = tmp.result_ring_highwater;
        out->venue_rejections += tmp.venue_rejections;
        out->stale_ticks_seen += tmp.stale_ticks_seen;
    }
}

void runtime_set_fee_bps_for_venue(runtime_ctx *ctx, int venue_id, double fee_bps) {
    if (!ctx)
        return;
    if (ctx->eng)
        engine_set_fee_bps_for_venue(ctx->eng, venue_id, fee_bps);
    for (const auto &bp : ctx->venue_books) {
        if (bp && bp->eng)
            engine_set_fee_bps_for_venue(bp->eng, venue_id, fee_bps);
    }
}

uint64_t runtime_ingest_dropped(const runtime_ctx *ctx) {
    return ctx ? ctx->ingest_dropped.load(std::memory_order_relaxed) : 0;
}

void runtime_ingest_reset(runtime_ctx *ctx) {
    if (ctx)
        ctx->ingest_dropped.store(0, std::memory_order_relaxed);
}

// =============================================================================
// Pair Arbitrage Polling
// =============================================================================

size_t runtime_poll_pair_arb(runtime_ctx *ctx,
                             const pair_arb_cfg *cfg,
                             pair_arb_result *out, size_t cap) {
    if (!ctx || !cfg || !out || cap == 0)
        return 0;

    ctx->pair_arb_pairs_cache.clear();
    ctx->pair_arb_venues_cache.clear();

    ctx->pair_arb_pairs_cache.reserve((size_t)ctx->n_pairs);
    for (int i = 0; i < ctx->n_pairs; ++i) {
        const struct pair_idx_entry *p = &ctx->pairs[i];
        if (p->streamed && p->pair_slash) {
            ctx->pair_arb_pairs_cache.push_back(p->pair_slash);
        }
    }

    if (ctx->pair_arb_pairs_cache.empty())
        return 0;

    if (ctx->venue_cache_valid) [[likely]] {
        ctx->pair_arb_venues_cache.reserve(ctx->active_venue_cache.size());
        for (const auto *vb : ctx->active_venue_cache) {
            ctx->pair_arb_venues_cache.push_back(vb->venue_id);
        }
    } else {
        ctx->pair_arb_venues_cache.reserve(ctx->venue_books.size());
        for (const auto &bp : ctx->venue_books) {
            if (bp)
                ctx->pair_arb_venues_cache.push_back(bp->venue_id);
        }
    }

    if (ctx->pair_arb_venues_cache.size() < 2)
        return 0;

    std::vector<pair_arb_result> results;
    results.reserve(cap);
    size_t found = plan_pair_arbitrage(ctx, ctx->pair_arb_pairs_cache,
                                       ctx->pair_arb_venues_cache, *cfg, results);

    size_t copied = std::min(found, cap);
    for (size_t i = 0; i < copied; ++i) {
        out[i] = results[i];
    }

    return copied;
}

// =============================================================================
// Seal-Pattern API
// =============================================================================

int runtime_register_venue(runtime_ctx *ctx, int venue_id) {
    if (!ctx || venue_id < 0)
        return 0;
    if (ctx->phase.load(std::memory_order_acquire) == runtime_ctx::Phase::RUNNING) {
        fprintf(stderr, "runtime_register_venue(%d) called after seal\n", venue_id);
        return 0;
    }
    return runtime_ensure_book(ctx, venue_id) != nullptr ? 1 : 0;
}

int runtime_register_venue_with_start(runtime_ctx *ctx, int venue_id,
                                      const char *start_ccy,
                                      const char **instruments, int n_instruments) {
    if (!ctx || venue_id < 0)
        return 0;
    if (ctx->phase.load(std::memory_order_acquire) == runtime_ctx::Phase::RUNNING) {
        fprintf(stderr, "runtime_register_venue_with_start(%d) called after seal\n", venue_id);
        return 0;
    }

    int start_i0 = ctx->start_i0;
    if (start_ccy && *start_ccy) {
        start_i0 = runtime_find_ccy_index(ctx, start_ccy);
        if (start_i0 < 0) {
            fprintf(stderr, "runtime_register_venue_with_start(%d): start_ccy '%s' not in currency universe\n",
                    venue_id, start_ccy);
            return 0;
        }
    }

    if (!instruments || n_instruments <= 0) {
        fprintf(stderr, "runtime_register_venue_with_start(%d): instruments list required\n", venue_id);
        return 0;
    }

    int *mid_end = nullptr;
    int n_routes = build_tri_routes(instruments, n_instruments,
                                    const_cast<const char **>(ctx->ccys),
                                    ctx->n_ccy, start_i0, &mid_end);
    if (n_routes < 0) {
        fprintf(stderr, "runtime_register_venue_with_start(%d): failed to build routes\n", venue_id);
        return 0;
    }

    runtime_ctx::venue_book *book = nullptr;
    auto idx_it = ctx->venue_book_index.find(venue_id);
    if (idx_it != ctx->venue_book_index.end()) {
        book = ctx->venue_books[idx_it->second].get();
        if (!book) {
            if (mid_end)
                free(mid_end);
            return 0;
        }
        if (book->eng) {
            engine_stop(book->eng);
            engine_destroy(book->eng);
            book->eng = nullptr;
        }
        if (mid_end && n_routes > 0 && start_i0 >= 0) {
            book->eng = engine_create_tri(ctx->n_ccy, start_i0 + 1, mid_end, n_routes, /*one_based=*/0);
            if (!book->eng) {
                if (mid_end)
                    free(mid_end);
                return 0;
            }
        }
        ctx->engines_dirty.store(true, std::memory_order_release);
    } else {
        book = runtime_ensure_book_with_routes(ctx, venue_id, start_i0, mid_end, n_routes);
    }
    if (mid_end)
        free(mid_end);
    if (!book)
        return 0;

    if (n_routes == 0) {
        fprintf(stderr, "runtime_register_venue_with_start(%d): no triangular routes for start_ccy '%s'\n",
                venue_id, start_ccy ? start_ccy : "(default)");
    }

    ctx->use_global_engine = false;
    return 1;
}

int runtime_seal_venues(runtime_ctx *ctx) {
    if (!ctx)
        return 0;
    auto expected = runtime_ctx::Phase::INIT;
    if (!ctx->phase.compare_exchange_strong(expected, runtime_ctx::Phase::RUNNING,
                                            std::memory_order_acq_rel)) {
        return 0;
    }

    ctx->active_venue_cache.clear();
    ctx->active_venue_cache.reserve(ctx->venue_books.size());
    for (auto &bp : ctx->venue_books) {
        if (bp) {
            ctx->active_venue_cache.push_back(bp.get());
        }
    }
    ctx->venue_cache_valid = true;

    fprintf(stderr, "Venues sealed: %zu registered, cache warmed\n", ctx->venue_books.size());
    return 1;
}

uint64_t runtime_unknown_venue_drops(const runtime_ctx *ctx) {
    return ctx ? ctx->unknown_venue_drops.load(std::memory_order_relaxed) : 0;
}
