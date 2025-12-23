#include "runtime.h"
#include "routes.h"
#include "ticks.h"
#include "venue_stream.h"
#include "engine.h"
#include "../trading/pair_arb_planner.h"

#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <stdio.h>
#include <cassert>
#include <vector>
#include <atomic>
#include <string>
#include <string_view>
#include <unordered_map>
#include <memory>

#if defined(__x86_64__) || defined(_M_X64)
#include <immintrin.h>  // for _mm_pause()
#endif

// Forward declarations for PR5 seal-pattern API
int runtime_seal_venues(runtime_ctx *ctx);
int runtime_register_venue(runtime_ctx *ctx, int venue_id);

// Transparent hasher for heterogeneous lookup (avoids std::string allocation on lookup)
// This allows find() with const char* or string_view without creating a temporary std::string
struct StringHash {
    using is_transparent = void;  // Enable heterogeneous lookup

    size_t operator()(const char* s) const noexcept {
        return std::hash<std::string_view>{}(s);
    }
    size_t operator()(std::string_view s) const noexcept {
        return std::hash<std::string_view>{}(s);
    }
    size_t operator()(const std::string& s) const noexcept {
        return std::hash<std::string_view>{}(s);
    }
};

struct StringEqual {
    using is_transparent = void;  // Enable heterogeneous lookup

    bool operator()(const std::string& lhs, const std::string& rhs) const noexcept {
        return lhs == rhs;
    }
    bool operator()(const std::string& lhs, const char* rhs) const noexcept {
        return lhs == rhs;
    }
    bool operator()(const char* lhs, const std::string& rhs) const noexcept {
        return lhs == rhs;
    }
    bool operator()(const std::string& lhs, std::string_view rhs) const noexcept {
        return lhs == rhs;
    }
    bool operator()(std::string_view lhs, const std::string& rhs) const noexcept {
        return lhs == rhs;
    }
};

struct pair_idx_entry
{
    char *pair_slash; // e.g., "EUR/USD"
    int i0;
    int j0;
    int streamed; // 1 if provided as input instrument
};

struct provenance_entry
{
    int venue_id;   // source venue for this edge
    uint64_t ts_ns; // ingress timestamp of best quote
};

struct runtime_ctx
{
    int n_ccy;
    char **ccys; // owned strings

    int n_pairs;
    struct pair_idx_entry *pairs; // includes both direct and inverse entries

    int start_i0;

    matrix_t mat;
    struct provenance_entry *prov; // size n_ccy * n_ccy, parallel to matrix
    engine_t *eng;
    int n_routes;
    int *routes_mid_end; // 0-based mid/end pairs
    std::atomic<uint64_t> mat_version{0};

    struct venue_book
    {
        int venue_id;
        matrix_t mat;
        struct provenance_entry *prov; // size n_ccy * n_ccy for this venue
        std::atomic<uint64_t> version{0};
        engine_t *eng{nullptr};
    };

    std::vector<std::unique_ptr<venue_book>> venue_books;

    // Dropped tick counter (when engine ringbuffer is full)
    std::atomic<uint64_t> ingest_dropped{0};

    // Optimization #11: Hash map for O(1) pair lookup (replaces linear search)
    // Uses transparent hasher for zero-allocation const char* lookup
    std::unordered_map<std::string, int, StringHash, StringEqual> pair_index_map;

    // Optimization #12: Cached normalized pair forms
    // Uses transparent hasher for zero-allocation const char* lookup
    std::unordered_map<std::string, std::string, StringHash, StringEqual> normalized_cache;

    // Optimization #13: Pre-allocated venue book indices
    std::unordered_map<int, size_t> venue_book_index;

    // Optimization #23: Pre-allocated engine list for polling (avoids allocation on hot path)
    std::vector<engine_t*> cached_engines;

    // PR1: Thread-safe engine cache invalidation flag
    std::atomic<bool> engines_dirty{true};

    // PR5: Phase tracking for seal-pattern (immutable after RUNNING)
    enum class Phase { INIT, RUNNING };
    std::atomic<Phase> phase{Phase::INIT};

    // PR5: Counter for unknown venue drops (fail-closed diagnostics)
    std::atomic<uint64_t> unknown_venue_drops{0};
};

static char *dupstr(const char *s)
{
    if (!s)
        return NULL;
    size_t len = strlen(s);
    char *p = (char *)malloc(len + 1);
    if (p)
        memcpy(p, s, len + 1);
    return p;
}

static void free_ccys(char **ccys, int n)
{
    if (!ccys)
        return;
    for (int i = 0; i < n; ++i)
        free(ccys[i]);
    free(ccys);
}

static void free_pairs(struct pair_idx_entry *p, int n)
{
    if (!p)
        return;
    for (int i = 0; i < n; ++i)
        free(p[i].pair_slash);
    free(p);
}

static void free_prov(struct provenance_entry *p)
{
    free(p);
}

static void free_venue_books(std::vector<std::unique_ptr<runtime_ctx::venue_book>> &books)
{
    for (auto &bp : books)
    {
        if (!bp)
            continue;
        auto &b = *bp;
        if (b.eng)
        {
            engine_stop(b.eng);
            engine_destroy(b.eng);
            b.eng = nullptr;
        }
        matrix_free(&b.mat);
        free_prov(b.prov);
    }
    books.clear();
}

static void normalize_pair(const char *in, char *out, size_t out_sz)
{
    // Converts "AAA_BBB" or "AAA/BBB" to "AAA/BBB"
    size_t len = strlen(in);
    size_t w = 0;
    for (size_t r = 0; r < len && w + 1 < out_sz; ++r)
    {
        char c = in[r];
        if (c == '_')
            c = '/';
        out[w++] = c;
    }
    out[w] = '\0';
}

// Optimization #12: Cached normalize for cold-path - returns pointer to cached string
// PR0: Seal-aware - refuses to add new entries after system is RUNNING
static const char* normalize_pair_cached(runtime_ctx *ctx, const char *in)
{
    if (!ctx || !in)
        return nullptr;

    // Check cache first (always safe - read-only)
    auto it = ctx->normalized_cache.find(in);
    if (it != ctx->normalized_cache.end())
        return it->second.c_str();

    // PR0: SEAL CHECK - refuse to add new entries after RUNNING
    if (ctx->phase.load(std::memory_order_acquire) == runtime_ctx::Phase::RUNNING) {
        // Not in cache and sealed - fail-closed
        // runtime_resolve_pair() should only be called during init anyway
        static std::atomic<int> warned{0};
        if (warned.fetch_add(1, std::memory_order_relaxed) == 0) {
            fprintf(stderr, "normalize_pair_cached() miss after seal - cold path violation\n");
        }
        return nullptr;
    }

    // Not in cache - normalize and store (INIT phase only)
    char buf[64];
    normalize_pair(in, buf, sizeof(buf));
    auto [inserted_it, success] = ctx->normalized_cache.emplace(in, buf);
    return inserted_it->second.c_str();
}

static int find_pair(const struct pair_idx_entry *pairs, int n, const char *pair_slash)
{
    for (int i = 0; i < n; ++i)
    {
        if (strcmp(pairs[i].pair_slash, pair_slash) == 0)
            return i;
    }
    return -1;
}

static int find_pair_fast(const runtime_ctx *ctx, const char *pair_slash)
{
    if (!ctx || !pair_slash)
        return -1;

    // Optimization #11: O(1) hash map lookup
    auto it = ctx->pair_index_map.find(pair_slash);
    if (it != ctx->pair_index_map.end()) {
        return it->second;
    }

    // Fallback to linear search (shouldn't happen after initialization)
    return find_pair(ctx->pairs, ctx->n_pairs, pair_slash);
}

int runtime_has_pair(const runtime_ctx *ctx, const char *pair_slash)
{
    return find_pair_fast(ctx, pair_slash) >= 0;
}

int runtime_route_count(const runtime_ctx *ctx)
{
    return ctx ? ctx->n_routes : 0;
}

int runtime_route_at(const runtime_ctx *ctx, int route_id, int *mid_i0, int *end_i0)
{
    if (!ctx || route_id < 0 || route_id >= ctx->n_routes)
        return 0;
    if (!ctx->routes_mid_end)
        return 0;

    // routes_mid_end is [mid0, end0, mid1, end1, ...]
    if (mid_i0) *mid_i0 = ctx->routes_mid_end[route_id * 2];
    if (end_i0) *end_i0 = ctx->routes_mid_end[route_id * 2 + 1];
    return 1;
}

static bool parse_pair(const char *pair_slash, std::string &base, std::string &quote)
{
    if (!pair_slash)
        return false;
    const char *slash = strchr(pair_slash, '/');
    if (!slash)
        return false;
    base.assign(pair_slash, (size_t)(slash - pair_slash));
    quote.assign(slash + 1);
    const size_t MIN_LEN = 2;
    const size_t MAX_LEN = 10;
    if (base.size() < MIN_LEN || base.size() > MAX_LEN)
        return false;
    if (quote.size() < MIN_LEN || quote.size() > MAX_LEN)
        return false;
    return true;
}

static int ensure_ccy_index(char **ccys, int *n_ccy, const char *ccy)
{
    for (int i = 0; i < *n_ccy; ++i)
    {
        if (strcmp(ccys[i], ccy) == 0)
            return i;
    }
    ccys[*n_ccy] = dupstr(ccy);
    if (!ccys[*n_ccy])
        return -1;
    (*n_ccy)++;
    return *n_ccy - 1;
}

static int build_ccy_universe(const char **instruments, int n_instruments, char ***out_ccys)
{
    // worst-case allocate 2*n slots
    char **ccys = (char **)calloc((size_t)n_instruments * 2, sizeof(char *));
    if (!ccys)
        return -1;

    int n = 0;
    char buf[64];
    for (int i = 0; i < n_instruments; ++i)
    {
        normalize_pair(instruments[i], buf, sizeof(buf));
        std::string base, quote;
        if (!parse_pair(buf, base, quote))
            continue; // skip malformed
        if (ensure_ccy_index(ccys, &n, base.c_str()) < 0)
        {
            free_ccys(ccys, n);
            return -1;
        }
        if (ensure_ccy_index(ccys, &n, quote.c_str()) < 0)
        {
            free_ccys(ccys, n);
            return -1;
        }
    }

    // shrink
    char **tight = (char **)calloc((size_t)n, sizeof(char *));
    if (!tight)
    {
        free_ccys(ccys, n);
        return -1;
    }
    for (int i = 0; i < n; ++i)
        tight[i] = ccys[i];
    free(ccys);
    *out_ccys = tight;
    return n;
}

static int add_pair_entry(struct pair_idx_entry *dst, int idx, const char *pair_slash, int i0, int j0, int streamed)
{
    dst[idx].pair_slash = dupstr(pair_slash);
    if (!dst[idx].pair_slash)
        return 0;
    dst[idx].i0 = i0;
    dst[idx].j0 = j0;
    dst[idx].streamed = streamed;
    return 1;
}

static struct pair_idx_entry *build_pair_index(const char **instruments, int n_instruments, char **ccys, int n_ccy, int *out_n_pairs)
{
    // allocate up to 2*n_instruments entries (direct + inverse)
    struct pair_idx_entry *arr = (struct pair_idx_entry *)calloc((size_t)n_instruments * 2, sizeof(struct pair_idx_entry));
    if (!arr)
        return NULL;

    int count = 0;
    char buf[64];
    char inv[64];
    for (int k = 0; k < n_instruments; ++k)
    {
        normalize_pair(instruments[k], buf, sizeof(buf));
        std::string base, quote;
        if (!parse_pair(buf, base, quote))
            continue;

        int ia = -1, ib = -1;
        for (int i = 0; i < n_ccy; ++i)
        {
            if (strcmp(ccys[i], base.c_str()) == 0)
                ia = i;
            if (strcmp(ccys[i], quote.c_str()) == 0)
                ib = i;
        }
        if (ia < 0 || ib < 0)
            continue;

        if (!add_pair_entry(arr, count++, buf, ia, ib, 1))
        {
            free_pairs(arr, count);
            return NULL;
        }

        // inverse entry (not marked streamed)
        snprintf(inv, sizeof(inv), "%s/%s", quote.c_str(), base.c_str());
        if (find_pair(arr, count, inv) < 0)
        {
            if (!add_pair_entry(arr, count++, inv, ib, ia, 0))
            {
                free_pairs(arr, count);
                return NULL;
            }
        }
    }

    *out_n_pairs = count;
    return arr;
}

static int find_start_idx(char **ccys, int n_ccy, const char *start_ccy)
{
    for (int i = 0; i < n_ccy; ++i)
    {
        if (strcmp(ccys[i], start_ccy) == 0)
            return i;
    }
    return -1;
}

runtime_ctx *runtime_create(const char **instruments, int n_instruments, const char *start_ccy)
{
    if (!instruments || n_instruments <= 0 || !start_ccy)
        return NULL;

    runtime_ctx *ctx = new (std::nothrow) runtime_ctx();
    if (!ctx)
        return NULL;

    ctx->n_ccy = build_ccy_universe(instruments, n_instruments, &ctx->ccys);
    if (ctx->n_ccy <= 1 || !ctx->ccys)
    {
        fprintf(stderr, "runtime_create: build_ccy_universe failed (n_ccy=%d)\n", ctx->n_ccy);
        runtime_destroy(ctx);
        return NULL;
    }

    ctx->start_i0 = find_start_idx(ctx->ccys, ctx->n_ccy, start_ccy);
    if (ctx->start_i0 < 0)
    {
        fprintf(stderr, "runtime_create: start_ccy '%s' not found in universe (n_ccy=%d)\n", start_ccy, ctx->n_ccy);
        runtime_destroy(ctx);
        return NULL;
    }

    ctx->pairs = build_pair_index(instruments, n_instruments, ctx->ccys, ctx->n_ccy, &ctx->n_pairs);
    if (!ctx->pairs || ctx->n_pairs <= 0)
    {
        fprintf(stderr, "runtime_create: build_pair_index failed (n_pairs=%d)\n", ctx->n_pairs);
        runtime_destroy(ctx);
        return NULL;
    }

    // Optimization #11: Build hash map for O(1) pair lookup
    ctx->pair_index_map.reserve((size_t)ctx->n_pairs);
    for (int i = 0; i < ctx->n_pairs; ++i)
    {
        if (ctx->pairs[i].pair_slash)
            ctx->pair_index_map[ctx->pairs[i].pair_slash] = i;
    }

    if (!matrix_init(&ctx->mat, ctx->n_ccy))
    {
        fprintf(stderr, "runtime_create: matrix_init failed (n_ccy=%d)\n", ctx->n_ccy);
        runtime_destroy(ctx);
        return NULL;
    }

    size_t cells = (size_t)ctx->n_ccy * (size_t)ctx->n_ccy;
    ctx->prov = (struct provenance_entry *)calloc(cells, sizeof(struct provenance_entry));
    if (!ctx->prov)
    {
        fprintf(stderr, "runtime_create: prov alloc failed\n");
        runtime_destroy(ctx);
        return NULL;
    }

    // Build routes and engine
    char **pair_slash = (char **)calloc((size_t)n_instruments, sizeof(char *));
    if (!pair_slash)
    {
        runtime_destroy(ctx);
        return NULL;
    }
    // PR4: Proper partial alloc cleanup on failure
    for (int i = 0; i < n_instruments; ++i)
    {
        char buf[64];  // Increased from 32 for consistency
        normalize_pair(instruments[i], buf, sizeof(buf));
        pair_slash[i] = dupstr(buf);
        if (!pair_slash[i]) {
            // Cleanup already-allocated strings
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

    if (n_routes <= 0 || !mid_end)
    {
        fprintf(stderr, "runtime_create: build_tri_routes returned %d (mid_end=%p)\n", n_routes, (void *)mid_end);
        runtime_destroy(ctx);
        return NULL;
    }

    ctx->n_routes = n_routes;
    ctx->routes_mid_end = (int *)malloc((size_t)n_routes * 2 * sizeof(int));
    if (!ctx->routes_mid_end)
    {
        free(mid_end);
        runtime_destroy(ctx);
        return NULL;
    }
    memcpy(ctx->routes_mid_end, mid_end, (size_t)n_routes * 2 * sizeof(int));

    ctx->eng = engine_create_tri(ctx->n_ccy, ctx->start_i0 + 1, mid_end, n_routes, /*one_based=*/0);
    free(mid_end);
    if (!ctx->eng)
    {
        runtime_destroy(ctx);
        return NULL;
    }

    // PR5: Auto-register venue 0 for legacy/test API (uses venue_id=0 by default)
    runtime_register_venue(ctx, 0);

    // PR0: Pre-populate normalized_cache for all known pairs before seal
    // This ensures runtime_resolve_pair() works even after seal
    ctx->normalized_cache.reserve((size_t)ctx->n_pairs * 2);
    for (int i = 0; i < ctx->n_pairs; ++i)
    {
        if (ctx->pairs[i].pair_slash)
        {
            // Store both original and normalized forms
            ctx->normalized_cache[ctx->pairs[i].pair_slash] = ctx->pairs[i].pair_slash;
        }
    }
    // Also pre-populate for input instrument formats (with underscores)
    for (int i = 0; i < n_instruments; ++i)
    {
        char buf[64];
        normalize_pair(instruments[i], buf, sizeof(buf));
        if (ctx->normalized_cache.find(instruments[i]) == ctx->normalized_cache.end())
        {
            ctx->normalized_cache[instruments[i]] = buf;
        }
    }

    return ctx;
}

// PR5: runtime_start - auto-seals venues and starts ALL engines
int runtime_start(runtime_ctx *ctx)
{
    if (!ctx || !ctx->eng)
        return 0;

    // PR5: Auto-seal as safety net (idempotent)
    runtime_seal_venues(ctx);

    // Start main engine
    if (!engine_start(ctx->eng))
        return 0;

    // PR5: Start ALL venue book engines (moved from ensure_book)
    for (auto &bp : ctx->venue_books)
    {
        if (bp && bp->eng && !engine_start(bp->eng))
        {
            // Cleanup on failure: stop main engine
            engine_stop(ctx->eng);
            return 0;
        }
    }
    return 1;
}

void runtime_stop(runtime_ctx *ctx)
{
    if (!ctx || !ctx->eng)
        return;
    engine_stop(ctx->eng);
    for (auto &bp : ctx->venue_books)
    {
        if (bp && bp->eng)
            engine_stop(bp->eng);
    }
}

void runtime_destroy(runtime_ctx *ctx)
{
    if (!ctx)
        return;
    if (ctx->eng)
    {
        engine_stop(ctx->eng);
        engine_destroy(ctx->eng);
    }
    matrix_free(&ctx->mat);
    free_prov(ctx->prov);
    free_venue_books(ctx->venue_books);
    if (ctx->routes_mid_end)
        free(ctx->routes_mid_end);
    free_pairs(ctx->pairs, ctx->n_pairs);
    free_ccys(ctx->ccys, ctx->n_ccy);
    delete ctx;
}

// Unified should_update for both ctx->mat and venue_book->mat
static int should_update(const matrix_t *mat, const struct provenance_entry *prov,
                         int i0, int j0, double bid, double ask, uint64_t ts_ns)
{
    size_t idx = matrix_idx(mat, i0, j0);
    const struct provenance_entry *p = &prov[idx];

    if (p->ts_ns == 0)
        return 1; // nothing there yet

    if (ts_ns > p->ts_ns)
        return 1;
    if (ts_ns < p->ts_ns)
        return 0;

    // Same timestamp: prefer better price
    const double eps = 1e-12;
    if (bid > mat->BID[idx] + eps)
        return 1;
    if (ask + eps < mat->ASK[idx])
        return 1;
    return 0;
}

// PR5: ensure_book - only works during INIT phase, does NOT start engine
static runtime_ctx::venue_book *ensure_book(runtime_ctx *ctx, int venue_id)
{
    // PR5: SEAL CHECK - refuse allocation after system is RUNNING
    if (ctx->phase.load(std::memory_order_acquire) == runtime_ctx::Phase::RUNNING) {
        static std::atomic<int> warned{0};
        if (warned.fetch_add(1, std::memory_order_relaxed) == 0) {
            fprintf(stderr, "ensure_book(%d) called after seal - rejected\n", venue_id);
        }
        ctx->unknown_venue_drops.fetch_add(1, std::memory_order_relaxed);
        return nullptr;
    }

    // Optimization #13: O(1) venue book lookup via index
    auto idx_it = ctx->venue_book_index.find(venue_id);
    if (idx_it != ctx->venue_book_index.end())
    {
        return ctx->venue_books[idx_it->second].get();
    }

    auto b = std::make_unique<runtime_ctx::venue_book>();
    b->venue_id = venue_id;
    if (!matrix_init(&b->mat, ctx->n_ccy))
        return NULL;
    size_t cells = (size_t)ctx->n_ccy * (size_t)ctx->n_ccy;
    b->prov = (struct provenance_entry *)calloc(cells, sizeof(struct provenance_entry));
    if (!b->prov)
    {
        matrix_free(&b->mat);
        return NULL;
    }
    if (ctx->routes_mid_end && ctx->n_routes > 0)
    {
        // PR5: CREATE engine but DO NOT START (runtime_start() is the only starter)
        b->eng = engine_create_tri(ctx->n_ccy, ctx->start_i0 + 1, ctx->routes_mid_end, ctx->n_routes, /*one_based=*/0);
        if (!b->eng)
        {
            matrix_free(&b->mat);
            free_prov(b->prov);
            return NULL;
        }
        // REMOVED: engine_start(b->eng) - moved to runtime_start()
    }

    // Add to vector and update index
    size_t new_idx = ctx->venue_books.size();
    ctx->venue_books.push_back(std::move(b));
    ctx->venue_book_index[venue_id] = new_idx;

    // PR1: Mark engine cache dirty when new venue added (atomic)
    ctx->engines_dirty.store(true, std::memory_order_release);

    return ctx->venue_books.back().get();
}

static const runtime_ctx::venue_book *find_book(const runtime_ctx *ctx, int venue_id)
{
    if (!ctx)
        return nullptr;

    // Optimization #13: O(1) venue book lookup via index
    auto idx_it = ctx->venue_book_index.find(venue_id);
    if (idx_it != ctx->venue_book_index.end())
    {
        return ctx->venue_books[idx_it->second].get();
    }
    return nullptr;
}

// ============================================================
// ZERO-STRING HOT PATH API IMPLEMENTATION
// ============================================================

int runtime_resolve_pair(runtime_ctx *ctx, const char *sym, resolved_pair_t *out)
{
    // Input validation (cold path - OK to have checks)
    if (!ctx || !sym || !out) {
        return 0;
    }

    // Initialize output to invalid state
    out->i0 = -1;
    out->j0 = -1;
    out->pair_idx = -1;
    out->valid = 0;

    // Normalize symbol (cold path - string ops OK here)
    const char* pair_slash = normalize_pair_cached(ctx, sym);
    if (!pair_slash) {
        return 0;
    }

    // Find pair index
    int idx = find_pair_fast(ctx, pair_slash);
    if (idx < 0) {
        return 0;
    }

    // Fill output
    out->i0 = ctx->pairs[idx].i0;
    out->j0 = ctx->pairs[idx].j0;
    out->pair_idx = idx;
    out->valid = 1;

    return 1;
}

// Internal: Apply tick by indices (no string operations)
// PR2: Correct seqlock ordering (acquire on begin, release on end)
// PR5: Uses find_book() instead of ensure_book() - ctx->mat ALWAYS updated
static void apply_tick_by_indices(runtime_ctx *ctx, int venue_id,
                                   int i0, int j0,
                                   double bid, double ask,
                                   uint64_t ingress_ts)
{
    // SEAL INVARIANT: After runtime_start(), all maps are immutable
    // This assert catches "forgot to call runtime_start()" bugs in debug builds
    assert(ctx->phase.load(std::memory_order_relaxed) == runtime_ctx::Phase::RUNNING &&
           "apply_tick called before runtime_start() - seal invariant violated");

    // Normalize to matrix convention (same as apply_tick):
    // ask[row][col] = cost in "row" currency to buy 1 unit of "col".
    // bid[row][col] = units of "col" received when selling 1 unit of "row".
    double bid_ab = bid;            // sell 1 base (i0) -> get bid_ab quote (j0)
    double ask_a_per_b = 1.0 / ask; // cost in base to buy 1 quote

    // PR2: Update global matrix with correct seqlock ordering
    ctx->mat_version.fetch_add(1, std::memory_order_acquire);  // begin (odd) - prevents reordering
    if (should_update(&ctx->mat, ctx->prov, i0, j0, bid_ab, ask_a_per_b, ingress_ts))
    {
        size_t k = matrix_idx(&ctx->mat, i0, j0);
        ctx->prov[k].venue_id = venue_id;
        ctx->prov[k].ts_ns = ingress_ts;
        matrix_update_pair(&ctx->mat, i0, j0, bid_ab, ask_a_per_b);
        if (!engine_push_tick(ctx->eng, i0 + 1, j0 + 1, venue_id, bid_ab, ask_a_per_b, ingress_ts))
            ctx->ingest_dropped.fetch_add(1, std::memory_order_relaxed);
    }
    ctx->mat_version.fetch_add(1, std::memory_order_release);  // end (even) - publishes data

    // PR5: Per-venue book maintenance - uses find_book (read-only after seal)
    // ctx->mat is ALWAYS updated above, only venue book is conditional
    if (venue_id >= 0)
    {
        auto *book = const_cast<runtime_ctx::venue_book*>(find_book(ctx, venue_id));
        if (book)
        {
            // PR2: Correct seqlock ordering for venue book
            book->version.fetch_add(1, std::memory_order_acquire);  // begin (odd)
            if (should_update(&book->mat, book->prov, i0, j0, bid_ab, ask_a_per_b, ingress_ts))
            {
                size_t k = matrix_idx(&book->mat, i0, j0);
                book->prov[k].venue_id = venue_id;
                book->prov[k].ts_ns = ingress_ts;
                matrix_update_pair(&book->mat, i0, j0, bid_ab, ask_a_per_b);
                if (book->eng && !engine_push_tick(book->eng, i0 + 1, j0 + 1, venue_id, bid_ab, ask_a_per_b, ingress_ts))
                    ctx->ingest_dropped.fetch_add(1, std::memory_order_relaxed);
            }
            book->version.fetch_add(1, std::memory_order_release);  // end (even)
        }
        else
        {
            // PR5: Unknown venue - count but don't fail (ctx->mat already updated)
            ctx->unknown_venue_drops.fetch_add(1, std::memory_order_relaxed);
        }
    }
}

int runtime_push_tick_by_indices(runtime_ctx *ctx,
                                  int i0, int j0,
                                  int venue_id,
                                  double bid, double ask,
                                  uint64_t ts_ns)
{
    // FAIL-CLOSED: Null check
    if (!ctx) [[unlikely]] {
        return 0;
    }

    // FAIL-CLOSED: Bounds check
    const int n = ctx->n_ccy;
    if (i0 < 0 || i0 >= n || j0 < 0 || j0 >= n) [[unlikely]] {
        return 0;
    }

    // FAIL-CLOSED: Diagonal check (no self-pair)
    if (i0 == j0) [[unlikely]] {
        return 0;
    }

    // FAIL-CLOSED: NaN/INF check
    if (!isfinite(bid) || !isfinite(ask)) [[unlikely]] {
        return 0;
    }

    // FAIL-CLOSED: Price sanity
    if (!(bid > 0.0) || !(ask > 0.0)) [[unlikely]] {
        return 0;
    }
    if (bid > ask) [[unlikely]] {
        return 0;
    }

    // Get timestamp (caller can provide 0 to use current time)
    uint64_t ingress_ts = ts_ns ? ts_ns : ticks_now_ns();

    // Apply tick - NO STRING OPERATIONS
    apply_tick_by_indices(ctx, venue_id, i0, j0, bid, ask, ingress_ts);
    return 1;
}

int runtime_push_full(runtime_ctx *ctx, const double *BID, const double *ASK)
{
    if (!ctx || !BID || !ASK)
        return 0;
    int n = ctx->n_ccy;
    uint64_t now = ticks_now_ns();

    // FAST PATH: Direct engine push (like old FX system)
    // Bypasses async queue for synchronous bulk updates
    for (int i = 0; i < n; ++i)
    {
        for (int j = 0; j < n; ++j)
        {
            double b = BID[(size_t)i * (size_t)n + (size_t)j];
            double a = ASK[(size_t)i * (size_t)n + (size_t)j];
            if (isfinite(b) && isfinite(a) && b > 0.0 && a > 0.0)
            {
                // Direct push to engine (lock-free ringbuffer)
                // venue_id = -1 for benchmark/backtest (no specific venue)
                engine_push_tick(ctx->eng, i + 1, j + 1, /*venue_id=*/-1, b, a, now);
            }
        }
    }
    return 1;
}

int runtime_poll(runtime_ctx *ctx, result_t *out, size_t cap, size_t *out_n)
{
    if (!ctx || !out || cap == 0 || !out_n)
        return 0;

    // Optimization #23: Use cached engine list (avoids allocation on hot path)
    // PR1: Thread-safe check using atomic
    if (ctx->engines_dirty.load(std::memory_order_acquire))
    {
        ctx->cached_engines.clear();
        ctx->cached_engines.reserve(1 + ctx->venue_books.size());
        if (ctx->eng)
            ctx->cached_engines.push_back(ctx->eng);
        for (auto &bp : ctx->venue_books)
        {
            if (bp && bp->eng)
                ctx->cached_engines.push_back(bp->eng);
        }
        ctx->engines_dirty.store(false, std::memory_order_release);
    }

    size_t n = 0;
    result_t r;

    // Optimization #24 & #25: Drain fully from each engine before moving to next
    // This improves cache locality by processing all results from one engine at a time
    for (auto *eng : ctx->cached_engines)
    {
        if (!eng)
            continue;

        // Batch drain: pop all available results from this engine
        while (n < cap && engine_pop_result(eng, &r))
        {
            if (r.executable)
            {
                // CRITICAL: Reject cross-venue triangular routes
                // Pair arbitrage (2-leg) can cross venues, but triangular (3-leg) must be intra-venue
                // All 3 legs must be on the same venue for atomic execution
                if (r.leg1_venue_id != r.leg2_venue_id || r.leg2_venue_id != r.leg3_venue_id)
                {
                    // Cross-venue triangular route - skip (can't execute atomically)
                    continue;
                }
                out[n++] = r;
            }
        }
    }

    *out_n = n;
    return 1;
}

int runtime_ccy_count(const runtime_ctx *ctx)
{
    return ctx ? ctx->n_ccy : 0;
}

const char *runtime_ccy_at(const runtime_ctx *ctx, int idx0)
{
    if (!ctx || idx0 < 0 || idx0 >= ctx->n_ccy)
        return NULL;
    return ctx->ccys[idx0];
}

engine_t *runtime_engine(const runtime_ctx *ctx)
{
    return ctx ? ctx->eng : NULL;
}

int runtime_start_index(const runtime_ctx *ctx)
{
    return ctx ? ctx->start_i0 : -1;
}

int runtime_find_streamed_pair(const runtime_ctx *ctx, int from_idx, int to_idx, char *out_instr, size_t out_sz, int *out_inverted)
{
    if (!ctx || !out_instr || out_sz == 0)
        return 0;
    if (from_idx < 0 || to_idx < 0 || from_idx >= ctx->n_ccy || to_idx >= ctx->n_ccy)
        return 0;

    int direct_idx = -1;
    int inverse_idx = -1;

    for (int i = 0; i < ctx->n_pairs; ++i)
    {
        const struct pair_idx_entry *p = &ctx->pairs[i];
        if (!p->streamed)
            continue;
        if (p->i0 == from_idx && p->j0 == to_idx)
        {
            direct_idx = i;
            break;
        }
        if (p->i0 == to_idx && p->j0 == from_idx)
        {
            inverse_idx = i;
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
    for (const char *p = slash; *p && w + 1 < out_sz; ++p)
    {
        out_instr[w++] = (*p == '/') ? '_' : *p;
    }
    out_instr[w] = '\0';

    if (out_inverted)
        *out_inverted = inverted;
    return 1;
}

int runtime_venue_book_count(const runtime_ctx *ctx)
{
    return ctx ? (int)ctx->venue_books.size() : 0;
}

// PR3: Bounded spin with fail-closed behavior
int runtime_venue_best(const runtime_ctx *ctx, int venue_id, int from_idx, int to_idx,
                       double *bid, double *ask, uint64_t *ts_ns)
{
    if (!ctx || from_idx < 0 || to_idx < 0 || from_idx >= ctx->n_ccy || to_idx >= ctx->n_ccy)
        return 0;
    const auto *b = find_book(ctx, venue_id);
    if (!b)
        return 0;

    constexpr int MAX_SPINS = 10000;

    for (int spins = 0; spins < MAX_SPINS; ++spins)
    {
        uint64_t v1 = b->version.load(std::memory_order_acquire);
        if (v1 & 1) {
            // Writer active - pause and retry
            #if defined(__x86_64__) || defined(_M_X64)
                _mm_pause();
            #elif defined(__aarch64__)
                __asm__ __volatile__("yield" ::: "memory");
            #endif
            // PR3: NO std::this_thread::yield() - causes scheduler jitter
            continue;
        }

        size_t k = matrix_idx(&b->mat, from_idx, to_idx);
        double bval = b->mat.BID[k];
        double aval = b->mat.ASK[k];
        uint64_t t = b->prov ? b->prov[k].ts_ns : 0;

        uint64_t v2 = b->version.load(std::memory_order_acquire);

        // Accept only if v1 == v2 AND v2 is even (no writer active)
        if (v1 == v2 && !(v2 & 1)) {
            if (!(bval > 0.0) || !(aval > 0.0))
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

    // PR3: Timeout - FAIL-CLOSED
    return 0;
}

void runtime_engine_stats(const runtime_ctx *ctx, engine_stats_t *out)
{
    if (!ctx || !out)
        return;
    engine_get_stats(ctx->eng, out);
}

uint64_t runtime_ingest_dropped(const runtime_ctx *ctx)
{
    return ctx ? ctx->ingest_dropped.load(std::memory_order_relaxed) : 0;
}

void runtime_ingest_reset(runtime_ctx *ctx)
{
    if (ctx)
        ctx->ingest_dropped.store(0, std::memory_order_relaxed);
}

// ============================================================
// SYNCHRONOUS (INLINE) EVALUATION API - Sub-microsecond latency
// ============================================================
// This function combines tick push + route evaluation in ONE call.
// No queues, no threads, no context switches.
//
// Typical latency: 200-800ns (vs ~9μs for async path)
// PR2: Correct seqlock ordering (acquire on begin, release on end)
// PR5: Uses find_book() instead of ensure_book()
// ============================================================
int runtime_push_tick_sync_by_indices(runtime_ctx *ctx,
                                       int i0, int j0,
                                       int venue_id,
                                       double bid, double ask,
                                       uint64_t ts_ns,
                                       result_t *out, size_t cap,
                                       size_t *out_n)
{
    // Null checks
    if (!ctx || !out || !out_n || cap == 0) [[unlikely]]
        return 0;

    // SEAL INVARIANT: All maps must be immutable (read-only) during tick processing
    assert(ctx->phase.load(std::memory_order_relaxed) == runtime_ctx::Phase::RUNNING &&
           "push_tick_sync called before runtime_start() - seal invariant violated");

    // Bounds check
    const int n = ctx->n_ccy;
    if (i0 < 0 || i0 >= n || j0 < 0 || j0 >= n) [[unlikely]]
        return 0;

    // Diagonal check (no self-pair)
    if (i0 == j0) [[unlikely]]
        return 0;

    // Price validation
    if (!(bid > 0.0) || !(ask > 0.0) || !isfinite(bid) || !isfinite(ask)) [[unlikely]]
        return 0;

    if (bid > ask) [[unlikely]]
        return 0;

    *out_n = 0;

    // Normalize to matrix convention (same as apply_tick)
    double bid_ab = bid;            // sell 1 base (i0) -> get bid_ab quote (j0)
    double ask_a_per_b = 1.0 / ask; // cost in base to buy 1 quote

    uint64_t ingress_ts = ts_ns ? ts_ns : ticks_now_ns();

    // PR5: Populate venue_books using find_book (read-only after seal)
    if (venue_id >= 0)
    {
        auto *book = const_cast<runtime_ctx::venue_book*>(find_book(ctx, venue_id));
        if (book)
        {
            // PR2: Correct seqlock ordering
            book->version.fetch_add(1, std::memory_order_acquire);  // begin (odd)
            size_t k = matrix_idx(&book->mat, i0, j0);
            book->prov[k].venue_id = venue_id;
            book->prov[k].ts_ns = ingress_ts;
            matrix_update_pair(&book->mat, i0, j0, bid_ab, ask_a_per_b);
            book->version.fetch_add(1, std::memory_order_release);  // end (even)
        }
        else
        {
            // PR5: Unknown venue - count but don't fail
            ctx->unknown_venue_drops.fetch_add(1, std::memory_order_relaxed);
        }
    }

    // Directly evaluate using engine sync API
    int rc = engine_eval_tick_sync(ctx->eng, i0 + 1, j0 + 1, venue_id,
                                   bid_ab, ask_a_per_b, ingress_ts,
                                   out, cap, out_n);
    if (rc && *out_n > 0)
    {
        // Filter out cross-venue triangular routes
        // Pair arbitrage (2-leg) can cross venues, but triangular (3-leg) must be intra-venue
        size_t write_idx = 0;
        for (size_t i = 0; i < *out_n; ++i)
        {
            const result_t &r = out[i];
            // All 3 legs must be on the same venue for atomic execution
            if (r.leg1_venue_id == r.leg2_venue_id && r.leg2_venue_id == r.leg3_venue_id)
            {
                if (write_idx != i)
                    out[write_idx] = out[i];
                write_idx++;
            }
        }
        *out_n = write_idx;
    }
    return rc;
}

size_t runtime_queue_results(runtime_ctx *ctx, const result_t *results, size_t n)
{
    if (!ctx || !ctx->eng || !results || n == 0)
        return 0;
    return engine_push_results(ctx->eng, results, n);
}

// ============================================================
// CROSS-VENUE PAIR ARBITRAGE POLLING
// ============================================================
// Unlike triangular arb (intra-venue only), pair arb can cross venues.
// Buy on venue A where ask is low, sell on venue B where bid is high.
// ============================================================
size_t runtime_poll_pair_arb(runtime_ctx *ctx,
                             const pair_arb_cfg *cfg,
                             pair_arb_result *out, size_t cap)
{
    if (!ctx || !cfg || !out || cap == 0)
        return 0;

    // Collect all streamed pairs
    std::vector<std::string> pairs;
    pairs.reserve((size_t)ctx->n_pairs);
    for (int i = 0; i < ctx->n_pairs; ++i)
    {
        const struct pair_idx_entry *p = &ctx->pairs[i];
        if (p->streamed && p->pair_slash)
        {
            pairs.push_back(p->pair_slash);
        }
    }

    if (pairs.empty())
        return 0;

    // Collect all active venue IDs
    std::vector<int> venues;
    venues.reserve(ctx->venue_books.size());
    for (const auto &bp : ctx->venue_books)
    {
        if (bp)
            venues.push_back(bp->venue_id);
    }

    if (venues.size() < 2)
        return 0;  // Need at least 2 venues for cross-venue arb

    // Call the pair arbitrage planner
    std::vector<pair_arb_result> results;
    results.reserve(cap);
    size_t found = plan_pair_arbitrage(ctx, pairs, venues, *cfg, results);

    // Copy to output buffer
    size_t copied = std::min(found, cap);
    for (size_t i = 0; i < copied; ++i)
    {
        out[i] = results[i];
    }

    return copied;
}

// ============================================================
// PR5: SEAL-PATTERN API
// ============================================================

int runtime_register_venue(runtime_ctx *ctx, int venue_id)
{
    if (!ctx || venue_id < 0)
        return 0;
    if (ctx->phase.load(std::memory_order_acquire) == runtime_ctx::Phase::RUNNING) {
        fprintf(stderr, "runtime_register_venue(%d) called after seal\n", venue_id);
        return 0;
    }
    return ensure_book(ctx, venue_id) != nullptr ? 1 : 0;
}

int runtime_seal_venues(runtime_ctx *ctx)
{
    if (!ctx)
        return 0;
    auto expected = runtime_ctx::Phase::INIT;
    if (!ctx->phase.compare_exchange_strong(expected, runtime_ctx::Phase::RUNNING,
                                            std::memory_order_acq_rel)) {
        return 0;  // Already sealed
    }
    fprintf(stderr, "Venues sealed: %zu registered\n", ctx->venue_books.size());
    return 1;
}

uint64_t runtime_unknown_venue_drops(const runtime_ctx *ctx)
{
    return ctx ? ctx->unknown_venue_drops.load(std::memory_order_relaxed) : 0;
}
