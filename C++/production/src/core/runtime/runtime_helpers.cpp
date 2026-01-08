// Runtime helper functions - Memory management and pair/currency operations
// Extracted from runtime.cpp for better organization

#include "runtime/runtime_internal.h"
#include "core/config/params.h"

// =============================================================================
// Memory Management Helpers
// =============================================================================

char *runtime_dupstr(const char *s) {
    if (!s)
        return NULL;
    size_t len = strlen(s);
    char *p = (char *)malloc(len + 1);
    if (p)
        memcpy(p, s, len + 1);
    return p;
}

void runtime_free_ccys(char **ccys, int n) {
    if (!ccys)
        return;
    for (int i = 0; i < n; ++i)
        free(ccys[i]);
    free(ccys);
}

void runtime_free_pairs(struct pair_idx_entry *p, int n) {
    if (!p)
        return;
    for (int i = 0; i < n; ++i)
        free(p[i].pair_slash);
    free(p);
}

void runtime_free_prov(struct provenance_entry *p) {
    free(p);
}

void runtime_free_audit(struct audit_quote_entry *a) {
    free(a);
}

void runtime_free_venue_books(std::vector<std::unique_ptr<runtime_ctx::venue_book>> &books) {
    for (auto &bp : books) {
        if (!bp)
            continue;
        auto &b = *bp;
        if (b.eng) {
            engine_stop(b.eng);
            engine_destroy(b.eng);
            b.eng = nullptr;
        }
        matrix_free(&b.mat);
        runtime_free_prov(b.prov);
        runtime_free_audit(b.audit);
    }
    books.clear();
}

// =============================================================================
// Pair Normalization and Lookup
// =============================================================================

void runtime_normalize_pair(const char *in, char *out, size_t out_sz) {
    // Converts "AAA_BBB" or "AAA/BBB" to "AAA/BBB"
    size_t len = strlen(in);
    size_t w = 0;
    for (size_t r = 0; r < len && w + 1 < out_sz; ++r) {
        char c = in[r];
        if (c == '_')
            c = '/';
        out[w++] = c;
    }
    out[w] = '\0';
}

const char* runtime_normalize_pair_cached(runtime_ctx *ctx, const char *in) {
    if (!ctx || !in) [[unlikely]]
        return nullptr;

    // Check cache first (always safe - read-only)
    auto it = ctx->normalized_cache.find(in);
    if (it != ctx->normalized_cache.end()) [[likely]]
        return it->second.c_str();

    // SEAL CHECK - refuse to add new entries after RUNNING
    if (ctx->phase.load(std::memory_order_acquire) == runtime_ctx::Phase::RUNNING) {
        static std::atomic<int> warned{0};
        if (warned.fetch_add(1, std::memory_order_relaxed) == 0) {
            fprintf(stderr, "normalize_pair_cached() miss after seal - cold path violation\n");
        }
        return nullptr;
    }

    // Not in cache - normalize and store (INIT phase only)
    char buf[params::buffers::TEMP_FORMAT_BUFFER];
    runtime_normalize_pair(in, buf, sizeof(buf));

    // Acquire spinlock for insertion
    bool expected = false;
    while (!ctx->normalized_cache_inserting.compare_exchange_weak(
               expected, true,
               std::memory_order_acquire,
               std::memory_order_relaxed)) {
        expected = false;
#if defined(__x86_64__) || defined(_M_X64)
        _mm_pause();
#elif defined(__aarch64__)
        asm volatile("yield" ::: "memory");
#endif
    }

    // Double-check after acquiring lock
    auto it2 = ctx->normalized_cache.find(in);
    if (it2 != ctx->normalized_cache.end()) {
        ctx->normalized_cache_inserting.store(false, std::memory_order_release);
        return it2->second.c_str();
    }

    // Insert under lock
    auto [inserted_it, success] = ctx->normalized_cache.emplace(in, buf);
    ctx->normalized_cache_inserting.store(false, std::memory_order_release);
    return inserted_it->second.c_str();
}

int runtime_find_pair(const struct pair_idx_entry *pairs, int n, const char *pair_slash) {
    for (int i = 0; i < n; ++i) {
        if (strcmp(pairs[i].pair_slash, pair_slash) == 0)
            return i;
    }
    return -1;
}

[[gnu::always_inline]]
int runtime_find_pair_fast(const runtime_ctx *ctx, const char *pair_slash) {
    if (!ctx || !pair_slash) [[unlikely]]
        return -1;

    // O(1) hash map lookup
    auto it = ctx->pair_index_map.find(pair_slash);
    if (it != ctx->pair_index_map.end()) [[likely]] {
        return it->second;
    }

    // Fallback to linear search
    return runtime_find_pair(ctx->pairs, ctx->n_pairs, pair_slash);
}

int runtime_find_ccy_index(const runtime_ctx *ctx, const char *ccy) {
    if (!ctx || !ccy || !*ccy)
        return -1;

    // O(1) hash map lookup
    auto it = ctx->currency_index_map.find(ccy);
    if (it != ctx->currency_index_map.end()) [[likely]] {
        return it->second;
    }
    return -1;
}

// =============================================================================
// Pair/Currency Building
// =============================================================================

bool runtime_parse_pair(const char *pair_slash, std::string &base, std::string &quote) {
    if (!pair_slash)
        return false;
    const char *slash = strchr(pair_slash, '/');
    if (!slash)
        return false;
    base.assign(pair_slash, (size_t)(slash - pair_slash));
    quote.assign(slash + 1);
    const size_t MIN_LEN = params::buffers::CURRENCY_MIN_LENGTH;
    const size_t MAX_LEN = params::buffers::CURRENCY_MAX_LENGTH;
    if (base.size() < MIN_LEN || base.size() > MAX_LEN)
        return false;
    if (quote.size() < MIN_LEN || quote.size() > MAX_LEN)
        return false;
    return true;
}

int runtime_ensure_ccy_index(char **ccys, int *n_ccy, const char *ccy) {
    for (int i = 0; i < *n_ccy; ++i) {
        if (strcmp(ccys[i], ccy) == 0)
            return i;
    }
    ccys[*n_ccy] = runtime_dupstr(ccy);
    if (!ccys[*n_ccy])
        return -1;
    (*n_ccy)++;
    return *n_ccy - 1;
}

int runtime_build_ccy_universe(const char **instruments, int n_instruments, char ***out_ccys) {
    char **ccys = (char **)calloc((size_t)n_instruments * 2, sizeof(char *));
    if (!ccys)
        return -1;

    int n = 0;
    char buf[params::buffers::TEMP_FORMAT_BUFFER];
    for (int i = 0; i < n_instruments; ++i) {
        runtime_normalize_pair(instruments[i], buf, sizeof(buf));
        std::string base, quote;
        if (!runtime_parse_pair(buf, base, quote))
            continue;
        if (runtime_ensure_ccy_index(ccys, &n, base.c_str()) < 0) {
            runtime_free_ccys(ccys, n);
            return -1;
        }
        if (runtime_ensure_ccy_index(ccys, &n, quote.c_str()) < 0) {
            runtime_free_ccys(ccys, n);
            return -1;
        }
    }

    // shrink
    char **tight = (char **)calloc((size_t)n, sizeof(char *));
    if (!tight) {
        runtime_free_ccys(ccys, n);
        return -1;
    }
    for (int i = 0; i < n; ++i)
        tight[i] = ccys[i];
    free(ccys);
    *out_ccys = tight;
    return n;
}

int runtime_add_pair_entry(struct pair_idx_entry *dst, int idx, const char *pair_slash, int i0, int j0, int streamed) {
    dst[idx].pair_slash = runtime_dupstr(pair_slash);
    if (!dst[idx].pair_slash)
        return 0;
    dst[idx].i0 = i0;
    dst[idx].j0 = j0;
    dst[idx].streamed = streamed;
    return 1;
}

struct pair_idx_entry *runtime_build_pair_index(const char **instruments, int n_instruments, char **ccys, int n_ccy, int *out_n_pairs) {
    struct pair_idx_entry *arr = (struct pair_idx_entry *)calloc((size_t)n_instruments * 2, sizeof(struct pair_idx_entry));
    if (!arr)
        return NULL;

    int count = 0;
    char buf[params::buffers::TEMP_FORMAT_BUFFER];
    char inv[params::buffers::TEMP_FORMAT_BUFFER];
    for (int k = 0; k < n_instruments; ++k) {
        runtime_normalize_pair(instruments[k], buf, sizeof(buf));
        std::string base, quote;
        if (!runtime_parse_pair(buf, base, quote))
            continue;

        int ia = -1, ib = -1;
        for (int i = 0; i < n_ccy; ++i) {
            if (strcmp(ccys[i], base.c_str()) == 0)
                ia = i;
            if (strcmp(ccys[i], quote.c_str()) == 0)
                ib = i;
        }
        if (ia < 0 || ib < 0)
            continue;

        if (!runtime_add_pair_entry(arr, count++, buf, ia, ib, 1)) {
            runtime_free_pairs(arr, count);
            return NULL;
        }

        // inverse entry
        snprintf(inv, sizeof(inv), "%s/%s", quote.c_str(), base.c_str());
        if (runtime_find_pair(arr, count, inv) < 0) {
            if (!runtime_add_pair_entry(arr, count++, inv, ib, ia, 0)) {
                runtime_free_pairs(arr, count);
                return NULL;
            }
        }
    }

    *out_n_pairs = count;
    return arr;
}

int runtime_find_start_idx(char **ccys, int n_ccy, const char *start_ccy) {
    for (int i = 0; i < n_ccy; ++i) {
        if (strcmp(ccys[i], start_ccy) == 0)
            return i;
    }
    return -1;
}

// =============================================================================
// Venue Book Management
// =============================================================================

runtime_ctx::venue_book *runtime_ensure_book_with_routes(runtime_ctx *ctx, int venue_id,
                                                          int start_i0,
                                                          const int *routes_mid_end,
                                                          int n_routes) {
    // SEAL CHECK - refuse allocation after system is RUNNING
    if (ctx->phase.load(std::memory_order_acquire) == runtime_ctx::Phase::RUNNING) {
        static std::atomic<int> warned{0};
        if (warned.fetch_add(1, std::memory_order_relaxed) == 0) {
            fprintf(stderr, "ensure_book(%d) called after seal - rejected\n", venue_id);
        }
        ctx->unknown_venue_drops.fetch_add(1, std::memory_order_relaxed);
        return nullptr;
    }

    // O(1) venue book lookup
    auto idx_it = ctx->venue_book_index.find(venue_id);
    if (idx_it != ctx->venue_book_index.end()) {
        return ctx->venue_books[idx_it->second].get();
    }

    auto b = std::make_unique<runtime_ctx::venue_book>();
    b->venue_id = venue_id;
    if (!matrix_init(&b->mat, ctx->n_ccy))
        return NULL;
    size_t cells = (size_t)ctx->n_ccy * (size_t)ctx->n_ccy;
    b->prov = (struct provenance_entry *)calloc(cells, sizeof(struct provenance_entry));
    if (!b->prov) {
        matrix_free(&b->mat);
        return NULL;
    }
    b->audit = (struct audit_quote_entry *)calloc(cells, sizeof(struct audit_quote_entry));
    if (!b->audit) {
        matrix_free(&b->mat);
        runtime_free_prov(b->prov);
        return NULL;
    }
    if (routes_mid_end && n_routes > 0 && start_i0 >= 0) {
        b->eng = engine_create_tri(ctx->n_ccy, start_i0 + 1, routes_mid_end, n_routes, /*one_based=*/0);
        if (!b->eng) {
            matrix_free(&b->mat);
            runtime_free_prov(b->prov);
            runtime_free_audit(b->audit);
            return NULL;
        }
    }

    size_t new_idx = ctx->venue_books.size();
    ctx->venue_books.push_back(std::move(b));
    ctx->venue_book_index[venue_id] = new_idx;

    // Optimization #13b: Populate O(1) array for venue_ids 0-15
    runtime_ctx::venue_book* book_ptr = ctx->venue_books.back().get();
    if (venue_id >= 0 && venue_id < runtime_ctx::MAX_VENUE_ARRAY_SIZE) {
        ctx->venue_book_array[venue_id] = book_ptr;
    }

    ctx->engines_dirty.store(true, std::memory_order_release);

    return book_ptr;
}

runtime_ctx::venue_book *runtime_ensure_book(runtime_ctx *ctx, int venue_id) {
    return runtime_ensure_book_with_routes(ctx, venue_id, ctx->start_i0, ctx->routes_mid_end, ctx->n_routes);
}

[[gnu::always_inline]]
const runtime_ctx::venue_book *runtime_find_book(const runtime_ctx *ctx, int venue_id) {
    if (!ctx) [[unlikely]]
        return nullptr;

    // Optimization #13b: O(1) array lookup for common venue_ids (0-15)
    if (venue_id >= 0 && venue_id < runtime_ctx::MAX_VENUE_ARRAY_SIZE) [[likely]] {
        return ctx->venue_book_array[venue_id];
    }

    // Fallback to hash map for venue_ids >= 16
    auto idx_it = ctx->venue_book_index.find(venue_id);
    if (idx_it != ctx->venue_book_index.end()) [[likely]] {
        return ctx->venue_books[idx_it->second].get();
    }
    return nullptr;
}

// =============================================================================
// Matrix Updates
// =============================================================================

int runtime_should_update(const matrix_t *mat, const struct provenance_entry *prov,
                          int i0, int j0, double bid, double ask, tick_time_t ts_cycles) {
    size_t idx = matrix_idx(mat, i0, j0);
    const struct provenance_entry *p = &prov[idx];

    if (p->ts_cycles == 0)
        return 1; // nothing there yet

    if (ts_cycles > p->ts_cycles)
        return 1;
    if (ts_cycles < p->ts_cycles)
        return 0;

    // Same timestamp: prefer better price
    const double eps = params::tuning::FLOAT_COMPARE_EPSILON;
    if (bid > mat->BID[idx] + eps)
        return 1;
    if (ask + eps < mat->ASK[idx])
        return 1;
    return 0;
}

void runtime_update_pair_with_inverse(matrix_t *mat, struct provenance_entry *prov,
                                       int i0, int j0, int venue_id, tick_time_t ts_cycles,
                                       double bid_ab, double ask_a_per_b, double ask_ab) {
    size_t k = matrix_idx(mat, i0, j0);
    size_t k_inv = matrix_idx(mat, j0, i0);

    if (prov) {
        prov[k].venue_id = venue_id;
        prov[k].ts_cycles = ts_cycles;
        prov[k_inv].venue_id = venue_id;
        prov[k_inv].ts_cycles = ts_cycles;
    }

    // Direct: i0 -> j0
    mat->BID[k] = bid_ab;
    mat->ASK[k] = ask_a_per_b;

    // Inverse: j0 -> i0
    mat->BID[k_inv] = ask_a_per_b;
    mat->ASK[k_inv] = ask_ab;
}
