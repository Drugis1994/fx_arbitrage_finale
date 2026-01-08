#pragma once
// Runtime internal types - shared between runtime*.cpp implementation files
// NOT for external use - include runtime.h for public API

#include "runtime/runtime.h"
#include "engine/routes.h"
#include "utils/ticks.h"
#include "venue/venue_stream.h"
#include "engine/engine.h"
#include "utils/fast_math.h"
#include "engine/matrix.h"
#include "planning/pair_arb_planner.h"
#include "core/config/params.h"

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

// =============================================================================
// Transparent hasher for heterogeneous lookup (avoids std::string allocation)
// =============================================================================
struct StringHash {
    using is_transparent = void;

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
    using is_transparent = void;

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

// =============================================================================
// Internal data structures
// =============================================================================
struct pair_idx_entry {
    char *pair_slash; // e.g., "EUR/USD"
    int i0;
    int j0;
    int streamed; // 1 if provided as input instrument
};

struct provenance_entry {
    int venue_id;   // source venue for this edge
    tick_time_t ts_cycles; // ingress timestamp of best quote (cycles)
};

struct audit_quote_entry {
    double bid;
    double ask;
    tick_time_t ts_local_cycles;
    tick_time_t ts_exchange_cycles;
    uint8_t source;
    uint8_t _pad[7];
};

// =============================================================================
// runtime_ctx - Full internal structure definition
// =============================================================================
struct runtime_ctx {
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

    struct venue_book {
        int venue_id;
        matrix_t mat;
        struct provenance_entry *prov; // size n_ccy * n_ccy for this venue
        struct audit_quote_entry *audit; // size n_ccy * n_ccy for audit logging
        std::atomic<uint64_t> version{0};
        engine_t *eng{nullptr};
    };

    std::vector<std::unique_ptr<venue_book>> venue_books;

    // Dropped tick counter (when engine ringbuffer is full)
    std::atomic<uint64_t> ingest_dropped{0};

    // Optimization #11: Hash map for O(1) pair lookup
    std::unordered_map<std::string, int, StringHash, StringEqual> pair_index_map;

    // Optimization #12: Cached normalized pair forms
    std::unordered_map<std::string, std::string, StringHash, StringEqual> normalized_cache;

    // Spinlock for thread-safe normalized_cache insertion during INIT phase
    alignas(params::tuning::CACHE_LINE) std::atomic<bool> normalized_cache_inserting{false};

    // Optimization #13: Pre-allocated venue book indices (hash map fallback)
    std::unordered_map<int, size_t> venue_book_index;

    // Optimization #13b: O(1) array lookup for venue books (venue_id 0-15)
    static constexpr int MAX_VENUE_ARRAY_SIZE = params::buffers::MAX_VENUES;
    venue_book* venue_book_array[MAX_VENUE_ARRAY_SIZE] = {nullptr};

    // Optimization #14: O(1) pair lookup by currency indices
    int *pair_by_indices{nullptr};

    // Optimization #23: Double-buffered engine list for lock-free polling
    struct alignas(params::tuning::CACHE_LINE) EngineCache {
        std::vector<engine_t*> engines;
        std::atomic<uint64_t> version{0};
    };
    EngineCache engine_caches[2];
    std::atomic<int> active_cache{0};

    // Thread-safe engine cache invalidation flag
    std::atomic<bool> engines_dirty{true};

    // Use global engine for triangular eval
    bool use_global_engine{true};

    // Phase tracking for seal-pattern
    enum class Phase { INIT, RUNNING };
    std::atomic<Phase> phase{Phase::INIT};

    // Counter for unknown venue drops
    std::atomic<uint64_t> unknown_venue_drops{0};

    // Pre-allocated buffers for pair_arb polling
    std::vector<std::string> pair_arb_pairs_cache;
    std::vector<int> pair_arb_venues_cache;

    // O(1) currency name → index lookup
    std::unordered_map<std::string, int, StringHash, StringEqual> currency_index_map;

    // Pre-warmed venue book cache for fast iteration
    std::vector<venue_book*> active_venue_cache;
    bool venue_cache_valid{false};
};

// =============================================================================
// Internal helper function declarations
// =============================================================================

// Memory management
char *runtime_dupstr(const char *s);
void runtime_free_ccys(char **ccys, int n);
void runtime_free_pairs(struct pair_idx_entry *p, int n);
void runtime_free_prov(struct provenance_entry *p);
void runtime_free_audit(struct audit_quote_entry *a);
void runtime_free_venue_books(std::vector<std::unique_ptr<runtime_ctx::venue_book>> &books);

// Pair normalization and lookup
void runtime_normalize_pair(const char *in, char *out, size_t out_sz);
const char* runtime_normalize_pair_cached(runtime_ctx *ctx, const char *in);
int runtime_find_pair(const struct pair_idx_entry *pairs, int n, const char *pair_slash);
int runtime_find_pair_fast(const runtime_ctx *ctx, const char *pair_slash);
int runtime_find_ccy_index(const runtime_ctx *ctx, const char *ccy);

// Pair/currency building
bool runtime_parse_pair(const char *pair_slash, std::string &base, std::string &quote);
int runtime_ensure_ccy_index(char **ccys, int *n_ccy, const char *ccy);
int runtime_build_ccy_universe(const char **instruments, int n_instruments, char ***out_ccys);
int runtime_add_pair_entry(struct pair_idx_entry *dst, int idx, const char *pair_slash, int i0, int j0, int streamed);
struct pair_idx_entry *runtime_build_pair_index(const char **instruments, int n_instruments, char **ccys, int n_ccy, int *out_n_pairs);
int runtime_find_start_idx(char **ccys, int n_ccy, const char *start_ccy);

// Venue book management
runtime_ctx::venue_book *runtime_ensure_book_with_routes(runtime_ctx *ctx, int venue_id,
                                                          int start_i0,
                                                          const int *routes_mid_end,
                                                          int n_routes);
runtime_ctx::venue_book *runtime_ensure_book(runtime_ctx *ctx, int venue_id);
const runtime_ctx::venue_book *runtime_find_book(const runtime_ctx *ctx, int venue_id);

// Matrix updates
int runtime_should_update(const matrix_t *mat, const struct provenance_entry *prov,
                          int i0, int j0, double bid, double ask, tick_time_t ts_cycles);
void runtime_update_pair_with_inverse(matrix_t *mat, struct provenance_entry *prov,
                                       int i0, int j0, int venue_id, tick_time_t ts_cycles,
                                       double bid_ab, double ask_a_per_b, double ask_ab);

// Tick processing
void runtime_apply_tick_by_indices(runtime_ctx *ctx, int venue_id,
                                    int i0, int j0,
                                    double bid, double ask,
                                    uint64_t ingress_ts);
