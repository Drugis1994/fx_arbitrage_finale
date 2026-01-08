#pragma once
// Engine internal types - shared between engine*.cpp implementation files
// NOT for external use - include engine.h for public API

#include "engine/engine.h"
// NOTE: matrix.h removed - engine uses dedicated ask_recip/bid_direct arrays
// matrix.h is still used by runtime's venue_book for external price queries
#include "utils/ringbuffer.h"
#include "engine/routes.h"
#include "seqlock.h"
#include "utils/cache_line_atomic.h"  // For g_producer_spin_limit
#include "utils/ticks.h"
#include "utils/fast_math.h"
#include "utils/math_utils.h"
#include "core/config/params.h"

#include <atomic>
#include <cstring>
#include <thread>
#include <vector>

// =============================================================================
// Constants (sourced from params.h)
// =============================================================================

// D3: Price Change Detection - Skip evaluation on epsilon changes
constexpr double PRICE_EPSILON = params::tuning::PRICE_CHANGE_EPSILON;

// D1: Bitmap-based Route Deduplication
constexpr size_t MAX_BITMAP_ROUTES = params::buffers::MAX_ROUTES;

// Ring buffer capacities (must be power of 2 for bitmask optimization)
constexpr size_t TICK_RB_CAP = params::buffers::TICK_RING_CAPACITY;
constexpr size_t RESULT_RB_CAP = params::buffers::RESULT_RING_CAPACITY;

using tick_rb_t = spsc_ring<tick_t, TICK_RB_CAP>;
using result_rb_t = spsc_ring<result_t, RESULT_RB_CAP>;

// =============================================================================
// D3: Fast price change detection
// =============================================================================
[[gnu::always_inline]]
static inline bool price_changed(double old_val, double new_val) {
    double diff = new_val - old_val;
    double abs_old = old_val > 0.0 ? old_val : -old_val;
    double abs_diff = diff > 0.0 ? diff : -diff;
    return abs_diff > abs_old * PRICE_EPSILON;
}

// =============================================================================
// D1: Bitmap for O(1) route deduplication
// =============================================================================
class alignas(params::tuning::CACHE_LINE) RouteBitmap {
    uint64_t bits_[MAX_BITMAP_ROUTES / 64];
    int count_{0};

public:
    void clear() {
        std::memset(bits_, 0, sizeof(bits_));
        count_ = 0;
    }

    [[gnu::always_inline]]
    bool test_and_set(int route_id) {
        if (route_id < 0 || static_cast<size_t>(route_id) >= MAX_BITMAP_ROUTES) [[unlikely]]
            return false;
        int word = route_id >> params::tuning::BITMAP_WORD_SHIFT;
        uint64_t mask = 1ULL << (route_id & params::tuning::BITMAP_WORD_MASK);
        if (bits_[word] & mask) return false;
        bits_[word] |= mask;
        ++count_;
        return true;
    }

    int count() const { return count_; }

    template<typename F>
    void for_each(F&& func) const {
        for (size_t word = 0; word < (MAX_BITMAP_ROUTES / 64); ++word) {
            uint64_t w = bits_[word];
            while (w) {
                int bit = __builtin_ctzll(w);
                func(static_cast<int>(word * 64 + bit));
                w &= w - 1;
            }
        }
    }
};

// Thread-local bitmap to avoid allocation in hot path
extern thread_local RouteBitmap g_route_bitmap;

// =============================================================================
// Ring buffer helpers
// =============================================================================
// Optimization: Use bitmask instead of modulo (TICK_RB_CAP is power of 2)
static inline size_t rb_occupancy(const tick_rb_t &rb) {
    size_t h = rb.head(), t = rb.tail();
    return (h - t) & (TICK_RB_CAP - 1);
}

static inline size_t rb_occupancy(const result_rb_t &rb) {
    size_t h = rb.head(), t = rb.tail();
    return (h - t) & (RESULT_RB_CAP - 1);
}

// =============================================================================
// Leg data for triangle evaluation
// =============================================================================
struct leg_view {
    double price{0.0};
    int venue_id{0};
    tick_time_t ts_cycles{0};  // cycles (local monotonic)
    int inverted{0};
};

// =============================================================================
// Engine structure with optimized field layout
// =============================================================================
struct engine_t {
    // === CACHE LINE 0: Hot-path scalars ===
    int n_ccy;
    int start0;
    double start_qty;
    double start_qty_recip;

    // === HOT PATH: Tight price arrays ===
    double *ask_recip;
    double *bid_direct;

    // === D3: Previous prices for change detection ===
    double *prev_ask_recip;
    double *prev_bid_direct;

    // === HOT PATH: Pre-computed row pointers ===
    double **ask_rows;
    double **bid_rows;

    // === HOT PATH: Tight venue_id array ===
    int *venue_ids;

    // NOTE: matrix_t mat removed - was redundant storage
    // Hot path uses ask_recip/bid_direct via ask_rows/bid_rows
    // Saved: 2 × N² × 8 bytes (14KB for 30 currencies)
    routes_t routes;
    // OPTIMIZATION: Cache-line align seqlock to prevent false sharing with adjacent fields
    // Multiple readers poll this lock - alignment reduces cache coherency traffic
    alignas(params::tuning::CACHE_LINE) seqlock_t matrix_lock;

    // === COLD PATH: Metadata for result building ===
    // Optimization: Reduced from 32-byte to 16-byte alignment (saves 50% memory)
    struct alignas(16) price_cell_t {
        tick_time_t ts_cycles;  // cycles (local monotonic)
        int venue_id;
        uint8_t inverted;
        uint8_t _pad[3];  // Pad to 16 bytes
    };

    price_cell_t *cells;

    // Allocation sizes for proper huge_free/numa_free cleanup
    size_t price_arr_size;
    size_t venue_arr_size;
    size_t cells_arr_size;
    bool use_numa_alloc;  // Track if NUMA allocation was used for cleanup

    // OPTIMIZATION: Cache-line align control flags to prevent false sharing
    // Engine thread polls running flag in tight loop - separate from other fields
    alignas(params::tuning::CACHE_LINE) std::atomic<bool> running;
    std::thread thread;

    // Single-producer/consumer enforcement for ring buffers (thread hash)
    alignas(params::tuning::CACHE_LINE) std::atomic<size_t> producer_thread_hash;
    alignas(params::tuning::CACHE_LINE) std::atomic<size_t> consumer_thread_hash;

    std::atomic<uint64_t> tick_seq;
    uint64_t snapshot_seq;
    tick_time_t snapshot_ts_cycles;      // cycles (local monotonic)
    uint64_t snapshot_tick_seq;
    tick_time_t snapshot_tick_ts_cycles; // cycles (local monotonic)
    tick_time_t last_tick_ts_cycles;     // cycles (local monotonic)
    int snapshot_tick_venue_id;         // venue id for snapshot tick (-1 = unknown)
    int last_tick_venue_id;             // venue id for last tick (-1 = unknown)

    tick_rb_t tick_rb;
    result_rb_t result_rb;

    // Stats: Single-writer counters (no atomics needed)
    // Producer-side stats (engine_push_tick caller):
    alignas(params::tuning::CACHE_LINE) uint64_t ticks_received{0};
    uint64_t ticks_dropped{0};
    uint64_t tick_rb_highwater{0};
    // Engine-thread stats (eval/emit):
    alignas(params::tuning::CACHE_LINE) uint64_t results_emitted{0};
    uint64_t results_dropped{0};
    uint64_t result_rb_highwater{0};
    uint64_t venue_rejections{0};
    uint64_t stale_ticks_seen{0};
    // NOTE: Sync/async modes are mutually exclusive - no concurrent writes

    // Fee configuration
    double fee_mult;
    alignas(params::tuning::CACHE_LINE) double fee_mult_by_venue[ENGINE_MAX_VENUES];
    alignas(params::tuning::CACHE_LINE) double fee_mult_cubed[ENGINE_MAX_VENUES];
    bool use_per_venue_fees;

    // Single-venue enforcement mode
    bool single_venue_mode;
    int single_venue_id;

    // Stale data detection
    tick_time_t stale_threshold_cycles;  // cycles (local monotonic)

    // Flattened pair_to_routes for cache-friendly lookup
    std::vector<int> pair_to_routes_flat;
    std::vector<int> pair_to_routes_offset;
    bool use_affected_routes;
    bool eval_all_next;

    std::vector<int> scratch_route_ids;
};

// =============================================================================
// Internal function declarations
// =============================================================================

// Producer spin limit (tunable at runtime)
extern CacheLineAtomic<int> g_producer_spin_limit;

// Build pair-to-routes index for affected route evaluation
void build_pair_to_routes_index(engine_t *e);

// Fast price/venue lookup using pre-computed row pointers
[[gnu::always_inline]]
static inline double fast_ask(const engine_t *e, int a0, int b0) {
    return e->ask_rows[a0][b0];
}

[[gnu::always_inline]]
static inline double fast_bid(const engine_t *e, int a0, int b0) {
    return e->bid_rows[a0][b0];
}

[[gnu::always_inline]]
static inline int fast_get_venue(const engine_t *e, int a0, int b0) {
    return e->venue_ids[(size_t)a0 * e->n_ccy + b0];
}

// Compute fee multiplier for intra-venue triangle
static inline double compute_tri_fee_mult(const engine_t *e, int v1, int /*v2*/, int /*v3*/) {
    if (!e->use_per_venue_fees) {
        return e->fee_mult;
    }
    if (v1 < 0 || v1 >= ENGINE_MAX_VENUES) [[unlikely]] {
        return e->fee_mult;
    }
    return e->fee_mult_cubed[v1];
}

// Metadata lookup - only called for profitable routes
void get_leg_meta(const engine_t *e, int a0, int b0, leg_view *out);

// Update matrix cell with tick data
// Returns: true if prices changed meaningfully
[[gnu::always_inline]]
bool update_matrix_cell(engine_t *e, int i0, int j0, int venue_id,
                        double bid, double ask, tick_time_t ts_cycles);

// Build result_t from leg data (fin removed - can be computed as start_qty * (1 + edge))
void build_result(result_t *r, engine_t *e, int route_id, int mid0, int end0,
                  const leg_view &l1, const leg_view &l2, const leg_view &l3,
                  double edge, double pnl, tick_time_t ts_cycles);

// Emit result to ring buffer
bool emit_result(engine_t *e, const result_t &r);

// Hot path evaluation functions
void eval_all_routes(engine_t *e);
void eval_affected_routes(engine_t *e, const std::vector<int>& affected_pairs);

// Common allocation for engine creation
engine_t *engine_alloc_common(int n_ccy, int start_i_1b);
