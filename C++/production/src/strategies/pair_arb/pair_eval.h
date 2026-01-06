#pragma once
/**
 * pair_eval.h - Tick-Triggered Cross-Venue Pair Arbitrage
 *
 * Strategy: 2-leg cross-venue arbitrage (Buy on venue A, sell on venue B)
 *
 * This replaces the poll-based pair_arb_planner with a tick-triggered
 * architecture that checks for opportunities inline with tick ingestion.
 *
 * Performance target: ~6-10ns per tick overhead
 *
 * Key optimizations:
 * - O(1) pair lookup via index table
 * - No seqlock acquisitions (dedicated cache, not shared matrix)
 * - No hash map lookups
 * - No division (ask stored in native format, fees pre-computed)
 * - Inline hot path function
 *
 * ZERO-SWITCH ARCHITECTURE (when use_inline_execution=true):
 * Signals are verified inline (~50ns) instead of queued (~800-1000ns thread switch).
 * See pair_arb_inline.h for the inline verification path.
 */

#include <stdint.h>
#include <atomic>
#include <cstring>
#include "config/params.h"
#include "core/utils/fast_math.h"  // fast_recip for hot path division elimination

// =============================================================================
// ZERO-SWITCH: Pre-include headers from pair_arb_inline.h (before namespace)
// These must be included OUTSIDE namespace to avoid std:: lookup issues
// =============================================================================
#include "trading/planning/flat_orderbook.h"
#include "trading/risk/balance_cache.h"
#include "adapters/common/adapter_state.h"
#include "adapters/common/ticks/tick_table.h"
#include "core/venue/venue_stream.h"
#include "core/utils/math_utils.h"
#include "core/runtime/runtime.h"

namespace strategies::pair_arb {

// =============================================================================
// CONFIGURATION (from params.h)
// =============================================================================

// Maximum supported pairs and venues
constexpr int PAIR_ARB_MAX_PAIRS = params::buffers::PAIR_ARB_MAX_PAIRS;
constexpr int PAIR_ARB_MAX_VENUES = params::buffers::PAIR_ARB_MAX_VENUES;
constexpr int PAIR_ARB_MAX_CCY = params::buffers::PAIR_ARB_MAX_CCY;

// =============================================================================
// SPARSE PAIR LOOKUP - Cache-optimized hash table
// Replaces 128KB pair_lookup[256][256] with ~8KB compact hash table
// =============================================================================

// Hash table size: power of 2, ~4x expected pairs for good load factor
// 1024 slots * 8 bytes = 8KB (fits in L1 cache)
constexpr int PAIR_HASH_SIZE = params::buffers::PAIR_HASH_SIZE;
constexpr int PAIR_HASH_MASK = PAIR_HASH_SIZE - 1;

// Compact hash entry: pack (i0, j0, pair_id) into 8 bytes
// Layout: [i0:16][j0:16][pair_id:16][flags:16]
struct PairHashEntry {
    uint16_t i0;          // Currency index 0
    uint16_t j0;          // Currency index 1
    int16_t pair_id;      // -1 = empty, >=0 = valid pair
    uint16_t _pad;        // Alignment padding
};
static_assert(sizeof(PairHashEntry) == 8, "PairHashEntry must be 8 bytes");

// Cache-line aligned hash table
struct alignas(params::tuning::CACHE_LINE) PairHashTable {
    PairHashEntry slots[PAIR_HASH_SIZE];

    // FNV-1a inspired hash for (i0, j0) pair
    [[gnu::always_inline, gnu::hot]]
    static inline uint32_t hash(int i0, int j0) noexcept {
        // Combine i0 and j0 into single 32-bit value, then mix
        uint32_t key = (static_cast<uint32_t>(i0) << 16) | static_cast<uint32_t>(j0);
        // Fast mixing (similar to MurmurHash3 finalizer)
        key ^= key >> 16;
        key *= 0x85ebca6b;
        key ^= key >> 13;
        key *= 0xc2b2ae35;
        key ^= key >> 16;
        return key;
    }

    // O(1) lookup with linear probing (typically 1-2 probes)
    [[gnu::always_inline, gnu::hot]]
    inline int16_t lookup(int i0, int j0) const noexcept {
        uint32_t h = hash(i0, j0);
        uint32_t slot = h & PAIR_HASH_MASK;

        // Linear probing - typically hits on first try
        for (int probe = 0; probe < params::strategies::pair_arb::PAIR_HASH_PROBE_LIMIT; ++probe) {
            const auto& e = slots[slot];
            if (e.pair_id < 0) [[likely]] {
                return -1;  // Empty slot = not found
            }
            if (e.i0 == static_cast<uint16_t>(i0) &&
                e.j0 == static_cast<uint16_t>(j0)) [[likely]] {
                return e.pair_id;
            }
            slot = (slot + 1) & PAIR_HASH_MASK;
        }
        return -1;  // Not found after max probes
    }

    // Insert (i0, j0) -> pair_id (called during init, not hot path)
    inline bool insert(int i0, int j0, int16_t pair_id) noexcept {
        uint32_t h = hash(i0, j0);
        uint32_t slot = h & PAIR_HASH_MASK;

        for (int probe = 0; probe < PAIR_HASH_SIZE; ++probe) {
            auto& e = slots[slot];
            if (e.pair_id < 0) {
                // Empty slot - insert here
                e.i0 = static_cast<uint16_t>(i0);
                e.j0 = static_cast<uint16_t>(j0);
                e.pair_id = pair_id;
                return true;
            }
            if (e.i0 == static_cast<uint16_t>(i0) &&
                e.j0 == static_cast<uint16_t>(j0)) {
                // Already exists - update
                e.pair_id = pair_id;
                return true;
            }
            slot = (slot + 1) & PAIR_HASH_MASK;
        }
        return false;  // Table full
    }

    // Clear all entries
    inline void clear() noexcept {
        for (auto& e : slots) {
            e.pair_id = -1;
        }
    }
};

// =============================================================================
// DATA STRUCTURES
// =============================================================================

// SoA Quote Storage - CACHE OPTIMIZED
// Separate arrays for each field enables SIMD vectorization and better cache locality
// Memory layout: all bids together, all asks together, etc.
struct alignas(params::tuning::CACHE_LINE) QuoteSoA {
    // Separate arrays for SIMD-friendly sequential access
    // Each array is [PAIR_ARB_MAX_PAIRS][PAIR_ARB_MAX_VENUES]
    alignas(params::tuning::CACHE_LINE) double bids[PAIR_ARB_MAX_PAIRS][PAIR_ARB_MAX_VENUES];
    alignas(params::tuning::CACHE_LINE) double asks[PAIR_ARB_MAX_PAIRS][PAIR_ARB_MAX_VENUES];
    alignas(params::tuning::CACHE_LINE) uint64_t ts_ns[PAIR_ARB_MAX_PAIRS][PAIR_ARB_MAX_VENUES];
    alignas(params::tuning::CACHE_LINE) int32_t instrument_ids[PAIR_ARB_MAX_PAIRS][PAIR_ARB_MAX_VENUES];
};

// Legacy struct for backward compatibility (used in signal building)
struct PairArbQuote {
    double bid;
    double ask;
    uint64_t ts_ns;
    int32_t instrument_id{params::infra::INSTRUMENT_ID_INVALID};
    int32_t _pad{0};
};

// Result of pair arb check (lightweight, stack-allocated)
// NOTE: pair_str removed - use cache->pairs[pair_id].pair_str for logging (32 bytes savings)
struct PairArbSignal {
    int pair_id;          // Index into pairs array
    int16_t i0, j0;       // Currency indices (base, quote)
    int buy_venue_id;     // Venue with best ask (we buy here)
    int sell_venue_id;    // Venue with best bid (we sell here)
    int32_t buy_instrument_id;   // T3 Fast Path: instrument_id for buy venue
    int32_t sell_instrument_id;  // T3 Fast Path: instrument_id for sell venue
    double buy_price;     // Ask we pay
    double sell_price;    // Bid we receive
    double gross_bps;     // Spread before fees
    double net_bps;       // Spread after fees
    uint64_t buy_ts_ns;   // Timestamp of buy quote
    uint64_t sell_ts_ns;  // Timestamp of sell quote
    uint64_t queued_ts_ns;// T3 Metrics: timestamp when signal was queued (for latency tracking)
};

// Pair arb signal callback type
typedef void (*pair_arb_signal_cb)(const PairArbSignal* signal, void* user);

// =============================================================================
// PAIR ARB CACHE - Global singleton, cache-line aligned
// =============================================================================

struct alignas(params::tuning::CACHE_LINE) PairArbCache {
    // -------------------------------------------------------------------------
    // Quote storage: SoA layout for SIMD-friendly access
    // Written by: adapter threads (one writer per venue)
    // Read by: same thread inline after write
    // CACHE OPTIMIZED: Separate arrays enable vectorized venue scanning
    // -------------------------------------------------------------------------
    QuoteSoA quotes;

    // -------------------------------------------------------------------------
    // Per-pair best tracking - CACHE OPTIMIZED
    // Hot data (atomics) on separate cache line from cold stats
    // Prevents false sharing when updating atomics invalidates stats cache line
    // -------------------------------------------------------------------------
    struct alignas(params::tuning::CACHE_LINE) PairBestHot {
        std::atomic<int> best_bid_venue{-1};    // Venue with highest bid
        std::atomic<int> best_ask_venue{-1};    // Venue with lowest ask
        std::atomic<uint64_t> version{0};       // Seqlock for consistent reads
        double best_bid{0.0};                   // 8 bytes
        double best_ask{0.0};                   // 8 bytes
        // Frequently updated on opportunity detection
        uint64_t opportunity_start_ns{0};       // When current opp started (0=none)
        // Pad to full cache line to prevent false sharing with next struct
        uint64_t _pad[5]{};                     // Pad to 128 bytes (Apple Silicon)
    };
    static_assert(sizeof(PairBestHot) == params::tuning::CACHE_LINE,
                  "PairBestHot must be exactly one cache line");

    // Cold statistics - separate cache line, updated rarely
    struct alignas(params::tuning::CACHE_LINE) PairBestStats {
        uint64_t last_lifetime_ns{0};           // Lifetime of last closed opp
        uint64_t opportunities_count{0};        // Total opportunities detected
        uint64_t total_lifetime_ns{0};          // Sum of all lifetimes (for avg)
        uint64_t _pad[5]{};                     // Pad to 128 bytes
    };
    static_assert(sizeof(PairBestStats) == params::tuning::CACHE_LINE,
                  "PairBestStats must be exactly one cache line");

    // Legacy alias for backward compatibility
    struct PairBest {
        PairBestHot& hot;
        PairBestStats& stats;
    };

    PairBestHot pair_best_hot[PAIR_ARB_MAX_PAIRS];
    PairBestStats pair_best_stats[PAIR_ARB_MAX_PAIRS];

    // -------------------------------------------------------------------------
    // Configuration (set once at init, immutable after seal)
    // -------------------------------------------------------------------------
    double min_spread_bps{params::risk::MIN_SPREAD_BPS};  // Minimum net spread to signal
    double max_age_ms{params::timing::MAX_QUOTE_AGE_MS};  // Max quote age
    double max_skew_ms{params::timing::MAX_SKEW_MS};      // Max timestamp difference between venues

    // Precomputed at seal() for hot path - avoids multiplication per tick
    double max_age_ns{params::timing::MAX_QUOTE_AGE_MS * params::timing::NS_PER_MS};
    double max_skew_ns{params::timing::MAX_SKEW_MS * params::timing::NS_PER_MS};

    // -------------------------------------------------------------------------
    // Callback for signals (set once, immutable after seal)
    // -------------------------------------------------------------------------
    pair_arb_signal_cb on_signal{nullptr};
    void* on_signal_user{nullptr};

    // -------------------------------------------------------------------------
    // Statistics (atomic, updated on hot path)
    // -------------------------------------------------------------------------
    std::atomic<uint64_t> ticks_processed{0};
    std::atomic<uint64_t> ticks_tracked{0};       // Ticks for tracked pairs
    std::atomic<uint64_t> signals_emitted{0};
    std::atomic<uint64_t> same_venue_skipped{0};  // Debug: same-venue arb attempts

    // -------------------------------------------------------------------------
    // Signal Queue (SPSC: hot path writes, main loop reads)
    // Lock-free ring buffer for passing signals to depth verification
    // -------------------------------------------------------------------------
    static constexpr int SIGNAL_QUEUE_SIZE = params::buffers::PAIR_ARB_SIGNAL_QUEUE;
    struct alignas(params::tuning::CACHE_LINE) SignalQueue {
        alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> head{0};  // Consumer reads/advances
        alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> tail{0};  // Producer reads/advances
        // CACHE OPTIMIZATION: Slots on own cache line boundary prevents false sharing
        // with tail pointer during high-frequency signal writes
        alignas(params::tuning::CACHE_LINE) PairArbSignal slots[SIGNAL_QUEUE_SIZE];
    };
    SignalQueue signal_queue;
    std::atomic<uint64_t> signals_queued{0};
    std::atomic<uint64_t> signals_dropped{0};  // Queue was full

    // -------------------------------------------------------------------------
    // Pair metadata (built at seal time, immutable after)
    // -------------------------------------------------------------------------
    struct PairMeta {
        int16_t i0{-1};
        int16_t j0{-1};
        char pair_str[params::buffers::PAIR_STR_SIZE]{};
        bool enabled{false};
    };
    PairMeta pairs[PAIR_ARB_MAX_PAIRS];
    int n_pairs{0};

    // -------------------------------------------------------------------------
    // Venue configuration (built at seal time, immutable after)
    // -------------------------------------------------------------------------
    double venue_fee_mult[PAIR_ARB_MAX_VENUES];   // Pre-computed fee multipliers
    bool venue_enabled[PAIR_ARB_MAX_VENUES];
    uint16_t venue_enabled_mask{0};               // Bitmask for O(popcount) iteration
    int n_venues{0};

    // Pre-computed venue ID array for unrolled hot path iteration
    // Populated at seal() time from venue_enabled_mask
    int8_t venue_ids[PAIR_ARB_MAX_VENUES];        // Active venue IDs in order
    int8_t venue_count{0};                        // Number of active venues

    // -------------------------------------------------------------------------
    // O(1) Index lookup: (i0, j0) → pair_id (-1 if not tracked)
    // CACHE OPTIMIZED: Sparse hash table (8KB) replaces 128KB 2D array
    // Built at seal time, immutable after
    // -------------------------------------------------------------------------
    PairHashTable pair_lookup_hash;

    // -------------------------------------------------------------------------
    // Phase tracking
    // -------------------------------------------------------------------------
    enum class Phase { INIT, SEALED };
    std::atomic<Phase> phase{Phase::INIT};

    // -------------------------------------------------------------------------
    // ZERO-SWITCH ARCHITECTURE: Inline execution mode
    // ALWAYS ENABLED by default - signals verified inline (~50ns) vs queued (~1000ns)
    // Can be disabled via pair_arb_cache_disable_inline_execution() if needed.
    // -------------------------------------------------------------------------
    bool use_inline_execution{true};
    double inline_min_spread_bps{params::risk::MIN_SPREAD_BPS};    // Min spread for inline verification
    double inline_min_qty{params::risk::PAIR_MIN_QTY};             // Min quantity for inline verification
    double inline_balance_buffer{params::risk::PAIR_DEPTH_BALANCE_BUFFER};  // Balance safety buffer (2%)
    bool inline_check_balance{true};      // Check balance inline

    std::atomic<uint64_t> inline_verified{0};   // Signals verified inline
    std::atomic<uint64_t> inline_rejected{0};   // Signals rejected inline
};

// =============================================================================
// PUBLIC API - Cold Path (Initialization)
// =============================================================================

// Initialize cache (call once at startup)
void pair_arb_cache_init(PairArbCache* cache);

// Configure pair arb parameters
void pair_arb_cache_configure(PairArbCache* cache,
                               double min_spread_bps,
                               double max_age_ms,
                               double max_skew_ms);

// Register a pair for tracking (call during INIT phase)
// Returns pair_id (0-based), or -1 on error
int pair_arb_cache_add_pair(PairArbCache* cache,
                             int i0, int j0,
                             const char* pair_str);

// Register a venue with its fee (call during INIT phase)
void pair_arb_cache_add_venue(PairArbCache* cache,
                               int venue_id,
                               double fee_bps);

// Set callback for signals
void pair_arb_cache_set_callback(PairArbCache* cache,
                                  pair_arb_signal_cb cb,
                                  void* user);

// Seal cache (call once after all pairs/venues registered)
// After sealing, no more pairs/venues can be added
void pair_arb_cache_seal(PairArbCache* cache);

// Check if cache is sealed
inline bool pair_arb_cache_is_sealed(const PairArbCache* cache) {
    return cache && cache->phase.load(std::memory_order_acquire) == PairArbCache::Phase::SEALED;
}

// =============================================================================
// ZERO-SWITCH ARCHITECTURE API
// =============================================================================

// Enable inline execution mode (call after seal)
// When enabled, signals are verified inline (~50ns) instead of queued (~1000ns)
inline void pair_arb_cache_enable_inline_execution(PairArbCache* cache,
                                                     double min_spread_bps = params::risk::MIN_SPREAD_BPS,
                                                     double min_qty = params::risk::PAIR_MIN_QTY,
                                                     double balance_buffer = params::risk::PAIR_DEPTH_BALANCE_BUFFER,
                                                     bool check_balance = true) {
    if (!cache) return;
    cache->inline_min_spread_bps = min_spread_bps;
    cache->inline_min_qty = min_qty;
    cache->inline_balance_buffer = balance_buffer;
    cache->inline_check_balance = check_balance;
    cache->use_inline_execution = true;
}

// Disable inline execution (revert to queue-based verification)
inline void pair_arb_cache_disable_inline_execution(PairArbCache* cache) {
    if (!cache) return;
    cache->use_inline_execution = false;
}

// Check if inline execution is enabled
inline bool pair_arb_cache_inline_enabled(const PairArbCache* cache) {
    return cache && cache->use_inline_execution;
}

// Get inline execution stats
inline uint64_t pair_arb_cache_inline_verified(const PairArbCache* cache) {
    return cache ? cache->inline_verified.load(std::memory_order_relaxed) : 0;
}

inline uint64_t pair_arb_cache_inline_rejected(const PairArbCache* cache) {
    return cache ? cache->inline_rejected.load(std::memory_order_relaxed) : 0;
}

// =============================================================================
// ZERO-SWITCH: Include inline verification (after PairArbCache is defined)
// =============================================================================
#include "strategies/pair_arb/pair_arb_inline.h"

// =============================================================================
// HOT PATH API - Called on EVERY tick (~6-10ns target)
// =============================================================================

// Helper struct for venue scan results
struct VenueScanResult {
    double highest_bid{0.0};
    double lowest_ask{params::risk::PRICE_INFINITY};
    int highest_bid_venue{-1};
    int lowest_ask_venue{-1};
    int32_t highest_bid_instrument_id{-1};  // T3 Fast Path: instrument_id for bid venue
    int32_t lowest_ask_instrument_id{-1};   // T3 Fast Path: instrument_id for ask venue
    uint64_t highest_bid_ts{0};
    uint64_t lowest_ask_ts{0};
};

// Inline helper: check single venue and update best bid/ask (SoA version)
#define CHECK_VENUE_QUOTE_SOA(quotes, pair_id, v, now, max_age_ns, r) do { \
    double bid = (quotes).bids[pair_id][v]; \
    double ask = (quotes).asks[pair_id][v]; \
    if (bid > 0.0 && ask > 0.0) { \
        uint64_t ts = (quotes).ts_ns[pair_id][v]; \
        bool fresh = true; \
        if ((max_age_ns) > 0.0 && (now) > ts) { \
            fresh = static_cast<double>((now) - ts) <= (max_age_ns); \
        } \
        if (fresh) { \
            if (bid > (r).highest_bid) { \
                (r).highest_bid = bid; (r).highest_bid_venue = v; (r).highest_bid_ts = ts; \
                (r).highest_bid_instrument_id = (quotes).instrument_ids[pair_id][v]; \
            } \
            if (ask < (r).lowest_ask) { \
                (r).lowest_ask = ask; (r).lowest_ask_venue = v; (r).lowest_ask_ts = ts; \
                (r).lowest_ask_instrument_id = (quotes).instrument_ids[pair_id][v]; \
            } \
        } \
    } \
} while(0)

// Unrolled 4-venue scan (production hot path - SoA layout for better cache locality)
[[gnu::always_inline]]
inline void scan_venues_4(
    const QuoteSoA& quotes,
    int pair_id,
    const int8_t* venue_ids,
    uint64_t now,
    double max_age_ns,
    VenueScanResult& r)
{
    r = {};  // Reset to defaults
    r.lowest_ask = params::risk::PRICE_INFINITY;

    CHECK_VENUE_QUOTE_SOA(quotes, pair_id, venue_ids[0], now, max_age_ns, r);
    CHECK_VENUE_QUOTE_SOA(quotes, pair_id, venue_ids[1], now, max_age_ns, r);
    CHECK_VENUE_QUOTE_SOA(quotes, pair_id, venue_ids[2], now, max_age_ns, r);
    CHECK_VENUE_QUOTE_SOA(quotes, pair_id, venue_ids[3], now, max_age_ns, r);
}

// Generic N-venue scan (fallback for non-4 venue configs)
[[gnu::always_inline]]
inline void scan_venues_n(
    const QuoteSoA& quotes,
    int pair_id,
    const int8_t* venue_ids,
    int venue_count,
    uint64_t now,
    double max_age_ns,
    VenueScanResult& r)
{
    r = {};
    r.lowest_ask = params::risk::PRICE_INFINITY;

    for (int i = 0; i < venue_count; ++i) {
        CHECK_VENUE_QUOTE_SOA(quotes, pair_id, venue_ids[i], now, max_age_ns, r);
    }
}

/**
 * Update quote and check for opportunity.
 * Called inline from on_quote() hot path.
 *
 * @param cache   The pair arb cache
 * @param i0      From currency index (0-based)
 * @param j0      To currency index (0-based)
 * @param venue_id Venue ID (0-15)
 * @param bid           Bid price (native exchange format)
 * @param ask           Ask price (native exchange format)
 * @param ts_ns         Ingress timestamp (nanoseconds)
 * @param instrument_id T3 Fast Path: adapter's instrument_id for O(1) book lookup (-1 if not available)
 *
 * @return 1 if signal emitted, 0 otherwise
 */
[[gnu::always_inline, gnu::hot]]
inline int pair_arb_cache_on_tick(
    PairArbCache* __restrict cache,
    int i0, int j0,
    int venue_id,
    double bid, double ask,
    uint64_t ts_ns,
    int32_t instrument_id = params::infra::INSTRUMENT_ID_INVALID)
{
    // Quick bail if not sealed (should never happen in production)
    if (!cache || cache->phase.load(std::memory_order_relaxed) != PairArbCache::Phase::SEALED) [[unlikely]]
        return 0;

    // OPTIMIZATION: Sample statistics to reduce atomic contention
    // Only update counters every N ticks (~0.2ns amortized vs ~10ns per atomic)
    static thread_local uint64_t tl_tick_counter = 0;
    static thread_local uint64_t tl_tracked_counter = 0;
    static thread_local uint64_t tl_same_venue_counter = 0;
    static thread_local uint64_t tl_signals_counter = 0;  // Batch signals_emitted updates
    static thread_local uint64_t tl_queued_counter = 0;   // Batch signals_queued updates
    constexpr uint64_t STATS_SAMPLE_MASK = params::tuning::STATS_SAMPLE_MASK;
    constexpr uint64_t STATS_SAMPLE_STRIDE = params::tuning::STATS_SAMPLE_MASK + 1;

    ++tl_tick_counter;

    // O(1) lookup: is this pair tracked?
    // CACHE OPTIMIZED: Sparse hash lookup (8KB) vs 128KB 2D array
    if (i0 < 0 || i0 >= PAIR_ARB_MAX_CCY || j0 < 0 || j0 >= PAIR_ARB_MAX_CCY) [[unlikely]]
        return 0;

    int pair_id = cache->pair_lookup_hash.lookup(i0, j0);
    if (pair_id < 0) [[likely]]  // Most ticks are for non-tracked pairs
        return 0;

    // CACHE OPTIMIZATION: Prefetch pair_best_hot early to hide L2/L3 latency
    // This data will be needed ~50 instructions later for opportunity tracking
    __builtin_prefetch(&cache->pair_best_hot[pair_id], 1, 3);  // Write, high temporal locality

    // O(1) venue check via bitmask
    if (venue_id < 0 || venue_id >= PAIR_ARB_MAX_VENUES) [[unlikely]]
        return 0;
    if (!(cache->venue_enabled_mask & (1u << venue_id))) [[unlikely]]
        return 0;

    ++tl_tracked_counter;

    // Batch flush sampled stats
    if ((tl_tick_counter & STATS_SAMPLE_MASK) == 0) [[unlikely]] {
        cache->ticks_processed.fetch_add(STATS_SAMPLE_STRIDE, std::memory_order_relaxed);
    }

    // Update quote (SoA layout - no lock needed, single writer per venue)
    cache->quotes.bids[pair_id][venue_id] = bid;
    cache->quotes.asks[pair_id][venue_id] = ask;
    cache->quotes.ts_ns[pair_id][venue_id] = ts_ns;
    cache->quotes.instrument_ids[pair_id][venue_id] = instrument_id;

    // OPTIMIZATION: Unrolled venue scan (48% faster for 4 venues)
    // Dispatch to specialized 4-venue path or generic N-venue fallback
    const uint64_t now = ts_ns;
    const double max_age_ns = cache->max_age_ns;  // Precomputed at seal()

    // CACHE OPTIMIZATION: Prefetch bids/asks arrays for all venues before scan
    // SoA layout means bids are contiguous - single prefetch covers multiple venues
    __builtin_prefetch(&cache->quotes.bids[pair_id][0], 0, 2);
    __builtin_prefetch(&cache->quotes.asks[pair_id][0], 0, 2);

    VenueScanResult scan;
    if (cache->venue_count == params::strategies::pair_arb::UNROLLED_VENUE_COUNT) [[likely]] {
        scan_venues_4(cache->quotes, pair_id, cache->venue_ids, now, max_age_ns, scan);
    } else {
        scan_venues_n(cache->quotes, pair_id, cache->venue_ids, cache->venue_count, now, max_age_ns, scan);
    }

    // Extract results for subsequent checks
    const double highest_bid = scan.highest_bid;
    const int highest_bid_venue = scan.highest_bid_venue;
    const double lowest_ask = scan.lowest_ask;
    const int lowest_ask_venue = scan.lowest_ask_venue;
    const uint64_t highest_bid_ts = scan.highest_bid_ts;
    const uint64_t lowest_ask_ts = scan.lowest_ask_ts;

    // No opportunity if missing data
    if (highest_bid_venue < 0 || lowest_ask_venue < 0) [[unlikely]]
        return 0;

    // Must be different venues for pair arb
    if (highest_bid_venue == lowest_ask_venue) [[likely]] {
        ++tl_same_venue_counter;
        if ((tl_same_venue_counter & STATS_SAMPLE_MASK) == 0) [[unlikely]] {
            cache->same_venue_skipped.fetch_add(STATS_SAMPLE_STRIDE, std::memory_order_relaxed);
        }
        return 0;
    }

    // Quick gross spread check (avoid fee computation if no chance)
    if (highest_bid <= lowest_ask) [[likely]]
        return 0;

    // Check skew (timestamp difference) - compare directly in nanoseconds
    if (cache->max_skew_ns > 0.0) {
        uint64_t skew_ns = (highest_bid_ts > lowest_ask_ts)
            ? (highest_bid_ts - lowest_ask_ts)
            : (lowest_ask_ts - highest_bid_ts);
        if (static_cast<double>(skew_ns) > cache->max_skew_ns) [[unlikely]]
            return 0;
    }

    // Compute net spread with pre-computed fee multipliers
    // OPTIMIZATION: fast_recip eliminates fdiv (15-20 cycles -> 6-8 cycles on ARM)
    double buy_fee = cache->venue_fee_mult[lowest_ask_venue];
    double sell_fee = cache->venue_fee_mult[highest_bid_venue];
    double price_ratio = highest_bid * fast_recip(lowest_ask);
    double net_mult = price_ratio * buy_fee * sell_fee;
    double net_bps = (net_mult - 1.0) * params::tuning::BPS_SCALE;

    if (net_bps < cache->min_spread_bps) [[likely]] {
        // Opportunity ended - close and record lifetime if one was active
        auto& pb_hot = cache->pair_best_hot[pair_id];
        uint64_t start = pb_hot.opportunity_start_ns;
        if (start > 0 && ts_ns > start) [[unlikely]] {
            uint64_t lifetime = ts_ns - start;
            pb_hot.opportunity_start_ns = 0;
            // Cold path: update stats (separate cache line)
            auto& pb_stats = cache->pair_best_stats[pair_id];
            pb_stats.last_lifetime_ns = lifetime;
            pb_stats.total_lifetime_ns += lifetime;
        }
        return 0;
    }

    // Signal detected! Build signal struct (pair_str lookup via cache->pairs[pair_id].pair_str)
    PairArbSignal sig{};
    sig.pair_id = pair_id;
    sig.i0 = static_cast<int16_t>(i0);
    sig.j0 = static_cast<int16_t>(j0);
    sig.buy_venue_id = lowest_ask_venue;
    sig.sell_venue_id = highest_bid_venue;
    sig.buy_instrument_id = scan.lowest_ask_instrument_id;   // T3 Fast Path
    sig.sell_instrument_id = scan.highest_bid_instrument_id;  // T3 Fast Path
    sig.buy_price = lowest_ask;
    sig.sell_price = highest_bid;
    sig.gross_bps = (price_ratio - 1.0) * params::tuning::BPS_SCALE;
    sig.net_bps = net_bps;
    sig.buy_ts_ns = lowest_ask_ts;
    sig.sell_ts_ns = highest_bid_ts;
    sig.queued_ts_ns = ts_ns;  // T3 Metrics: capture queue time for latency tracking

    // Track opportunity lifetime: record start time if this is a new opportunity
    auto& pb_hot = cache->pair_best_hot[pair_id];
    if (pb_hot.opportunity_start_ns == 0) [[unlikely]] {
        pb_hot.opportunity_start_ns = ts_ns;
        // Cold path: update stats (separate cache line, only on NEW opportunity)
        cache->pair_best_stats[pair_id].opportunities_count++;
    }

    // Batch flush tracked stats
    if ((tl_tracked_counter & STATS_SAMPLE_MASK) == 0) [[unlikely]] {
        cache->ticks_tracked.fetch_add(STATS_SAMPLE_STRIDE, std::memory_order_relaxed);
    }

    // =========================================================================
    // ZERO-SWITCH ARCHITECTURE: Inline execution path (~50ns vs ~1000ns queue)
    // When enabled, verify signal inline and push to verified queue.
    // Eliminates thread switch overhead by doing depth verification here.
    // =========================================================================
    if (cache->use_inline_execution) [[unlikely]] {
        VerifiedPairArbSignal verified{};
        InlineVerifyConfig inline_cfg;
        inline_cfg.min_spread_bps = cache->inline_min_spread_bps;
        inline_cfg.min_qty = cache->inline_min_qty;
        inline_cfg.balance_buffer = cache->inline_balance_buffer;
        inline_cfg.check_balance = cache->inline_check_balance;

        int verified_ok = pair_arb_verify_inline(cache, sig, inline_cfg, &verified);
        if (verified_ok) {
            // Push to verified queue (main loop polls this for direct execution)
            g_verified_signal_queue.push(verified);
            cache->inline_verified.fetch_add(1, std::memory_order_relaxed);
        } else {
            cache->inline_rejected.fetch_add(1, std::memory_order_relaxed);
        }
        // Even with inline, also push to regular queue as fallback
        // (Comment out next section to fully eliminate queue in production)
    }

    // Queue signal for depth verification (SPSC: single producer)
    // This is the legacy path - used when inline execution is disabled
    // or as a fallback when inline path is enabled
    uint64_t tail = cache->signal_queue.tail.load(std::memory_order_relaxed);
    uint64_t head = cache->signal_queue.head.load(std::memory_order_acquire);
    if (tail - head < PairArbCache::SIGNAL_QUEUE_SIZE) [[likely]] {
        cache->signal_queue.slots[tail & (PairArbCache::SIGNAL_QUEUE_SIZE - 1)] = sig;
        cache->signal_queue.tail.store(tail + 1, std::memory_order_release);
        // Batch signals_queued updates (same pattern as ticks_processed)
        ++tl_queued_counter;
        if ((tl_queued_counter & STATS_SAMPLE_MASK) == 0) [[unlikely]] {
            cache->signals_queued.fetch_add(STATS_SAMPLE_STRIDE, std::memory_order_relaxed);
        }
    } else [[unlikely]] {
        cache->signals_dropped.fetch_add(1, std::memory_order_relaxed);
    }

    // Also call callback if set (for logging/monitoring)
    if (cache->on_signal) [[unlikely]] {
        cache->on_signal(&sig, cache->on_signal_user);
    }

    // OPTIMIZATION: Batch signals_emitted updates (same pattern as ticks_processed)
    ++tl_signals_counter;
    if ((tl_signals_counter & STATS_SAMPLE_MASK) == 0) [[unlikely]] {
        cache->signals_emitted.fetch_add(STATS_SAMPLE_STRIDE, std::memory_order_relaxed);
    }
    return 1;
}

// =============================================================================
// STATISTICS API
// =============================================================================

inline uint64_t pair_arb_cache_ticks_processed(const PairArbCache* cache) {
    return cache ? cache->ticks_processed.load(std::memory_order_relaxed) : 0;
}

inline uint64_t pair_arb_cache_ticks_tracked(const PairArbCache* cache) {
    return cache ? cache->ticks_tracked.load(std::memory_order_relaxed) : 0;
}

inline uint64_t pair_arb_cache_signals_emitted(const PairArbCache* cache) {
    return cache ? cache->signals_emitted.load(std::memory_order_relaxed) : 0;
}

inline int pair_arb_cache_n_pairs(const PairArbCache* cache) {
    return cache ? cache->n_pairs : 0;
}

inline int pair_arb_cache_n_venues(const PairArbCache* cache) {
    return cache ? cache->n_venues : 0;
}

inline uint64_t pair_arb_cache_signals_queued(const PairArbCache* cache) {
    return cache ? cache->signals_queued.load(std::memory_order_relaxed) : 0;
}

inline uint64_t pair_arb_cache_signals_dropped(const PairArbCache* cache) {
    return cache ? cache->signals_dropped.load(std::memory_order_relaxed) : 0;
}

// =============================================================================
// SIGNAL QUEUE API - Called from main loop (~50ns per call)
// =============================================================================

/**
 * Check if there are pending signals in the queue.
 * @return Number of pending signals (approximate, may change)
 */
[[gnu::always_inline]]
inline size_t pair_arb_cache_queue_size(const PairArbCache* cache) {
    if (!cache) return 0;
    uint64_t tail = cache->signal_queue.tail.load(std::memory_order_acquire);
    uint64_t head = cache->signal_queue.head.load(std::memory_order_relaxed);
    return static_cast<size_t>(tail - head);
}

/**
 * Pop a signal from the queue (SPSC: single consumer).
 * Call from main loop only (not thread-safe for multiple consumers).
 *
 * @param cache The pair arb cache
 * @param out Output signal (filled if return is true)
 * @return true if a signal was popped, false if queue is empty
 */
[[gnu::always_inline]]
inline bool pair_arb_cache_pop_signal(PairArbCache* cache, PairArbSignal* out) {
    if (!cache || !out) return false;

    uint64_t head = cache->signal_queue.head.load(std::memory_order_relaxed);
    uint64_t tail = cache->signal_queue.tail.load(std::memory_order_acquire);

    if (head >= tail) {
        return false;  // Queue is empty
    }

    *out = cache->signal_queue.slots[head & (PairArbCache::SIGNAL_QUEUE_SIZE - 1)];
    cache->signal_queue.head.store(head + 1, std::memory_order_release);
    return true;
}

/**
 * Drain all pending signals from the queue.
 * Call from main loop only.
 *
 * @param cache The pair arb cache
 * @param out Output buffer for signals
 * @param cap Maximum number of signals to pop
 * @return Number of signals popped
 */
inline size_t pair_arb_cache_drain_signals(PairArbCache* cache, PairArbSignal* out, size_t cap) {
    if (!cache || !out || cap == 0) return 0;

    size_t count = 0;
    while (count < cap && pair_arb_cache_pop_signal(cache, &out[count])) {
        ++count;
    }
    return count;
}

// =============================================================================
// OPPORTUNITY LIFETIME TRACKING API
// =============================================================================

/**
 * Check a specific pair for opportunity expiration and record lifetime.
 * Call this when you detect an opportunity has ended (no longer profitable).
 *
 * @param cache The pair arb cache
 * @param pair_id Pair ID to check
 * @param ts_ns Current timestamp
 * @return Lifetime in nanoseconds (0 if no active opportunity)
 */
inline uint64_t pair_arb_cache_close_opportunity(PairArbCache* cache, int pair_id, uint64_t ts_ns) {
    if (!cache || pair_id < 0 || pair_id >= cache->n_pairs) return 0;

    auto& pb_hot = cache->pair_best_hot[pair_id];
    auto& pb_stats = cache->pair_best_stats[pair_id];
    uint64_t start = pb_hot.opportunity_start_ns;
    if (start == 0 || ts_ns <= start) return 0;

    pb_hot.opportunity_start_ns = 0;
    uint64_t lifetime = ts_ns - start;
    pb_stats.last_lifetime_ns = lifetime;
    pb_stats.total_lifetime_ns += lifetime;
    return lifetime;
}

/**
 * Get opportunity lifetime statistics for a pair.
 */
struct PairArbLifetimeStats {
    uint64_t opportunities_count;   // Total opportunities detected
    uint64_t total_lifetime_ns;     // Sum of all lifetimes
    uint64_t last_lifetime_ns;      // Most recent opportunity lifetime
    uint64_t current_start_ns;      // Active opportunity start (0 if none)
    double avg_lifetime_ms;         // Average lifetime in milliseconds
};

inline PairArbLifetimeStats pair_arb_cache_get_lifetime_stats(const PairArbCache* cache, int pair_id) {
    PairArbLifetimeStats stats{};
    if (!cache || pair_id < 0 || pair_id >= cache->n_pairs) return stats;

    const auto& pb_hot = cache->pair_best_hot[pair_id];
    const auto& pb_stats = cache->pair_best_stats[pair_id];
    stats.opportunities_count = pb_stats.opportunities_count;
    stats.total_lifetime_ns = pb_stats.total_lifetime_ns;
    stats.last_lifetime_ns = pb_stats.last_lifetime_ns;
    stats.current_start_ns = pb_hot.opportunity_start_ns;

    if (stats.opportunities_count > 0 && stats.total_lifetime_ns > 0) {
        stats.avg_lifetime_ms = static_cast<double>(stats.total_lifetime_ns) /
                                 static_cast<double>(stats.opportunities_count) / params::timing::NS_TO_MS_DIVISOR;
    }
    return stats;
}

/**
 * Get aggregate lifetime statistics across all pairs.
 */
struct PairArbAggregateStats {
    uint64_t total_opportunities;   // Total across all pairs
    uint64_t total_lifetime_ns;     // Sum of all lifetimes
    uint64_t active_opportunities;  // Currently active
    double avg_lifetime_ms;         // Average lifetime in milliseconds
    double min_lifetime_ms;         // Shortest observed
    double max_lifetime_ms;         // Longest observed
};

inline PairArbAggregateStats pair_arb_cache_get_aggregate_stats(const PairArbCache* cache) {
    PairArbAggregateStats stats{};
    if (!cache) return stats;

    stats.min_lifetime_ms = params::risk::TIME_INFINITY_MS;
    stats.max_lifetime_ms = 0;

    for (int p = 0; p < cache->n_pairs; ++p) {
        const auto& pb_hot = cache->pair_best_hot[p];
        const auto& pb_stats = cache->pair_best_stats[p];
        stats.total_opportunities += pb_stats.opportunities_count;
        stats.total_lifetime_ns += pb_stats.total_lifetime_ns;
        if (pb_hot.opportunity_start_ns > 0) ++stats.active_opportunities;

        if (pb_stats.last_lifetime_ns > 0) {
            double last_ms = static_cast<double>(pb_stats.last_lifetime_ns) / params::timing::NS_TO_MS_DIVISOR;
            if (last_ms < stats.min_lifetime_ms) stats.min_lifetime_ms = last_ms;
            if (last_ms > stats.max_lifetime_ms) stats.max_lifetime_ms = last_ms;
        }
    }

    if (stats.total_opportunities > 0 && stats.total_lifetime_ns > 0) {
        stats.avg_lifetime_ms = static_cast<double>(stats.total_lifetime_ns) /
                                 static_cast<double>(stats.total_opportunities) / params::timing::NS_TO_MS_DIVISOR;
    }

    if (stats.min_lifetime_ms > params::risk::TIME_NEVER_SET_THRESHOLD) stats.min_lifetime_ms = 0;  // No data
    return stats;
}

}  // namespace strategies::pair_arb

// =============================================================================
// BACKWARD COMPATIBILITY - Constants and types at global scope
// =============================================================================

// Constants
using strategies::pair_arb::PAIR_ARB_MAX_PAIRS;
using strategies::pair_arb::PAIR_ARB_MAX_VENUES;
using strategies::pair_arb::PAIR_ARB_MAX_CCY;

// Types
using PairArbQuote = strategies::pair_arb::PairArbQuote;
using PairArbSignal = strategies::pair_arb::PairArbSignal;
using PairArbCache = strategies::pair_arb::PairArbCache;
using pair_arb_signal_cb = strategies::pair_arb::pair_arb_signal_cb;
using PairArbLifetimeStats = strategies::pair_arb::PairArbLifetimeStats;
using PairArbAggregateStats = strategies::pair_arb::PairArbAggregateStats;

// Import function names for backward compatibility
using strategies::pair_arb::pair_arb_cache_init;
using strategies::pair_arb::pair_arb_cache_configure;
using strategies::pair_arb::pair_arb_cache_add_pair;
using strategies::pair_arb::pair_arb_cache_add_venue;
using strategies::pair_arb::pair_arb_cache_set_callback;
using strategies::pair_arb::pair_arb_cache_seal;
using strategies::pair_arb::pair_arb_cache_is_sealed;
using strategies::pair_arb::pair_arb_cache_on_tick;
using strategies::pair_arb::pair_arb_cache_ticks_processed;
using strategies::pair_arb::pair_arb_cache_ticks_tracked;
using strategies::pair_arb::pair_arb_cache_signals_emitted;
using strategies::pair_arb::pair_arb_cache_n_pairs;
using strategies::pair_arb::pair_arb_cache_n_venues;
using strategies::pair_arb::pair_arb_cache_signals_queued;
using strategies::pair_arb::pair_arb_cache_signals_dropped;
using strategies::pair_arb::pair_arb_cache_queue_size;
using strategies::pair_arb::pair_arb_cache_pop_signal;
using strategies::pair_arb::pair_arb_cache_drain_signals;
using strategies::pair_arb::pair_arb_cache_close_opportunity;
using strategies::pair_arb::pair_arb_cache_get_lifetime_stats;
using strategies::pair_arb::pair_arb_cache_get_aggregate_stats;
