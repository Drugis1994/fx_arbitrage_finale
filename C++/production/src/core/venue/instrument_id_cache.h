#pragma once
/**
 * instrument_id_cache.h - Global cache for O(1) instrument_id lookup
 *
 * Maps (venue_id, i0, j0) -> instrument_id for T3 fast path.
 * Populated from quote callbacks, used by triangle signal bridge.
 *
 * Key insight: instrument_id enables O(1) FlatOrderbook lookup via
 * get_flat_book_fast(instrument_id) instead of O(n) string-based lookup.
 *
 * Performance target: ~5ns lookup (array indexing + bounds check)
 */

#include <cstdint>
#include <limits>
#include <atomic>
#include "core/engine/engine.h"  // ENGINE_MAX_VENUES
#include "config/params.h"

namespace venue {

// Cache dimensions (from params.h)
static constexpr int MAX_VENUES = params::buffers::MAX_VENUES;
static constexpr int MAX_CCY = params::buffers::PAIR_ARB_MAX_CCY;  // Maximum currencies

/**
 * Global instrument_id cache.
 *
 * Storage: [venue_id][i0][j0] = (generation, instrument_id)
 * Size: ~16 venues * 256 ccys * 256 ccys * 8 bytes = 8MB
 *
 * Lock-free: single writer per (venue, pair), many readers.
 * Uses relaxed atomics for store/load (no ordering dependency).
 */
struct alignas(params::tuning::CACHE_LINE * 2) InstrumentIdCache {
    // -1 means not cached
    static constexpr int32_t NOT_CACHED = -1;
    static constexpr uint64_t NOT_CACHED_VAL = std::numeric_limits<uint64_t>::max();

    // 3D array: [venue][base_ccy][quote_ccy] -> packed (generation, instrument_id)
    std::atomic<uint64_t> ids[MAX_VENUES][MAX_CCY][MAX_CCY];
    std::atomic<uint32_t> generations[MAX_VENUES];

    // Statistics
    alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> hits{0};
    alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> misses{0};
    alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> updates{0};

    /**
     * Initialize cache (call once at startup).
     */
    void init() noexcept {
        for (int v = 0; v < MAX_VENUES; ++v) {
            generations[v].store(0, std::memory_order_relaxed);
            for (int i = 0; i < MAX_CCY; ++i) {
                for (int j = 0; j < MAX_CCY; ++j) {
                    ids[v][i][j].store(NOT_CACHED_VAL, std::memory_order_relaxed);
                }
            }
        }
        hits.store(0, std::memory_order_relaxed);
        misses.store(0, std::memory_order_relaxed);
        updates.store(0, std::memory_order_relaxed);
    }

    void bump_generation(int venue_id) noexcept {
        if (venue_id < 0 || venue_id >= MAX_VENUES) [[unlikely]] return;
        generations[venue_id].fetch_add(1, std::memory_order_relaxed);
    }

    /**
     * Store instrument_id for a pair (called from quote callback).
     * Lock-free: only one writer per (venue, i0, j0).
     *
     * @param venue_id  Venue ID (0-based)
     * @param i0        Base currency index
     * @param j0        Quote currency index
     * @param id        Instrument ID from adapter
     */
    // Note: always_inline removed - store() is init-time only (lookup() remains hot)
    void store(int venue_id, int i0, int j0, int32_t id) noexcept {
        if (venue_id < 0 || venue_id >= MAX_VENUES) [[unlikely]] return;
        if (i0 < 0 || i0 >= MAX_CCY || j0 < 0 || j0 >= MAX_CCY) [[unlikely]] return;
        if (id < 0) [[unlikely]] return;

        uint32_t gen = generations[venue_id].load(std::memory_order_relaxed);
        uint64_t packed = (static_cast<uint64_t>(gen) << 32) | static_cast<uint32_t>(id);

        // Only update if different (reduces cache line invalidation)
        auto& slot = ids[venue_id][i0][j0];
        if (slot.load(std::memory_order_relaxed) != packed) {
            slot.store(packed, std::memory_order_relaxed);
            updates.fetch_add(1, std::memory_order_relaxed);
        }
    }

    /**
     * Lookup instrument_id for a pair.
     * Returns NOT_CACHED (-1) if not found.
     *
     * @param venue_id  Venue ID (0-based)
     * @param i0        Base currency index
     * @param j0        Quote currency index
     * @return instrument_id or -1 if not cached
     */
    [[gnu::always_inline, gnu::hot]]
    int32_t lookup(int venue_id, int i0, int j0) const noexcept {
        if (venue_id < 0 || venue_id >= MAX_VENUES) [[unlikely]] return NOT_CACHED;
        if (i0 < 0 || i0 >= MAX_CCY || j0 < 0 || j0 >= MAX_CCY) [[unlikely]] return NOT_CACHED;

        uint64_t packed = ids[venue_id][i0][j0].load(std::memory_order_relaxed);
        if (packed == NOT_CACHED_VAL) return NOT_CACHED;

        uint32_t gen = static_cast<uint32_t>(packed >> 32);
        if (gen != generations[venue_id].load(std::memory_order_relaxed)) {
            return NOT_CACHED;
        }
        return static_cast<int32_t>(packed & 0xFFFFFFFFu);
    }

    /**
     * Lookup with stats tracking (for debugging).
     */
    int32_t lookup_with_stats(int venue_id, int i0, int j0) noexcept {
        int32_t id = lookup(venue_id, i0, j0);
        if (id != NOT_CACHED) {
            hits.fetch_add(1, std::memory_order_relaxed);
        } else {
            misses.fetch_add(1, std::memory_order_relaxed);
        }
        return id;
    }
};

// Global singleton (initialized in Run.cpp or main)
inline InstrumentIdCache g_instrument_id_cache;

// Convenience functions
inline void instrument_id_cache_init() {
    g_instrument_id_cache.init();
}

inline void instrument_id_cache_bump_generation(int venue_id) {
    g_instrument_id_cache.bump_generation(venue_id);
}

[[gnu::always_inline, gnu::hot]]
inline void instrument_id_cache_store(int venue_id, int i0, int j0, int32_t id) {
    g_instrument_id_cache.store(venue_id, i0, j0, id);
}

[[gnu::always_inline, gnu::hot]]
inline int32_t instrument_id_cache_lookup(int venue_id, int i0, int j0) {
    return g_instrument_id_cache.lookup(venue_id, i0, j0);
}

}  // namespace venue
