// pair_eval.cpp - Implementation of PairArbCache cold-path functions
// Hot-path functions are inline in pair_eval.h for performance

#include "pair_eval.h"
#include "core/config/params.h"
#include <cstring>
#include <cmath>

namespace strategies::pair_arb {

// =============================================================================
// Cold Path API Implementation
// =============================================================================

void pair_arb_cache_init(PairArbCache* cache) {
    if (!cache) return;

    // Zero out the SoA quote storage
    std::memset(&cache->quotes, 0, sizeof(cache->quotes));

    // Initialize pair_best (hot + stats)
    for (int i = 0; i < PAIR_ARB_MAX_PAIRS; ++i) {
        cache->pair_best_hot[i].best_bid_venue.store(-1, std::memory_order_relaxed);
        cache->pair_best_hot[i].best_ask_venue.store(-1, std::memory_order_relaxed);
        cache->pair_best_hot[i].version.store(0, std::memory_order_relaxed);
        cache->pair_best_hot[i].best_bid = 0.0;
        cache->pair_best_hot[i].best_ask = 0.0;
        cache->pair_best_hot[i].opportunity_start_cycles = 0;
        cache->pair_best_stats[i].last_lifetime_cycles = 0;
        cache->pair_best_stats[i].opportunities_count = 0;
        cache->pair_best_stats[i].total_lifetime_cycles = 0;
    }

    // Initialize pair lookup hash table (8KB vs 128KB 2D array)
    cache->pair_lookup_hash.clear();

    // Initialize pair metadata
    for (int i = 0; i < PAIR_ARB_MAX_PAIRS; ++i) {
        cache->pairs[i].i0 = -1;
        cache->pairs[i].j0 = -1;
        cache->pairs[i].pair_str[0] = '\0';
        cache->pairs[i].enabled = false;
    }
    cache->n_pairs = 0;

    // Initialize venue configuration
    for (int i = 0; i < PAIR_ARB_MAX_VENUES; ++i) {
        cache->venue_fee_mult[i] = 1.0;
        cache->venue_enabled[i] = false;
        cache->venue_ids[i] = -1;
    }
    cache->venue_enabled_mask = 0;
    cache->n_venues = 0;
    cache->venue_count = 0;

    // Initialize signal queue
    cache->signal_queue.head.store(0, std::memory_order_relaxed);
    cache->signal_queue.tail.store(0, std::memory_order_relaxed);
    cache->signals_queued.store(0, std::memory_order_relaxed);
    cache->signals_dropped.store(0, std::memory_order_relaxed);

    // Initialize statistics
    cache->ticks_processed.store(0, std::memory_order_relaxed);
    cache->ticks_tracked.store(0, std::memory_order_relaxed);
    cache->signals_emitted.store(0, std::memory_order_relaxed);
    cache->same_venue_skipped.store(0, std::memory_order_relaxed);

    // Default configuration from params
    cache->min_spread_bps = params::risk::MIN_SPREAD_BPS;
    cache->max_age_ms = params::timing::MAX_QUOTE_AGE_MS;
    cache->max_skew_ms = params::timing::MAX_SKEW_MS;
    cache->max_age_cycles = ticks_ns_to_cycles(
        static_cast<uint64_t>(params::timing::MAX_QUOTE_AGE_MS * params::timing::NS_PER_MS));
    cache->max_skew_cycles = ticks_ns_to_cycles(
        static_cast<uint64_t>(params::timing::MAX_SKEW_MS * params::timing::NS_PER_MS));

    // Callback
    cache->on_signal = nullptr;
    cache->on_signal_user = nullptr;

    // Phase
    cache->phase.store(PairArbCache::Phase::INIT, std::memory_order_relaxed);
}

void pair_arb_cache_configure(PairArbCache* cache,
                               double min_spread_bps,
                               double max_age_ms,
                               double max_skew_ms) {
    if (!cache) return;
    if (cache->phase.load(std::memory_order_relaxed) != PairArbCache::Phase::INIT) return;

    cache->min_spread_bps = min_spread_bps;
    cache->max_age_ms = max_age_ms;
    cache->max_skew_ms = max_skew_ms;
    cache->max_age_cycles = ticks_ns_to_cycles(
        static_cast<uint64_t>(max_age_ms * params::timing::NS_PER_MS));
    cache->max_skew_cycles = ticks_ns_to_cycles(
        static_cast<uint64_t>(max_skew_ms * params::timing::NS_PER_MS));
}

int pair_arb_cache_add_pair(PairArbCache* cache,
                             int i0, int j0,
                             const char* pair_str) {
    if (!cache || !pair_str) return -1;
    if (cache->phase.load(std::memory_order_relaxed) != PairArbCache::Phase::INIT) return -1;
    if (i0 < 0 || i0 >= PAIR_ARB_MAX_CCY) return -1;
    if (j0 < 0 || j0 >= PAIR_ARB_MAX_CCY) return -1;
    if (cache->n_pairs >= PAIR_ARB_MAX_PAIRS) return -1;

    // Check for duplicate using hash table
    int16_t existing = cache->pair_lookup_hash.lookup(i0, j0);
    if (existing >= 0) {
        return existing;  // Already registered
    }

    int pair_id = cache->n_pairs++;
    cache->pairs[pair_id].i0 = static_cast<int16_t>(i0);
    cache->pairs[pair_id].j0 = static_cast<int16_t>(j0);
    std::strncpy(cache->pairs[pair_id].pair_str, pair_str, sizeof(cache->pairs[pair_id].pair_str) - 1);
    cache->pairs[pair_id].pair_str[sizeof(cache->pairs[pair_id].pair_str) - 1] = '\0';
    cache->pairs[pair_id].enabled = true;

    // Update lookup hash table (8KB vs 128KB 2D array)
    cache->pair_lookup_hash.insert(i0, j0, static_cast<int16_t>(pair_id));

    return pair_id;
}

void pair_arb_cache_add_venue(PairArbCache* cache,
                               int venue_id,
                               double fee_bps) {
    if (!cache) return;
    if (cache->phase.load(std::memory_order_relaxed) != PairArbCache::Phase::INIT) return;
    if (venue_id < 0 || venue_id >= PAIR_ARB_MAX_VENUES) return;

    // Calculate fee multiplier: (1 - fee/10000)
    double fee_mult = 1.0 - fee_bps / params::tuning::BPS_SCALE;
    cache->venue_fee_mult[venue_id] = fee_mult;
    cache->venue_enabled[venue_id] = true;
    cache->venue_enabled_mask |= (1u << venue_id);
    cache->n_venues++;
}

void pair_arb_cache_set_callback(PairArbCache* cache,
                                  pair_arb_signal_cb cb,
                                  void* user) {
    if (!cache) return;
    if (cache->phase.load(std::memory_order_relaxed) != PairArbCache::Phase::INIT) return;

    cache->on_signal = cb;
    cache->on_signal_user = user;
}

void pair_arb_cache_seal(PairArbCache* cache) {
    if (!cache) return;
    if (cache->phase.load(std::memory_order_relaxed) != PairArbCache::Phase::INIT) return;

    // Build venue_ids array for fast iteration
    cache->venue_count = 0;
    for (int v = 0; v < PAIR_ARB_MAX_VENUES && cache->venue_count < PAIR_ARB_MAX_VENUES; ++v) {
        if (cache->venue_enabled[v]) {
            cache->venue_ids[cache->venue_count++] = static_cast<int8_t>(v);
        }
    }

    // Seal the cache
    cache->phase.store(PairArbCache::Phase::SEALED, std::memory_order_release);
}

}  // namespace strategies::pair_arb
