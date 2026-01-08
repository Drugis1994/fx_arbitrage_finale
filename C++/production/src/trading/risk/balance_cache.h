#pragma once
#include <stdint.h>
#include <stdbool.h>
#include <stddef.h>
#include "core/config/params.h"

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// BALANCE CACHE - HFT-Grade Async Balance Management
// =============================================================================
// Lock-free balance cache with seqlock for ultra-low-latency reads.
// Designed for concurrent access from IO thread (updates) and trading thread (reads).
// Writers are serialized to preserve the single-writer seqlock contract.
//
// Key features:
// - Seqlock per entry: ~5ns reads, writers never block readers
// - Atomic fetch coordination: prevents duplicate REST calls
// - Automatic invalidation on fill: marks balance stale after order execution
// - Reserve tracking: prevents over-trading during async execution
// =============================================================================

// NOTE: These must match params::buffers::MAX_VENUES and params::buffers::MAX_CURRENCIES
// See: core/config/params.h for authoritative values
static constexpr int BALANCE_CACHE_MAX_VENUES = params::buffers::MAX_VENUES;
static constexpr int BALANCE_CACHE_MAX_CURRENCIES = params::buffers::MAX_CURRENCIES;

// Per-currency balance entry (cache-line aligned for seqlock)
typedef struct balance_entry_t {
    char currency[params::buffers::CURRENCY_BUFFER_SIZE];
    double free;           // Available for trading
    double locked;         // In open orders
    double total;          // free + locked
    double reserved;       // Reserved by pending async orders (subtract from free)
    uint64_t ts_updated_cycles;  // cycles
    int valid;             // 1 if this entry has been populated
} balance_entry_t;

// Per-venue balance cache
typedef struct venue_balance_cache_t {
    int venue_id;
    balance_entry_t entries[BALANCE_CACHE_MAX_CURRENCIES];
    size_t n_entries;
    uint64_t last_fetch_cycles;  // cycles
    // NOTE: fetch_pending and rate_limited are now atomic (implemented in .cpp)
    int _fetch_pending_storage;   // Use balance_cache_try_start_fetch()
    int _rate_limited_storage;    // Use internal atomic access
} venue_balance_cache_t;

// =============================================================================
// CONFIGURATION (write-once, set before workers start)
// =============================================================================

typedef struct balance_cache_config_t {
    uint64_t min_fetch_interval_ns;  // minimum time between fetches (default 1s)
    uint64_t rate_limit_backoff_ns;  // extra delay after rate limit (default 5s)
    uint64_t stale_threshold_ns;     // balance considered stale after this (default 10s)
    double min_balance_buffer;       // require free > cost * (1 + buffer) (default 0.05 = 5%)
    int auto_fetch_on_miss;          // 1 = auto-trigger fetch on cache miss
} balance_cache_config_t;

// Initialize with config (call once at startup, before workers)
void balance_cache_init(const balance_cache_config_t* config);

// Get current config (read-only after init)
balance_cache_config_t balance_cache_get_config(void);
// Precomputed stale threshold in cycles (set during init)
uint64_t balance_cache_stale_threshold_cycles(void);

// =============================================================================
// CACHE OPERATIONS (lock-free, safe from any thread)
// =============================================================================

// Register a venue (call during setup)
void balance_cache_register_venue(int venue_id);

// Get cached balance for currency at venue
// Returns: 1 if found and valid, 0 if not cached or stale
// Sets *out_free (minus reserved) and *out_total if found
int balance_cache_get(int venue_id, const char* currency,
                      double* out_free, double* out_total);

// Get balance with staleness info
// Returns: 1 if found, 0 if not cached
// Sets *out_stale_cycles to age in cycles (0 = fresh)
int balance_cache_get_with_age(int venue_id, const char* currency,
                               double* out_free, double* out_total,
                               uint64_t* out_stale_cycles);

// Update cache with fresh balance data (called by background fetcher)
void balance_cache_update(int venue_id, const char* currency,
                          double free, double locked, uint64_t now_cycles);  // now_cycles in cycles

// =============================================================================
// RESERVE MANAGEMENT (prevents over-trading during async execution)
// =============================================================================

// Reserve balance for pending order (atomic, returns 1 if successful)
// Checks: free - reserved >= amount * (1 + buffer)
int balance_cache_reserve(int venue_id, const char* currency, double amount);

// Release reserved balance (call when order completes or fails)
void balance_cache_release(int venue_id, const char* currency, double amount);

// Apply fill: reduce balance by cost, clear reservation
// Called when order fills successfully
void balance_cache_apply_fill(int venue_id, const char* currency,
                              double cost, double reserved_amount);

// Invalidate balance (mark as stale, triggers refetch)
// Called after order execution to force fresh data
void balance_cache_invalidate(int venue_id, const char* currency);

// =============================================================================
// FETCH COORDINATION (prevents duplicate REST calls)
// =============================================================================

// Try to acquire fetch lock for venue (atomic CAS)
// Returns: 1 if acquired (caller should fetch), 0 if fetch already pending
int balance_cache_try_start_fetch(int venue_id);

// Mark fetch complete (clears pending flag)
void balance_cache_fetch_done(int venue_id, int was_rate_limited);

// Check if fetch is allowed (respects rate limits and intervals)
int balance_cache_should_fetch(int venue_id, uint64_t now_cycles);  // now_cycles in cycles

// Force immediate refetch (bypasses rate limit for critical situations)
void balance_cache_force_refetch(int venue_id);

// =============================================================================
// DIAGNOSTICS
// =============================================================================

typedef struct balance_cache_stats_t {
    int venue_id;
    size_t n_currencies;
    uint64_t last_fetch_cycles;   // cycles
    int fetch_pending;
    int rate_limited;
    uint64_t oldest_entry_cycles; // cycles
    double total_reserved;       // Sum of all reservations
    uint64_t reserve_count;      // Number of active reservations
    uint64_t fills_applied;      // Number of fills processed
} balance_cache_stats_t;

balance_cache_stats_t balance_cache_get_stats(int venue_id);

// Print all balances for venue (debug)
void balance_cache_dump(int venue_id);

#ifdef __cplusplus
}
#endif
