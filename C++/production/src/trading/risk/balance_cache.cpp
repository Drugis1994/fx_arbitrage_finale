#include "risk/balance_cache.h"
#include "utils/ticks.h"
#include "utils/cache_line_atomic.h"
#include "config/params.h"

#include <string.h>
#include <atomic>
#include <stdio.h>

#if defined(__x86_64__) || defined(_M_X64)
#include <immintrin.h>
#define CPU_PAUSE() _mm_pause()
#elif defined(__aarch64__)
#define CPU_PAUSE() __asm__ __volatile__("yield" ::: "memory")
#else
#define CPU_PAUSE() ((void)0)
#endif

// =============================================================================
// FAST CURRENCY KEY - Pack currency string into uint64_t for O(1) comparison
// =============================================================================
// Currencies are 3-8 chars (BTC, ETH, USDT, etc.). Pack into 64-bit integer
// for single-instruction comparison instead of strncmp() loop.
// =============================================================================

[[gnu::hot, gnu::always_inline]]
static inline uint64_t currency_to_key(const char* currency) {
    uint64_t key = 0;
    // Pack up to 8 chars into uint64_t (little-endian, zero-padded)
    for (size_t i = 0; i < params::buffers::CURRENCY_SYMBOL_SIZE && currency[i]; ++i) {
        key |= static_cast<uint64_t>(static_cast<unsigned char>(currency[i])) << (i * 8);
    }
    return key;
}

// =============================================================================
// HFT-GRADE BALANCE CACHE
// =============================================================================
// Uses seqlock pattern for lock-free concurrent reads.
// Writers increment version before/after writes (odd = writing, even = stable).
// Readers retry if version changed or was odd during read.
// =============================================================================

// Seqlock-protected balance entry (internal, cache-line aligned)
struct alignas(params::tuning::CACHE_LINE) SeqlockBalanceEntry {
    std::atomic<uint64_t> version{0};  // Seqlock version (odd = write in progress)
    uint64_t currency_key;             // Packed currency for O(1) comparison
    char currency[params::buffers::CURRENCY_BUFFER_SIZE];
    double free;
    double locked;
    double total;
    double reserved;
    uint64_t ts_updated_cycles;
    int valid;
    // Note: entry size exceeds one cache line; keep alignas for predictable placement
};

// Per-venue cache with atomic coordination
struct alignas(params::tuning::CACHE_LINE) VenueCache {
    int venue_id;
    std::atomic<int> fetch_pending{0};      // Atomic CAS for fetch coordination
    std::atomic<int> rate_limited{0};       // Atomic flag
    std::atomic<uint64_t> last_fetch_cycles{0}; // Atomic for cross-thread visibility
    std::atomic<size_t> n_entries{0};       // Atomic entry count
    std::atomic<uint64_t> fills_applied{0}; // Stats counter

    SeqlockBalanceEntry entries[BALANCE_CACHE_MAX_CURRENCIES];
};

// =============================================================================
// GLOBAL STATE
// =============================================================================

static balance_cache_config_t g_config = {
    .min_fetch_interval_ns = params::timing::BALANCE_MIN_FETCH_NS,
    .rate_limit_backoff_ns = params::timing::BALANCE_RATE_LIMIT_NS,
    .stale_threshold_ns = params::timing::BALANCE_STALE_THRESHOLD_NS,
    .min_balance_buffer = params::risk::BALANCE_BUFFER_DEFAULT,
    .auto_fetch_on_miss = params::risk::BALANCE_AUTO_FETCH_ON_MISS
};

static uint64_t g_min_fetch_interval_cycles = 0;
static uint64_t g_backoff_interval_cycles = 0;
static uint64_t g_stale_threshold_cycles = 0;

static VenueCache g_venues[BALANCE_CACHE_MAX_VENUES];
static CacheLineAtomic<int> g_n_venues{0};
static CacheLineAtomic<bool> g_initialized{false};

// Serialize writers across threads to satisfy seqlock single-writer contract.
static std::atomic_flag g_write_lock = ATOMIC_FLAG_INIT;

struct BalanceWriteGuard {
    BalanceWriteGuard() {
        while (g_write_lock.test_and_set(std::memory_order_acquire)) {
            CPU_PAUSE();
        }
    }
    ~BalanceWriteGuard() {
        g_write_lock.clear(std::memory_order_release);
    }
};

// O(1) venue_id -> slot lookup (initialized to -1 = not registered)
// Optimization: eliminates O(n) linear search in find_venue_slot()
static std::atomic<int> g_venue_to_slot[BALANCE_CACHE_MAX_VENUES];

// Spinlock for venue registration (low contention, called once per venue at startup)
static std::atomic_flag g_registration_lock = ATOMIC_FLAG_INIT;

static void init_venue_to_slot() {
    for (int i = 0; i < BALANCE_CACHE_MAX_VENUES; ++i) {
        g_venue_to_slot[i].store(-1, std::memory_order_relaxed);
    }
}

// =============================================================================
// INITIALIZATION (write-once)
// =============================================================================

void balance_cache_init(const balance_cache_config_t* config)
{
    bool expected = false;
    if (!g_initialized.compare_exchange_strong(expected, true,
            std::memory_order_acq_rel, std::memory_order_relaxed)) {
        return;  // Already initialized
    }

    if (config) {
        g_config = *config;
    }

    g_min_fetch_interval_cycles = ticks_ns_to_cycles(g_config.min_fetch_interval_ns);
    g_backoff_interval_cycles = ticks_ns_to_cycles(
        g_config.min_fetch_interval_ns + g_config.rate_limit_backoff_ns);
    g_stale_threshold_cycles = ticks_ns_to_cycles(g_config.stale_threshold_ns);

    // Zero all venue caches and O(1) lookup table
    init_venue_to_slot();
    for (int i = 0; i < BALANCE_CACHE_MAX_VENUES; ++i) {
        g_venues[i].venue_id = -1;  // Mark as unused
        g_venues[i].fetch_pending.store(0, std::memory_order_relaxed);
        g_venues[i].rate_limited.store(0, std::memory_order_relaxed);
        g_venues[i].last_fetch_cycles.store(0, std::memory_order_relaxed);
        g_venues[i].n_entries.store(0, std::memory_order_relaxed);
        g_venues[i].fills_applied.store(0, std::memory_order_relaxed);

        for (int j = 0; j < BALANCE_CACHE_MAX_CURRENCIES; ++j) {
            g_venues[i].entries[j].version.store(0, std::memory_order_relaxed);
            g_venues[i].entries[j].valid = 0;
        }
    }
    g_n_venues.store(0, std::memory_order_release);
}

balance_cache_config_t balance_cache_get_config(void)
{
    return g_config;
}

uint64_t balance_cache_stale_threshold_cycles(void)
{
    return g_stale_threshold_cycles;
}

// =============================================================================
// VENUE REGISTRATION
// =============================================================================

void balance_cache_register_venue(int venue_id)
{
    // Bounds check for O(1) lookup table
    if (venue_id < 0 || venue_id >= BALANCE_CACHE_MAX_VENUES)
        return;

    // Fast path: O(1) check if already registered (no lock needed for read)
    if (g_venue_to_slot[venue_id].load(std::memory_order_acquire) >= 0)
        return;

    // Slow path: acquire lock for registration (rare, startup only)
    while (g_registration_lock.test_and_set(std::memory_order_acquire)) { /* spin */ }

    // Double-check under lock
    if (g_venue_to_slot[venue_id].load(std::memory_order_relaxed) >= 0) {
        g_registration_lock.clear(std::memory_order_release);
        return;
    }

    int n = g_n_venues.load(std::memory_order_relaxed);
    if (n >= BALANCE_CACHE_MAX_VENUES) {
        g_registration_lock.clear(std::memory_order_release);
        return;
    }

    // Slot allocation under lock (no race possible)
    int slot = n;
    g_n_venues.store(n + 1, std::memory_order_relaxed);

    g_venues[slot].venue_id = venue_id;
    g_venues[slot].n_entries.store(0, std::memory_order_relaxed);
    g_venues[slot].last_fetch_cycles.store(0, std::memory_order_relaxed);
    g_venues[slot].fetch_pending.store(0, std::memory_order_relaxed);
    g_venues[slot].rate_limited.store(0, std::memory_order_relaxed);

    // Populate O(1) lookup table (must be visible before lock release)
    g_venue_to_slot[venue_id].store(slot, std::memory_order_release);

    g_registration_lock.clear(std::memory_order_release);
}

// Find venue slot (returns -1 if not found)
// O(1) direct array lookup - no loop!
[[gnu::hot, gnu::always_inline]]
static inline int find_venue_slot(int venue_id)
{
    if (venue_id < 0 || venue_id >= BALANCE_CACHE_MAX_VENUES) [[unlikely]]
        return -1;
    return g_venue_to_slot[venue_id].load(std::memory_order_acquire);
}

// Find or create entry slot for currency (returns -1 if full)
// O(n) scan but uses uint64_t key comparison instead of strncmp (~10x faster)
static int find_or_create_entry(VenueCache* vc, const char* currency)
{
    const uint64_t key = currency_to_key(currency);
    size_t n = vc->n_entries.load(std::memory_order_acquire);

    // Find existing - O(1) per comparison using packed key
    for (size_t i = 0; i < n; ++i) {
        if (vc->entries[i].currency_key == key) {
            return (int)i;  // No [[likely]]: most loop iterations don't match
        }
    }

    // Create new (atomic increment)
    size_t slot = vc->n_entries.fetch_add(1, std::memory_order_acq_rel);
    if (slot >= BALANCE_CACHE_MAX_CURRENCIES) {
        vc->n_entries.fetch_sub(1, std::memory_order_relaxed);
        return -1;
    }

    // Initialize currency key and name (safe - new slot, no readers yet)
    vc->entries[slot].currency_key = key;
    size_t len = strlen(currency);
    size_t max_len = params::buffers::CURRENCY_BUFFER_SIZE - 1;
    size_t copy_len = len < max_len ? len : max_len;
    memcpy(vc->entries[slot].currency, currency, copy_len);
    vc->entries[slot].currency[copy_len] = '\0';

    return (int)slot;
}

// =============================================================================
// SEQLOCK READ (lock-free, ~5ns)
// =============================================================================

static constexpr int MAX_READ_SPINS = params::tuning::BALANCE_READ_SPINS;

static int seqlock_read_entry(const SeqlockBalanceEntry* entry,
                              double* out_free, double* out_total,
                              double* out_reserved, uint64_t* out_ts)
{
    for (int spin = 0; spin < MAX_READ_SPINS; ++spin) {
        // Read version before
        uint64_t v1 = entry->version.load(std::memory_order_acquire);

        // If odd, writer is active - spin
        if (v1 & 1) {
            CPU_PAUSE();
            continue;
        }

        // Read data
        double free = entry->free;
        double total = entry->total;
        double reserved = entry->reserved;
        uint64_t ts = entry->ts_updated_cycles;
        int valid = entry->valid;

        // Memory fence to ensure reads complete before version check
        std::atomic_thread_fence(std::memory_order_acquire);

        // Read version after
        uint64_t v2 = entry->version.load(std::memory_order_relaxed);

        // If versions match and still even, data is consistent
        if (v1 == v2 && valid) {
            if (out_free) *out_free = free;
            if (out_total) *out_total = total;
            if (out_reserved) *out_reserved = reserved;
            if (out_ts) *out_ts = ts;
            return 1;
        }

        CPU_PAUSE();
    }

    // Timeout - return failure (caller should retry or skip)
    return 0;
}

// =============================================================================
// SEQLOCK WRITE (brief lock, ~10ns)
// =============================================================================

static void seqlock_write_entry(SeqlockBalanceEntry* entry,
                                double free, double locked, double reserved,
                                uint64_t ts)
{
    // Increment version to odd (signals write in progress)
    uint64_t v = entry->version.fetch_add(1, std::memory_order_acquire);

    // Write data
    entry->free = free;
    entry->locked = locked;
    entry->total = free + locked;
    entry->reserved = reserved;
    entry->ts_updated_cycles = ts;
    entry->valid = 1;

    // Memory fence to ensure writes complete before version update
    std::atomic_thread_fence(std::memory_order_release);

    // Increment version to even (signals write complete)
    entry->version.store(v + 2, std::memory_order_release);
}

// =============================================================================
// CACHE OPERATIONS
// =============================================================================

int balance_cache_get(int venue_id, const char* currency,
                      double* out_free, double* out_total)
{
    if (!currency || !out_free || !out_total) [[unlikely]]
        return 0;

    int slot = find_venue_slot(venue_id);
    if (slot < 0) [[unlikely]]
        return 0;

    VenueCache* vc = &g_venues[slot];
    const uint64_t key = currency_to_key(currency);
    size_t n = vc->n_entries.load(std::memory_order_acquire);

    for (size_t i = 0; i < n; ++i) {
        if (vc->entries[i].currency_key == key) {
            // No [[likely]] on loop match - most iterations don't match
            double free, total, reserved;
            if (seqlock_read_entry(&vc->entries[i], &free, &total, &reserved, nullptr)) [[likely]] {
                // Subtract reserved from available free balance
                *out_free = free - reserved;
                *out_total = total;
                return 1;
            }
            return 0;  // Read failed (contention)
        }
    }

    return 0;  // Not found
}

int balance_cache_get_with_age(int venue_id, const char* currency,
                               double* out_free, double* out_total,
                               uint64_t* out_stale_cycles)
{
    if (!currency || !out_free || !out_total) [[unlikely]]
        return 0;

    int slot = find_venue_slot(venue_id);
    if (slot < 0) [[unlikely]]
        return 0;

    VenueCache* vc = &g_venues[slot];
    const uint64_t key = currency_to_key(currency);
    size_t n = vc->n_entries.load(std::memory_order_acquire);

    for (size_t i = 0; i < n; ++i) {
        if (vc->entries[i].currency_key == key) {
            // No [[likely]] on loop match - most iterations don't match
            double free, total, reserved;
            uint64_t ts;
            if (seqlock_read_entry(&vc->entries[i], &free, &total, &reserved, &ts)) [[likely]] {
                *out_free = free - reserved;
                *out_total = total;
                if (out_stale_cycles) {
                    uint64_t now = ticks_now_cycles();
                    *out_stale_cycles = (now > ts) ? (now - ts) : 0;
                }
                return 1;
            }
            return 0;
        }
    }

    return 0;
}

void balance_cache_update(int venue_id, const char* currency,
                          double free, double locked, uint64_t now_cycles)
{
    if (!currency)
        return;

    BalanceWriteGuard guard;

    int slot = find_venue_slot(venue_id);
    if (slot < 0) {
        balance_cache_register_venue(venue_id);
        slot = find_venue_slot(venue_id);
        if (slot < 0)
            return;
    }

    VenueCache* vc = &g_venues[slot];
    int entry_idx = find_or_create_entry(vc, currency);
    if (entry_idx < 0)
        return;

    // Preserve existing reservation when updating from REST
    double current_reserved = 0.0;
    seqlock_read_entry(&vc->entries[entry_idx], nullptr, nullptr, &current_reserved, nullptr);

    seqlock_write_entry(&vc->entries[entry_idx], free, locked, current_reserved, now_cycles);
    vc->last_fetch_cycles.store(now_cycles, std::memory_order_release);
}

// =============================================================================
// RESERVE MANAGEMENT
// =============================================================================

int balance_cache_reserve(int venue_id, const char* currency, double amount)
{
    if (!currency || amount <= 0)
        return 0;

    BalanceWriteGuard guard;

    int slot = find_venue_slot(venue_id);
    if (slot < 0)
        return 0;

    VenueCache* vc = &g_venues[slot];
    const uint64_t key = currency_to_key(currency);
    size_t n = vc->n_entries.load(std::memory_order_acquire);

    for (size_t i = 0; i < n; ++i) {
        if (vc->entries[i].currency_key == key) {
            SeqlockBalanceEntry* entry = &vc->entries[i];

            // Spin to get consistent read
            for (int spin = 0; spin < MAX_READ_SPINS; ++spin) {
                uint64_t v1 = entry->version.load(std::memory_order_acquire);
                if (v1 & 1) {
                    CPU_PAUSE();
                    continue;
                }

                double free = entry->free;
                double reserved = entry->reserved;
                uint64_t ts = entry->ts_updated_cycles;
                double locked = entry->locked;

                std::atomic_thread_fence(std::memory_order_acquire);

                uint64_t v2 = entry->version.load(std::memory_order_relaxed);
                if (v1 != v2) {
                    CPU_PAUSE();
                    continue;
                }

                // Check if we have enough balance with buffer
                double available = free - reserved;
                double required = amount * (1.0 + g_config.min_balance_buffer);

                if (available < required) [[unlikely]] {
                    return 0;  // Insufficient balance
                }

                // Write new reservation (includes all current data + new reserved)
                seqlock_write_entry(entry, free, locked, reserved + amount, ts);
                return 1;
            }
            return 0;  // Contention timeout
        }
    }

    return 0;  // Currency not found
}

void balance_cache_release(int venue_id, const char* currency, double amount)
{
    if (!currency || amount <= 0) [[unlikely]]
        return;

    BalanceWriteGuard guard;

    int slot = find_venue_slot(venue_id);
    if (slot < 0) [[unlikely]]
        return;

    VenueCache* vc = &g_venues[slot];
    const uint64_t key = currency_to_key(currency);
    size_t n = vc->n_entries.load(std::memory_order_acquire);

    for (size_t i = 0; i < n; ++i) {
        if (vc->entries[i].currency_key == key) {
            SeqlockBalanceEntry* entry = &vc->entries[i];

            // Read current values
            double free, reserved;
            uint64_t ts;
            for (int spin = 0; spin < MAX_READ_SPINS; ++spin) {
                uint64_t v1 = entry->version.load(std::memory_order_acquire);
                if (v1 & 1) { CPU_PAUSE(); continue; }

                free = entry->free;
                reserved = entry->reserved;
                ts = entry->ts_updated_cycles;
                double locked = entry->locked;

                std::atomic_thread_fence(std::memory_order_acquire);
                uint64_t v2 = entry->version.load(std::memory_order_relaxed);
                if (v1 == v2) {
                    // Reduce reservation (don't go negative)
                    double new_reserved = reserved - amount;
                    if (new_reserved < 0) new_reserved = 0;
                    seqlock_write_entry(entry, free, locked, new_reserved, ts);
                    return;
                }
                CPU_PAUSE();
            }
            return;
        }
    }
}

void balance_cache_apply_fill(int venue_id, const char* currency,
                              double cost, double reserved_amount)
{
    if (!currency)
        return;

    BalanceWriteGuard guard;

    int slot = find_venue_slot(venue_id);
    if (slot < 0)
        return;

    VenueCache* vc = &g_venues[slot];
    const uint64_t key = currency_to_key(currency);
    size_t n = vc->n_entries.load(std::memory_order_acquire);

    for (size_t i = 0; i < n; ++i) {
        if (vc->entries[i].currency_key == key) {
            SeqlockBalanceEntry* entry = &vc->entries[i];

            for (int spin = 0; spin < MAX_READ_SPINS; ++spin) {
                uint64_t v1 = entry->version.load(std::memory_order_acquire);
                if (v1 & 1) { CPU_PAUSE(); continue; }

                double free = entry->free;
                double locked = entry->locked;
                double reserved = entry->reserved;

                std::atomic_thread_fence(std::memory_order_acquire);
                uint64_t v2 = entry->version.load(std::memory_order_relaxed);
                if (v1 == v2) {
                    // Reduce free balance by cost, release reservation
                    double new_free = free - cost;
                    if (new_free < 0) new_free = 0;

                    double new_reserved = reserved - reserved_amount;
                    if (new_reserved < 0) new_reserved = 0;

                    seqlock_write_entry(entry, new_free, locked, new_reserved, ticks_now_cycles());
                    vc->fills_applied.fetch_add(1, std::memory_order_relaxed);
                    return;
                }
                CPU_PAUSE();
            }
            return;
        }
    }
}

void balance_cache_invalidate(int venue_id, const char* currency)
{
    if (!currency)
        return;

    BalanceWriteGuard guard;

    int slot = find_venue_slot(venue_id);
    if (slot < 0)
        return;

    VenueCache* vc = &g_venues[slot];
    const uint64_t key = currency_to_key(currency);
    size_t n = vc->n_entries.load(std::memory_order_acquire);

    for (size_t i = 0; i < n; ++i) {
        if (vc->entries[i].currency_key == key) {
            SeqlockBalanceEntry* entry = &vc->entries[i];

            // Set timestamp to 0 to force refetch
            uint64_t v = entry->version.fetch_add(1, std::memory_order_acquire);
            entry->ts_updated_cycles = 0;
            std::atomic_thread_fence(std::memory_order_release);
            entry->version.store(v + 2, std::memory_order_release);
            return;
        }
    }
}

// =============================================================================
// FETCH COORDINATION (atomic CAS)
// =============================================================================

int balance_cache_try_start_fetch(int venue_id)
{
    int slot = find_venue_slot(venue_id);
    if (slot < 0)
        return 0;

    VenueCache* vc = &g_venues[slot];

    // Atomic compare-and-swap: only succeed if currently 0
    int expected = 0;
    return vc->fetch_pending.compare_exchange_strong(
        expected, 1,
        std::memory_order_acq_rel,
        std::memory_order_relaxed
    ) ? 1 : 0;
}

void balance_cache_fetch_done(int venue_id, int was_rate_limited)
{
    int slot = find_venue_slot(venue_id);
    if (slot < 0)
        return;

    VenueCache* vc = &g_venues[slot];
    vc->last_fetch_cycles.store(ticks_now_cycles(), std::memory_order_release);

    if (was_rate_limited) {
        vc->rate_limited.store(1, std::memory_order_release);
        // Keep fetch_pending = 1 so should_fetch respects backoff
    } else {
        vc->rate_limited.store(0, std::memory_order_relaxed);
        vc->fetch_pending.store(0, std::memory_order_release);
    }
}

int balance_cache_should_fetch(int venue_id, uint64_t now_cycles)
{
    int slot = find_venue_slot(venue_id);
    if (slot < 0)
        return 0;

    VenueCache* vc = &g_venues[slot];

    // If rate-limited, check if backoff expired
    if (vc->rate_limited.load(std::memory_order_acquire)) [[unlikely]] {
        uint64_t last = vc->last_fetch_cycles.load(std::memory_order_relaxed);
        uint64_t interval = g_backoff_interval_cycles;
        if (last > 0 && (now_cycles - last) < interval)
            return 0;

        // Backoff expired - clear rate limit and pending
        vc->rate_limited.store(0, std::memory_order_relaxed);
        vc->fetch_pending.store(0, std::memory_order_release);
    }

    // If fetch already pending (and not rate-limited), don't start another
    if (vc->fetch_pending.load(std::memory_order_acquire)) [[unlikely]]
        return 0;

    // Check minimum interval
    uint64_t last = vc->last_fetch_cycles.load(std::memory_order_relaxed);
    uint64_t min_interval = g_min_fetch_interval_cycles;
    if (last > 0 && (now_cycles - last) < min_interval) [[unlikely]]
        return 0;

    return 1;
}

void balance_cache_force_refetch(int venue_id)
{
    int slot = find_venue_slot(venue_id);
    if (slot < 0)
        return;

    VenueCache* vc = &g_venues[slot];

    // Clear all flags to allow immediate fetch
    vc->rate_limited.store(0, std::memory_order_relaxed);
    vc->fetch_pending.store(0, std::memory_order_relaxed);
    vc->last_fetch_cycles.store(0, std::memory_order_release);
}

// =============================================================================
// DIAGNOSTICS
// =============================================================================

balance_cache_stats_t balance_cache_get_stats(int venue_id)
{
    balance_cache_stats_t stats = {};
    stats.venue_id = venue_id;

    int slot = find_venue_slot(venue_id);
    if (slot < 0)
        return stats;

    VenueCache* vc = &g_venues[slot];

    stats.n_currencies = vc->n_entries.load(std::memory_order_relaxed);
    stats.last_fetch_cycles = vc->last_fetch_cycles.load(std::memory_order_relaxed);
    stats.fetch_pending = vc->fetch_pending.load(std::memory_order_relaxed);
    stats.rate_limited = vc->rate_limited.load(std::memory_order_relaxed);
    stats.fills_applied = vc->fills_applied.load(std::memory_order_relaxed);

    // Calculate totals and find oldest
    stats.oldest_entry_cycles = UINT64_MAX;
    stats.total_reserved = 0.0;
    stats.reserve_count = 0;

    for (size_t i = 0; i < stats.n_currencies; ++i) {
        double free, total, reserved;
        uint64_t ts;
        if (seqlock_read_entry(&vc->entries[i], &free, &total, &reserved, &ts)) {
            if (ts < stats.oldest_entry_cycles && ts > 0) {
                stats.oldest_entry_cycles = ts;
            }
            if (reserved > 0) {
                stats.total_reserved += reserved;
                stats.reserve_count++;
            }
        }
    }

    if (stats.oldest_entry_cycles == UINT64_MAX)
        stats.oldest_entry_cycles = 0;

    return stats;
}

void balance_cache_dump(int venue_id)
{
    int slot = find_venue_slot(venue_id);
    if (slot < 0) {
        fprintf(stderr, "balance_cache_dump: venue %d not found\n", venue_id);
        return;
    }

    VenueCache* vc = &g_venues[slot];
    size_t n = vc->n_entries.load(std::memory_order_acquire);

    fprintf(stderr, "=== Balance Cache: Venue %d ===\n", venue_id);
    fprintf(stderr, "  fetch_pending: %d\n", vc->fetch_pending.load(std::memory_order_relaxed));
    fprintf(stderr, "  rate_limited: %d\n", vc->rate_limited.load(std::memory_order_relaxed));
    fprintf(stderr, "  last_fetch_cycles: %llu\n",
            (unsigned long long)tsc_to_ns(vc->last_fetch_cycles.load(std::memory_order_relaxed)));
    fprintf(stderr, "  entries: %zu\n", n);

    for (size_t i = 0; i < n; ++i) {
        double free, total, reserved;
        uint64_t ts;
        if (seqlock_read_entry(&vc->entries[i], &free, &total, &reserved, &ts)) {
            uint64_t now = ticks_now_cycles();
            // Safe subtraction: avoid underflow when ts > now
            uint64_t age_ms = (now >= ts) ? tsc_to_ns(now - ts) / params::timing::NS_PER_MS : 0;
            fprintf(stderr, "    [%zu] %s: free=%.8f reserved=%.8f total=%.8f age=%llums\n",
                    i, vc->entries[i].currency, free, reserved, total, (unsigned long long)age_ms);
        }
    }
}
