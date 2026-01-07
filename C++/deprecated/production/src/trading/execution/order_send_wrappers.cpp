// order_send_wrappers.cpp - Implementation of order send wrapper functions
//
// Bridges between executors and venue adapters via venue_stream_t interface.
//
// OPTIMIZATIONS:
// - O(1) venue lookup via direct array cache (no callback loop)
// - Thread-local stats batching (reduces atomic contention)
// - Prefetch hints for cache efficiency

#include "order_send_wrappers.h"
#include "core/utils/timer.h"
#include "core/utils/ticks.h"
#include "core/utils/cache_line_atomic.h"
#include "core/config/params.h"
#include <atomic>
#include <cstdio>
#include <cstring>

namespace {

// =============================================================================
// Constants
// =============================================================================

constexpr int MAX_VENUES = params::buffers::MAX_VENUES;
constexpr int STATS_BATCH_SIZE = params::tuning::ORDER_STATS_BATCH_SIZE;

// =============================================================================
// O(1) Venue Cache - eliminates callback lookup overhead
// =============================================================================

alignas(params::tuning::CACHE_LINE * 2) struct {
    venue_stream_t* streams[MAX_VENUES];
    bool initialized;
} g_venue_cache{};

// Fallback callback (used only if direct cache not populated)
alignas(params::tuning::CACHE_LINE) struct {
    venue_lookup_fn lookup;
    void* user;
} g_venue_lookup{nullptr, nullptr};

// =============================================================================
// Order ID generator
// =============================================================================

alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> g_next_order_id{1};

// =============================================================================
// Thread-local stats batching - reduces atomic contention in hot path
// =============================================================================

struct alignas(params::tuning::CACHE_LINE) ThreadLocalStats {
    uint32_t ioc_sent{0};
    uint32_t ioc_success{0};
    uint32_t ioc_failed{0};
    uint32_t market_sent{0};
    uint32_t market_success{0};
    uint32_t market_failed{0};
    uint32_t venue_lookup_failed{0};
    uint32_t batch_count{0};
};

thread_local ThreadLocalStats tl_stats{};

// Global stats (updated in batches)
CacheLineAtomic<uint64_t> g_ioc_sent{0};
CacheLineAtomic<uint64_t> g_ioc_success{0};
CacheLineAtomic<uint64_t> g_ioc_failed{0};
CacheLineAtomic<uint64_t> g_market_sent{0};
CacheLineAtomic<uint64_t> g_market_success{0};
CacheLineAtomic<uint64_t> g_market_failed{0};
CacheLineAtomic<uint64_t> g_venue_lookup_failed{0};

// Execution latency tracking (cycles)
CacheLineAtomic<uint64_t> g_total_order_latency_cycles{0};
CacheLineAtomic<uint64_t> g_order_count{0};
CacheLineAtomic<uint64_t> g_max_order_latency_cycles{0};

// =============================================================================
// Helper Functions
// =============================================================================

[[gnu::always_inline]]
inline void flush_thread_local_stats() {
    if (tl_stats.ioc_sent > 0)
        g_ioc_sent.fetch_add(tl_stats.ioc_sent, std::memory_order_relaxed);
    if (tl_stats.ioc_success > 0)
        g_ioc_success.fetch_add(tl_stats.ioc_success, std::memory_order_relaxed);
    if (tl_stats.ioc_failed > 0)
        g_ioc_failed.fetch_add(tl_stats.ioc_failed, std::memory_order_relaxed);
    if (tl_stats.market_sent > 0)
        g_market_sent.fetch_add(tl_stats.market_sent, std::memory_order_relaxed);
    if (tl_stats.market_success > 0)
        g_market_success.fetch_add(tl_stats.market_success, std::memory_order_relaxed);
    if (tl_stats.market_failed > 0)
        g_market_failed.fetch_add(tl_stats.market_failed, std::memory_order_relaxed);
    if (tl_stats.venue_lookup_failed > 0)
        g_venue_lookup_failed.fetch_add(tl_stats.venue_lookup_failed, std::memory_order_relaxed);

    tl_stats = ThreadLocalStats{};
}

[[gnu::always_inline]]
inline void maybe_flush_stats() {
    if (++tl_stats.batch_count >= STATS_BATCH_SIZE) {
        flush_thread_local_stats();
    }
}

[[gnu::always_inline, gnu::hot]]
inline venue_stream_t* lookup_venue_fast(int32_t venue_id) {
    // O(1) direct array lookup
    if (venue_id >= 0 && venue_id < MAX_VENUES) [[likely]] {
        // Prefetch next cache line for consecutive lookups
        __builtin_prefetch(&g_venue_cache.streams[(venue_id + 1) & (MAX_VENUES - 1)], 0, 3);
        return g_venue_cache.streams[venue_id];
    }

    // Fallback to callback (rare - venue_id out of range)
    if (g_venue_lookup.lookup) {
        return g_venue_lookup.lookup(venue_id, g_venue_lookup.user);
    }
    return nullptr;
}

[[gnu::always_inline]]
inline void generate_order_id(char* out, size_t len) {
    uint64_t id = g_next_order_id.fetch_add(1, std::memory_order_relaxed);
    uint64_t ts = ticks_now_cycles();
    // Format: "B{timestamp_hex}{id_hex}" - compact but unique
    std::snprintf(out, len, "B%08llX%08llX",
                  static_cast<unsigned long long>(ts & 0xFFFFFFFF),
                  static_cast<unsigned long long>(id));
}

inline void record_latency(uint64_t start_cycles) {
    uint64_t now = ticks_now_cycles();
    uint64_t elapsed = (now > start_cycles) ? (now - start_cycles) : 0;
    g_total_order_latency_cycles.fetch_add(elapsed, std::memory_order_relaxed);
    g_order_count.fetch_add(1, std::memory_order_relaxed);

    // Update max latency (lock-free)
    uint64_t old_max = g_max_order_latency_cycles.load(std::memory_order_relaxed);
    while (elapsed > old_max) {
        if (g_max_order_latency_cycles.compare_exchange_weak(old_max, elapsed,
                std::memory_order_relaxed, std::memory_order_relaxed)) break;
    }
}

}  // namespace

// =============================================================================
// API Implementation
// =============================================================================

void order_send_set_venue_lookup(venue_lookup_fn lookup, void* user) {
    g_venue_lookup.lookup = lookup;
    g_venue_lookup.user = user;

    // Populate direct cache for O(1) lookup
    if (lookup) {
        for (int i = 0; i < MAX_VENUES; ++i) {
            g_venue_cache.streams[i] = lookup(i, user);
        }
        g_venue_cache.initialized = true;
    }
}

void order_send_register_venue(int venue_id, venue_stream_t* stream) {
    if (venue_id >= 0 && venue_id < MAX_VENUES) {
        g_venue_cache.streams[venue_id] = stream;
    }
}

int order_send_ioc(
    int32_t venue_id,
    const char* symbol,
    int8_t side,
    double qty,
    double price,
    char* client_order_id
) {
    uint64_t start_cycles = ticks_now_cycles();
    tl_stats.ioc_sent++;

    // O(1) venue lookup
    venue_stream_t* venue = lookup_venue_fast(venue_id);
    if (!venue) [[unlikely]] {
        tl_stats.venue_lookup_failed++;
        tl_stats.ioc_failed++;
        maybe_flush_stats();
        return 0;
    }

    // Check if venue supports IOC
    if (!venue->place_ioc) [[unlikely]] {
        tl_stats.ioc_failed++;
        maybe_flush_stats();
        return 0;
    }

    // Generate order ID
    generate_order_id(client_order_id, params::buffers::CLIENT_ORDER_ID_LEN);

    // Convert side to string (compile-time known strings)
    const char* side_str = (side > 0) ? "buy" : "sell";

    // Send IOC order
    venue_fill_t fill{};
    int rc = venue->place_ioc(venue, symbol, side_str, qty, price, &fill);

    // Record execution latency
    record_latency(start_cycles);

    if (rc == 0) {
        tl_stats.ioc_success++;
        maybe_flush_stats();
        return 1;
    } else {
        tl_stats.ioc_failed++;
        maybe_flush_stats();
        return 0;
    }
}

int order_send_market_exit(
    int32_t venue_id,
    const char* symbol,
    int8_t side,
    double qty,
    char* client_order_id
) {
    uint64_t start_cycles = ticks_now_cycles();
    tl_stats.market_sent++;

    // O(1) venue lookup
    venue_stream_t* venue = lookup_venue_fast(venue_id);
    if (!venue) [[unlikely]] {
        tl_stats.venue_lookup_failed++;
        tl_stats.market_failed++;
        maybe_flush_stats();
        return 0;
    }

    // Check if venue supports market orders
    if (!venue->place_market) [[unlikely]] {
        tl_stats.market_failed++;
        maybe_flush_stats();
        return 0;
    }

    // Generate order ID
    generate_order_id(client_order_id, params::buffers::CLIENT_ORDER_ID_LEN);

    // Convert side to string
    const char* side_str = (side > 0) ? "buy" : "sell";

    // Send market order
    venue_fill_t fill{};
    int rc = venue->place_market(venue, symbol, side_str, qty, &fill);

    // Record execution latency
    record_latency(start_cycles);

    if (rc == 0) {
        tl_stats.market_success++;
        maybe_flush_stats();
        return 1;
    } else {
        tl_stats.market_failed++;
        maybe_flush_stats();
        return 0;
    }
}

order_send_stats_t order_send_get_stats(void) {
    // Flush any pending thread-local stats first
    flush_thread_local_stats();

    return order_send_stats_t{
        .ioc_sent = g_ioc_sent.load(std::memory_order_relaxed),
        .ioc_success = g_ioc_success.load(std::memory_order_relaxed),
        .ioc_failed = g_ioc_failed.load(std::memory_order_relaxed),
        .market_sent = g_market_sent.load(std::memory_order_relaxed),
        .market_success = g_market_success.load(std::memory_order_relaxed),
        .market_failed = g_market_failed.load(std::memory_order_relaxed),
        .venue_lookup_failed = g_venue_lookup_failed.load(std::memory_order_relaxed),
    };
}

void order_send_reset_stats(void) {
    flush_thread_local_stats();
    g_ioc_sent.store(0, std::memory_order_relaxed);
    g_ioc_success.store(0, std::memory_order_relaxed);
    g_ioc_failed.store(0, std::memory_order_relaxed);
    g_market_sent.store(0, std::memory_order_relaxed);
    g_market_success.store(0, std::memory_order_relaxed);
    g_market_failed.store(0, std::memory_order_relaxed);
    g_venue_lookup_failed.store(0, std::memory_order_relaxed);
    g_total_order_latency_cycles.store(0, std::memory_order_relaxed);
    g_order_count.store(0, std::memory_order_relaxed);
    g_max_order_latency_cycles.store(0, std::memory_order_relaxed);
}

// Extended stats for execution metrics
void order_send_get_latency_stats(uint64_t* avg_ns, uint64_t* max_ns, uint64_t* count) {
    uint64_t total_cycles = g_total_order_latency_cycles.load(std::memory_order_relaxed);
    uint64_t cnt = g_order_count.load(std::memory_order_relaxed);
    if (avg_ns) {
        uint64_t avg_cycles = (cnt > 0) ? (total_cycles / cnt) : 0;
        *avg_ns = (cnt > 0) ? ticks_cycles_to_ns(avg_cycles) : 0;
    }
    if (max_ns) *max_ns = ticks_cycles_to_ns(g_max_order_latency_cycles.load(std::memory_order_relaxed));
    if (count) *count = cnt;
}
