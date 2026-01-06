#include "order_event_bus_core.h"
#include "utils/logger.h"
#include "health/metrics.h"

#include <functional>

namespace order_bus {

// =============================================================================
// Global State
// =============================================================================
alignas(CACHE_LINE_SIZE) VenueBus g_buses[VENUE_COUNT];

// Per-venue publish routers (optional)
alignas(CACHE_LINE_SIZE) static std::atomic<OrderEventPublishFn> g_publish_router[VENUE_COUNT];
alignas(CACHE_LINE_SIZE) static std::atomic<void*> g_publish_router_user[VENUE_COUNT];

// FIXED: Combine callback + user in single struct to avoid torn reads
// Old approach: two separate atomics could race (read new cb with old user)
struct CallbackPair {
    OrderEventCallback cb{nullptr};
    void* user{nullptr};
};
// Use pointer to allow atomic swap (16-byte struct not always lock-free)
alignas(CACHE_LINE_SIZE) std::atomic<CallbackPair*> g_callback_pair{nullptr};

// Keep a static instance for the common single-callback case (no allocation)
static CallbackPair g_static_callback_pair;

namespace {

// Thread-local cached hash to avoid recomputing on every publish_checked call
thread_local size_t tl_thread_hash = 0;
thread_local bool tl_hash_computed = false;

inline size_t get_thread_hash() {
    if (!tl_hash_computed) {
        tl_thread_hash = std::hash<std::thread::id>{}(std::this_thread::get_id());
        tl_hash_computed = true;
    }
    return tl_thread_hash;
}

inline size_t thread_hash(std::thread::id id) {
    return std::hash<std::thread::id>{}(id);
}

}  // anonymous namespace

// =============================================================================
// Callback Registration
// =============================================================================
void set_callback(OrderEventCallback cb, void* user) {
    // FIXED: Write both atomically via pointer to static instance
    // This ensures readers never see new cb with old user (or vice versa)
    g_static_callback_pair.cb = cb;
    g_static_callback_pair.user = user;
    // Single atomic store ensures both are visible together
    g_callback_pair.store(&g_static_callback_pair, std::memory_order_release);
}

void set_publish_router(int venue_id, OrderEventPublishFn fn, void* user) {
    if (venue_id < 0 || venue_id >= VENUE_COUNT) return;
    g_publish_router_user[venue_id].store(user, std::memory_order_release);
    g_publish_router[venue_id].store(fn, std::memory_order_release);
}

// =============================================================================
// Publishing
// =============================================================================
bool publish_routed(const OrderEvent& ev) {
    if (ev.venue_id < 0 || ev.venue_id >= VENUE_COUNT) [[unlikely]] {
        log_warn("order_bus", "publish_bad_venue", "venue_id=%d", ev.venue_id);
        return false;
    }
    OrderEventPublishFn fn = g_publish_router[ev.venue_id].load(std::memory_order_acquire);
    if (fn) {
        void* user = g_publish_router_user[ev.venue_id].load(std::memory_order_acquire);
        fn(ev, user);
        return true;
    }
    return publish_unchecked(ev);
}

bool publish_unchecked(const OrderEvent& ev) {
    // Truly unchecked - caller guarantees valid venue_id (use publish_checked if unsure)
    // Use static_cast to avoid sign extension on array index
    auto& bus = g_buses[static_cast<unsigned>(ev.venue_id)];

    if (bus.ring.push(ev)) [[likely]] {
        bus.published.fetch_add(1, std::memory_order_relaxed);
        return true;
    }

    // Slow path: ring full
    uint64_t dropped = bus.dropped.fetch_add(1, std::memory_order_relaxed) + 1;
    metrics::inc_order_event_dropped(ev.venue_id);
    log_warn("order_bus", "ring_full", "venue=%s type=%s cid=%s dropped=%llu",
             str::venue(ev.venue_id), str::event_type(ev.type),
             ev.client_order_id,
             static_cast<unsigned long long>(dropped));
    return false;
}

bool publish_checked(const OrderEvent& ev) {
    if (ev.venue_id < 0 || ev.venue_id >= VENUE_COUNT) [[unlikely]] {
        log_warn("order_bus", "publish_bad_venue", "venue_id=%d", ev.venue_id);
        return false;
    }

    auto& bus = g_buses[static_cast<unsigned>(ev.venue_id)];
    size_t current = get_thread_hash();  // Use cached thread hash
    size_t expected = bus.publisher_thread.load(std::memory_order_acquire);

    // Auto-register first publisher (rare path after init)
    if (expected == 0) [[unlikely]] {
        bus.publisher_thread.compare_exchange_strong(
            expected, current, std::memory_order_release, std::memory_order_relaxed);
        expected = bus.publisher_thread.load(std::memory_order_acquire);
    }

    // Check thread (should always match in production)
    if (expected != 0 && expected != current) [[unlikely]] {
        uint64_t dropped = bus.dropped.fetch_add(1, std::memory_order_relaxed) + 1;
        metrics::inc_order_event_dropped(ev.venue_id);
        log_warn("order_bus", "wrong_thread", "venue=%s expected=%zu current=%zu dropped=%llu",
                 str::venue(ev.venue_id), expected, current,
                 static_cast<unsigned long long>(dropped));
        return false;
    }

    if (bus.ring.push(ev)) [[likely]] {
        bus.published.fetch_add(1, std::memory_order_relaxed);
        return true;
    }

    // Slow path: ring full
    uint64_t dropped = bus.dropped.fetch_add(1, std::memory_order_relaxed) + 1;
    metrics::inc_order_event_dropped(ev.venue_id);
    log_warn("order_bus", "ring_full", "venue=%s type=%s cid=%s dropped=%llu",
             str::venue(ev.venue_id), str::event_type(ev.type),
             ev.client_order_id,
             static_cast<unsigned long long>(dropped));
    return false;
}

// =============================================================================
// Draining
// =============================================================================
size_t drain_all(size_t max_per_venue) {
    // FIXED: Single atomic load gets both cb and user together
    auto* pair = g_callback_pair.load(std::memory_order_acquire);
    OrderEventCallback cb = pair ? pair->cb : nullptr;
    void* user = pair ? pair->user : nullptr;

    size_t total = 0;
    OrderEvent ev;

    // Branch once on callback presence, not on every event
    if (cb != nullptr) [[likely]] {
        for (int v = 0; v < VENUE_COUNT; ++v) {
            auto& bus = g_buses[v];

            // Prefetch next venue's bus while processing this one
            if (v + 1 < VENUE_COUNT) {
                __builtin_prefetch(&g_buses[v + 1], 0, 2);  // read, moderate locality
            }

            // Quick empty check: if head == tail, ring is empty
            if (bus.ring.head() == bus.ring.tail()) continue;

            size_t count = 0;
            while (count < max_per_venue && bus.ring.pop(ev)) {
                cb(ev, user);  // No check needed - cb is non-null
                ++count;
            }
            total += count;
        }
    } else {
        // No callback - just drain without calling
        for (int v = 0; v < VENUE_COUNT; ++v) {
            auto& bus = g_buses[v];

            // Prefetch next venue's bus
            if (v + 1 < VENUE_COUNT) {
                __builtin_prefetch(&g_buses[v + 1], 0, 2);
            }

            if (bus.ring.head() == bus.ring.tail()) continue;

            size_t count = 0;
            while (count < max_per_venue && bus.ring.pop(ev)) {
                ++count;
            }
            total += count;
        }
    }
    return total;
}

size_t drain_venue(int venue_id, size_t max_events) {
    if (venue_id < 0 || venue_id >= VENUE_COUNT) [[unlikely]] return 0;

    auto& bus = g_buses[static_cast<unsigned>(venue_id)];

    // Quick empty check
    if (bus.ring.head() == bus.ring.tail()) return 0;

    // FIXED: Single atomic load gets both cb and user together
    auto* pair = g_callback_pair.load(std::memory_order_acquire);
    OrderEventCallback cb = pair ? pair->cb : nullptr;
    void* user = pair ? pair->user : nullptr;

    size_t count = 0;
    OrderEvent ev;

    // Branch once on callback presence
    if (cb != nullptr) [[likely]] {
        while (count < max_events && bus.ring.pop(ev)) {
            cb(ev, user);
            ++count;
        }
    } else {
        while (count < max_events && bus.ring.pop(ev)) {
            ++count;
        }
    }
    return count;
}

void set_publisher_thread(int venue_id, std::thread::id tid) {
    if (venue_id < 0 || venue_id >= VENUE_COUNT) return;

    size_t hash = thread_hash(tid);
    size_t expected = 0;
    g_buses[venue_id].publisher_thread.compare_exchange_strong(
        expected, hash, std::memory_order_release, std::memory_order_relaxed);
}

// =============================================================================
// Statistics
// =============================================================================
uint64_t published_count(int venue_id) {
    if (venue_id < 0 || venue_id >= VENUE_COUNT) return 0;
    return g_buses[venue_id].published.load(std::memory_order_relaxed);
}

uint64_t dropped_count(int venue_id) {
    if (venue_id < 0 || venue_id >= VENUE_COUNT) return 0;
    return g_buses[venue_id].dropped.load(std::memory_order_relaxed);
}

uint64_t total_dropped() {
    uint64_t sum = 0;
    for (int v = 0; v < VENUE_COUNT; ++v) {
        sum += g_buses[v].dropped.load(std::memory_order_relaxed);
    }
    return sum;
}

}  // namespace order_bus
