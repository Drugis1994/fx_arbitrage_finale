#include "order_event_bus.h"

#include "utils/logger.h"
#include "utils/ringbuffer.h"

#include <atomic>
#include <functional>
#include <thread>

namespace adapter {
namespace {

constexpr size_t kOrderEventQueueCap = 1024;  // Must be power of 2 (usable slots = N-1).
using order_event_rb_t = spsc_ring<OrderEvent, kOrderEventQueueCap>;

order_event_rb_t g_order_event_rb;
std::atomic<uint64_t> g_order_event_dropped{0};
std::atomic<OrderEventCallback> g_order_event_cb{nullptr};
std::atomic<void*> g_order_event_user{nullptr};
std::atomic<size_t> g_order_event_publish_thread_hash{0};

static inline size_t thread_hash(std::thread::id id) {
    return std::hash<std::thread::id>{}(id);
}

// Thread-local cached thread hash - avoids syscall + hash on every publish
static size_t get_cached_thread_hash() {
    thread_local size_t tl_hash = thread_hash(std::this_thread::get_id());
    return tl_hash;
}

}  // namespace

void set_order_event_callback(OrderEventCallback cb, void* user) {
    g_order_event_cb.store(cb, std::memory_order_release);
    g_order_event_user.store(user, std::memory_order_release);
}

bool publish_order_event(const OrderEvent& ev) {
    // Use cached thread hash to avoid syscall + hash computation on every call
    const size_t cur = get_cached_thread_hash();

    size_t allowed = g_order_event_publish_thread_hash.load(std::memory_order_acquire);
    if (allowed == 0) [[unlikely]] {
        size_t expected = 0;
        g_order_event_publish_thread_hash.compare_exchange_strong(
            expected, cur, std::memory_order_release, std::memory_order_relaxed);
        allowed = g_order_event_publish_thread_hash.load(std::memory_order_acquire);
    }
    if (allowed != 0 && cur != allowed) [[unlikely]] {
        uint64_t dropped = g_order_event_dropped.fetch_add(1, std::memory_order_relaxed) + 1;
        log_warn("order_event_bus", "wrong_thread", "venue_id=%d dropped=%llu",
                 ev.venue_id, static_cast<unsigned long long>(dropped));
        return false;
    }
    if (!g_order_event_rb.push(ev)) [[unlikely]] {
        uint64_t dropped = g_order_event_dropped.fetch_add(1, std::memory_order_relaxed) + 1;
        log_warn("order_event_bus", "drop", "venue_id=%d dropped=%llu",
                 ev.venue_id, static_cast<unsigned long long>(dropped));
        return false;
    }
    return true;
}

void set_order_event_publish_thread_id(std::thread::id id) {
    size_t hash = thread_hash(id);
    size_t expected = 0;
    if (!g_order_event_publish_thread_hash.compare_exchange_strong(
            expected, hash, std::memory_order_release, std::memory_order_relaxed)) {
        if (expected != hash) {
            log_warn("order_event_bus", "publisher_mismatch", "existing=%zu new=%zu", expected, hash);
        }
    }
}

size_t drain_order_events(size_t max_events) {
    size_t count = 0;
    OrderEvent ev;
    auto cb = g_order_event_cb.load(std::memory_order_acquire);
    void* user = g_order_event_user.load(std::memory_order_acquire);
    while (count < max_events && g_order_event_rb.pop(ev)) {
        if (cb) {
            cb(ev, user);
        }
        ++count;
    }
    return count;
}

uint64_t order_event_dropped() {
    return g_order_event_dropped.load(std::memory_order_relaxed);
}

}  // namespace adapter
