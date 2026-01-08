#pragma once
#include <atomic>
#include <cstdarg>
#include <cstdint>
#include <cstdio>
#include <cstring>

#include "utils/timer.h"
#include "utils/ticks.h"
#include "config/params.h"

// =============================================================================
// ASYNC LOGGER - Lock-free logging for hot path
// =============================================================================
// Uses MPSC (Multi-Producer Single Consumer) ringbuffer to avoid blocking I/O
// on the hot path. Background thread handles actual writes to stderr.
//
// Performance characteristics:
//   - push() is lock-free (uses atomic CAS)
//   - No heap allocation on hot path
//   - Fixed-size entries for predictable memory layout
// =============================================================================

namespace async_log {

// Fixed-size log entry - fits in cache line
struct alignas(params::tuning::CACHE_LINE) log_entry_t {
    uint64_t ts_ms;
    char level[params::buffers::LOG_LEVEL_SIZE];      // "DEBUG", "INFO", "WARN", "ERROR"
    char venue[params::buffers::LOG_VENUE_SIZE];
    char event[params::buffers::LOG_EVENT_SIZE];
    char message[params::buffers::LOG_MESSAGE_SIZE];  // Remaining space for formatted message
};

static_assert(sizeof(log_entry_t) == 256, "log_entry_t should be 256 bytes");

// MPSC ringbuffer capacity (must be power of 2)
constexpr size_t LOG_RING_CAP = params::buffers::LOG_RING_CAPACITY;
constexpr size_t LOG_RING_MASK = LOG_RING_CAP - 1;

// Global state
extern std::atomic<size_t> g_log_head;
extern std::atomic<size_t> g_log_tail;
extern log_entry_t g_log_ring[LOG_RING_CAP];
extern std::atomic<bool> g_log_enabled;
extern std::atomic<uint64_t> g_log_dropped;

// Initialize async logger (call once at startup)
void init();

// Shutdown async logger (call before exit)
void shutdown();

// Get dropped message count
inline uint64_t dropped() {
    return g_log_dropped.load(std::memory_order_relaxed);
}

// Push log entry to ringbuffer (lock-free, multi-producer safe)
[[gnu::always_inline]]
inline bool push(const log_entry_t& entry) noexcept {
    if (!g_log_enabled.load(std::memory_order_relaxed)) {
        return false;
    }

    // Claim slot using CAS
    size_t head = g_log_head.load(std::memory_order_relaxed);
    size_t next_head;
    do {
        next_head = (head + 1) & LOG_RING_MASK;
        size_t tail = g_log_tail.load(std::memory_order_acquire);
        if (next_head == tail) {
            // Ring full - drop message
            g_log_dropped.fetch_add(1, std::memory_order_relaxed);
            return false;
        }
    } while (!g_log_head.compare_exchange_weak(head, next_head,
                                                std::memory_order_release,
                                                std::memory_order_relaxed));

    // Write to claimed slot
    g_log_ring[head] = entry;
    return true;
}

// Helper to copy string safely
[[gnu::always_inline]]
inline void copy_str(char* dst, size_t dst_sz, const char* src) noexcept {
    if (!src) {
        dst[0] = '\0';
        return;
    }
    size_t len = strlen(src);
    size_t copy_len = (len < dst_sz - 1) ? len : dst_sz - 1;
    memcpy(dst, src, copy_len);
    dst[copy_len] = '\0';
}

// Format and push log message
[[gnu::always_inline]]
inline void emit(const char* level, const char* venue, const char* event,
                 const char* fmt, va_list args) noexcept {
    log_entry_t entry{};
    uint64_t now_cycles = ticks_now_cycles();
    entry.ts_ms = tsc_to_ns(now_cycles) / timer::NS_PER_MS;

    copy_str(entry.level, sizeof(entry.level), level);
    copy_str(entry.venue, sizeof(entry.venue), venue ? venue : "?");
    copy_str(entry.event, sizeof(entry.event), event ? event : "?");

    if (fmt) {
        vsnprintf(entry.message, sizeof(entry.message), fmt, args);
    } else {
        entry.message[0] = '\0';
    }

    push(entry);
}

} // namespace async_log
