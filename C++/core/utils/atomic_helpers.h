// atomic_helpers.h - Common atomic operation patterns
// Consolidates ~80 lines of duplicated atomic patterns across core files
#pragma once

#include "utils/cache_line_atomic.h"
#include <atomic>
#include <cstdint>

namespace atomic_helpers {

// =============================================================================
// Counter Increment (relaxed ordering)
// Used for statistics counters where exact ordering doesn't matter
// Consolidates 26+ instances of fetch_add(..., memory_order_relaxed)
// =============================================================================
template<typename T>
inline void inc_counter(std::atomic<T>& counter) {
    counter.fetch_add(1, std::memory_order_relaxed);
}

template<typename T>
inline void inc_counter(CacheLineAtomic<T>& counter) {
    counter.fetch_add(1, std::memory_order_relaxed);
}

template<typename T>
inline void add_counter(std::atomic<T>& counter, T value) {
    counter.fetch_add(value, std::memory_order_relaxed);
}

template<typename T>
inline void add_counter(CacheLineAtomic<T>& counter, T value) {
    counter.fetch_add(value, std::memory_order_relaxed);
}

// =============================================================================
// Seqlock RAII Guard
// Ensures correct acquire/release ordering for seqlock write critical sections
// Consolidates 4+ instances of paired fetch_add calls
//
// Usage:
//   {
//       SeqlockWriteGuard guard(version);
//       // ... modify protected data ...
//   } // automatically releases
//
// Invariant: version is odd during write, even when idle
// =============================================================================
class SeqlockWriteGuard {
public:
    explicit SeqlockWriteGuard(std::atomic<uint64_t>& version) noexcept
        : version_(version)
    {
        // Begin: increment to odd (acquire prevents reordering with subsequent reads)
        version_.fetch_add(1, std::memory_order_acquire);
    }

    ~SeqlockWriteGuard() noexcept {
        // End: increment to even (release publishes all prior writes)
        version_.fetch_add(1, std::memory_order_release);
    }

    // Non-copyable, non-movable
    SeqlockWriteGuard(const SeqlockWriteGuard&) = delete;
    SeqlockWriteGuard& operator=(const SeqlockWriteGuard&) = delete;
    SeqlockWriteGuard(SeqlockWriteGuard&&) = delete;
    SeqlockWriteGuard& operator=(SeqlockWriteGuard&&) = delete;

private:
    std::atomic<uint64_t>& version_;
};

// =============================================================================
// Seqlock Read Helpers
// Standard seqlock reader pattern helpers
// =============================================================================

// Check if sequence indicates writer is active (odd = writing)
inline bool seqlock_is_writing(uint64_t seq) noexcept {
    return (seq & 1) != 0;
}

// Begin read: get current sequence with acquire semantics
inline uint64_t seqlock_read_begin(const std::atomic<uint64_t>& version) noexcept {
    return version.load(std::memory_order_acquire);
}

// Check if read should be retried (sequence changed or writer was active)
inline bool seqlock_read_retry(const std::atomic<uint64_t>& version, uint64_t seq) noexcept {
    uint64_t seq2 = version.load(std::memory_order_acquire);
    return seq != seq2 || seqlock_is_writing(seq2);
}

// =============================================================================
// Boolean Flag Helpers
// For atomic flags with specific memory ordering needs
// =============================================================================
inline void set_flag(std::atomic<bool>& flag, bool value,
                     std::memory_order order = std::memory_order_release) {
    flag.store(value, order);
}

inline bool check_and_clear_flag(std::atomic<bool>& flag) {
    if (flag.load(std::memory_order_acquire)) {
        flag.store(false, std::memory_order_release);
        return true;
    }
    return false;
}

} // namespace atomic_helpers

// Convenience using declarations for common patterns
using atomic_helpers::SeqlockWriteGuard;
