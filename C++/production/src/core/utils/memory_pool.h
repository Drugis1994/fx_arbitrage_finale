#pragma once
// ============================================================================
// A1: Custom Memory Pool for Hot-Path Structures
// ============================================================================
// Eliminates ALL dynamic allocation from hot path, including vector resizes.
//
// Benefits:
// - Zero allocation latency in hot path (~5-10ns per avoided alloc)
// - Predictable memory layout (better cache behavior)
// - Thread-safe lock-free allocate/deallocate
//
// Risk: MEDIUM - Memory corruption if pool exhausted (fail-closed: returns nullptr)

#include <array>
#include <atomic>
#include <cstddef>
#include <cstdint>
#include "config/params.h"

// Fixed-size object pool with lock-free allocate/deallocate
// Template parameters:
//   T: Object type to pool
//   PoolSize: Maximum number of objects (must be <= 65536 for uint16_t free list)
template<typename T, size_t PoolSize = params::buffers::FIXED_POOL_DEFAULT_SIZE>
class alignas(params::tuning::CACHE_LINE) FixedPool {
    static_assert(PoolSize > 0 && PoolSize <= 65536, "PoolSize must be 1-65536");

    // Storage for pooled objects (cache-line aligned)
    alignas(params::tuning::CACHE_LINE) std::array<T, PoolSize> storage_;

    // Free list using indices instead of pointers (16-bit for cache efficiency)
    // Each entry points to the next free slot, or PoolSize if none
    alignas(params::tuning::CACHE_LINE) std::array<uint32_t, PoolSize> free_list_;

    // Lock-free stack head (index of first free slot)
    std::atomic<uint32_t> head_{0};

    // Count of available slots (for monitoring)
    std::atomic<uint32_t> count_{static_cast<uint32_t>(PoolSize)};

    // Statistics
    std::atomic<uint64_t> alloc_count_{0};
    std::atomic<uint64_t> dealloc_count_{0};
    std::atomic<uint64_t> exhausted_count_{0};

public:
    FixedPool() {
        // Initialize free list as linked list: 0 -> 1 -> 2 -> ... -> PoolSize-1 -> PoolSize
        for (size_t i = 0; i < PoolSize; ++i) {
            free_list_[i] = static_cast<uint32_t>(i + 1);
        }
        head_.store(0, std::memory_order_relaxed);
        count_.store(static_cast<uint32_t>(PoolSize), std::memory_order_relaxed);
    }

    // Allocate an object from the pool (lock-free)
    // Returns nullptr if pool is exhausted - caller must handle gracefully
    [[nodiscard]] T* allocate() noexcept {
        uint32_t idx = head_.load(std::memory_order_acquire);

        while (idx < PoolSize) {
            uint32_t next = free_list_[idx];

            if (head_.compare_exchange_weak(idx, next,
                    std::memory_order_release, std::memory_order_relaxed)) {
                count_.fetch_sub(1, std::memory_order_relaxed);
                alloc_count_.fetch_add(1, std::memory_order_relaxed);
                return &storage_[idx];
            }
            // CAS failed, idx now contains updated head - retry
        }

        // Pool exhausted
        exhausted_count_.fetch_add(1, std::memory_order_relaxed);
        return nullptr;
    }

    // Return an object to the pool (lock-free)
    // ptr must have been obtained from this pool's allocate()
    void deallocate(T* ptr) noexcept {
        if (!ptr) return;

        // Calculate index from pointer
        ptrdiff_t diff = ptr - storage_.data();
        if (diff < 0 || static_cast<size_t>(diff) >= PoolSize) {
            // Invalid pointer - not from this pool
            return;
        }
        uint32_t idx = static_cast<uint32_t>(diff);

        // Push onto free list stack
        uint32_t old_head = head_.load(std::memory_order_relaxed);
        do {
            free_list_[idx] = old_head;
        } while (!head_.compare_exchange_weak(old_head, idx,
                    std::memory_order_release, std::memory_order_relaxed));

        count_.fetch_add(1, std::memory_order_relaxed);
        dealloc_count_.fetch_add(1, std::memory_order_relaxed);
    }

    // Query available slots
    [[nodiscard]] uint32_t available() const noexcept {
        return count_.load(std::memory_order_relaxed);
    }

    // Query pool capacity
    [[nodiscard]] constexpr size_t capacity() const noexcept {
        return PoolSize;
    }

    // Query statistics
    [[nodiscard]] uint64_t alloc_count() const noexcept {
        return alloc_count_.load(std::memory_order_relaxed);
    }
    [[nodiscard]] uint64_t dealloc_count() const noexcept {
        return dealloc_count_.load(std::memory_order_relaxed);
    }
    [[nodiscard]] uint64_t exhausted_count() const noexcept {
        return exhausted_count_.load(std::memory_order_relaxed);
    }

    // Check if pool is under pressure (< 10% available)
    [[nodiscard]] bool is_low() const noexcept {
        return available() < PoolSize / params::tuning::POOL_LOW_WATER_DIVISOR;
    }

    // Reset pool to initial state (NOT thread-safe - call only when idle)
    void reset() noexcept {
        for (size_t i = 0; i < PoolSize; ++i) {
            free_list_[i] = static_cast<uint32_t>(i + 1);
        }
        head_.store(0, std::memory_order_relaxed);
        count_.store(static_cast<uint32_t>(PoolSize), std::memory_order_relaxed);
    }
};

// Stack-allocated fixed array for hot-path use (no heap allocation)
// Use instead of std::vector when max size is known and small
template<typename T, size_t MaxSize>
class alignas(params::tuning::CACHE_LINE) FixedArray {
    alignas(params::tuning::CACHE_LINE) std::array<T, MaxSize> data_;
    size_t size_{0};

public:
    constexpr FixedArray() = default;

    void clear() noexcept { size_ = 0; }

    [[nodiscard]] size_t size() const noexcept { return size_; }
    [[nodiscard]] constexpr size_t capacity() const noexcept { return MaxSize; }
    [[nodiscard]] bool empty() const noexcept { return size_ == 0; }
    [[nodiscard]] bool full() const noexcept { return size_ >= MaxSize; }

    // Add element (returns false if full)
    bool push_back(const T& value) noexcept {
        if (size_ >= MaxSize) return false;
        data_[size_++] = value;
        return true;
    }

    // Add element (returns false if full) - move version
    bool push_back(T&& value) noexcept {
        if (size_ >= MaxSize) return false;
        data_[size_++] = std::move(value);
        return true;
    }

    // Access elements
    [[nodiscard]] T& operator[](size_t idx) noexcept { return data_[idx]; }
    [[nodiscard]] const T& operator[](size_t idx) const noexcept { return data_[idx]; }

    // Iterators for range-for
    [[nodiscard]] T* begin() noexcept { return data_.data(); }
    [[nodiscard]] T* end() noexcept { return data_.data() + size_; }
    [[nodiscard]] const T* begin() const noexcept { return data_.data(); }
    [[nodiscard]] const T* end() const noexcept { return data_.data() + size_; }

    // Data access
    [[nodiscard]] T* data() noexcept { return data_.data(); }
    [[nodiscard]] const T* data() const noexcept { return data_.data(); }
};
