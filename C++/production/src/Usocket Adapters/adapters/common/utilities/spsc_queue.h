#pragma once
// =============================================================================
// Lock-Free SPSC Queue - Zero-contention single-producer single-consumer queue
// =============================================================================
//
// Optimized for WebSocket send queues where:
// - One thread enqueues (application/trading thread)
// - One thread dequeues (I/O loop thread)
//
// Performance characteristics:
// - Zero mutex contention (lock-free)
// - Cache-line aligned to prevent false sharing
// - Power-of-2 capacity for fast modulo via bitmask
// - Memory ordering optimized for x86 (seq_cst for ARM compatibility)
//

#include "config/params.h"
#include <atomic>
#include <array>
#include <cstddef>
#include <cstdint>
#include <new>
#include <optional>
#include <type_traits>
#include <utility>

namespace adapter {

// =============================================================================
// SPSCQueue - Lock-free single-producer single-consumer queue
// =============================================================================
template<typename T, size_t CAPACITY = 1024>
class SPSCQueue {
    static_assert((CAPACITY & (CAPACITY - 1)) == 0, "CAPACITY must be power of 2");
    static_assert(CAPACITY >= 2, "CAPACITY must be at least 2");

public:
    SPSCQueue() = default;
    ~SPSCQueue() = default;

    // Non-copyable, non-movable
    SPSCQueue(const SPSCQueue&) = delete;
    SPSCQueue& operator=(const SPSCQueue&) = delete;
    SPSCQueue(SPSCQueue&&) = delete;
    SPSCQueue& operator=(SPSCQueue&&) = delete;

    // =========================================================================
    // try_push() - Producer: Attempt to enqueue an item
    // =========================================================================
    // Returns: true if successful, false if queue is full
    // Thread-safety: Only ONE producer thread may call this
    //
    template<typename U>
    [[nodiscard]] bool try_push(U&& item) noexcept(std::is_nothrow_constructible_v<T, U&&>) {
        const size_t head = head_.load(std::memory_order_relaxed);
        const size_t next_head = (head + 1) & kMask;

        // Check if queue is full (next_head would overlap with tail)
        if (next_head == tail_.load(std::memory_order_acquire)) {
            return false;  // Queue full
        }

        // Construct item in-place
        new (&storage_[head]) T(std::forward<U>(item));

        // Publish the new head (release ensures item is visible before head update)
        head_.store(next_head, std::memory_order_release);
        return true;
    }

    // =========================================================================
    // try_pop() - Consumer: Attempt to dequeue an item
    // =========================================================================
    // Returns: optional<T> with value if successful, nullopt if queue is empty
    // Thread-safety: Only ONE consumer thread may call this
    //
    [[nodiscard]] std::optional<T> try_pop() noexcept(std::is_nothrow_move_constructible_v<T>) {
        const size_t tail = tail_.load(std::memory_order_relaxed);

        // Check if queue is empty
        if (tail == head_.load(std::memory_order_acquire)) {
            return std::nullopt;  // Queue empty
        }

        // Move item out and destroy
        T* ptr = reinterpret_cast<T*>(&storage_[tail]);
        T item = std::move(*ptr);
        ptr->~T();

        // Publish the new tail (release ensures destruction is complete)
        tail_.store((tail + 1) & kMask, std::memory_order_release);
        return item;
    }

    // =========================================================================
    // pop_into() - Consumer: Dequeue directly into destination (avoids move)
    // =========================================================================
    // Returns: true if successful, false if queue is empty
    //
    [[nodiscard]] bool pop_into(T& dest) noexcept(std::is_nothrow_move_assignable_v<T>) {
        const size_t tail = tail_.load(std::memory_order_relaxed);

        if (tail == head_.load(std::memory_order_acquire)) {
            return false;  // Queue empty
        }

        T* ptr = reinterpret_cast<T*>(&storage_[tail]);
        dest = std::move(*ptr);
        ptr->~T();

        tail_.store((tail + 1) & kMask, std::memory_order_release);
        return true;
    }

    // =========================================================================
    // Batch operations for draining queue
    // =========================================================================
    template<typename OutputIt>
    size_t drain(OutputIt out, size_t max_count = SIZE_MAX) noexcept(std::is_nothrow_move_constructible_v<T>) {
        size_t count = 0;
        while (count < max_count) {
            auto item = try_pop();
            if (!item) break;
            *out++ = std::move(*item);
            ++count;
        }
        return count;
    }

    // =========================================================================
    // Query operations (approximate - may be stale)
    // =========================================================================
    [[nodiscard]] bool empty() const noexcept {
        return head_.load(std::memory_order_acquire) == tail_.load(std::memory_order_acquire);
    }

    [[nodiscard]] size_t size_approx() const noexcept {
        const size_t head = head_.load(std::memory_order_acquire);
        const size_t tail = tail_.load(std::memory_order_acquire);
        return (head - tail) & kMask;
    }

    [[nodiscard]] static constexpr size_t capacity() noexcept {
        return CAPACITY - 1;  // One slot reserved to distinguish full from empty
    }

private:
    static constexpr size_t kMask = CAPACITY - 1;

    // Storage with proper alignment for T
    struct alignas(alignof(T)) Storage {
        std::byte data[sizeof(T)];
    };

    // Cache-line separation to prevent false sharing between producer and consumer
    alignas(params::tuning::CACHE_LINE) std::atomic<size_t> head_{0};
    alignas(params::tuning::CACHE_LINE) std::atomic<size_t> tail_{0};
    alignas(params::tuning::CACHE_LINE) Storage storage_[CAPACITY];
};

// =============================================================================
// Convenience type alias for WebSocket write queues
// =============================================================================
template<typename T>
using WsSendQueue = SPSCQueue<T, 1024>;

}  // namespace adapter
