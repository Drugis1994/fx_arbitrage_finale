#pragma once
// =============================================================================
// Lock-Free Object Pool for async_order_t
// =============================================================================
// Eliminates heap allocation overhead for async order handles.
// Pre-allocates a fixed number of order handles per adapter.
//
// Performance: ~50ns acquire vs ~200-500ns for new/delete
//
// Design:
// - Fixed-size pool (typical: 8-16 orders, rarely more than 4 in flight)
// - Lock-free using atomic bitset for slot tracking
// - Cache-line aligned storage to prevent false sharing
// - Fallback to heap if pool exhausted (graceful degradation)

#include <atomic>
#include <cstdint>
#include <cstring>
#include <new>
#include "venue/venue_stream.h"
#include "core/config/params.h"

namespace adapter {

// Use centralized cache line size from params
inline constexpr size_t ASYNC_CACHE_LINE = params::tuning::CACHE_LINE;

/**
 * Lock-free object pool for async_order_t handles.
 *
 * Template parameter N: pool capacity (default 8, max 64 due to bitset)
 *
 * Usage:
 *   AsyncOrderPool<8> pool_;  // Member of adapter class
 *
 *   async_order_t* order = pool_.acquire();
 *   if (!order) order = new async_order_t{};  // Fallback
 *
 *   // ... use order ...
 *
 *   pool_.release(order);  // Returns to pool or deletes if heap-allocated
 */
template<size_t N = params::adapters::ASYNC_ORDER_POOL_DEFAULT_SIZE>
class AsyncOrderPool {
    static_assert(N > 0 && N <= params::adapters::ASYNC_ORDER_POOL_MAX_SIZE,
                  "Pool size must be within adapter limits");

public:
    AsyncOrderPool() noexcept {
        // Mark all slots as free (bits set = free)
        free_mask_.store((1ULL << N) - 1, std::memory_order_relaxed);

        // Zero-initialize all slots
        for (size_t i = 0; i < N; ++i) {
            new (&storage_[i]) async_order_t{};
        }
    }

    ~AsyncOrderPool() {
        // Slots are trivially destructible (no dynamic memory in async_order_t)
    }

    // Non-copyable, non-movable
    AsyncOrderPool(const AsyncOrderPool&) = delete;
    AsyncOrderPool& operator=(const AsyncOrderPool&) = delete;

    /**
     * Acquire an order handle from the pool.
     * Returns nullptr if pool exhausted (caller should fall back to new).
     *
     * Thread-safe, lock-free.
     */
    [[nodiscard]] async_order_t* acquire() noexcept {
        uint64_t mask = free_mask_.load(std::memory_order_acquire);

        while (mask != 0) {
            // Find first free slot (lowest set bit)
            int slot = __builtin_ctzll(mask);
            uint64_t bit = 1ULL << slot;

            // Try to claim this slot (clear the bit)
            uint64_t new_mask = mask & ~bit;
            if (free_mask_.compare_exchange_weak(mask, new_mask,
                                                  std::memory_order_acquire,
                                                  std::memory_order_relaxed)) {
                // Successfully claimed slot
                async_order_t* order = &storage_[slot].order;
                reset_order(order);
                return order;
            }
            // CAS failed, mask was updated, retry with new value
        }

        return nullptr;  // Pool exhausted
    }

    /**
     * Release an order handle back to the pool.
     * If the handle was not from this pool (heap-allocated), deletes it.
     *
     * Thread-safe, lock-free.
     */
    void release(async_order_t* order) noexcept {
        if (!order) return;

        // Check if this order belongs to our pool
        intptr_t base = reinterpret_cast<intptr_t>(storage_);
        intptr_t addr = reinterpret_cast<intptr_t>(order);
        intptr_t offset = addr - base;

        if (offset >= 0 && offset < static_cast<intptr_t>(sizeof(storage_))) {
            // It's one of ours
            size_t slot = offset / sizeof(AlignedOrder);
            if (slot < N && &storage_[slot].order == order) {
                // Mark slot as free (set the bit)
                uint64_t bit = 1ULL << slot;
                free_mask_.fetch_or(bit, std::memory_order_release);
                return;
            }
        }

        // Not from our pool - was heap allocated, delete it
        delete order;
    }

    /**
     * Check how many slots are currently free.
     * For diagnostics only.
     */
    size_t free_count() const noexcept {
        return __builtin_popcountll(free_mask_.load(std::memory_order_relaxed));
    }

    /**
     * Check if an order belongs to this pool.
     */
    bool owns(const async_order_t* order) const noexcept {
        intptr_t base = reinterpret_cast<intptr_t>(storage_);
        intptr_t addr = reinterpret_cast<intptr_t>(order);
        intptr_t offset = addr - base;

        if (offset >= 0 && offset < static_cast<intptr_t>(sizeof(storage_))) {
            size_t slot = offset / sizeof(AlignedOrder);
            return slot < N && &storage_[slot].order == order;
        }
        return false;
    }

private:
    /**
     * Reset an order handle to initial state.
     * Properly handles the atomic member.
     */
    static void reset_order(async_order_t* order) noexcept {
        // Reset scalar fields
        order->id = 0;
        order->venue_id = 0;
        order->submit_time_cycles = 0;
        order->complete_time_cycles = 0;
        order->error_msg = nullptr;
        order->user_data = nullptr;

        // Reset atomic status (must use atomic store, not memset)
        order->status.store(ASYNC_ORDER_PENDING, std::memory_order_relaxed);

        // Zero the fill struct (no atomics inside)
        std::memset(&order->fill, 0, sizeof(order->fill));
    }

    // Cache-line aligned storage to prevent false sharing
    struct alignas(ASYNC_CACHE_LINE) AlignedOrder {
        async_order_t order;
        // Padding to fill cache line is handled by alignas
    };

    AlignedOrder storage_[N];

    // Bitset: bit i set = slot i is free
    alignas(ASYNC_CACHE_LINE) std::atomic<uint64_t> free_mask_{0};
};

/**
 * Convenience wrapper that handles fallback to heap.
 *
 * Usage:
 *   auto [order, from_pool] = pool_.acquire_or_new();
 *   // ... use order ...
 *   pool_.release_or_delete(order, from_pool);
 */
template<size_t N = params::adapters::ASYNC_ORDER_POOL_DEFAULT_SIZE>
class AsyncOrderPoolWithFallback {
public:
    struct AcquireResult {
        async_order_t* order;
        bool from_pool;
    };

    [[nodiscard]] AcquireResult acquire() noexcept {
        async_order_t* order = pool_.acquire();
        if (order) {
            pool_hits_.fetch_add(1, std::memory_order_relaxed);
            return {order, true};
        }

        // Pool exhausted, fall back to heap
        pool_misses_.fetch_add(1, std::memory_order_relaxed);
        return {new async_order_t{}, false};
    }

    void release(async_order_t* order, bool from_pool) noexcept {
        if (from_pool) {
            pool_.release(order);
        } else {
            delete order;
        }
    }

    // Stats for monitoring
    uint64_t hits() const noexcept { return pool_hits_.load(std::memory_order_relaxed); }
    uint64_t misses() const noexcept { return pool_misses_.load(std::memory_order_relaxed); }
    double hit_rate() const noexcept {
        uint64_t h = hits(), m = misses();
        return h + m > 0 ? static_cast<double>(h) / (h + m) : 1.0;
    }

private:
    AsyncOrderPool<N> pool_;
    std::atomic<uint64_t> pool_hits_{0};
    std::atomic<uint64_t> pool_misses_{0};
};

} // namespace adapter
