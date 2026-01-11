#pragma once
// =============================================================================
// Lock-Free Object Pool - Zero-allocation hot path pooling
// =============================================================================
//
// DRY CONSOLIDATION: Replaces ~160 lines of duplicated pool code across adapters.
//
// Generic lock-free pool for fixed-size objects. Uses bitmask for O(1) acquire/release.
// Falls back to heap allocation if pool is exhausted (rare in practice).
//
// Usage:
//   struct MyContext { async_order_t* order; ... };
//   static LockFreePool<MyContext, params::adapters::ASYNC_ORDER_CONTEXT_POOL_SIZE> pool;
//
//   // Acquire (hot path - no allocation)
//   auto [ctx, from_pool] = pool.acquire();
//   ctx->order = ...;
//
//   // Release
//   pool.release(ctx, from_pool);
//

#include "config/params.h"
#include <atomic>
#include <cstddef>
#include <cstdint>
#include <new>
#include <utility>

namespace adapter {

// =============================================================================
// LockFreePool - Template for lock-free object pooling
// =============================================================================
template<typename T, size_t POOL_SIZE = params::adapters::ASYNC_ORDER_CONTEXT_POOL_SIZE>
class LockFreePool {
    static_assert(POOL_SIZE <= 64, "Pool size must be <= 64 (bitmask limitation)");
    static_assert(POOL_SIZE > 0, "Pool size must be > 0");

public:
    // Result of acquire: (pointer, from_pool_flag)
    // from_pool is true if allocated from pool, false if heap-allocated
    using AcquireResult = std::pair<T*, bool>;

    LockFreePool() = default;
    ~LockFreePool() = default;

    // Non-copyable, non-movable (pool is static storage)
    LockFreePool(const LockFreePool&) = delete;
    LockFreePool& operator=(const LockFreePool&) = delete;
    LockFreePool(LockFreePool&&) = delete;
    LockFreePool& operator=(LockFreePool&&) = delete;

    // =========================================================================
    // acquire() - Get an object from pool or heap
    // =========================================================================
    // Returns: (pointer, from_pool)
    // - from_pool=true: Object from pool, must be released with release(ptr, true)
    // - from_pool=false: Heap-allocated, must be released with release(ptr, false)
    //
    // Lock-free: Uses CAS loop with exponential backoff
    [[nodiscard]] AcquireResult acquire() noexcept {
        uint64_t mask = free_mask_.load(std::memory_order_acquire);
        while (mask != 0) {
            // Find lowest set bit (first free slot)
            int slot = __builtin_ctzll(mask);
            uint64_t new_mask = mask & ~(1ULL << slot);

            if (free_mask_.compare_exchange_weak(
                    mask, new_mask,
                    std::memory_order_acquire,
                    std::memory_order_relaxed)) {
                // Successfully acquired slot
                void* mem = &pool_[slot];
                return {new (mem) T{}, true};
            }
            // CAS failed, mask updated by compare_exchange_weak, retry
        }

        // Pool exhausted - fallback to heap (rare)
        return {new T{}, false};
    }

    // =========================================================================
    // release() - Return object to pool or delete from heap
    // =========================================================================
    void release(T* ptr, bool from_pool) noexcept {
        if (!ptr) return;

        if (from_pool) {
            // Call destructor but don't free memory (pool-managed)
            ptr->~T();

            // Calculate slot index
            auto* base = reinterpret_cast<std::byte*>(&pool_[0]);
            auto* p = reinterpret_cast<std::byte*>(ptr);
            ptrdiff_t offset = p - base;
            size_t slot = static_cast<size_t>(offset) / sizeof(Storage);

            if (slot < POOL_SIZE) {
                // Return slot to free mask
                free_mask_.fetch_or(1ULL << slot, std::memory_order_release);
            }
        } else {
            // Heap-allocated
            delete ptr;
        }
    }

    // =========================================================================
    // Statistics
    // =========================================================================
    [[nodiscard]] size_t available() const noexcept {
        return __builtin_popcountll(free_mask_.load(std::memory_order_relaxed));
    }

    [[nodiscard]] size_t in_use() const noexcept {
        return POOL_SIZE - available();
    }

    [[nodiscard]] static constexpr size_t capacity() noexcept {
        return POOL_SIZE;
    }

private:
    // Storage with proper alignment for T
    struct alignas(T) Storage {
        std::byte data[sizeof(T)];
    };

    // Cache-line aligned to prevent false sharing
    alignas(params::tuning::CACHE_LINE) Storage pool_[POOL_SIZE];
    // Use conditional to avoid UB when POOL_SIZE=64 (1ULL << 64 is undefined)
    alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> free_mask_{POOL_SIZE == 64 ? UINT64_MAX : (1ULL << POOL_SIZE) - 1};  // All slots free
};

// =============================================================================
// RAII wrapper for pool-acquired objects
// =============================================================================
template<typename T, size_t POOL_SIZE = params::adapters::ASYNC_ORDER_CONTEXT_POOL_SIZE>
class PooledObject {
public:
    PooledObject(LockFreePool<T, POOL_SIZE>& pool)
        : pool_(pool) {
        auto [ptr, from_pool] = pool_.acquire();
        ptr_ = ptr;
        from_pool_ = from_pool;
    }

    ~PooledObject() {
        if (ptr_) {
            pool_.release(ptr_, from_pool_);
        }
    }

    // Move-only
    PooledObject(PooledObject&& other) noexcept
        : pool_(other.pool_), ptr_(other.ptr_), from_pool_(other.from_pool_) {
        other.ptr_ = nullptr;
    }

    PooledObject& operator=(PooledObject&&) = delete;
    PooledObject(const PooledObject&) = delete;
    PooledObject& operator=(const PooledObject&) = delete;

    T* get() noexcept { return ptr_; }
    const T* get() const noexcept { return ptr_; }
    T* operator->() noexcept { return ptr_; }
    const T* operator->() const noexcept { return ptr_; }
    T& operator*() noexcept { return *ptr_; }
    const T& operator*() const noexcept { return *ptr_; }

    // Release ownership (caller takes responsibility)
    [[nodiscard]] std::pair<T*, bool> release() noexcept {
        T* p = ptr_;
        bool fp = from_pool_;
        ptr_ = nullptr;
        return {p, fp};
    }

private:
    LockFreePool<T, POOL_SIZE>& pool_;
    T* ptr_;
    bool from_pool_;
};

}  // namespace adapter
