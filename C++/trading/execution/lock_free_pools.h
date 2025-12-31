#pragma once
/**
 * Lock-Free Object Pools for Order Execution
 *
 * High-performance lock-free pools for order handles and async contexts.
 * Eliminates heap allocation overhead (~200-500ns -> ~50ns per allocation).
 *
 * Features:
 * - Lock-free allocation using atomic bitmask
 * - Cache-line aligned to prevent false sharing
 * - Double-free detection
 * - Automatic heap fallback when pool is exhausted
 *
 * Usage:
 *   order_handle_t* h = pool_acquire_order_handle();
 *   // ... use handle ...
 *   pool_release_order_handle(h);
 */

#include "order_executor.h"  // For order_handle_t

#include <atomic>
#include <cstdint>
#include <cstdio>
#include <cstring>

// Cache line size for padding (prevents false sharing)
#if defined(__aarch64__) && defined(__APPLE__)
static constexpr size_t POOL_CACHE_LINE = 128;  // Apple Silicon
#else
static constexpr size_t POOL_CACHE_LINE = 64;   // x86_64, other ARM
#endif

namespace execution {

// =============================================================================
// Order Handle Pool (~50ns vs ~200-500ns for new/delete)
// =============================================================================

static constexpr size_t ORDER_HANDLE_POOL_SIZE = 64;  // Support up to 20 bots × 3 legs (doubled from 32)

struct alignas(POOL_CACHE_LINE) PooledOrderHandle {
    order_handle_t handle;
};

// Pool storage and free bitmask
inline PooledOrderHandle g_order_handle_pool[ORDER_HANDLE_POOL_SIZE];
alignas(POOL_CACHE_LINE) inline std::atomic<uint64_t> g_order_handle_pool_free{UINT64_MAX};

// Pool statistics
alignas(POOL_CACHE_LINE) inline std::atomic<uint64_t> g_order_pool_hits{0};
alignas(POOL_CACHE_LINE) inline std::atomic<uint64_t> g_order_pool_misses{0};

/**
 * Acquire an order handle from the pool.
 * Falls back to heap allocation if pool is exhausted.
 *
 * @return  Order handle pointer (never null)
 */
[[gnu::hot]]
inline order_handle_t* pool_acquire_order_handle() noexcept {
    uint64_t mask = g_order_handle_pool_free.load(std::memory_order_acquire);

    while (mask != 0) {
        int slot = __builtin_ctzll(mask);
        uint64_t bit = 1ULL << slot;
        uint64_t new_mask = mask & ~bit;

        if (g_order_handle_pool_free.compare_exchange_weak(mask, new_mask,
                                                            std::memory_order_acquire,
                                                            std::memory_order_relaxed)) {
            g_order_pool_hits.fetch_add(1, std::memory_order_relaxed);
            order_handle_t* h = &g_order_handle_pool[slot].handle;
            // Reset fields
            h->venue_order = nullptr;
            h->valid_qty = 0.0;
            h->submit_ns = 0;
            h->from_heap = false;  // Pool-allocated
            std::memset(&h->request, 0, sizeof(h->request));
            // Reset event-driven signal fields
            h->fill_ready.store(false, std::memory_order_relaxed);
            h->fill_status.store(0, std::memory_order_relaxed);
            return h;
        }
    }

    // Pool exhausted, fall back to heap with marker
    g_order_pool_misses.fetch_add(1, std::memory_order_relaxed);
    order_handle_t* h = new order_handle_t{};
    h->from_heap = true;  // Mark as heap-allocated for safe release
    return h;
}

/**
 * Release an order handle back to the pool.
 * Safely handles both pooled and heap-allocated handles.
 *
 * @param handle  Handle to release (may be null)
 */
[[gnu::hot]]
inline void pool_release_order_handle(order_handle_t* handle) noexcept {
    if (!handle) return;

    // Fast path: check heap marker first (set in pool_acquire if heap-allocated)
    if (handle->from_heap) {
        delete handle;
        return;
    }

    // Verify pool membership with bounds check
    intptr_t base = reinterpret_cast<intptr_t>(g_order_handle_pool);
    intptr_t addr = reinterpret_cast<intptr_t>(handle);
    intptr_t offset = addr - base;

    if (offset >= 0 && offset < static_cast<intptr_t>(sizeof(g_order_handle_pool))) {
        size_t slot = offset / sizeof(PooledOrderHandle);
        if (slot < ORDER_HANDLE_POOL_SIZE && &g_order_handle_pool[slot].handle == handle) {
            // Return to pool with double-free detection
            uint64_t bit = 1ULL << slot;
            uint64_t old_mask = g_order_handle_pool_free.fetch_or(bit, std::memory_order_acq_rel);

            // Double-free detection: if bit was already set, this slot was already free
            if (old_mask & bit) [[unlikely]] {
                fprintf(stderr, "lock_free_pools: CRITICAL double-free detected for order handle slot %zu\n", slot);
                // Do NOT delete - slot is already in free pool
                return;
            }
            return;
        }
    }

    // Fallback: unknown origin, safe delete (shouldn't happen with from_heap marker)
    fprintf(stderr, "lock_free_pools: WARNING releasing order handle with unknown origin\n");
    delete handle;
}

// =============================================================================
// Async Execution Context Pool (~50ns vs ~200-500ns for new/delete)
// =============================================================================

static constexpr size_t ASYNC_CTX_POOL_SIZE = 64;  // Match order handle pool

struct alignas(POOL_CACHE_LINE) PooledAsyncCtx {
    // Storage for AsyncExecContext (will be placement-new'd)
    alignas(8) char storage[256];  // Sized for AsyncExecContext
    std::atomic<bool> in_use{false};
};

// Pool storage and free bitmask
inline PooledAsyncCtx g_async_ctx_pool[ASYNC_CTX_POOL_SIZE];
alignas(POOL_CACHE_LINE) inline std::atomic<uint64_t> g_async_ctx_pool_free{UINT64_MAX};

// Pool statistics
alignas(POOL_CACHE_LINE) inline std::atomic<uint64_t> g_async_pool_hits{0};
alignas(POOL_CACHE_LINE) inline std::atomic<uint64_t> g_async_pool_misses{0};

/**
 * Acquire storage for an async context from the pool.
 * Caller must use placement-new to construct the context.
 *
 * @return  Storage pointer, or nullptr if pool exhausted (caller should use heap)
 */
[[gnu::hot]]
inline void* pool_acquire_async_ctx() noexcept {
    uint64_t mask = g_async_ctx_pool_free.load(std::memory_order_acquire);

    while (mask != 0) {
        int slot = __builtin_ctzll(mask);
        uint64_t bit = 1ULL << slot;
        uint64_t new_mask = mask & ~bit;

        if (g_async_ctx_pool_free.compare_exchange_weak(mask, new_mask,
                                                         std::memory_order_acquire,
                                                         std::memory_order_relaxed)) {
            g_async_pool_hits.fetch_add(1, std::memory_order_relaxed);
            g_async_ctx_pool[slot].in_use.store(true, std::memory_order_release);
            return g_async_ctx_pool[slot].storage;
        }
    }

    // Pool exhausted, signal caller to use heap
    g_async_pool_misses.fetch_add(1, std::memory_order_relaxed);
    return nullptr;
}

/**
 * Release async context storage back to the pool.
 * Caller must have already called destructor.
 *
 * @param ptr  Storage pointer (may be null)
 */
[[gnu::hot]]
inline void pool_release_async_ctx(void* ptr) noexcept {
    if (!ptr) return;

    // Check if ptr is within pool
    intptr_t base = reinterpret_cast<intptr_t>(g_async_ctx_pool);
    intptr_t addr = reinterpret_cast<intptr_t>(ptr);
    intptr_t offset = addr - base;

    if (offset >= 0 && offset < static_cast<intptr_t>(sizeof(g_async_ctx_pool))) {
        size_t slot = offset / sizeof(PooledAsyncCtx);
        if (slot < ASYNC_CTX_POOL_SIZE && g_async_ctx_pool[slot].storage == ptr) {
            g_async_ctx_pool[slot].in_use.store(false, std::memory_order_release);
            uint64_t bit = 1ULL << slot;
            g_async_ctx_pool_free.fetch_or(bit, std::memory_order_release);
            return;
        }
    }

    // Not from pool - this was heap allocated, caller handles delete
}

/**
 * Check if a pointer was allocated from the async context pool.
 *
 * @param ptr  Pointer to check
 * @return     True if from pool, false if heap-allocated
 */
[[gnu::hot]]
inline bool pool_is_async_ctx_pooled(void* ptr) noexcept {
    intptr_t base = reinterpret_cast<intptr_t>(g_async_ctx_pool);
    intptr_t addr = reinterpret_cast<intptr_t>(ptr);
    intptr_t offset = addr - base;
    return offset >= 0 && offset < static_cast<intptr_t>(sizeof(g_async_ctx_pool));
}

// =============================================================================
// Pool Statistics
// =============================================================================

struct PoolStats {
    uint64_t order_handle_hits;
    uint64_t order_handle_misses;
    uint64_t async_ctx_hits;
    uint64_t async_ctx_misses;
    double order_handle_hit_rate;
    double async_ctx_hit_rate;
};

inline PoolStats pool_get_stats() noexcept {
    PoolStats s;
    s.order_handle_hits = g_order_pool_hits.load(std::memory_order_relaxed);
    s.order_handle_misses = g_order_pool_misses.load(std::memory_order_relaxed);
    s.async_ctx_hits = g_async_pool_hits.load(std::memory_order_relaxed);
    s.async_ctx_misses = g_async_pool_misses.load(std::memory_order_relaxed);

    uint64_t order_total = s.order_handle_hits + s.order_handle_misses;
    uint64_t async_total = s.async_ctx_hits + s.async_ctx_misses;

    s.order_handle_hit_rate = order_total > 0 ? (double)s.order_handle_hits / order_total : 1.0;
    s.async_ctx_hit_rate = async_total > 0 ? (double)s.async_ctx_hits / async_total : 1.0;

    return s;
}

} // namespace execution
