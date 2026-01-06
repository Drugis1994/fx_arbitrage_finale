#pragma once
// ============================================================================
// A2: Complete Huge Pages Support
// ============================================================================
// Provides unified huge page allocation with transparent fallback:
// - Linux: Explicit 2MB huge pages (MAP_HUGETLB), fallback to THP (MADV_HUGEPAGE)
// - macOS: mlock'd aligned allocation (prevents page faults in hot path)
//
// Benefits: Reduces TLB misses by ~10x for large matrices (n > 100 currencies)
// Risk: Medium - requires CAP_IPC_LOCK or vm.nr_hugepages on Linux

#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <atomic>
#include "config/params.h"

#ifdef __linux__
#include <sys/mman.h>
#include <unistd.h>
#elif defined(__APPLE__)
#include <sys/mman.h>
#include <mach/mach.h>
#endif

// Allocation statistics for monitoring
struct HugePageStats {
    size_t total_allocated;     // Total bytes allocated
    size_t huge_page_bytes;     // Bytes in explicit huge pages
    size_t thp_advised_bytes;   // Bytes with THP advice (may not be honored)
    size_t mlock_bytes;         // Bytes locked in RAM (macOS)
    size_t regular_bytes;       // Bytes in regular pages
    int huge_page_count;        // Number of explicit huge page allocations
    int thp_advised_count;      // Number of THP-advised allocations
    int mlock_count;            // Number of mlock'd allocations (macOS)
    int regular_count;          // Number of regular allocations
};

// Global stats (thread-safe)
namespace huge_pages_detail {
    inline std::atomic<size_t> g_huge_bytes{0};
    inline std::atomic<size_t> g_thp_bytes{0};
    inline std::atomic<size_t> g_mlock_bytes{0};
    inline std::atomic<size_t> g_regular_bytes{0};
    inline std::atomic<int> g_huge_count{0};
    inline std::atomic<int> g_thp_count{0};
    inline std::atomic<int> g_mlock_count{0};
    inline std::atomic<int> g_regular_count{0};
}

// Thresholds for allocation strategy (from params.h)
constexpr size_t HUGE_PAGE_SIZE = params::tuning::HUGE_PAGE_SIZE;
constexpr size_t HUGE_PAGE_THRESHOLD = params::tuning::HUGE_PAGE_THRESHOLD;
constexpr size_t THP_THRESHOLD = params::tuning::THP_THRESHOLD;
constexpr size_t MLOCK_THRESHOLD = params::tuning::MLOCK_THRESHOLD;

// Allocate with huge pages if available, fallback to THP, then aligned
// alignment: Must be power of 2, typically 64 for cache-line alignment
// Returns nullptr on failure
[[nodiscard]]
inline void* huge_alloc(size_t size, size_t alignment = params::tuning::CACHE_LINE) {
    using namespace huge_pages_detail;

    if (size == 0) return nullptr;

#ifdef __linux__
    // Strategy 1: Explicit huge pages for large allocations (>= 2MB)
    if (size >= HUGE_PAGE_THRESHOLD) {
        // Round up to huge page boundary
        size_t aligned_size = (size + HUGE_PAGE_SIZE - 1) & ~(HUGE_PAGE_SIZE - 1);

        void* ptr = mmap(nullptr, aligned_size,
                         PROT_READ | PROT_WRITE,
                         MAP_PRIVATE | MAP_ANONYMOUS | MAP_HUGETLB,
                         -1, 0);

        if (ptr != MAP_FAILED) {
            g_huge_bytes.fetch_add(aligned_size, std::memory_order_relaxed);
            g_huge_count.fetch_add(1, std::memory_order_relaxed);
            return ptr;
        }
        // Fall through to THP if explicit huge pages unavailable
    }

    // Strategy 2: THP-advised mmap for medium allocations (>= 512KB)
    if (size >= THP_THRESHOLD) {
        size_t aligned_size = (size + alignment - 1) & ~(alignment - 1);

        void* ptr = mmap(nullptr, aligned_size,
                         PROT_READ | PROT_WRITE,
                         MAP_PRIVATE | MAP_ANONYMOUS,
                         -1, 0);

        if (ptr != MAP_FAILED) {
            // Request transparent huge pages (kernel may or may not honor)
            madvise(ptr, aligned_size, MADV_HUGEPAGE);
            g_thp_bytes.fetch_add(aligned_size, std::memory_order_relaxed);
            g_thp_count.fetch_add(1, std::memory_order_relaxed);
            return ptr;
        }
        // Fall through to standard allocation
    }

#elif defined(__APPLE__)
    // macOS Strategy: mlock for large allocations to prevent page faults in hot path
    // Apple Silicon uses 16KB pages - no huge page support, but mlock keeps pages in RAM
    if (size >= MLOCK_THRESHOLD) {
        size_t aligned_size = (size + alignment - 1) & ~(alignment - 1);
        void* ptr = std::aligned_alloc(alignment, aligned_size);
        if (ptr) {
            // Touch all pages first to ensure they're allocated
            memset(ptr, 0, aligned_size);
            // Lock in RAM - prevents page faults during hot path
            if (mlock(ptr, aligned_size) == 0) {
                g_mlock_bytes.fetch_add(aligned_size, std::memory_order_relaxed);
                g_mlock_count.fetch_add(1, std::memory_order_relaxed);
                return ptr;
            }
            // mlock failed (maybe hit limit), but allocation is still valid
            g_regular_bytes.fetch_add(aligned_size, std::memory_order_relaxed);
            g_regular_count.fetch_add(1, std::memory_order_relaxed);
            return ptr;
        }
    }
#endif

    // Strategy 3: Standard aligned allocation for small sizes
    size_t aligned_size = (size + alignment - 1) & ~(alignment - 1);
    void* ptr = std::aligned_alloc(alignment, aligned_size);
    if (ptr) {
        g_regular_bytes.fetch_add(aligned_size, std::memory_order_relaxed);
        g_regular_count.fetch_add(1, std::memory_order_relaxed);
    }
    return ptr;
}

// Free allocation (must pass original size for proper cleanup)
inline void huge_free(void* ptr, size_t size) {
    if (!ptr) return;

#ifdef __linux__
    // Large allocations were mmap'd
    if (size >= THP_THRESHOLD) {
        size_t aligned_size;
        if (size >= HUGE_PAGE_THRESHOLD) {
            aligned_size = (size + HUGE_PAGE_SIZE - 1) & ~(HUGE_PAGE_SIZE - 1);
        } else {
            size_t align = params::tuning::CACHE_LINE;
            aligned_size = (size + align - 1) & ~(align - 1);
        }
        munmap(ptr, aligned_size);
        return;
    }
#elif defined(__APPLE__)
    // Large allocations may be mlock'd - unlock first
    if (size >= MLOCK_THRESHOLD) {
        size_t align = params::tuning::CACHE_LINE;
        size_t aligned_size = (size + align - 1) & ~(align - 1);
        munlock(ptr, aligned_size);  // Ignore errors - may not have been locked
    }
#endif
    (void)size;

    // aligned_alloc'd memory
    std::free(ptr);
}

// Try to enable transparent huge pages for an existing region
// Returns true if advice was accepted (doesn't guarantee THP usage)
inline bool huge_advise_thp(void* ptr, size_t size) {
#ifdef __linux__
    return madvise(ptr, size, MADV_HUGEPAGE) == 0;
#else
    (void)ptr; (void)size;
    return false;  // Not supported on macOS
#endif
}

// Get allocation statistics
inline HugePageStats huge_get_stats() {
    using namespace huge_pages_detail;
    return {
        g_huge_bytes.load() + g_thp_bytes.load() + g_mlock_bytes.load() + g_regular_bytes.load(),
        g_huge_bytes.load(),
        g_thp_bytes.load(),
        g_mlock_bytes.load(),
        g_regular_bytes.load(),
        g_huge_count.load(),
        g_thp_count.load(),
        g_mlock_count.load(),
        g_regular_count.load()
    };
}

// Reset statistics (for testing)
inline void huge_reset_stats() {
    using namespace huge_pages_detail;
    g_huge_bytes.store(0);
    g_thp_bytes.store(0);
    g_mlock_bytes.store(0);
    g_regular_bytes.store(0);
    g_huge_count.store(0);
    g_thp_count.store(0);
    g_mlock_count.store(0);
    g_regular_count.store(0);
}
