# RISKY Improvements Implementation Plan

## Executive Summary

This document details implementation plans for high-risk optimizations that require
careful architectural changes. Each improvement includes risk assessment, implementation
steps, testing strategy, and rollback procedures.

**Estimated total impact:** 20-50% latency reduction (from ~31ns to ~15-25ns/tick)

---

## A. Memory Management Optimizations

### A1: Custom Memory Pool for Hot-Path Structures

**Current state:** Ring buffers avoid malloc in steady state, but initial allocation
uses standard allocator.

**Goal:** Eliminate ALL dynamic allocation from hot path, including vector resizes.

**Risk:** ⚠️ MEDIUM - Memory corruption if pool exhausted

#### Implementation

```cpp
// File: core/memory_pool.h

template<typename T, size_t PoolSize = 4096>
class alignas(64) FixedPool {
    alignas(64) std::array<T, PoolSize> storage_;
    alignas(64) std::array<uint32_t, PoolSize> free_list_;
    std::atomic<uint32_t> head_{0};
    std::atomic<uint32_t> count_{PoolSize};

public:
    T* allocate() noexcept {
        uint32_t idx = head_.load(std::memory_order_acquire);
        while (idx < PoolSize) {
            uint32_t next = free_list_[idx];
            if (head_.compare_exchange_weak(idx, next,
                    std::memory_order_release, std::memory_order_relaxed)) {
                count_.fetch_sub(1, std::memory_order_relaxed);
                return &storage_[idx];
            }
        }
        return nullptr;  // Pool exhausted - fail closed
    }

    void deallocate(T* ptr) noexcept {
        if (!ptr) return;
        uint32_t idx = static_cast<uint32_t>(ptr - storage_.data());
        if (idx >= PoolSize) return;  // Invalid pointer

        uint32_t old_head = head_.load(std::memory_order_relaxed);
        do {
            free_list_[idx] = old_head;
        } while (!head_.compare_exchange_weak(old_head, idx,
                    std::memory_order_release, std::memory_order_relaxed));
        count_.fetch_add(1, std::memory_order_relaxed);
    }

    uint32_t available() const noexcept {
        return count_.load(std::memory_order_relaxed);
    }
};
```

#### Integration Points

1. **engine.cpp:** Replace `new engine_t` with pool allocation
2. **runtime.cpp:** Pre-allocate venue_book pool
3. **pair_arb_planner.cpp:** Use stack-allocated VenueQuote array (max 16 venues)

#### Testing Strategy

```cpp
// tests/memory_pool_test.cpp
TEST(MemoryPool, ConcurrentAllocDealloc) {
    FixedPool<result_t, 1024> pool;
    std::vector<std::thread> threads;
    std::atomic<int> success{0}, failure{0};

    for (int t = 0; t < 8; ++t) {
        threads.emplace_back([&] {
            for (int i = 0; i < 10000; ++i) {
                auto* p = pool.allocate();
                if (p) {
                    success.fetch_add(1);
                    pool.deallocate(p);
                } else {
                    failure.fetch_add(1);
                }
            }
        });
    }
    for (auto& t : threads) t.join();

    EXPECT_EQ(pool.available(), 1024);  // All returned
    EXPECT_GT(success.load(), 0);
}
```

#### Rollback

```cpp
#ifdef USE_MEMORY_POOL
    #define ALLOC_RESULT() g_result_pool.allocate()
    #define FREE_RESULT(p) g_result_pool.deallocate(p)
#else
    #define ALLOC_RESULT() new result_t()
    #define FREE_RESULT(p) delete p
#endif
```

---

### A2: Huge Pages for Price Matrices (Complete Implementation)

**Current state:** Partial implementation in `alloc_huge_or_aligned()`, Linux only.

**Goal:** Full huge page support on Linux, transparent huge pages fallback.

**Risk:** ⚠️ MEDIUM - Requires root or `CAP_IPC_LOCK`

#### Implementation

```cpp
// File: core/huge_pages.h

#pragma once
#include <cstddef>
#include <cstdint>

struct HugePageStats {
    size_t allocated_bytes;
    size_t huge_page_bytes;
    size_t regular_bytes;
    int huge_pages_used;
};

// Allocate with huge pages if available, fallback to aligned
void* huge_alloc(size_t size, size_t alignment = 64);

// Free huge-page or aligned allocation
void huge_free(void* ptr, size_t size);

// Query allocation stats
HugePageStats huge_get_stats();

// Try to enable transparent huge pages for a region
bool huge_advise_thp(void* ptr, size_t size);
```

```cpp
// File: core/huge_pages.cpp

#include "huge_pages.h"
#include <atomic>
#include <cstdlib>

#ifdef __linux__
#include <sys/mman.h>
#include <unistd.h>

// Track allocations for proper cleanup
struct AllocRecord {
    void* ptr;
    size_t size;
    bool is_huge;
};

static std::atomic<size_t> g_huge_bytes{0};
static std::atomic<size_t> g_regular_bytes{0};
static std::atomic<int> g_huge_count{0};

void* huge_alloc(size_t size, size_t alignment) {
    // Huge pages only worthwhile for large allocations (> 2MB threshold)
    constexpr size_t HUGE_THRESHOLD = 2 * 1024 * 1024;
    constexpr size_t HUGE_PAGE_SIZE = 2 * 1024 * 1024;  // 2MB

    if (size >= HUGE_THRESHOLD) {
        // Round up to huge page boundary
        size_t aligned_size = (size + HUGE_PAGE_SIZE - 1) & ~(HUGE_PAGE_SIZE - 1);

        // Try explicit huge pages first
        void* ptr = mmap(nullptr, aligned_size,
                         PROT_READ | PROT_WRITE,
                         MAP_PRIVATE | MAP_ANONYMOUS | MAP_HUGETLB,
                         -1, 0);

        if (ptr != MAP_FAILED) {
            g_huge_bytes.fetch_add(aligned_size, std::memory_order_relaxed);
            g_huge_count.fetch_add(1, std::memory_order_relaxed);
            return ptr;
        }

        // Fallback: regular mmap with THP advice
        ptr = mmap(nullptr, aligned_size,
                   PROT_READ | PROT_WRITE,
                   MAP_PRIVATE | MAP_ANONYMOUS,
                   -1, 0);

        if (ptr != MAP_FAILED) {
            // Request transparent huge pages
            madvise(ptr, aligned_size, MADV_HUGEPAGE);
            g_regular_bytes.fetch_add(aligned_size, std::memory_order_relaxed);
            return ptr;
        }
    }

    // Standard aligned allocation for small sizes
    size_t aligned_size = (size + alignment - 1) & ~(alignment - 1);
    void* ptr = std::aligned_alloc(alignment, aligned_size);
    if (ptr) {
        g_regular_bytes.fetch_add(aligned_size, std::memory_order_relaxed);
    }
    return ptr;
}

void huge_free(void* ptr, size_t size) {
    if (!ptr) return;

    constexpr size_t HUGE_THRESHOLD = 2 * 1024 * 1024;

    if (size >= HUGE_THRESHOLD) {
        size_t aligned_size = (size + (2*1024*1024) - 1) & ~((2*1024*1024) - 1);
        munmap(ptr, aligned_size);
    } else {
        std::free(ptr);
    }
}

bool huge_advise_thp(void* ptr, size_t size) {
    return madvise(ptr, size, MADV_HUGEPAGE) == 0;
}

HugePageStats huge_get_stats() {
    return {
        g_huge_bytes.load() + g_regular_bytes.load(),
        g_huge_bytes.load(),
        g_regular_bytes.load(),
        g_huge_count.load()
    };
}

#else  // Non-Linux (macOS, etc.)

void* huge_alloc(size_t size, size_t alignment) {
    size_t aligned_size = (size + alignment - 1) & ~(alignment - 1);
    return std::aligned_alloc(alignment, aligned_size);
}

void huge_free(void* ptr, size_t /*size*/) {
    std::free(ptr);
}

bool huge_advise_thp(void* /*ptr*/, size_t /*size*/) {
    return false;  // Not supported on macOS
}

HugePageStats huge_get_stats() {
    return {0, 0, 0, 0};
}

#endif
```

#### Integration in engine.cpp

```cpp
// Replace alloc_huge_or_aligned calls
e->ask_recip = static_cast<double*>(huge_alloc(mat_bytes, 64));
e->bid_direct = static_cast<double*>(huge_alloc(mat_bytes, 64));

// In engine_destroy:
huge_free(e->ask_recip, mat_bytes);
huge_free(e->bid_direct, mat_bytes);
```

---

### A3: NUMA-Aware Allocation

**Current state:** No NUMA awareness.

**Goal:** Pin allocations to local NUMA node for multi-socket systems.

**Risk:** 🔴 HIGH - Complex, only relevant for multi-socket servers

#### Implementation (Linux only)

```cpp
// File: optimizations/numa_allocator.h (extend existing)

#ifdef __linux__
#include <numa.h>
#include <numaif.h>

class NumaAllocator {
    int preferred_node_{-1};

public:
    void set_preferred_node(int node) {
        if (numa_available() >= 0 && node < numa_num_configured_nodes()) {
            preferred_node_ = node;
        }
    }

    void* allocate(size_t size, size_t alignment = 64) {
        if (preferred_node_ >= 0 && numa_available() >= 0) {
            void* ptr = numa_alloc_onnode(size, preferred_node_);
            if (ptr) return ptr;
        }
        // Fallback to standard
        return huge_alloc(size, alignment);
    }

    void deallocate(void* ptr, size_t size) {
        if (preferred_node_ >= 0 && numa_available() >= 0) {
            numa_free(ptr, size);
        } else {
            huge_free(ptr, size);
        }
    }

    // Migrate existing allocation to preferred node
    bool migrate(void* ptr, size_t size) {
        if (preferred_node_ < 0 || numa_available() < 0) return false;

        unsigned long nodemask = 1UL << preferred_node_;
        return mbind(ptr, size, MPOL_BIND, &nodemask,
                     numa_num_configured_nodes() + 1, MPOL_MF_MOVE) == 0;
    }
};
#endif
```

**Decision:** SKIP for macOS deployment. Only implement if targeting Linux servers.

---

## B. Concurrency Optimizations

### B1: Seqlock to RCU Migration

**Current state:** Seqlock for matrix reads (~10ns overhead per read).

**Goal:** Read-Copy-Update for zero-overhead reads.

**Risk:** 🔴 HIGH - Complete architecture change, memory reclamation complexity

#### Analysis

Current seqlock pattern:
```cpp
// Writer (single)
version.fetch_add(1);  // Odd = writing
// ... modify matrix ...
version.fetch_add(1);  // Even = done

// Reader
do {
    v1 = version.load();
    if (v1 & 1) continue;  // Spin while writer active
    // ... read data ...
    v2 = version.load();
} while (v1 != v2);
```

RCU pattern:
```cpp
// Writer
auto* new_matrix = clone_and_modify(current_matrix);
rcu_assign_pointer(current_matrix, new_matrix);
synchronize_rcu();  // Wait for readers
delete old_matrix;

// Reader (ZERO overhead)
rcu_read_lock();  // Just memory barrier
auto* m = rcu_dereference(current_matrix);
// ... read directly ...
rcu_read_unlock();
```

#### Implementation Approach

```cpp
// File: core/rcu_matrix.h

#include <atomic>
#include <array>

// Epoch-based RCU for matrix updates
class RcuMatrix {
    struct alignas(128) MatrixSlot {
        std::atomic<matrix_t*> ptr{nullptr};
        std::atomic<uint64_t> epoch{0};
    };

    // Double-buffered matrices
    std::array<MatrixSlot, 2> slots_;
    std::atomic<int> active_slot_{0};

    // Per-CPU epoch counters for grace period detection
    static constexpr int MAX_CPUS = 128;
    alignas(128) std::array<std::atomic<uint64_t>, MAX_CPUS> cpu_epochs_;
    std::atomic<uint64_t> global_epoch_{0};

public:
    // Reader: Get current matrix (no locks, just atomic load)
    [[gnu::always_inline]]
    matrix_t* read_begin() noexcept {
        int slot = active_slot_.load(std::memory_order_acquire);
        return slots_[slot].ptr.load(std::memory_order_acquire);
    }

    // Reader: Mark read complete (for grace period tracking)
    [[gnu::always_inline]]
    void read_end(int cpu_id) noexcept {
        uint64_t epoch = global_epoch_.load(std::memory_order_relaxed);
        cpu_epochs_[cpu_id].store(epoch, std::memory_order_release);
    }

    // Writer: Update matrix (single-writer assumed)
    void update(matrix_t* new_matrix) {
        int old_slot = active_slot_.load(std::memory_order_relaxed);
        int new_slot = 1 - old_slot;

        // Store new matrix
        slots_[new_slot].ptr.store(new_matrix, std::memory_order_release);

        // Flip active slot
        active_slot_.store(new_slot, std::memory_order_release);

        // Increment global epoch
        uint64_t new_epoch = global_epoch_.fetch_add(1, std::memory_order_acq_rel) + 1;

        // Wait for all readers to see new epoch (grace period)
        for (int cpu = 0; cpu < MAX_CPUS; ++cpu) {
            while (cpu_epochs_[cpu].load(std::memory_order_acquire) < new_epoch - 1) {
                _mm_pause();  // Spin wait
            }
        }

        // Old matrix can now be freed
        matrix_t* old = slots_[old_slot].ptr.exchange(nullptr);
        if (old) delete old;
    }
};
```

**Decision:** DEFER - Seqlock is already fast enough. Only consider if profiling shows
seqlock as >10% of tick latency.

---

### B2: Lock-Free Venue Book Updates

**Current state:** Venue books use seqlock similar to main matrix.

**Goal:** Eliminate writer blocking during venue updates.

**Risk:** ⚠️ MEDIUM - Requires careful ordering

#### Implementation

```cpp
// File: core/lockfree_venue.h

// Lock-free venue book using hazard pointers
template<typename T>
class LockFreeVenue {
    std::atomic<T*> current_{nullptr};

    // Hazard pointer for safe memory reclamation
    static thread_local std::atomic<T*> hazard_ptr;

public:
    // Reader: Acquire hazard pointer protection
    T* acquire() {
        T* ptr;
        do {
            ptr = current_.load(std::memory_order_acquire);
            hazard_ptr.store(ptr, std::memory_order_release);
        } while (ptr != current_.load(std::memory_order_acquire));
        return ptr;
    }

    // Reader: Release hazard pointer
    void release() {
        hazard_ptr.store(nullptr, std::memory_order_release);
    }

    // Writer: Swap in new version
    T* update(T* new_ptr) {
        return current_.exchange(new_ptr, std::memory_order_acq_rel);
    }

    // Writer: Retire old pointer (after checking hazard pointers)
    static void retire(T* old_ptr) {
        // Scan all hazard pointers before delete
        // ... (complex reclamation logic)
    }
};
```

**Decision:** CONSIDER - Simpler than RCU, could reduce venue update latency.

---

### B3: Thread-Per-Venue Architecture

**Current state:** Single engine thread evaluates all venues.

**Goal:** Dedicated thread per venue for parallel evaluation.

**Risk:** 🔴 HIGH - Major architectural change

#### Architecture Diagram

```
Current:
┌─────────────────────────────────────────────────┐
│                   Engine Thread                  │
│  ┌─────────┐  ┌─────────┐  ┌─────────┐         │
│  │ Venue 1 │→ │ Venue 2 │→ │ Venue 3 │→ eval   │
│  └─────────┘  └─────────┘  └─────────┘         │
└─────────────────────────────────────────────────┘

Proposed:
┌──────────────┐  ┌──────────────┐  ┌──────────────┐
│ Venue Thread │  │ Venue Thread │  │ Venue Thread │
│  ┌────────┐  │  │  ┌────────┐  │  │  ┌────────┐  │
│  │ Binance│  │  │  │Coinbase│  │  │  │  Kraken│  │
│  └────┬───┘  │  │  └────┬───┘  │  │  └────┬───┘  │
│       ↓      │  │       ↓      │  │       ↓      │
│   eval_all   │  │   eval_all   │  │   eval_all   │
│       ↓      │  │       ↓      │  │       ↓      │
└───────┼──────┘  └───────┼──────┘  └───────┼──────┘
        └─────────────────┼─────────────────┘
                          ↓
              ┌───────────────────────┐
              │   Result Aggregator   │
              │   (lock-free merge)   │
              └───────────────────────┘
```

#### Key Components

```cpp
// Per-venue thread context
struct VenueThreadContext {
    int venue_id;
    int cpu_core;  // Pinned CPU
    engine_t* engine;  // Venue-local engine
    spsc_ring<result_t, 1024> result_queue;
    std::atomic<bool> running{false};
};

// Result aggregator
class ResultAggregator {
    mpmc_ring<result_t, 4096> merged_results_;
    std::vector<VenueThreadContext*> venues_;

public:
    // Non-blocking merge from all venue queues
    size_t poll(result_t* out, size_t cap) {
        size_t total = 0;
        for (auto* ctx : venues_) {
            result_t r;
            while (total < cap && ctx->result_queue.pop(r)) {
                out[total++] = r;
            }
        }
        return total;
    }
};
```

**Decision:** DEFER - Only implement if single-thread becomes bottleneck with >10 venues.

---

## C. I/O Optimizations

### C1: io_uring for WebSocket (Linux)

**Current state:** Boost.Asio with epoll backend.

**Goal:** Zero-copy I/O with io_uring.

**Risk:** 🔴🔴 VERY HIGH - Complete network stack rewrite

#### Analysis

Current Boost.Asio flow:
```
recv() → copy to user buffer → parse → process
  ^
  └── syscall overhead: ~1-2μs
```

io_uring flow:
```
kernel ring buffer → direct parse → process
  ^
  └── no syscall in fast path: ~100-300ns
```

#### Implementation Sketch

```cpp
// File: webosockets/io_uring_ws.h (Linux only)

#ifdef __linux__
#include <liburing.h>

class IoUringWebSocket {
    struct io_uring ring_;
    int socket_fd_;

    // Pre-registered buffers for zero-copy
    static constexpr int NUM_BUFFERS = 64;
    static constexpr size_t BUFFER_SIZE = 64 * 1024;
    alignas(4096) char buffers_[NUM_BUFFERS][BUFFER_SIZE];
    int buffer_group_id_{0};

public:
    bool init(int fd) {
        socket_fd_ = fd;

        // Setup io_uring with SQPOLL for kernel-side polling
        struct io_uring_params params = {};
        params.flags = IORING_SETUP_SQPOLL | IORING_SETUP_SQ_AFF;
        params.sq_thread_cpu = 0;  // Pin SQ thread to CPU 0
        params.sq_thread_idle = 100;  // 100ms idle before sleep

        if (io_uring_queue_init_params(256, &ring_, &params) < 0) {
            return false;
        }

        // Register buffers for zero-copy
        struct iovec iovs[NUM_BUFFERS];
        for (int i = 0; i < NUM_BUFFERS; ++i) {
            iovs[i].iov_base = buffers_[i];
            iovs[i].iov_len = BUFFER_SIZE;
        }
        io_uring_register_buffers(&ring_, iovs, NUM_BUFFERS);

        return true;
    }

    // Submit async recv
    void submit_recv(int buffer_idx) {
        struct io_uring_sqe* sqe = io_uring_get_sqe(&ring_);
        io_uring_prep_recv(sqe, socket_fd_, buffers_[buffer_idx],
                          BUFFER_SIZE, 0);
        sqe->flags |= IOSQE_FIXED_FILE | IOSQE_BUFFER_SELECT;
        sqe->buf_group = buffer_group_id_;
        io_uring_submit(&ring_);
    }

    // Poll completions (non-blocking)
    int poll_completions(char** data_out, size_t* len_out, int max) {
        struct io_uring_cqe* cqe;
        int count = 0;

        while (count < max) {
            if (io_uring_peek_cqe(&ring_, &cqe) != 0) break;

            if (cqe->res > 0) {
                int buf_idx = cqe->flags >> IORING_CQE_BUFFER_SHIFT;
                data_out[count] = buffers_[buf_idx];
                len_out[count] = cqe->res;
                count++;
            }

            io_uring_cqe_seen(&ring_, cqe);
        }

        return count;
    }
};
#endif
```

**Decision:** SKIP for macOS. Consider for Linux production deployment.

---

### C2: Kernel Bypass (DPDK)

**Risk:** 🔴🔴🔴 EXTREME

**Decision:** NOT RECOMMENDED - Requires dedicated NICs, complex setup, only for
sub-microsecond requirements.

---

### C3: Hardware Timestamping

**Current state:** Software timestamps via `ticks_now_ns()`.

**Goal:** Use NIC hardware timestamps for accurate latency measurement.

**Risk:** ⚠️ MEDIUM - Requires NIC support

```cpp
// File: core/hw_timestamp.h

#ifdef __linux__
#include <linux/net_tstamp.h>
#include <sys/socket.h>

class HardwareTimestamp {
public:
    // Enable hardware timestamping on socket
    static bool enable(int socket_fd) {
        int flags = SOF_TIMESTAMPING_RX_HARDWARE |
                    SOF_TIMESTAMPING_RAW_HARDWARE |
                    SOF_TIMESTAMPING_SOFTWARE;

        return setsockopt(socket_fd, SOL_SOCKET, SO_TIMESTAMPING,
                         &flags, sizeof(flags)) == 0;
    }

    // Extract timestamp from received message
    static uint64_t extract(struct msghdr* msg) {
        for (struct cmsghdr* cmsg = CMSG_FIRSTHDR(msg);
             cmsg != nullptr;
             cmsg = CMSG_NXTHDR(msg, cmsg)) {

            if (cmsg->cmsg_level == SOL_SOCKET &&
                cmsg->cmsg_type == SCM_TIMESTAMPING) {

                struct scm_timestamping* ts =
                    (struct scm_timestamping*)CMSG_DATA(cmsg);

                // Prefer hardware timestamp if available
                if (ts->ts[2].tv_sec != 0 || ts->ts[2].tv_nsec != 0) {
                    return ts->ts[2].tv_sec * 1000000000ULL + ts->ts[2].tv_nsec;
                }
                // Fallback to software
                return ts->ts[0].tv_sec * 1000000000ULL + ts->ts[0].tv_nsec;
            }
        }
        return 0;  // No timestamp available
    }
};
#endif
```

**Decision:** IMPLEMENT if deploying on hardware with NIC timestamping (Intel X710, Mellanox).

---

## D. Algorithmic Optimizations

### D1: Improved Incremental Route Evaluation

**Current state:** `eval_affected_routes()` exists but could be optimized.

**Goal:** Further reduce routes evaluated per tick.

**Risk:** ⚠️ LOW - Algorithmic improvement

#### Current Implementation Analysis

```cpp
// Current: O(affected_pairs * routes_per_pair)
for (int pair_idx : affected_pairs) {
    for (int rid : pair_to_routes[pair_idx]) {
        if (!seen[rid]) {
            seen[rid] = 1;
            route_ids.push_back(rid);  // Dedup
        }
    }
}
```

#### Optimization: Bitmap-Based Deduplication

```cpp
// File: core/route_bitmap.h

class RouteBitmap {
    alignas(64) uint64_t bits_[MAX_ROUTES / 64 + 1];
    int count_{0};

public:
    void clear() {
        std::memset(bits_, 0, sizeof(bits_));
        count_ = 0;
    }

    [[gnu::always_inline]]
    bool test_and_set(int route_id) {
        int word = route_id >> 6;
        uint64_t mask = 1ULL << (route_id & 63);

        if (bits_[word] & mask) return false;  // Already set

        bits_[word] |= mask;
        ++count_;
        return true;  // Newly set
    }

    int count() const { return count_; }

    // Iterate set bits efficiently
    template<typename F>
    void for_each(F&& func) {
        for (int word = 0; word < (MAX_ROUTES / 64 + 1); ++word) {
            uint64_t w = bits_[word];
            while (w) {
                int bit = __builtin_ctzll(w);  // Count trailing zeros
                func(word * 64 + bit);
                w &= w - 1;  // Clear lowest set bit
            }
        }
    }
};
```

#### Integration

```cpp
// In eval_affected_routes:
static thread_local RouteBitmap route_bitmap;
route_bitmap.clear();

for (int pair_idx : affected_pairs) {
    const int start = pair_to_routes_offset[pair_idx];
    const int end = pair_to_routes_offset[pair_idx + 1];

    for (int i = start; i < end; ++i) {
        route_bitmap.test_and_set(pair_to_routes_flat[i]);
    }
}

// Evaluate only unique routes
route_bitmap.for_each([&](int rid) {
    evaluate_single_route(rid);
});
```

---

### D2: Bloom Filter for Route Pre-Filtering

**Goal:** Skip routes that can't possibly be profitable before full evaluation.

**Risk:** ⚠️ LOW - Pure addition, no existing code changes

#### Implementation

```cpp
// File: core/bloom_filter.h

class RouteBloomFilter {
    static constexpr size_t BITS = 65536;  // 8KB
    static constexpr int NUM_HASHES = 3;

    alignas(64) uint64_t bits_[BITS / 64];

    // Fast hash functions
    static uint32_t hash1(int mid, int end) {
        return (mid * 31 + end) & (BITS - 1);
    }
    static uint32_t hash2(int mid, int end) {
        return ((mid << 16) | end) * 0x9E3779B9 >> 16 & (BITS - 1);
    }
    static uint32_t hash3(int mid, int end) {
        return (mid ^ (end << 8)) * 2654435761U >> 16 & (BITS - 1);
    }

public:
    void clear() {
        std::memset(bits_, 0, sizeof(bits_));
    }

    // Add route to filter (call when route has been profitable)
    void add(int mid, int end) {
        bits_[hash1(mid, end) >> 6] |= 1ULL << (hash1(mid, end) & 63);
        bits_[hash2(mid, end) >> 6] |= 1ULL << (hash2(mid, end) & 63);
        bits_[hash3(mid, end) >> 6] |= 1ULL << (hash3(mid, end) & 63);
    }

    // Check if route might be profitable (false = definitely not)
    [[gnu::always_inline]]
    bool maybe_profitable(int mid, int end) const {
        return (bits_[hash1(mid, end) >> 6] & (1ULL << (hash1(mid, end) & 63))) &&
               (bits_[hash2(mid, end) >> 6] & (1ULL << (hash2(mid, end) & 63))) &&
               (bits_[hash3(mid, end) >> 6] & (1ULL << (hash3(mid, end) & 63)));
    }
};
```

---

### D3: Price Change Detection

**Goal:** Skip evaluation if prices haven't changed meaningfully.

**Risk:** ⚠️ LOW - Simple optimization

#### Implementation

```cpp
// In engine.cpp, add price change detection

// Store previous prices for change detection
alignas(64) double prev_ask_recip_[MAX_CCY * MAX_CCY];
alignas(64) double prev_bid_direct_[MAX_CCY * MAX_CCY];

// Epsilon for "meaningful" price change (0.01 bps = 0.000001)
constexpr double PRICE_EPSILON = 1e-6;

[[gnu::always_inline]]
static bool price_changed(double old_val, double new_val) {
    // Relative change > epsilon
    double diff = new_val - old_val;
    double abs_old = old_val > 0 ? old_val : -old_val;
    double abs_diff = diff > 0 ? diff : -diff;
    return abs_diff > abs_old * PRICE_EPSILON;
}

// In set_tick:
void engine_set_tick_optimized(engine_t* e, int i0, int j0,
                                double bid, double ask) {
    size_t idx = i0 * e->n_ccy + j0;

    // Check if price actually changed
    double new_ask = safe_recip(ask);
    double new_bid = bid;

    bool ask_changed = price_changed(e->prev_ask_recip_[idx], new_ask);
    bool bid_changed = price_changed(e->prev_bid_direct_[idx], new_bid);

    if (!ask_changed && !bid_changed) {
        return;  // No meaningful change, skip evaluation
    }

    // Update prices
    e->ask_recip[idx] = new_ask;
    e->bid_direct[idx] = new_bid;
    e->prev_ask_recip_[idx] = new_ask;
    e->prev_bid_direct_[idx] = new_bid;

    // Mark affected routes for evaluation
    // ...
}
```

---

## Implementation Priority Matrix

| Phase | Improvements | Effort | Impact | Risk |
|-------|-------------|--------|--------|------|
| 1 | D3 (Price change detection) | 1 day | 20-30% fewer evals | Low |
| 1 | D1 (Bitmap dedup) | 1 day | 10-15% faster affected routes | Low |
| 2 | A2 (Huge pages complete) | 2 days | 5-10% TLB reduction | Medium |
| 2 | D2 (Bloom filter) | 1 day | 10-20% fewer false evals | Low |
| 3 | A1 (Memory pool) | 3 days | 5-10ns per alloc | Medium |
| 3 | B2 (Lock-free venue) | 3 days | 2-5ns per venue update | Medium |
| 4 | C3 (HW timestamps) | 2 days | Better latency measurement | Medium |
| DEFER | B1 (RCU) | 1 week | 5-10ns per read | High |
| DEFER | B3 (Thread-per-venue) | 2 weeks | Parallel venue eval | High |
| SKIP | C1 (io_uring) | 2 weeks | 1μs syscall savings | Very High |
| SKIP | C2 (DPDK) | 1 month | Sub-μs networking | Extreme |

---

## Rollback Strategy

All changes will be feature-flagged:

```cpp
// build_config.h
#define ENABLE_HUGE_PAGES 1
#define ENABLE_MEMORY_POOL 0
#define ENABLE_PRICE_CHANGE_DETECTION 1
#define ENABLE_BLOOM_FILTER 0
#define ENABLE_BITMAP_DEDUP 1
#define ENABLE_RCU_MATRIX 0
#define ENABLE_LOCKFREE_VENUE 0
```

Each feature can be disabled at compile time without code changes.
