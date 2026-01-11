#pragma once
// Adapter utility classes - extracted from base_adapter.h
// Low-level utilities used by all exchange adapters

#include <array>
#include <atomic>
#include <cstddef>
#include <cstdint>
#include <string_view>

// Platform-specific CPU affinity
#ifdef __linux__
#include <pthread.h>
#include <sched.h>
#endif

#include "utils/logger.h"
#include "core/config/params.h"

namespace adapter {

// =============================================================================
// FNV-1a Hash (fast, no dependencies)
// =============================================================================
inline uint64_t fnv1a_hash(const char* data, size_t len) {
    uint64_t hash = params::tuning::FNV_OFFSET;
    for (size_t i = 0; i < len; ++i) {
        hash ^= static_cast<uint64_t>(static_cast<unsigned char>(data[i]));
        hash *= params::tuning::FNV_PRIME;
    }
    return hash;
}

// =============================================================================
// Message Deduplicator (ring buffer of recent hashes)
// =============================================================================
template<size_t N = params::buffers::DEDUP_CAPACITY>
class MessageDeduplicator {
    std::array<uint64_t, N> hashes_{};
    size_t idx_{0};

public:
    bool is_duplicate(std::string_view msg) {
        uint64_t hash = fnv1a_hash(msg.data(), msg.size());
        // Linear scan is O(N) but N=DEDUP_CAPACITY and cache-friendly
        for (size_t i = 0; i < N; ++i) {
            if (hashes_[i] == hash) return true;
        }
        hashes_[idx_++ % N] = hash;
        return false;
    }

    void clear() {
        hashes_.fill(0);
        idx_ = 0;
    }
};

// =============================================================================
// Latency Histogram (lock-free, microsecond buckets)
// =============================================================================
class LatencyHistogram {
    // 0-99ms in 1ms buckets, overflow for >99ms
    std::array<std::atomic<uint64_t>, params::adapters::LATENCY_BUCKET_COUNT> buckets_{};
    std::atomic<uint64_t> overflow_{0};
    std::atomic<uint64_t> count_{0};
    std::atomic<uint64_t> sum_us_{0};

public:
    void record(uint64_t latency_us) {
        count_.fetch_add(1, std::memory_order_relaxed);
        sum_us_.fetch_add(latency_us, std::memory_order_relaxed);

        size_t bucket = latency_us / params::timing::US_PER_MS;  // Convert us to ms
        if (bucket < buckets_.size()) {
            buckets_[bucket].fetch_add(1, std::memory_order_relaxed);
        } else {
            overflow_.fetch_add(1, std::memory_order_relaxed);
        }
    }

    // Get percentile in milliseconds (0.0-1.0, e.g., 0.95 for p95)
    uint64_t percentile_ms(double p) const {
        uint64_t total = count_.load(std::memory_order_relaxed);
        if (total == 0) return 0;

        uint64_t target = static_cast<uint64_t>(total * p);
        uint64_t cumulative = 0;

        for (size_t i = 0; i < buckets_.size(); ++i) {
            cumulative += buckets_[i].load(std::memory_order_relaxed);
            if (cumulative >= target) return i;
        }
        return params::adapters::LATENCY_BUCKET_COUNT;  // Overflow bucket
    }

    uint64_t p50_ms() const { return percentile_ms(0.50); }
    uint64_t p95_ms() const { return percentile_ms(0.95); }
    uint64_t p99_ms() const { return percentile_ms(0.99); }

    double avg_us() const {
        uint64_t c = count_.load(std::memory_order_relaxed);
        return c > 0 ? static_cast<double>(sum_us_.load(std::memory_order_relaxed)) / c : 0.0;
    }

    uint64_t count() const { return count_.load(std::memory_order_relaxed); }

    void reset() {
        for (auto& b : buckets_) b.store(0, std::memory_order_relaxed);
        overflow_.store(0, std::memory_order_relaxed);
        count_.store(0, std::memory_order_relaxed);
        sum_us_.store(0, std::memory_order_relaxed);
    }
};

// =============================================================================
// CPU Affinity Helper (Linux only, no-op on macOS)
// =============================================================================
inline bool pin_to_core(int core_id) {
#ifdef __linux__
    cpu_set_t cpuset;
    CPU_ZERO(&cpuset);
    CPU_SET(core_id, &cpuset);
    int rc = pthread_setaffinity_np(pthread_self(), sizeof(cpu_set_t), &cpuset);
    if (rc != 0) {
        log_warn("cpu_affinity", "pin_fail", "core=%d errno=%d", core_id, rc);
        return false;
    }
    log_event("cpu_affinity", "pinned", "core=%d", core_id);
    return true;
#else
    (void)core_id;  // macOS: no pthread_setaffinity_np, use Mach APIs if needed
    return false;
#endif
}

} // namespace adapter
