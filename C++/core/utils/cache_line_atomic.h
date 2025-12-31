#pragma once

#include <atomic>
#include <cstddef>
#include <cstdint>

#ifndef CACHE_LINE_SIZE
  #if defined(__aarch64__) && defined(__APPLE__)
    #define CACHE_LINE_SIZE 128
  #else
    #define CACHE_LINE_SIZE 64
  #endif
#endif

// CacheLineAtomic: Atomic with explicit padding to prevent false sharing.
// alignas() gives alignment, padding ensures we occupy full cache line.
template<typename T>
struct alignas(CACHE_LINE_SIZE) CacheLineAtomic {
    std::atomic<T> value;

private:
    // Padding to ensure struct size >= CACHE_LINE_SIZE
    static constexpr std::size_t kPadSize =
        (sizeof(std::atomic<T>) < CACHE_LINE_SIZE)
            ? (CACHE_LINE_SIZE - sizeof(std::atomic<T>))
            : 0;
    [[maybe_unused]] std::byte pad_[kPadSize];

    // GENERIC STATIC ASSERT - verified for ALL instantiations of T
    static_assert(sizeof(std::atomic<T>) + kPadSize >= CACHE_LINE_SIZE,
                  "CacheLineAtomic padding calculation error");

public:
    CacheLineAtomic() : value{} {}
    explicit CacheLineAtomic(T v) : value{v} {}

    // OPTIMIZED DEFAULTS: Most uses are statistics counters that don't need
    // sequential consistency. Callers requiring stronger ordering should
    // explicitly specify it. Changed from seq_cst (2024-12-31).
    T load(std::memory_order order = std::memory_order_acquire) const noexcept {
        return value.load(order);
    }
    void store(T v, std::memory_order order = std::memory_order_release) noexcept {
        value.store(v, order);
    }
    T fetch_add(T arg, std::memory_order order = std::memory_order_relaxed) noexcept {
        return value.fetch_add(arg, order);
    }
    T fetch_sub(T arg, std::memory_order order = std::memory_order_relaxed) noexcept {
        return value.fetch_sub(arg, order);
    }
    T exchange(T desired, std::memory_order order = std::memory_order_acq_rel) noexcept {
        return value.exchange(desired, order);
    }
    bool compare_exchange_weak(T& expected, T desired,
                                std::memory_order success,
                                std::memory_order failure) noexcept {
        return value.compare_exchange_weak(expected, desired, success, failure);
    }
    bool compare_exchange_strong(T& expected, T desired,
                                  std::memory_order success,
                                  std::memory_order failure) noexcept {
        return value.compare_exchange_strong(expected, desired, success, failure);
    }
};

// Compile-time verification for commonly used types
static_assert(sizeof(CacheLineAtomic<uint64_t>) >= CACHE_LINE_SIZE,
              "CacheLineAtomic<uint64_t> must be at least CACHE_LINE_SIZE");
static_assert(sizeof(CacheLineAtomic<int>) >= CACHE_LINE_SIZE,
              "CacheLineAtomic<int> must be at least CACHE_LINE_SIZE");
static_assert(sizeof(CacheLineAtomic<size_t>) >= CACHE_LINE_SIZE,
              "CacheLineAtomic<size_t> must be at least CACHE_LINE_SIZE");
