#pragma once

#ifdef __cplusplus
#include <array>
#include <atomic>
#include <cstddef>

// Cache line size for padding
// Apple M1/M2/M3 (ARM64) uses 128-byte cache lines
// x86_64 and older ARM use 64-byte cache lines
#if defined(__aarch64__) && defined(__APPLE__)
constexpr size_t CACHE_LINE_SIZE = 128;  // Apple Silicon
#else
constexpr size_t CACHE_LINE_SIZE = 64;   // x86_64, other ARM
#endif

// Compile-time check that N is power of 2 (enables fast bitmask modulo)
template <size_t N>
struct is_power_of_2 {
    static constexpr bool value = (N > 0) && ((N & (N - 1)) == 0);
};

// C++23 SPSC ringbuffer (single-producer, single-consumer)
// Capacity is N, usable slots are N-1.
// Optimizations:
//   #21: Cache line padding between head_ and tail_ prevents false sharing
//   #22: Power-of-2 bitmask (h & (N-1)) instead of modulo (h % N)
template <typename T, size_t N>
class spsc_ring
{
    static_assert(is_power_of_2<N>::value, "Ring buffer capacity must be a power of 2 for bitmask optimization");
    static constexpr size_t MASK = N - 1;  // Optimization #22: bitmask for fast modulo

public:
    spsc_ring() : head_(0), tail_(0) {}

    [[gnu::always_inline]]
    bool push(const T &v)
    {
        size_t h = head_.load(std::memory_order_relaxed);
        size_t n = (h + 1) & MASK;  // Optimization #22: bitmask instead of modulo
        size_t t = tail_.load(std::memory_order_acquire);
        if (n == t) [[unlikely]]
            return false;
        buffer_[h] = v;
        head_.store(n, std::memory_order_release);
        return true;
    }

    [[gnu::always_inline]]
    bool pop(T &out)
    {
        size_t t = tail_.load(std::memory_order_relaxed);
        size_t h = head_.load(std::memory_order_acquire);
        if (t == h) [[unlikely]]
            return false;
        out = buffer_[t];
        tail_.store((t + 1) & MASK, std::memory_order_release);  // Optimization #22
        return true;
    }

    size_t head() const { return head_.load(std::memory_order_acquire); }
    size_t tail() const { return tail_.load(std::memory_order_acquire); }
    static constexpr size_t capacity() { return N; }

private:
    std::array<T, N> buffer_{};

    // Optimization #21: Cache line padding prevents false sharing between producer (head) and consumer (tail)
    alignas(CACHE_LINE_SIZE) std::atomic<size_t> head_;
    char pad_[CACHE_LINE_SIZE - sizeof(std::atomic<size_t>)];  // Pad to fill cache line
    alignas(CACHE_LINE_SIZE) std::atomic<size_t> tail_;
};
#endif // __cplusplus