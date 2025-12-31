#pragma once
/**
 * MPSC Ring Buffer (Multi-Producer, Single-Consumer)
 *
 * Lock-free bounded queue for multiple producer threads pushing to a single consumer.
 *
 * Algorithm: Vyukov bounded MPSC queue with per-slot sequence numbers
 * - Producers claim slots via CAS on head counter
 * - Each slot has a sequence number for publish/consume synchronization
 * - Consumer checks sequence == tail+1 to verify data is ready
 *
 * Use Case: order_journal where multiple order executor threads push events
 * to a single journal writer thread.
 *
 * Performance:
 * - Push: ~10-15ns (single CAS, no mutex)
 * - Pop: ~5ns (load + store, no contention)
 * - Replaces mutex-protected SPSC: eliminates 50-100ns mutex overhead
 *
 * Thread Safety:
 * - Multiple producers: thread-safe (CAS-based slot claiming)
 * - Single consumer: NOT thread-safe (single consumer only)
 */

#ifdef __cplusplus
#include <array>
#include <atomic>
#include <cstddef>
#include <cstdint>

// Cache line size for padding
#if defined(__aarch64__) && defined(__APPLE__)
constexpr size_t MPSC_CACHE_LINE = 128;  // Apple Silicon
#else
constexpr size_t MPSC_CACHE_LINE = 64;   // x86_64, other ARM
#endif

/**
 * MPSC Ring Buffer
 *
 * Template Parameters:
 *   T - Element type (must be trivially copyable for lock-free operation)
 *   N - Capacity (must be power of 2 for bitmask optimization)
 */
template <typename T, size_t N>
class mpsc_ring {
    static_assert((N & (N - 1)) == 0, "Capacity must be power of 2");
    static_assert(N >= 4 && N <= 65536, "Capacity should be 4-65536");

    static constexpr size_t MASK = N - 1;

    // Slot with sequence number for publish synchronization
    struct alignas(MPSC_CACHE_LINE) Slot {
        std::atomic<uint64_t> sequence;
        T data;

        Slot() noexcept : sequence(0) {}
    };

public:
    mpsc_ring() noexcept : head_(0), tail_(0) {
        // Initialize sequence numbers: slot[i].sequence = i
        for (size_t i = 0; i < N; ++i) {
            slots_[i].sequence.store(i, std::memory_order_relaxed);
        }
    }

    /**
     * Push element to queue (multi-producer safe)
     *
     * Returns:
     *   true  - Element pushed successfully
     *   false - Queue is full (consumer too slow)
     *
     * Thread Safety: Safe to call from multiple threads concurrently
     */
    [[gnu::always_inline]]
    bool push(const T& value) noexcept {
        // Claim a slot via CAS loop
        uint64_t pos;
        Slot* slot;

        do {
            pos = head_.load(std::memory_order_relaxed);
            slot = &slots_[pos & MASK];

            uint64_t seq = slot->sequence.load(std::memory_order_acquire);

            // Slot is available when sequence == pos (empty, ready for write)
            int64_t diff = static_cast<int64_t>(seq) - static_cast<int64_t>(pos);

            if (diff < 0) {
                // Queue is full: slot not consumed yet
                return false;
            }

            if (diff > 0) {
                // Another producer took this slot, retry with new head
                continue;
            }

            // Try to claim this slot
        } while (!head_.compare_exchange_weak(pos, pos + 1,
                                               std::memory_order_relaxed,
                                               std::memory_order_relaxed));

        // Slot claimed - write data
        slot->data = value;

        // Publish: set sequence = pos + 1 (signals consumer data is ready)
        slot->sequence.store(pos + 1, std::memory_order_release);

        return true;
    }

    /**
     * Pop element from queue (single-consumer only)
     *
     * Returns:
     *   true  - Element popped successfully
     *   false - Queue is empty
     *
     * Thread Safety: NOT safe for concurrent consumers (single consumer only)
     */
    [[gnu::always_inline]]
    bool pop(T& out) noexcept {
        Slot* slot = &slots_[tail_ & MASK];

        uint64_t seq = slot->sequence.load(std::memory_order_acquire);

        // Data is ready when sequence == tail + 1
        int64_t diff = static_cast<int64_t>(seq) - static_cast<int64_t>(tail_ + 1);

        if (diff < 0) {
            // Not ready yet (producer hasn't published)
            return false;
        }

        // Read data
        out = slot->data;

        // Release slot: set sequence = tail + N (ready for producer at wrap-around)
        slot->sequence.store(tail_ + N, std::memory_order_release);

        ++tail_;
        return true;
    }

    /**
     * Check if queue is empty (approximate, may have false negatives)
     */
    [[gnu::always_inline]]
    bool empty() const noexcept {
        size_t pos = tail_;
        const Slot* slot = &slots_[pos & MASK];
        uint64_t seq = slot->sequence.load(std::memory_order_acquire);
        return static_cast<int64_t>(seq) - static_cast<int64_t>(pos + 1) < 0;
    }

    /**
     * Approximate size (may be inaccurate under concurrent access)
     */
    size_t size_approx() const noexcept {
        uint64_t h = head_.load(std::memory_order_relaxed);
        uint64_t t = tail_;
        return static_cast<size_t>(h >= t ? h - t : 0);
    }

    static constexpr size_t capacity() noexcept { return N; }

private:
    // Producer shared: head counter (cache line aligned)
    alignas(MPSC_CACHE_LINE) std::atomic<uint64_t> head_;
    char pad1_[MPSC_CACHE_LINE - sizeof(std::atomic<uint64_t>)];

    // Consumer exclusive: tail counter (cache line aligned, non-atomic for single consumer)
    alignas(MPSC_CACHE_LINE) uint64_t tail_;
    char pad2_[MPSC_CACHE_LINE - sizeof(uint64_t)];

    // Slot array
    std::array<Slot, N> slots_;
};

#endif // __cplusplus
