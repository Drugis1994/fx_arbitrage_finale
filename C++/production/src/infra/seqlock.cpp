#include "seqlock.h"
#include "core/config/params.h"

void seqlock_write_begin(seqlock_t *lock) {
    // Increment local writer counter and publish odd sequence (write in progress)
    // OPTIMIZATION: Avoid atomic RMW by keeping a writer-owned counter
    lock->write_seq += 2;
    lock->sequence.store(lock->write_seq - 1, std::memory_order_release);
}

void seqlock_write_end(seqlock_t *lock) {
    // Publish even sequence (write complete)
    lock->sequence.store(lock->write_seq, std::memory_order_release);
}

uint64_t seqlock_read_begin(const seqlock_t *lock) {
    // Read sequence with acquire semantics
    // Ensures we see all writes that happened-before this sequence value
    uint64_t seq = lock->sequence.load(std::memory_order_acquire);

    // If odd, spin until even (wait for writer to finish)
    // This is rare - only happens if we catch writer mid-update
    // BOUNDED SPIN: Prevent infinite freeze if writer is stuck/preempted
    constexpr int MAX_SPINS = params::tuning::SEQLOCK_MAX_SPINS;
    int spins = 0;

    while ((seq & 1) && spins < MAX_SPINS) [[unlikely]] {
        // Small pause to reduce contention
        #if defined(__x86_64__) || defined(__i386__)
            __builtin_ia32_pause();
        #elif defined(__aarch64__) || defined(__arm__)
            __asm__ __volatile__("yield" ::: "memory");
        #endif
        ++spins;
        seq = lock->sequence.load(std::memory_order_acquire);
    }

    // Return current seq (may be odd if timeout)
    // Caller's seqlock_read_retry() will detect this and retry
    return seq;
}

bool seqlock_read_retry(const seqlock_t *lock, uint64_t start_seq) {
    // Full memory barrier before reading sequence again
    // Ensures all reads in critical section complete before validation
    std::atomic_thread_fence(std::memory_order_acquire);

    // Check if sequence changed
    uint64_t end_seq = lock->sequence.load(std::memory_order_acquire);

    // Retry if:
    // 1. Sequence changed (writer modified data during our read)
    // 2. Sequence is odd (shouldn't happen since read_begin waits, but defensive)
    return (start_seq != end_seq) || (end_seq & 1);
}

uint64_t seqlock_sequence(const seqlock_t *lock) {
    return lock->sequence.load(std::memory_order_relaxed);
}

bool seqlock_is_writing(const seqlock_t *lock) {
    uint64_t seq = lock->sequence.load(std::memory_order_relaxed);
    return (seq & 1) != 0;
}
