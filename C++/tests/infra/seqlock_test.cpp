#include "seqlock.h"
#include "common/test_framework.h"
#include <assert.h>
#include <thread>
#include <vector>
#include <atomic>

// Use rdtsc from test_framework.h
#define rdtsc test_rdtsc

// Test 1: Basic write-read cycle
static void test_basic_write_read(void) {
    seqlock_t lock;
    int data = 0;

    // Write
    seqlock_write_begin(&lock);
    data = 42;
    seqlock_write_end(&lock);

    // Read
    uint64_t seq;
    int value;
    do {
        seq = seqlock_read_begin(&lock);
        value = data;
    } while (seqlock_read_retry(&lock, seq));

    assert(value == 42);
    assert(seqlock_sequence(&lock) == 2);  // 0 -> 1 (begin) -> 2 (end)

    TEST_PASS("Basic write-read cycle");
}

// Test 2: Sequence number progression
static void test_sequence_progression(void) {
    seqlock_t lock;

    assert(seqlock_sequence(&lock) == 0);

    // First write
    seqlock_write_begin(&lock);
    assert(seqlock_sequence(&lock) == 1);  // Odd = writing
    assert(seqlock_is_writing(&lock));
    seqlock_write_end(&lock);
    assert(seqlock_sequence(&lock) == 2);  // Even = idle
    assert(!seqlock_is_writing(&lock));

    // Second write
    seqlock_write_begin(&lock);
    assert(seqlock_sequence(&lock) == 3);  // Odd
    seqlock_write_end(&lock);
    assert(seqlock_sequence(&lock) == 4);  // Even

    TEST_PASS("Sequence number progression");
}

// Test 3: Read retry on concurrent write
static void test_read_retry(void) {
    seqlock_t lock;
    int data = 0;

    // Start read
    uint64_t seq = seqlock_read_begin(&lock);
    int value = data;

    // Concurrent write (simulated)
    seqlock_write_begin(&lock);
    data = 123;
    seqlock_write_end(&lock);

    // Read should detect change and retry
    bool should_retry = seqlock_read_retry(&lock, seq);
    assert(should_retry);  // Sequence changed, must retry

    // Retry read
    do {
        seq = seqlock_read_begin(&lock);
        value = data;
    } while (seqlock_read_retry(&lock, seq));

    assert(value == 123);

    TEST_PASS("Read retry on concurrent write");
}

// Test 4: Multiple readers (concurrent reads are safe)
static void test_multiple_readers(void) {
    seqlock_t lock;
    std::atomic<int> data{0};
    std::atomic<int> successful_reads{0};
    std::atomic<int> total_retries{0};

    const int NUM_READERS = 4;
    const int READS_PER_THREAD = 10000;

    // Writer thread
    std::thread writer([&]() {
        for (int i = 0; i < 1000; i++) {
            seqlock_write_begin(&lock);
            data.store(i, std::memory_order_relaxed);
            seqlock_write_end(&lock);
            std::this_thread::yield();
        }
    });

    // Reader threads
    std::vector<std::thread> readers;
    for (int r = 0; r < NUM_READERS; r++) {
        readers.emplace_back([&]() {
            int local_retries = 0;
            for (int i = 0; i < READS_PER_THREAD; i++) {
                uint64_t seq;
                int value;
                int attempts = 0;
                do {
                    seq = seqlock_read_begin(&lock);
                    value = data.load(std::memory_order_relaxed);
                    attempts++;
                } while (seqlock_read_retry(&lock, seq));

                local_retries += (attempts - 1);
                successful_reads.fetch_add(1, std::memory_order_relaxed);
            }
            total_retries.fetch_add(local_retries, std::memory_order_relaxed);
        });
    }

    writer.join();
    for (auto &t : readers) {
        t.join();
    }

    assert(successful_reads.load() == NUM_READERS * READS_PER_THREAD);

    TEST_INFO("Successful reads: %d", successful_reads.load());
    TEST_INFO("Total retries: %d (%.2f%% retry rate)",
              total_retries.load(),
              100.0 * total_retries.load() / successful_reads.load());

    TEST_PASS("Multiple readers (concurrent)");
}

// Test 5: Data consistency (no torn reads)
static void test_data_consistency(void) {
    seqlock_t lock;

    // Two values that should always be consistent (value2 = value1 * 2)
    std::atomic<int> value1{0};
    std::atomic<int> value2{0};

    std::atomic<bool> stop{false};
    std::atomic<int> inconsistent_reads{0};

    // Writer thread
    std::thread writer([&]() {
        for (int i = 0; i < 100000; i++) {
            seqlock_write_begin(&lock);
            value1.store(i, std::memory_order_relaxed);
            value2.store(i * 2, std::memory_order_relaxed);
            seqlock_write_end(&lock);

            if (i % 10000 == 0) {
                std::this_thread::yield();
            }
        }
        stop.store(true, std::memory_order_release);
    });

    // Reader thread (verify consistency)
    std::thread reader([&]() {
        while (!stop.load(std::memory_order_acquire)) {
            uint64_t seq;
            int v1, v2;
            do {
                seq = seqlock_read_begin(&lock);
                v1 = value1.load(std::memory_order_relaxed);
                v2 = value2.load(std::memory_order_relaxed);
            } while (seqlock_read_retry(&lock, seq));

            // Check consistency
            if (v2 != v1 * 2) {
                inconsistent_reads.fetch_add(1, std::memory_order_relaxed);
            }
        }
    });

    writer.join();
    reader.join();

    assert(inconsistent_reads.load() == 0);

    TEST_PASS("Data consistency (no torn reads)");
}

// Test 6: Performance benchmark
static void test_performance(void) {
    seqlock_t lock;
    int data = 0;

    const int iterations = 100000;

    // Warmup
    for (int i = 0; i < 100; i++) {
        seqlock_write_begin(&lock);
        data = i;
        seqlock_write_end(&lock);

        uint64_t seq;
        int value;
        do {
            seq = seqlock_read_begin(&lock);
            value = data;
        } while (seqlock_read_retry(&lock, seq));
    }

    // Benchmark write
    uint64_t start = rdtsc();
    for (int i = 0; i < iterations; i++) {
        seqlock_write_begin(&lock);
        data = i;
        seqlock_write_end(&lock);
    }
    uint64_t end = rdtsc();

    uint64_t cycles_per_write = (end - start) / iterations;

    TEST_INFO("Write latency: ~%llu cycles (~%.1f ns @ 3GHz)",
              (unsigned long long)cycles_per_write,
              cycles_per_write / 3.0);

    // Benchmark read (no contention)
    start = rdtsc();
    for (int i = 0; i < iterations; i++) {
        uint64_t seq;
        int value;
        do {
            seq = seqlock_read_begin(&lock);
            value = data;
        } while (seqlock_read_retry(&lock, seq));
    }
    end = rdtsc();

    uint64_t cycles_per_read = (end - start) / iterations;

    TEST_INFO("Read latency: ~%llu cycles (~%.1f ns @ 3GHz)",
              (unsigned long long)cycles_per_read,
              cycles_per_read / 3.0);

    if (cycles_per_read < 50 && cycles_per_write < 50) {
        TEST_INFO("Performance: EXCELLENT (<15ns target met)");
    } else if (cycles_per_read < 100 && cycles_per_write < 100) {
        TEST_INFO("Performance: GOOD (<30ns)");
    } else {
        TEST_INFO("Performance: ACCEPTABLE");
    }

    TEST_PASS("Performance benchmark");
}

// Test 7: Read-heavy workload (realistic scenario)
static void test_read_heavy_workload(void) {
    seqlock_t lock;
    std::atomic<int> data{0};
    std::atomic<int> total_reads{0};

    const int NUM_READERS = 8;
    const int READS_PER_READER = 100000;

    // Single writer (low frequency)
    std::thread writer([&]() {
        for (int i = 0; i < 1000; i++) {
            seqlock_write_begin(&lock);
            data.store(i, std::memory_order_relaxed);
            seqlock_write_end(&lock);
            std::this_thread::sleep_for(std::chrono::microseconds(10));
        }
    });

    // Multiple readers (high frequency)
    std::vector<std::thread> readers;
    for (int r = 0; r < NUM_READERS; r++) {
        readers.emplace_back([&]() {
            for (int i = 0; i < READS_PER_READER; i++) {
                uint64_t seq;
                int value;
                do {
                    seq = seqlock_read_begin(&lock);
                    value = data.load(std::memory_order_relaxed);
                } while (seqlock_read_retry(&lock, seq));

                total_reads.fetch_add(1, std::memory_order_relaxed);
            }
        });
    }

    writer.join();
    for (auto &t : readers) {
        t.join();
    }

    assert(total_reads.load() == NUM_READERS * READS_PER_READER);

    TEST_INFO("Total reads: %d", total_reads.load());

    TEST_PASS("Read-heavy workload");
}

int main(void) {
    printf("\n");
    printf("========================================\n");
    printf("  Seqlock Unit Tests\n");
    printf("========================================\n\n");

    test_basic_write_read();
    test_sequence_progression();
    test_read_retry();
    test_multiple_readers();
    test_data_consistency();
    test_read_heavy_workload();
    test_performance();

    printf("\n");
    printf(COLOR_GREEN "All tests passed!" COLOR_RESET "\n\n");

    return 0;
}
