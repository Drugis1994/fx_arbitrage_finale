// slot_orderbook_test.cpp - Unit tests for SlotOrderBook
//
// Tests all invariants:
// 1. count_ <= MAX_LEVELS
// 2. free_count_ + count_ == MAX_LEVELS
// 3. sorted_[0..count_) contains unique indices in [0, MAX_LEVELS)
// 4. free_list_[0..free_count_) contains the rest
// 5. sorted_ is correctly sorted

#include <cassert>
#include <cstdio>
#include <cstdlib>
#include <random>

#include "adapters/common/orderbook/slot_orderbook.h"
#include "adapters/common/ticks/tick_convert.h"
#include "adapters/common/ticks/tick_sizes.h"
#include "adapters/common/ticks/tick_table.h"

// =============================================================================
// Test Helpers
// =============================================================================
#define TEST_ASSERT(cond, msg) do { \
    if (!(cond)) { \
        printf("FAIL: %s at %s:%d\n", msg, __FILE__, __LINE__); \
        exit(1); \
    } \
} while(0)

#define TEST_PASS(name) printf("  ✓ %s\n", name)

template<size_t N>
void verify_invariants(const slot_book::SlotOrderBook<N>& book, bool descending) {
    // We can't directly access private members, but we can verify behavior
    // Test that size() is consistent
    TEST_ASSERT(book.size() <= N, "size <= MAX_LEVELS");

    // Verify sorted order via iteration
    int64_t prev_tick = 0;
    bool first = true;
    book.for_each([&](int64_t tick, double qty) {
        TEST_ASSERT(qty > 0.0, "all levels have positive qty");
        if (!first) {
            if (descending) {
                TEST_ASSERT(tick < prev_tick, "bids sorted descending");
            } else {
                TEST_ASSERT(tick > prev_tick, "asks sorted ascending");
            }
        }
        prev_tick = tick;
        first = false;
    });
}

// =============================================================================
// Tests
// =============================================================================

void test_basic_insert_update() {
    slot_book::SlotOrderBook<50> bids{true};  // descending

    // Insert
    bids.set_level(10000, 1.0);
    TEST_ASSERT(bids.size() == 1, "size after insert");
    TEST_ASSERT(bids.best()->tick == 10000, "best tick");
    TEST_ASSERT(bids.best()->qty == 1.0, "best qty");

    // Update
    bids.set_level(10000, 2.0);
    TEST_ASSERT(bids.size() == 1, "size after update");
    TEST_ASSERT(bids.best()->qty == 2.0, "updated qty");

    // Insert more
    bids.set_level(10001, 0.5);  // Higher = better for bids
    TEST_ASSERT(bids.size() == 2, "size after second insert");
    TEST_ASSERT(bids.best()->tick == 10001, "best is highest");

    verify_invariants(bids, true);
    TEST_PASS("basic_insert_update");
}

void test_remove() {
    slot_book::SlotOrderBook<50> asks{false};  // ascending

    asks.set_level(10000, 1.0);
    asks.set_level(10001, 1.0);
    asks.set_level(10002, 1.0);
    TEST_ASSERT(asks.size() == 3, "size before remove");
    TEST_ASSERT(asks.best()->tick == 10000, "best is lowest");

    // Remove by setting qty=0
    asks.set_level(10000, 0.0);
    TEST_ASSERT(asks.size() == 2, "size after remove");
    TEST_ASSERT(asks.best()->tick == 10001, "new best");

    // Remove middle
    asks.set_level(10002, 0.0);
    TEST_ASSERT(asks.size() == 1, "size after second remove");
    TEST_ASSERT(asks.best()->tick == 10001, "remaining");

    verify_invariants(asks, false);
    TEST_PASS("remove");
}

void test_clear_idempotent() {
    slot_book::SlotOrderBook<50> bids{true};

    // Fill
    for (int64_t i = 0; i < 30; ++i) {
        bids.set_level(10000 + i, 1.0);
    }
    TEST_ASSERT(bids.size() == 30, "size before clear");

    // Clear 3x
    bids.clear();
    TEST_ASSERT(bids.size() == 0, "size after clear 1");
    TEST_ASSERT(bids.empty(), "empty after clear 1");

    bids.clear();
    TEST_ASSERT(bids.size() == 0, "size after clear 2");

    bids.clear();
    TEST_ASSERT(bids.size() == 0, "size after clear 3");

    // Should be able to insert again
    bids.set_level(10000, 1.0);
    TEST_ASSERT(bids.size() == 1, "size after re-insert");

    verify_invariants(bids, true);
    TEST_PASS("clear_idempotent");
}

void test_full_book_eviction() {
    slot_book::SlotOrderBook<10> bids{true};  // Small for testing

    // Fill completely
    for (int64_t i = 0; i < 10; ++i) {
        bids.set_level(10000 + i, 1.0);
    }
    TEST_ASSERT(bids.size() == 10, "size at capacity");
    TEST_ASSERT(bids.best()->tick == 10009, "best is highest");

    // Insert better level - should evict worst
    bids.set_level(10010, 2.0);
    TEST_ASSERT(bids.size() == 10, "size still at capacity");
    TEST_ASSERT(bids.best()->tick == 10010, "new best");

    // Verify worst was evicted (10000)
    const auto* worst = bids.level(9);
    TEST_ASSERT(worst != nullptr, "worst exists");
    TEST_ASSERT(worst->tick == 10001, "worst is now 10001");

    verify_invariants(bids, true);
    TEST_PASS("full_book_eviction");
}

void test_tick_conversion_bids() {
    // Test bid_to_tick (floor behavior)
    TEST_ASSERT(tick::bid_to_tick(50000.00, 100.0) == 5000000, "exact tick");
    TEST_ASSERT(tick::bid_to_tick(50000.01, 100.0) == 5000001, "one tick up");
    TEST_ASSERT(tick::bid_to_tick(50000.009, 100.0) == 5000000, "just under - floor");
    TEST_ASSERT(tick::bid_to_tick(50000.011, 100.0) == 5000001, "just over - floor");

    TEST_PASS("tick_conversion_bids");
}

void test_tick_conversion_asks() {
    // Test ask_to_tick (ceil behavior)
    TEST_ASSERT(tick::ask_to_tick(50000.00, 100.0) == 5000000, "exact tick");
    TEST_ASSERT(tick::ask_to_tick(50000.01, 100.0) == 5000001, "one tick up");
    TEST_ASSERT(tick::ask_to_tick(50000.001, 100.0) == 5000001, "just over - ceil");

    TEST_PASS("tick_conversion_asks");
}

void test_tick_sizes_fail_closed() {
    // Initialize TickTable with test data
    auto& table = tick_table::TickTable::instance();
    table.set_info(1, "BTCUSDT", 0.01, 0.00001);  // venue_id=1 (Binance)
    table.set_initialized();

    // Known symbols (must use venue-aware lookup)
    tick::TickInfo btc = tick::get_info(1, "BTCUSDT");
    TEST_ASSERT(btc.supported, "BTCUSDT supported");
    TEST_ASSERT(btc.tick_size == 0.01, "BTCUSDT tick_size");

    // Unknown symbol - must fail closed
    tick::TickInfo unknown = tick::get_info(1, "UNKNOWNSYM123");
    TEST_ASSERT(!unknown.supported, "unknown not supported");
    TEST_ASSERT(unknown.tick_size == 0.0, "unknown tick_size is 0");

    TEST_PASS("tick_sizes_fail_closed");
}

void test_level_access() {
    slot_book::SlotOrderBook<50> asks{false};

    asks.set_level(10000, 1.0);
    asks.set_level(10001, 2.0);
    asks.set_level(10002, 3.0);

    // Access by index
    TEST_ASSERT(asks.level(0)->tick == 10000, "level 0");
    TEST_ASSERT(asks.level(1)->tick == 10001, "level 1");
    TEST_ASSERT(asks.level(2)->tick == 10002, "level 2");
    TEST_ASSERT(asks.level(3) == nullptr, "level 3 out of bounds");
    TEST_ASSERT(asks.level(100) == nullptr, "level 100 out of bounds");

    TEST_PASS("level_access");
}

void test_for_each_n() {
    slot_book::SlotOrderBook<50> bids{true};

    for (int64_t i = 0; i < 20; ++i) {
        bids.set_level(10000 + i, static_cast<double>(i + 1));
    }

    // Iterate top 5
    int count = 0;
    bids.for_each_n(5, [&](int64_t tick, double qty) {
        count++;
        (void)tick;
        (void)qty;
    });
    TEST_ASSERT(count == 5, "for_each_n limited to 5");

    // Iterate all
    count = 0;
    bids.for_each([&](int64_t tick, double qty) {
        count++;
        (void)tick;
        (void)qty;
    });
    TEST_ASSERT(count == 20, "for_each iterates all");

    TEST_PASS("for_each_n");
}

void test_stress_random() {
    std::mt19937 rng(12345);
    std::uniform_int_distribution<int64_t> tick_dist(1000, 2000);
    std::uniform_real_distribution<double> qty_dist(0.0, 1.0);

    slot_book::SlotOrderBook<50> bids{true};
    slot_book::SlotOrderBook<50> asks{false};

    // Random operations
    for (int i = 0; i < 10000; ++i) {
        int64_t tick = tick_dist(rng);
        double qty = qty_dist(rng);

        bids.set_level(tick, qty);
        asks.set_level(tick + 100, qty);

        // Periodic clear
        if (i % 1000 == 999) {
            bids.clear();
            asks.clear();
        }
    }

    verify_invariants(bids, true);
    verify_invariants(asks, false);
    TEST_PASS("stress_random");
}

#ifndef NDEBUG
void test_debug_invariants() {
    slot_book::SlotOrderBook<50> bids{true};

    for (int64_t i = 0; i < 30; ++i) {
        bids.set_level(10000 + i, 1.0);
    }

    TEST_ASSERT(bids.check_invariants(), "invariants hold");

    // Remove some
    bids.set_level(10015, 0.0);
    bids.set_level(10010, 0.0);
    TEST_ASSERT(bids.check_invariants(), "invariants hold after remove");

    bids.clear();
    TEST_ASSERT(bids.check_invariants(), "invariants hold after clear");

    TEST_PASS("debug_invariants");
}
#endif

// =============================================================================
// Main
// =============================================================================
int main() {
    printf("\n╔══════════════════════════════════════════════════════════════════╗\n");
    printf("║           SlotOrderBook Unit Tests                               ║\n");
    printf("╠══════════════════════════════════════════════════════════════════╣\n");

    test_basic_insert_update();
    test_remove();
    test_clear_idempotent();
    test_full_book_eviction();
    test_tick_conversion_bids();
    test_tick_conversion_asks();
    test_tick_sizes_fail_closed();
    test_level_access();
    test_for_each_n();
    test_stress_random();

#ifndef NDEBUG
    test_debug_invariants();
#endif

    printf("╠══════════════════════════════════════════════════════════════════╣\n");
    printf("║  All tests passed!                                               ║\n");
    printf("╚══════════════════════════════════════════════════════════════════╝\n");

    return 0;
}
