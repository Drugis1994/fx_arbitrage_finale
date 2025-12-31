// slot_orderbook_bench.cpp - A/B Benchmark: SlotOrderBook vs flat_map
//
// Compares performance of:
// - SlotOrderBook (pre-allocated, tick-based, linear scan)
// - flat_map (boost::container::flat_map)
//
// Usage: ./slot_orderbook_bench

#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <random>
#include <vector>

// Include both backends directly (not via hft_orderbook.h)
#include "adapters/common/orderbook/slot_orderbook.h"
#include "adapters/common/ticks/tick_convert.h"
#include "adapters/common/orderbook/flat_orderbook.h"

using Clock = std::chrono::high_resolution_clock;

// =============================================================================
// Benchmark Parameters
// =============================================================================
constexpr size_t WARMUP_ITERS = 10000;
constexpr size_t BENCH_ITERS = 1000000;
constexpr size_t MAX_LEVELS = 50;

// Generate realistic order book updates
struct Update {
    int64_t tick;
    double price;
    double qty;
    bool is_bid;
};

std::vector<Update> generate_updates(size_t count, std::mt19937& rng) {
    std::vector<Update> updates;
    updates.reserve(count);

    std::uniform_int_distribution<int64_t> tick_dist(4990000, 5010000);  // Around 50000.00
    std::uniform_real_distribution<double> qty_dist(0.0, 2.0);  // 0 = remove
    std::uniform_int_distribution<int> side_dist(0, 1);

    for (size_t i = 0; i < count; ++i) {
        Update u;
        u.tick = tick_dist(rng);
        u.price = u.tick * 0.01;  // tick_size = 0.01
        u.qty = qty_dist(rng);
        u.is_bid = side_dist(rng) == 0;
        updates.push_back(u);
    }
    return updates;
}

// =============================================================================
// Benchmark: SlotOrderBook
// =============================================================================
double bench_slot_orderbook(const std::vector<Update>& updates) {
    slot_book::SlotOrderBook<MAX_LEVELS> bids{true};
    slot_book::SlotOrderBook<MAX_LEVELS> asks{false};

    // Warmup
    for (size_t i = 0; i < WARMUP_ITERS && i < updates.size(); ++i) {
        const auto& u = updates[i];
        if (u.is_bid) bids.set_level(u.tick, u.qty);
        else asks.set_level(u.tick, u.qty);
    }
    bids.clear();
    asks.clear();

    // Benchmark
    auto start = Clock::now();
    for (size_t i = 0; i < BENCH_ITERS && i < updates.size(); ++i) {
        const auto& u = updates[i];
        if (u.is_bid) bids.set_level(u.tick, u.qty);
        else asks.set_level(u.tick, u.qty);
    }
    auto end = Clock::now();

    size_t iters = std::min(BENCH_ITERS, updates.size());
    double ns_per_op = std::chrono::duration<double, std::nano>(end - start).count() / iters;

    // Prevent optimization
    volatile double v = bids.best() ? bids.best()->qty : 0.0;
    (void)v;

    return ns_per_op;
}

// =============================================================================
// Benchmark: flat_map
// =============================================================================
double bench_flat_map(const std::vector<Update>& updates) {
    flat_book::bids_t bids;
    flat_book::asks_t asks;
    flat_book::reserve_levels(bids, asks, MAX_LEVELS);

    // Warmup
    for (size_t i = 0; i < WARMUP_ITERS && i < updates.size(); ++i) {
        const auto& u = updates[i];
        if (u.is_bid) {
            if (u.qty > 0.0) bids[u.price] = u.qty;
            else bids.erase(u.price);
        } else {
            if (u.qty > 0.0) asks[u.price] = u.qty;
            else asks.erase(u.price);
        }
    }
    bids.clear();
    asks.clear();

    // Benchmark
    auto start = Clock::now();
    for (size_t i = 0; i < BENCH_ITERS && i < updates.size(); ++i) {
        const auto& u = updates[i];
        if (u.is_bid) {
            if (u.qty > 0.0) bids[u.price] = u.qty;
            else bids.erase(u.price);
        } else {
            if (u.qty > 0.0) asks[u.price] = u.qty;
            else asks.erase(u.price);
        }
    }
    auto end = Clock::now();

    size_t iters = std::min(BENCH_ITERS, updates.size());
    double ns_per_op = std::chrono::duration<double, std::nano>(end - start).count() / iters;

    // Prevent optimization
    volatile double v = bids.empty() ? 0.0 : bids.rbegin()->second;
    (void)v;

    return ns_per_op;
}

// =============================================================================
// Benchmark: Best price access
// =============================================================================
double bench_slot_best_access(size_t iters) {
    slot_book::SlotOrderBook<MAX_LEVELS> bids{true};

    // Fill with some levels
    for (int64_t i = 0; i < 50; ++i) {
        bids.set_level(5000000 + i, 1.0);
    }

    auto start = Clock::now();
    volatile double sum = 0.0;
    for (size_t i = 0; i < iters; ++i) {
        const auto* best = bids.best();
        if (best) sum += best->qty;
    }
    auto end = Clock::now();

    return std::chrono::duration<double, std::nano>(end - start).count() / iters;
}

double bench_flat_best_access(size_t iters) {
    flat_book::bids_t bids;
    flat_book::asks_t asks_unused;
    flat_book::reserve_levels(bids, asks_unused, MAX_LEVELS);

    // Fill with some levels
    for (int i = 0; i < 50; ++i) {
        bids[50000.0 + i * 0.01] = 1.0;
    }

    auto start = Clock::now();
    volatile double sum = 0.0;
    for (size_t i = 0; i < iters; ++i) {
        if (!bids.empty()) sum += bids.rbegin()->second;
    }
    auto end = Clock::now();

    return std::chrono::duration<double, std::nano>(end - start).count() / iters;
}

// =============================================================================
// Main
// =============================================================================
int main() {
    printf("╔══════════════════════════════════════════════════════════════════╗\n");
    printf("║       SlotOrderBook vs flat_map Benchmark (N=%zu)              ║\n", MAX_LEVELS);
    printf("╠══════════════════════════════════════════════════════════════════╣\n");

    std::mt19937 rng(42);  // Fixed seed for reproducibility
    auto updates = generate_updates(BENCH_ITERS + WARMUP_ITERS, rng);

    printf("║  Updates generated: %zu                                       ║\n", updates.size());
    printf("╠══════════════════════════════════════════════════════════════════╣\n");

    // Run benchmarks multiple times
    constexpr int RUNS = 5;
    double slot_total = 0, flat_total = 0;
    double slot_best_total = 0, flat_best_total = 0;

    for (int run = 0; run < RUNS; ++run) {
        double slot_ns = bench_slot_orderbook(updates);
        double flat_ns = bench_flat_map(updates);
        slot_total += slot_ns;
        flat_total += flat_ns;

        double slot_best = bench_slot_best_access(1000000);
        double flat_best = bench_flat_best_access(1000000);
        slot_best_total += slot_best;
        flat_best_total += flat_best;

        printf("║  Run %d: SlotBook=%.1fns  flat_map=%.1fns  (%.2fx)          ║\n",
               run + 1, slot_ns, flat_ns, flat_ns / slot_ns);
    }

    printf("╠══════════════════════════════════════════════════════════════════╣\n");

    double slot_avg = slot_total / RUNS;
    double flat_avg = flat_total / RUNS;
    double slot_best_avg = slot_best_total / RUNS;
    double flat_best_avg = flat_best_total / RUNS;

    printf("║  AVERAGE set_level():                                            ║\n");
    printf("║    SlotOrderBook:  %6.1f ns/op                                  ║\n", slot_avg);
    printf("║    flat_map:       %6.1f ns/op                                  ║\n", flat_avg);
    printf("║    Speedup:        %5.2fx                                        ║\n", flat_avg / slot_avg);
    printf("╠══════════════════════════════════════════════════════════════════╣\n");
    printf("║  AVERAGE best() access:                                          ║\n");
    printf("║    SlotOrderBook:  %6.2f ns/op                                  ║\n", slot_best_avg);
    printf("║    flat_map:       %6.2f ns/op                                  ║\n", flat_best_avg);
    printf("║    Speedup:        %5.2fx                                        ║\n", flat_best_avg / slot_best_avg);
    printf("╚══════════════════════════════════════════════════════════════════╝\n");

    return 0;
}
