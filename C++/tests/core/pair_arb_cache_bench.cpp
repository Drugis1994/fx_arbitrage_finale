// pair_arb_cache_bench.cpp - Benchmark for tick-triggered pair arb cache
//
// Measures latency of pair_arb_cache_on_tick() hot path.
// Target: ~6-10ns per tick overhead

#include "pair_arb/pair_strategy.h"
#include "core/utils/timer.h"
#include <cstdio>
#include <cstdlib>
#include <random>

// Global cache for benchmarking
static PairArbCache g_cache;

// Callback for signals (counts only, no I/O in hot path)
static std::atomic<uint64_t> g_callback_count{0};
static void signal_callback(const PairArbSignal* sig, void* /*user*/) {
    (void)sig;
    g_callback_count.fetch_add(1, std::memory_order_relaxed);
}

// Warm up CPU and cache
static void warmup(int iterations) {
    std::mt19937 rng(42);
    std::uniform_int_distribution<int> pair_dist(0, 9);   // 10 pairs
    std::uniform_int_distribution<int> venue_dist(0, 3);  // 4 venues (production config)
    std::uniform_real_distribution<double> price_dist(30000.0, 40000.0);

    for (int i = 0; i < iterations; ++i) {
        int pair_id = pair_dist(rng);
        int venue_id = venue_dist(rng);
        double mid = price_dist(rng);
        double spread = mid * 0.0001;  // 1 bps spread
        pair_arb_cache_on_tick(&g_cache, pair_id, pair_id + 10, venue_id,
                                mid - spread, mid + spread, timer::mono_ns());
    }
}

// Benchmark: no-match path (pair not tracked)
static void bench_no_match(int iterations) {
    uint64_t start = timer::mono_ns();

    for (int i = 0; i < iterations; ++i) {
        // Use indices that aren't tracked (pair_lookup returns -1)
        pair_arb_cache_on_tick(&g_cache, 50, 51, 0,
                                35000.0, 35001.0, timer::mono_ns());
    }

    uint64_t elapsed = timer::mono_ns() - start;
    double ns_per_tick = static_cast<double>(elapsed) / iterations;
    printf("  no_match path: %.2f ns/tick (%d iterations)\n", ns_per_tick, iterations);
}

// Benchmark: tracked pair, same venue (no opportunity)
static void bench_same_venue(int iterations) {
    uint64_t start = timer::mono_ns();

    for (int i = 0; i < iterations; ++i) {
        // All ticks from venue 0, so highest_bid_venue == lowest_ask_venue
        pair_arb_cache_on_tick(&g_cache, 0, 10, 0,
                                35000.0, 35001.0, timer::mono_ns());
    }

    uint64_t elapsed = timer::mono_ns() - start;
    double ns_per_tick = static_cast<double>(elapsed) / iterations;
    printf("  same_venue path: %.2f ns/tick (%d iterations)\n", ns_per_tick, iterations);
}

// Benchmark: tracked pair, different venues, no opportunity (bid < ask)
static void bench_no_opportunity(int iterations) {
    // Setup: venue 0 has best bid, venue 1 has best ask, but bid < ask
    pair_arb_cache_on_tick(&g_cache, 0, 10, 0,
                            35000.0, 35002.0, timer::mono_ns());  // bid=35000
    pair_arb_cache_on_tick(&g_cache, 0, 10, 1,
                            34999.0, 35001.0, timer::mono_ns());  // ask=35001

    uint64_t start = timer::mono_ns();

    for (int i = 0; i < iterations; ++i) {
        // Alternate venues to ensure different best_bid and best_ask venues
        int venue = i & 1;
        double bid = venue ? 34999.0 : 35000.0;
        double ask = venue ? 35001.0 : 35002.0;
        pair_arb_cache_on_tick(&g_cache, 0, 10, venue,
                                bid, ask, timer::mono_ns());
    }

    uint64_t elapsed = timer::mono_ns() - start;
    double ns_per_tick = static_cast<double>(elapsed) / iterations;
    printf("  no_opportunity path: %.2f ns/tick (%d iterations)\n", ns_per_tick, iterations);
}

// Benchmark: opportunity detected (bid > ask across venues)
static void bench_opportunity(int iterations) {
    // Reset callback counter
    g_callback_count.store(0, std::memory_order_relaxed);

    // Setup: create opportunity where venue 0 bid > venue 1 ask
    pair_arb_cache_on_tick(&g_cache, 1, 11, 0,
                            35100.0, 35200.0, timer::mono_ns());  // bid=35100
    pair_arb_cache_on_tick(&g_cache, 1, 11, 1,
                            35000.0, 35050.0, timer::mono_ns());  // ask=35050

    uint64_t start = timer::mono_ns();

    for (int i = 0; i < iterations; ++i) {
        // Alternate between venues, maintaining the opportunity
        int venue = i & 1;
        double bid = venue ? 35000.0 : 35100.0;
        double ask = venue ? 35050.0 : 35200.0;
        pair_arb_cache_on_tick(&g_cache, 1, 11, venue,
                                bid, ask, timer::mono_ns());
    }

    uint64_t elapsed = timer::mono_ns() - start;
    double ns_per_tick = static_cast<double>(elapsed) / iterations;
    uint64_t signals = g_callback_count.load(std::memory_order_relaxed);
    printf("  opportunity path: %.2f ns/tick (%d iterations, %llu signals)\n",
           ns_per_tick, iterations, (unsigned long long)signals);
}

// Benchmark: realistic mixed workload
static void bench_mixed(int iterations) {
    std::mt19937 rng(42);
    std::uniform_int_distribution<int> pair_dist(0, 63);   // Any pair index
    std::uniform_int_distribution<int> tracked_dist(0, 9);  // Tracked pairs
    std::uniform_int_distribution<int> venue_dist(0, 3);   // 4 venues (production config)
    std::uniform_real_distribution<double> price_dist(30000.0, 40000.0);
    std::uniform_real_distribution<double> spread_dist(0.0001, 0.001);

    // 80% untracked, 20% tracked
    std::uniform_int_distribution<int> track_roll(0, 4);

    g_callback_count.store(0, std::memory_order_relaxed);
    uint64_t start = timer::mono_ns();

    for (int i = 0; i < iterations; ++i) {
        int i0, j0;
        if (track_roll(rng) == 0) {
            // Tracked pair (20%)
            i0 = tracked_dist(rng);
            j0 = i0 + 10;
        } else {
            // Untracked pair (80%)
            i0 = pair_dist(rng);
            j0 = (i0 + 20) % 64;  // Likely not tracked
        }
        int venue = venue_dist(rng);
        double mid = price_dist(rng);
        double spread = mid * spread_dist(rng);
        pair_arb_cache_on_tick(&g_cache, i0, j0, venue,
                                mid - spread/2, mid + spread/2, timer::mono_ns());
    }

    uint64_t elapsed = timer::mono_ns() - start;
    double ns_per_tick = static_cast<double>(elapsed) / iterations;
    uint64_t signals = g_callback_count.load(std::memory_order_relaxed);
    printf("  mixed workload: %.2f ns/tick (%d iterations, %llu signals)\n",
           ns_per_tick, iterations, (unsigned long long)signals);
}

int main() {
    printf("=== PairArbCache Benchmark ===\n\n");

    // Initialize cache
    pair_arb_cache_init(&g_cache);
    pair_arb_cache_configure(&g_cache, 5.0, 100.0, 200.0);  // 5 bps min, 100ms max age

    // Register 10 pairs (using i0=0-9, j0=10-19)
    for (int i = 0; i < 10; ++i) {
        char pair_str[32];
        snprintf(pair_str, sizeof(pair_str), "PAIR%d/QUOTE%d", i, i + 10);
        pair_arb_cache_add_pair(&g_cache, i, i + 10, pair_str);
    }

    // Register 4 venues (production config - triggers unrolled hot path)
    pair_arb_cache_add_venue(&g_cache, 0, 10.0);   // Binance: 10 bps
    pair_arb_cache_add_venue(&g_cache, 1, 15.0);   // Kraken: 15 bps
    pair_arb_cache_add_venue(&g_cache, 2, 8.0);    // Coinbase: 8 bps
    pair_arb_cache_add_venue(&g_cache, 3, 12.0);   // Bybit: 12 bps

    // Set callback
    pair_arb_cache_set_callback(&g_cache, signal_callback, nullptr);

    // Seal cache
    pair_arb_cache_seal(&g_cache);

    printf("Configuration:\n");
    printf("  pairs: %d\n", pair_arb_cache_n_pairs(&g_cache));
    printf("  venues: %d\n", pair_arb_cache_n_venues(&g_cache));
    printf("  min_spread_bps: %.1f\n", g_cache.min_spread_bps);
    printf("\n");

    // Warmup
    printf("Warming up...\n");
    warmup(100000);
    printf("\n");

    // Run benchmarks
    const int ITERATIONS = 1000000;
    printf("Benchmark results (target: ~6-10ns/tick):\n");
    bench_no_match(ITERATIONS);
    bench_same_venue(ITERATIONS);
    bench_no_opportunity(ITERATIONS);
    bench_opportunity(ITERATIONS);
    bench_mixed(ITERATIONS);

    printf("\nStatistics:\n");
    printf("  ticks_processed: %llu\n",
           (unsigned long long)pair_arb_cache_ticks_processed(&g_cache));
    printf("  ticks_tracked: %llu\n",
           (unsigned long long)pair_arb_cache_ticks_tracked(&g_cache));
    printf("  signals_emitted: %llu\n",
           (unsigned long long)pair_arb_cache_signals_emitted(&g_cache));
    printf("  signals_queued: %llu\n",
           (unsigned long long)pair_arb_cache_signals_queued(&g_cache));
    printf("  signals_dropped: %llu\n",
           (unsigned long long)pair_arb_cache_signals_dropped(&g_cache));

    printf("\n=== Benchmark Complete ===\n");
    return 0;
}