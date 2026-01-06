// flat_orderbook_bench.cpp - Benchmark for SIMD-optimized flat orderbook
//
// Tests the T3 optimization: SIMD-accelerated pair arb depth verification
// Target: <50ns per verification

#include <chrono>
#include <cstdio>
#include <cstdlib>
#include "trading/planning/flat_orderbook.h"
#include "trading/execution/depth_simulator.h"

using namespace std::chrono;

int main() {
    constexpr size_t LEVELS = 20;
    constexpr size_t ITERATIONS = 100000;
    constexpr size_t WARMUP = 10000;

    // Generate test orderbooks with profitable spread
    depth_level_t buy_asks_raw[LEVELS];
    depth_level_t sell_bids_raw[LEVELS];

    // Buy asks: 50000, 50010, 50020... (we buy at these prices)
    for (size_t i = 0; i < LEVELS; ++i) {
        buy_asks_raw[i].price = 50000.0 + i * 10.0;
        buy_asks_raw[i].quantity = 0.5;
    }

    // Sell bids: 50150, 50140, 50130... (we sell at these prices)
    // 30 bps gross spread at L1 -> 10 bps net after 20 bps fees
    for (size_t i = 0; i < LEVELS; ++i) {
        sell_bids_raw[i].price = 50150.0 - i * 10.0;
        sell_bids_raw[i].quantity = 0.5;
    }

    double buy_fee_bps = 10.0;
    double sell_fee_bps = 10.0;
    double min_spread_bps = 5.0;

    // L1 spread verification
    double l1_gross_bps = ((sell_bids_raw[0].price / buy_asks_raw[0].price) - 1.0) * 10000.0;
    double l1_net_bps = l1_gross_bps - buy_fee_bps - sell_fee_bps;

    printf("  L1 spread: %.1f bps gross, %.1f bps net (after fees)\n", l1_gross_bps, l1_net_bps);
    printf("  Buy asks[0]: %.2f, Sell bids[0]: %.2f\n\n", buy_asks_raw[0].price, sell_bids_raw[0].price);

    printf("=======================================================================\n");
    printf("  FLAT ORDERBOOK SIMD BENCHMARK (T3 Optimization)\n");
    printf("=======================================================================\n");
    printf("  Orderbook levels: %zu\n", LEVELS);
    printf("  Iterations: %zu\n\n", ITERATIONS);

    // =========================================================================
    // SETUP: Create flat orderbooks (simulating adapter pre-computation)
    // =========================================================================
    flat_ob::FlatOrderbook buy_flat, sell_flat;
    buy_flat.update(buy_asks_raw, LEVELS, 0);
    sell_flat.update(sell_bids_raw, LEVELS, 0);

    flat_ob::FastPairArbConfig cfg;
    cfg.min_spread_bps = min_spread_bps;
    cfg.buy_fee_bps = buy_fee_bps;
    cfg.sell_fee_bps = sell_fee_bps;
    cfg.min_qty = 0.0001;
    cfg.init();  // Pre-compute fee multipliers

    // =========================================================================
    // BENCHMARK 1: Full SIMD verification
    // =========================================================================
    volatile double sink1 = 0.0;

    // Warmup
    for (size_t i = 0; i < WARMUP; ++i) {
        auto r = flat_ob::verify_pair_arb_simd(&buy_flat, &sell_flat, cfg);
        sink1 += r.optimal_qty;
    }

    auto t0 = high_resolution_clock::now();
    for (size_t i = 0; i < ITERATIONS; ++i) {
        auto r = flat_ob::verify_pair_arb_simd(&buy_flat, &sell_flat, cfg);
        sink1 += r.optimal_qty;
    }
    auto t1 = high_resolution_clock::now();

    double simd_ns = duration<double, std::nano>(t1 - t0).count() / ITERATIONS;

    printf("SIMD: flat_orderbook.h verify_pair_arb_simd():\n");
    printf("  Time: %.1f ns/call\n", simd_ns);
    printf("  (sink=%f)\n\n", (double)sink1);

    // =========================================================================
    // BENCHMARK 2: Ultra-fast L3 check
    // =========================================================================
    volatile double sink2 = 0.0;

    // Warmup
    for (size_t i = 0; i < WARMUP; ++i) {
        auto r = flat_ob::verify_pair_arb_l3_simd(&buy_flat, &sell_flat, cfg);
        sink2 += r.optimal_qty;
    }

    t0 = high_resolution_clock::now();
    for (size_t i = 0; i < ITERATIONS; ++i) {
        auto r = flat_ob::verify_pair_arb_l3_simd(&buy_flat, &sell_flat, cfg);
        sink2 += r.optimal_qty;
    }
    t1 = high_resolution_clock::now();

    double l3_ns = duration<double, std::nano>(t1 - t0).count() / ITERATIONS;

    printf("ULTRA: flat_orderbook.h verify_pair_arb_l3_simd():\n");
    printf("  Time: %.1f ns/call\n", l3_ns);
    printf("  (sink=%f)\n\n", (double)sink2);

    // =========================================================================
    // BENCHMARK 3: Pre-computation cost (amortized)
    // =========================================================================
    t0 = high_resolution_clock::now();
    for (size_t i = 0; i < ITERATIONS; ++i) {
        flat_ob::FlatOrderbook tmp_buy, tmp_sell;
        tmp_buy.update(buy_asks_raw, LEVELS, 0);
        tmp_sell.update(sell_bids_raw, LEVELS, 0);
    }
    t1 = high_resolution_clock::now();

    double precompute_ns = duration<double, std::nano>(t1 - t0).count() / ITERATIONS;

    printf("PRE-COMPUTE: FlatOrderbook::update() (both sides):\n");
    printf("  Time: %.1f ns/update\n", precompute_ns);
    printf("  (amortized over many verifications per orderbook update)\n\n");

    // =========================================================================
    // SUMMARY
    // =========================================================================
    printf("=======================================================================\n");
    printf("  SUMMARY\n");
    printf("=======================================================================\n");
    printf("  SIMD verification:         %6.1f ns\n", simd_ns);
    printf("  Ultra (L3 only):           %6.1f ns  (%.1fx faster)\n", l3_ns, simd_ns / l3_ns);
    printf("  Pre-compute overhead:      %6.1f ns  (one-time per update)\n", precompute_ns);
    printf("\n");

    // Target comparison
    printf("  T2 baseline (triangle):       ~19 ns\n");
    printf("  T3 original (before opt):   ~536 ns\n");
    printf("  T3 new (flat_orderbook):    %5.1f ns\n", simd_ns);
    printf("\n");

    double speedup_vs_original = 536.0 / simd_ns;
    printf("  Speedup vs original T3:     %.1fx\n", speedup_vs_original);

    if (simd_ns < 50.0) {
        printf("\n  TARGET MET: T3 < 50ns ✓\n");
    } else if (simd_ns < 100.0) {
        printf("\n  CLOSE: T3 < 100ns (target was < 50ns)\n");
    } else {
        printf("\n  NEEDS WORK: T3 still > 100ns\n");
    }

    printf("=======================================================================\n");

    return 0;
}
