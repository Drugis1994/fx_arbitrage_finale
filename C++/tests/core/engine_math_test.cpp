// =============================================================================
// ENGINE MATH VALIDATION TEST
// Uses actual runtime/engine API with known prices to validate math
// =============================================================================

#include <cstdio>
#include <cmath>
#include <cstdint>
#include "runtime/runtime.h"
#include "engine/engine.h"
#include "engine/results.h"

// Test configuration
static const double FEE_BPS = 10.0;  // 10 bps = 0.1%
static const double START_CAPITAL = 10000.0;

// Known prices for our test triangle: USDT -> BTC -> ETH -> USDT
// BTC/USDT = 100000 (buy BTC for 100000 USDT each)
// ETH/BTC = 0.04 (buy ETH for 0.04 BTC each)
// ETH/USDT = 4000 (sell ETH for 4000 USDT each)
//
// NO arbitrage case (prices are balanced):
//   USDT -> BTC: 10000 / 100000 = 0.1 BTC
//   BTC -> ETH: 0.1 / 0.04 = 2.5 ETH
//   ETH -> USDT: 2.5 * 4000 = 10000 USDT (back to start, no profit)
//
// WITH arbitrage case (ETH/USDT slightly higher = 4020):
//   USDT -> BTC: 10000 / 100000 = 0.1 BTC
//   BTC -> ETH: 0.1 / 0.04 = 2.5 ETH
//   ETH -> USDT: 2.5 * 4020 = 10050 USDT (50 USDT gross profit = 50 bps)

int main() {
    printf("═══════════════════════════════════════════════════════════════════\n");
    printf("  ENGINE MATH VALIDATION (using actual runtime API)\n");
    printf("═══════════════════════════════════════════════════════════════════\n\n");

    // Create runtime with our 3 instruments
    const char* instruments[] = {"BTC/USDT", "ETH/BTC", "ETH/USDT"};
    runtime_ctx* ctx = runtime_create(instruments, 3, "USDT");
    if (!ctx) {
        fprintf(stderr, "FAIL: Could not create runtime\n");
        return 1;
    }
    if (!runtime_register_venue(ctx, 0)) {
        fprintf(stderr, "FAIL: runtime_register_venue failed\n");
        runtime_destroy(ctx);
        return 1;
    }

    // Set fee on engine
    engine_t* eng = runtime_engine(ctx);
    if (!eng) {
        fprintf(stderr, "FAIL: Could not get engine\n");
        runtime_destroy(ctx);
        return 1;
    }
    runtime_set_fee_bps_for_venue(ctx, 0, FEE_BPS);

    // Configure venue safety settings (exercising new APIs)
    engine_set_stale_threshold_ns(eng, 1000000);  // 1ms stale threshold
    // Note: single-venue mode not enabled since we want to accept ticks from venue 0

    // For sync mode testing, seal venues but don't start engine thread
    // runtime_seal_venues() sets phase to RUNNING (required for push_tick_sync)
    // but doesn't start the async engine thread (which would block sync API)
    runtime_seal_venues(ctx);

    printf("Runtime created: 3 instruments, fee=%.1f bps\n\n", FEE_BPS);

    // Pre-resolve all pairs for zero-string hot path
    resolved_pair_t rp_btcusdt, rp_ethbtc, rp_ethusdt;
    runtime_resolve_pair(ctx, "BTC/USDT", &rp_btcusdt);
    runtime_resolve_pair(ctx, "ETH/BTC", &rp_ethbtc);
    runtime_resolve_pair(ctx, "ETH/USDT", &rp_ethusdt);

    // Helper to push tick and get sync results
    result_t results[64];
    size_t n_results = 0;

    auto push_and_eval = [&](const resolved_pair_t& rp, double bid, double ask, uint64_t ts) {
        size_t n = 0;
        runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0, bid, ask, ts, results, 64, &n);
        n_results += n;
    };

    // =========================================================================
    // TEST 1: Push balanced prices (no arbitrage expected)
    // =========================================================================
    printf("─────────────────────────────────────────────────────────────────\n");
    printf("TEST 1: Balanced prices (no arb expected)\n");
    printf("─────────────────────────────────────────────────────────────────\n");
    printf("  BTC/USDT: bid=99990, ask=100010\n");
    printf("  ETH/BTC:  bid=0.0399, ask=0.0401\n");
    printf("  ETH/USDT: bid=3996, ask=4004\n\n");

    uint64_t ts = 1000000000ULL;
    n_results = 0;
    push_and_eval(rp_btcusdt, 99990.0, 100010.0, ts++);
    push_and_eval(rp_ethbtc, 0.0399, 0.0401, ts++);
    push_and_eval(rp_ethusdt, 3996.0, 4004.0, ts++);

    printf("  Engine returned %zu results\n", n_results);
    for (size_t i = 0; i < n_results; i++) {
        double edge_bps = results[i].edge * 10000.0;
        printf("    Route %d: edge=%.2f bps, pnl=$%.2f, executable=%d\n",
               results[i].route_id, edge_bps, results[i].pnl, result_executable(&results[i]));
    }

    bool test1_pass = true;
    for (size_t i = 0; i < n_results; i++) {
        if (results[i].edge > 0) {
            printf("  WARNING: Found positive edge %.2f bps in balanced scenario\n",
                   results[i].edge * 10000.0);
            test1_pass = false;
        }
    }
    printf("  %s TEST 1\n\n", test1_pass ? "✅ PASS" : "❌ FAIL");

    // =========================================================================
    // TEST 2: Push prices with 50 bps gross arbitrage
    // =========================================================================
    printf("─────────────────────────────────────────────────────────────────\n");
    printf("TEST 2: 50 bps gross arb (should be ~20 bps net after 3x10bps fees)\n");
    printf("─────────────────────────────────────────────────────────────────\n");
    printf("  BTC/USDT: bid=99990, ask=100010  (mid=100000)\n");
    printf("  ETH/BTC:  bid=0.0399, ask=0.0401 (mid=0.04)\n");
    printf("  ETH/USDT: bid=4016, ask=4024     (mid=4020, +0.5%% vs balanced)\n\n");

    // ETH/USDT bid raised to create arb opportunity
    n_results = 0;
    push_and_eval(rp_ethusdt, 4016.0, 4024.0, ts++);

    printf("  Engine returned %zu results\n", n_results);

    bool found_profitable = false;
    double best_edge = -1e9;
    int best_route = -1;

    for (size_t i = 0; i < n_results; i++) {
        double edge_bps = results[i].edge * 10000.0;
        printf("    Route %d: edge=%.2f bps, pnl=$%.2f, exec=%d\n",
               results[i].route_id, edge_bps, results[i].pnl, result_executable(&results[i]));
        if (edge_bps > best_edge) {
            best_edge = edge_bps;
            best_route = results[i].route_id;
        }
        if (edge_bps > 0) found_profitable = true;
    }

    // Manual calculation to verify:
    // Leg 1: Buy BTC with USDT @ ask=100010
    //   10000 USDT -> 0.0999 BTC (fee: receive 0.0999 * 0.999 = 0.0998001 BTC)
    // Leg 2: Buy ETH with BTC @ ask=0.0401
    //   0.0998001 BTC -> 2.489 ETH (fee: receive 2.489 * 0.999 = 2.4865 ETH)
    // Leg 3: Sell ETH for USDT @ bid=4016
    //   2.4865 ETH -> 9989.7 USDT (fee: receive 9989.7 * 0.999 = 9979.7 USDT)
    //
    // Wait, that's a loss! Let me recalculate with the route USDT->BTC->ETH->USDT
    // Actually the engine finds the OPTIMAL direction. Let me check ETH first:
    // Leg 1: Buy ETH @ 4024 ask -> 10000/4024 = 2.485 ETH * 0.999 = 2.4825 ETH
    // Leg 2: Sell ETH for BTC @ 0.0399 bid -> 2.4825 * 0.0399 = 0.0990 BTC * 0.999 = 0.0989 BTC
    // Leg 3: Sell BTC for USDT @ 99990 bid -> 0.0989 * 99990 = 9889 USDT * 0.999 = 9879 USDT
    // That's also a loss...
    //
    // The issue is bid/ask spread eats into the arb. Need bigger price discrepancy.

    printf("\n  Manual verification (USDT->BTC->ETH->USDT):\n");
    double usdt_start = 10000.0;
    double fee_mult = 1.0 - FEE_BPS / 10000.0;

    // Buy BTC @ ask
    double btc_ask = 100010.0;
    double btc_received = (usdt_start / btc_ask) * fee_mult;
    printf("    Leg 1: %.2f USDT -> %.6f BTC (@ ask=%.2f, fee=%.1f bps)\n",
           usdt_start, btc_received, btc_ask, FEE_BPS);

    // Buy ETH @ ask (using ETH/BTC, so we buy ETH with BTC)
    double ethbtc_ask = 0.0401;
    double eth_received = (btc_received / ethbtc_ask) * fee_mult;
    printf("    Leg 2: %.6f BTC -> %.6f ETH (@ ask=%.6f, fee=%.1f bps)\n",
           btc_received, eth_received, ethbtc_ask, FEE_BPS);

    // Sell ETH @ bid
    double eth_bid = 4016.0;
    double usdt_final = eth_received * eth_bid * fee_mult;
    printf("    Leg 3: %.6f ETH -> %.2f USDT (@ bid=%.2f, fee=%.1f bps)\n",
           eth_received, usdt_final, eth_bid, FEE_BPS);

    double manual_pnl = usdt_final - usdt_start;
    double manual_edge_bps = (usdt_final / usdt_start - 1.0) * 10000.0;
    printf("    ─────────────────────────────────────\n");
    printf("    Manual PnL: $%.2f (%.2f bps)\n", manual_pnl, manual_edge_bps);

    // 50 bps gross - spreads - 30 bps fees = loss, so engine correctly returns 0 results
    bool test2_pass = (n_results == 0 && manual_edge_bps < 0);
    printf("\n  %s TEST 2 (correctly rejected: gross edge eaten by spreads + fees)\n\n",
           test2_pass ? "✅ PASS" : "❌ FAIL");

    // =========================================================================
    // TEST 3: Large arbitrage (200 bps gross)
    // =========================================================================
    printf("─────────────────────────────────────────────────────────────────\n");
    printf("TEST 3: 200 bps gross arb (clear profit after fees)\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    // Push prices with 2% discrepancy
    // Balanced: ETH = 4000 USDT, BTC = 100000 USDT, ETH = 0.04 BTC
    // Arb: ETH/USDT bid = 4080 (2% higher than balanced 4000)
    printf("  BTC/USDT: bid=99995, ask=100005\n");
    printf("  ETH/BTC:  bid=0.03995, ask=0.04005\n");
    printf("  ETH/USDT: bid=4076, ask=4084 (2%% above balanced)\n\n");

    n_results = 0;
    push_and_eval(rp_btcusdt, 99995.0, 100005.0, ts++);
    push_and_eval(rp_ethbtc, 0.03995, 0.04005, ts++);
    push_and_eval(rp_ethusdt, 4076.0, 4084.0, ts++);

    printf("  Engine returned %zu results\n", n_results);
    found_profitable = false;
    for (size_t i = 0; i < n_results; i++) {
        double edge_bps = results[i].edge * 10000.0;
        printf("    Route %d: edge=%.2f bps, pnl=$%.2f, exec=%d\n",
               results[i].route_id, edge_bps, results[i].pnl, result_executable(&results[i]));
        if (edge_bps > 0) found_profitable = true;
    }

    // Manual calc for comparison
    printf("\n  Manual (USDT->BTC->ETH->USDT):\n");
    btc_received = (10000.0 / 100005.0) * fee_mult;
    eth_received = (btc_received / 0.04005) * fee_mult;
    usdt_final = eth_received * 4076.0 * fee_mult;
    manual_pnl = usdt_final - 10000.0;
    manual_edge_bps = (usdt_final / 10000.0 - 1.0) * 10000.0;
    printf("    Final: %.2f USDT, PnL: $%.2f (%.2f bps)\n", usdt_final, manual_pnl, manual_edge_bps);

    // Compare engine edge with manual calculation
    double engine_edge = (n_results > 0) ? results[0].edge * 10000.0 : 0.0;
    double edge_diff = fabs(engine_edge - manual_edge_bps);
    bool edge_matches = (edge_diff < 0.1);  // Within 0.1 bps tolerance

    bool test3_pass = found_profitable && edge_matches;
    printf("\n  Engine edge: %.2f bps\n", engine_edge);
    printf("  Manual edge: %.2f bps\n", manual_edge_bps);
    printf("  Difference:  %.4f bps %s\n", edge_diff, edge_matches ? "✅" : "❌");
    printf("\n  %s TEST 3\n\n", test3_pass ? "✅ PASS" : "❌ FAIL");

    runtime_destroy(ctx);

    // =========================================================================
    // TEST 4: Directional correctness (base->quote leg uses bid)
    // =========================================================================
    printf("─────────────────────────────────────────────────────────────────\n");
    printf("TEST 4: Directional correctness (base->quote uses bid)\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    const char* instruments2[] = {"BTC/USDT", "ETH/USDT", "ETH/BTC"};
    runtime_ctx* ctx2 = runtime_create(instruments2, 3, "BTC");
    if (!ctx2) {
        printf("  ❌ FAIL TEST 4 (runtime_create)\n");
        // Summary will count this as failure.
    }

    bool test4_pass = false;
    if (ctx2) {
        if (!runtime_register_venue(ctx2, 0)) {
            printf("  ❌ FAIL TEST 4 (runtime_register_venue)\n");
            runtime_destroy(ctx2);
            ctx2 = nullptr;
        }
    }

    if (ctx2) {
        engine_t* eng2 = runtime_engine(ctx2);
        if (eng2) {
            runtime_set_fee_bps_for_venue(ctx2, 0, 0.0);  // isolate directional math
        }
        runtime_seal_venues(ctx2);

        resolved_pair_t rp2_btcusdt, rp2_ethusdt, rp2_ethbtc;
        runtime_resolve_pair(ctx2, "BTC/USDT", &rp2_btcusdt);
        runtime_resolve_pair(ctx2, "ETH/USDT", &rp2_ethusdt);
        runtime_resolve_pair(ctx2, "ETH/BTC", &rp2_ethbtc);

        // Wide spread on BTC/USDT so using ask would be obviously wrong.
        double btc_usdt_bid = 50000.0, btc_usdt_ask = 70000.0;
        double eth_usdt_bid = 2400.0, eth_usdt_ask = 2500.0;
        double eth_btc_bid = 0.0600, eth_btc_ask = 0.0610;

        // Expected for BTC->USDT->ETH->BTC:
        // BTC->USDT uses bid, USDT->ETH uses ask, ETH->BTC uses bid.
        double start_qty = 1.0;
        double qty_mid = start_qty * btc_usdt_bid;
        double qty_end = qty_mid / eth_usdt_ask;
        double qty_final = qty_end * eth_btc_bid;
        double expected_edge = (qty_final / start_qty) - 1.0;

        result_t dir_results[64];
        size_t n_dir = 0;
        runtime_push_tick_sync_by_indices(ctx2, rp2_btcusdt.i0, rp2_btcusdt.j0, 0,
                                          btc_usdt_bid, btc_usdt_ask, 0, dir_results, 64, &n_dir);
        runtime_push_tick_sync_by_indices(ctx2, rp2_ethusdt.i0, rp2_ethusdt.j0, 0,
                                          eth_usdt_bid, eth_usdt_ask, 0, dir_results, 64, &n_dir);
        runtime_push_tick_sync_by_indices(ctx2, rp2_ethbtc.i0, rp2_ethbtc.j0, 0,
                                          eth_btc_bid, eth_btc_ask, 0, dir_results, 64, &n_dir);

        int usdt_idx = rp2_btcusdt.j0;
        int eth_idx = rp2_ethusdt.i0;
        double engine_edge = NAN;
        for (size_t i = 0; i < n_dir; ++i) {
            if (dir_results[i].mid_i == usdt_idx + 1 && dir_results[i].end_i == eth_idx + 1) {
                engine_edge = dir_results[i].edge;
                break;
            }
        }

        if (std::isfinite(engine_edge)) {
            double edge_diff = fabs((engine_edge - expected_edge) * 10000.0);
            test4_pass = edge_diff < 0.1;  // within 0.1 bps
            printf("  Expected edge: %.2f bps\n", expected_edge * 10000.0);
            printf("  Engine edge:   %.2f bps\n", engine_edge * 10000.0);
            printf("  Difference:    %.4f bps %s\n", edge_diff, test4_pass ? "✅" : "❌");
        } else {
            printf("  ❌ FAIL TEST 4 (route not emitted)\n");
        }

        runtime_destroy(ctx2);
    }

    // =========================================================================
    // SUMMARY
    // =========================================================================
    printf("═══════════════════════════════════════════════════════════════════\n");
    printf("  SUMMARY\n");
    printf("═══════════════════════════════════════════════════════════════════\n");
    int passed = (test1_pass ? 1 : 0) + (test2_pass ? 1 : 0) + (test3_pass ? 1 : 0) + (test4_pass ? 1 : 0);
    printf("  Tests passed: %d/4\n", passed);
    printf("  %s\n", passed == 4 ? "✅ ALL TESTS PASSED" : "❌ SOME TESTS FAILED");

    return (passed == 4) ? 0 : 1;
}
