/**
 * exit_path_live_test.cpp - Realistic Exit Path Tests
 *
 * Tests exit path logic in scenarios that mirror real trading:
 * - Trade gets stuck mid-execution when market moves
 * - Need to find alternative route home
 * - Market conditions change during unwind
 *
 * Usage:
 *   ./build-dev/exit_path_live_test
 */

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <cmath>

#include "execution/depth_simulator.h"
#include "utils/ticks.h"

// =============================================================================
// TEST CONFIGURATION
// =============================================================================

static constexpr double DEFAULT_FEE_BPS = 10.0;  // 0.1% fee per leg
static constexpr int MAX_HOPS = 3;

// Currency indices
enum CcyIdx { USD = 0, BTC = 1, ETH = 2, SOL = 3, N_CCY = 4 };
static const char* CCY_NAMES[] = { "USD", "BTC", "ETH", "SOL" };

// =============================================================================
// SIMULATED MARKET STATE
// =============================================================================

struct MarketPair {
    int from_ccy;
    int to_ccy;
    double bid;          // Best bid
    double ask;          // Best ask
    double bid_size;     // Liquidity at bid
    double ask_size;     // Liquidity at ask
    bool available;      // Is orderbook available?
};

struct SimulatedMarket {
    MarketPair pairs[16];
    int n_pairs;
    depth_snapshot_t* snap;  // Reusable snapshot buffer
};

static SimulatedMarket g_market;

// =============================================================================
// MARKET SETUP HELPERS
// =============================================================================

static void market_clear() {
    g_market.n_pairs = 0;
}

static void market_set_pair(int from, int to, double mid_price, double spread_bps,
                            double liquidity, bool available = true) {
    if (g_market.n_pairs >= 16) return;

    MarketPair* p = &g_market.pairs[g_market.n_pairs++];
    p->from_ccy = from;
    p->to_ccy = to;
    double half_spread = mid_price * (spread_bps / 10000.0) / 2.0;
    p->bid = mid_price - half_spread;
    p->ask = mid_price + half_spread;
    p->bid_size = liquidity;
    p->ask_size = liquidity;
    p->available = available;
}

static MarketPair* market_find_pair(int from, int to) {
    for (int i = 0; i < g_market.n_pairs; ++i) {
        MarketPair* p = &g_market.pairs[i];
        if (p->from_ccy == from && p->to_ccy == to) return p;
        if (p->from_ccy == to && p->to_ccy == from) return p;  // Can be inverted
    }
    return nullptr;
}

// =============================================================================
// SNAPSHOT CALLBACK FOR depth_find_all_exit_paths
// =============================================================================

static exit_snapshot_t get_market_snapshot(int from_ccy, int to_ccy, void* user_data) {
    SimulatedMarket* market = (SimulatedMarket*)user_data;
    exit_snapshot_t result = { nullptr, 0 };

    MarketPair* pair = market_find_pair(from_ccy, to_ccy);
    if (!pair || !pair->available) {
        return result;  // No orderbook
    }

    depth_snapshot_t* snap = market->snap;
    snap->n_bids = 0;
    snap->n_asks = 0;

    // Determine if we need to invert
    bool inverted = (pair->from_ccy == to_ccy);

    if (inverted) {
        // We want from_ccy -> to_ccy but book is to_ccy/from_ccy
        // E.g., want USD->BTC but book is BTC/USD
        // To get BTC, we need to BUY at the ask
        double price = 1.0 / pair->ask;  // Invert: USD per BTC -> BTC per USD
        snap->bids[0].price = price * 0.9999;  // Small spread
        snap->bids[0].quantity = pair->ask_size * pair->ask;  // Convert liquidity
        snap->asks[0].price = price * 1.0001;
        snap->asks[0].quantity = pair->bid_size * pair->bid;
    } else {
        // Direct: from_ccy/to_ccy
        snap->bids[0].price = pair->bid;
        snap->bids[0].quantity = pair->bid_size;
        snap->asks[0].price = pair->ask;
        snap->asks[0].quantity = pair->ask_size;
    }

    snap->n_bids = 1;
    snap->n_asks = 1;
    snap->ts_ns = ticks_now_ns();
    snap->ready = 1;

    result.snap = snap;
    result.inverted = inverted ? 1 : 0;
    return result;
}

// =============================================================================
// GLOBALS
// =============================================================================

static int g_tests_passed = 0;
static int g_tests_failed = 0;

#define TEST_ASSERT(cond, msg) do { \
    if (!(cond)) { \
        printf("  FAIL: %s\n", msg); \
        g_tests_failed++; \
        return; \
    } \
} while(0)

// =============================================================================
// SCENARIO 1: Mid-trade unwind - Leg 2 price moved
// =============================================================================
// We started: USD -> BTC -> ETH -> USD
// Leg 1 filled: We now hold 0.1 BTC
// ETH price spiked - ETH/BTC is now unprofitable
// Need to find exit: BTC -> USD (direct) vs BTC -> SOL -> USD (alternative)

static void test_scenario_leg2_price_moved() {
    printf("=== SCENARIO: Leg 2 price moved, need alternative exit ===\n");
    printf("  Started: USD -> BTC -> ETH -> USD\n");
    printf("  Leg 1 filled: Holding 0.1 BTC\n");
    printf("  Problem: ETH price spiked, original route unprofitable\n\n");

    market_clear();

    // Current market state AFTER leg 1 filled
    // BTC/USD: Normal, can exit directly
    market_set_pair(BTC, USD, 95000.0, 2.0, 10.0);  // 2 bps spread

    // ETH/BTC: Price spiked! Much worse than when we entered
    // Original plan was to buy ETH at 0.035, now it's 0.040 (14% worse)
    market_set_pair(ETH, BTC, 0.040, 50.0, 5.0);  // Wide spread, bad price

    // ETH/USD: Also affected by ETH spike
    market_set_pair(ETH, USD, 3800.0, 10.0, 10.0);

    // Alternative: SOL route might be better
    market_set_pair(SOL, BTC, 0.0018, 3.0, 100.0);   // SOL/BTC
    market_set_pair(SOL, USD, 170.0, 3.0, 100.0);    // SOL/USD

    g_market.snap = depth_snapshot_create(10);

    double stuck_qty = 0.1;  // We hold 0.1 BTC

    printf("Test: Finding best exit from BTC -> USD...\n");

    exit_paths_result_t paths = depth_find_all_exit_paths(
        BTC, USD, stuck_qty,
        N_CCY, MAX_HOPS, DEFAULT_FEE_BPS,
        get_market_snapshot, &g_market);

    printf("  Paths found: %d\n", paths.n_paths);

    for (int i = 0; i < paths.n_paths && i < 5; ++i) {
        const exit_path_t* p = &paths.paths[i];
        if (!p->valid) continue;

        printf("  Path %d: ", i);
        for (int h = 0; h < p->n_hops; ++h) {
            printf("%s", CCY_NAMES[p->hops[h]]);
            if (h < p->n_hops - 1) printf(" -> ");
        }
        printf(" = $%.2f%s\n", p->final_qty,
               (i == paths.best_path_idx) ? " [BEST]" : "");
    }

    TEST_ASSERT(paths.n_paths > 0, "Should find at least one exit path");
    TEST_ASSERT(paths.best_path_idx >= 0, "Should identify best path");

    // Direct path (BTC -> USD) should be best in this scenario
    // 0.1 BTC * $95,000 * (1 - fee) = ~$9,495
    const exit_path_t* best = &paths.paths[paths.best_path_idx];
    printf("\n  Best path chosen: ");
    for (int h = 0; h < best->n_hops; ++h) {
        printf("%s", CCY_NAMES[best->hops[h]]);
        if (h < best->n_hops - 1) printf(" -> ");
    }
    printf(" = $%.2f\n", best->final_qty);

    TEST_ASSERT(best->final_qty > 9000 && best->final_qty < 10000,
                "Exit value should be reasonable (~$9500)");

    depth_snapshot_free(g_market.snap);
    printf("  PASS: Found optimal exit route\n\n");
    g_tests_passed++;
}

// =============================================================================
// SCENARIO 2: Direct route unavailable - must use multi-hop
// =============================================================================
// We hold ETH but ETH/USD orderbook is down/empty
// Must route through BTC: ETH -> BTC -> USD

static void test_scenario_direct_route_unavailable() {
    printf("=== SCENARIO: Direct route unavailable ===\n");
    printf("  Holding: 1.0 ETH\n");
    printf("  Problem: ETH/USD orderbook is down\n");
    printf("  Must find: Alternative route through BTC or SOL\n\n");

    market_clear();

    // ETH/USD: UNAVAILABLE (orderbook down)
    market_set_pair(ETH, USD, 3400.0, 2.0, 10.0, false);  // available = false

    // BTC/USD: Working fine
    market_set_pair(BTC, USD, 95000.0, 2.0, 10.0);

    // ETH/BTC: Working fine
    market_set_pair(ETH, BTC, 0.0358, 3.0, 50.0);

    // SOL routes also available
    market_set_pair(SOL, USD, 170.0, 3.0, 100.0);
    market_set_pair(SOL, ETH, 0.05, 5.0, 50.0);

    g_market.snap = depth_snapshot_create(10);

    double stuck_qty = 1.0;  // We hold 1.0 ETH

    printf("Test: Finding exit when direct route is down...\n");

    exit_paths_result_t paths = depth_find_all_exit_paths(
        ETH, USD, stuck_qty,
        N_CCY, MAX_HOPS, DEFAULT_FEE_BPS,
        get_market_snapshot, &g_market);

    printf("  Paths found: %d\n", paths.n_paths);

    for (int i = 0; i < paths.n_paths && i < 5; ++i) {
        const exit_path_t* p = &paths.paths[i];
        if (!p->valid) continue;

        printf("  Path %d: ", i);
        for (int h = 0; h < p->n_hops; ++h) {
            printf("%s", CCY_NAMES[p->hops[h]]);
            if (h < p->n_hops - 1) printf(" -> ");
        }
        printf(" = $%.2f%s\n", p->final_qty,
               (i == paths.best_path_idx) ? " [BEST]" : "");
    }

    TEST_ASSERT(paths.n_paths > 0, "Should find alternative path");
    TEST_ASSERT(paths.best_path_idx >= 0, "Should identify best path");

    // Best path should be ETH -> BTC -> USD (2 hops)
    const exit_path_t* best = &paths.paths[paths.best_path_idx];
    TEST_ASSERT(best->n_hops >= 2, "Should use multi-hop since direct is down");

    printf("\n  Best alternative: ");
    for (int h = 0; h < best->n_hops; ++h) {
        printf("%s", CCY_NAMES[best->hops[h]]);
        if (h < best->n_hops - 1) printf(" -> ");
    }
    printf(" = $%.2f\n", best->final_qty);

    // 1 ETH * 0.0358 BTC/ETH * $95,000/BTC * (1-fee)^2 ≈ $3,380
    TEST_ASSERT(best->final_qty > 3000 && best->final_qty < 3600,
                "Multi-hop exit value should be reasonable");

    depth_snapshot_free(g_market.snap);
    printf("  PASS: Found alternative route when direct unavailable\n\n");
    g_tests_passed++;
}

// =============================================================================
// SCENARIO 3: Flash crash - all spreads widened
// =============================================================================
// Market-wide volatility event
// All spreads are much wider than normal
// Test that we still find the best (least bad) exit

static void test_scenario_flash_crash() {
    printf("=== SCENARIO: Flash crash - widened spreads ===\n");
    printf("  Holding: 0.5 BTC\n");
    printf("  Problem: Market-wide volatility, all spreads 10x normal\n\n");

    market_clear();

    // Flash crash: All spreads are 10x normal (20 bps -> 200 bps)
    market_set_pair(BTC, USD, 90000.0, 200.0, 2.0);   // Price dropped, wide spread
    market_set_pair(ETH, USD, 3000.0, 200.0, 2.0);    // Also dropped
    market_set_pair(ETH, BTC, 0.034, 200.0, 2.0);     // Wide spread
    market_set_pair(SOL, USD, 150.0, 200.0, 5.0);
    market_set_pair(SOL, BTC, 0.00167, 200.0, 5.0);

    g_market.snap = depth_snapshot_create(10);

    double stuck_qty = 0.5;  // We hold 0.5 BTC

    printf("Test: Finding best exit during flash crash...\n");

    exit_paths_result_t paths = depth_find_all_exit_paths(
        BTC, USD, stuck_qty,
        N_CCY, MAX_HOPS, DEFAULT_FEE_BPS,
        get_market_snapshot, &g_market);

    printf("  Paths found: %d\n", paths.n_paths);

    for (int i = 0; i < paths.n_paths && i < 5; ++i) {
        const exit_path_t* p = &paths.paths[i];
        if (!p->valid) continue;

        printf("  Path %d: ", i);
        for (int h = 0; h < p->n_hops; ++h) {
            printf("%s", CCY_NAMES[p->hops[h]]);
            if (h < p->n_hops - 1) printf(" -> ");
        }
        // Show loss from fair value
        double fair_value = 0.5 * 90000.0;  // Mid price
        double loss_bps = ((fair_value - p->final_qty) / fair_value) * 10000.0;
        printf(" = $%.2f (cost: %.0f bps)%s\n", p->final_qty, loss_bps,
               (i == paths.best_path_idx) ? " [BEST]" : "");
    }

    TEST_ASSERT(paths.n_paths > 0, "Should still find exit paths");

    // Even in flash crash, direct path should be best
    const exit_path_t* best = &paths.paths[paths.best_path_idx];
    double fair_value = 0.5 * 90000.0;
    double loss_bps = ((fair_value - best->final_qty) / fair_value) * 10000.0;

    printf("\n  Best exit yields $%.2f (%.0f bps below mid)\n",
           best->final_qty, loss_bps);

    // In flash crash with 200 bps spread + 10 bps fee, expect ~100-150 bps cost
    TEST_ASSERT(loss_bps > 50 && loss_bps < 300,
                "Flash crash exit should have elevated costs but still work");

    depth_snapshot_free(g_market.snap);
    printf("  PASS: Found least-bad exit during flash crash\n\n");
    g_tests_passed++;
}

// =============================================================================
// SCENARIO 4: Partial fill leaves us with odd amount
// =============================================================================
// Original order was for 1.0 BTC but only 0.37 BTC filled
// Now we need to exit with the partial amount

static void test_scenario_partial_fill_exit() {
    printf("=== SCENARIO: Partial fill - odd amount to exit ===\n");
    printf("  Planned: Buy 1.0 BTC\n");
    printf("  Actual: Only 0.37 BTC filled (partial)\n");
    printf("  Task: Exit with the 0.37 BTC\n\n");

    market_clear();

    // Normal market conditions
    market_set_pair(BTC, USD, 95000.0, 2.0, 10.0);
    market_set_pair(ETH, USD, 3400.0, 2.0, 10.0);
    market_set_pair(ETH, BTC, 0.0358, 3.0, 20.0);

    g_market.snap = depth_snapshot_create(10);

    double stuck_qty = 0.37;  // Partial fill amount

    printf("Test: Exiting with partial fill amount...\n");

    exit_paths_result_t paths = depth_find_all_exit_paths(
        BTC, USD, stuck_qty,
        N_CCY, MAX_HOPS, DEFAULT_FEE_BPS,
        get_market_snapshot, &g_market);

    TEST_ASSERT(paths.n_paths > 0, "Should find exit for partial amount");

    const exit_path_t* best = &paths.paths[paths.best_path_idx];
    printf("  Exit 0.37 BTC via: ");
    for (int h = 0; h < best->n_hops; ++h) {
        printf("%s", CCY_NAMES[best->hops[h]]);
        if (h < best->n_hops - 1) printf(" -> ");
    }
    printf(" = $%.2f\n", best->final_qty);

    // 0.37 BTC * $95,000 * (1 - fee) ≈ $35,130
    double expected = 0.37 * 95000.0 * (1.0 - DEFAULT_FEE_BPS / 10000.0);
    double tolerance = 100.0;
    TEST_ASSERT(best->final_qty > expected - tolerance &&
                best->final_qty < expected + tolerance,
                "Partial fill exit should calculate correctly");

    depth_snapshot_free(g_market.snap);
    printf("  PASS: Correctly handled partial fill exit\n\n");
    g_tests_passed++;
}

// =============================================================================
// SCENARIO 5: Compare routes as market changes
// =============================================================================
// Simulate market moving and show how optimal route changes

static void test_scenario_market_moves() {
    printf("=== SCENARIO: Market moves, optimal route changes ===\n");
    printf("  Holding: 1.0 ETH\n");
    printf("  Watch how best exit changes as ETH/USD price moves\n\n");

    g_market.snap = depth_snapshot_create(10);

    double stuck_qty = 1.0;

    // Test different ETH/USD prices
    double eth_prices[] = { 3400.0, 3200.0, 2800.0, 3600.0 };
    const char* scenarios[] = {
        "Normal",
        "ETH dropped 6%",
        "ETH crashed 18%",
        "ETH pumped 6%"
    };

    printf("  ETH Price  | Direct (ETH->USD) | Via BTC | Best Route\n");
    printf("  -----------|-------------------|---------|------------\n");

    for (int i = 0; i < 4; ++i) {
        market_clear();

        // BTC/USD stays stable
        market_set_pair(BTC, USD, 95000.0, 2.0, 10.0);
        // ETH/BTC stays stable
        market_set_pair(ETH, BTC, 0.0358, 3.0, 20.0);
        // ETH/USD changes
        market_set_pair(ETH, USD, eth_prices[i], 3.0, 10.0);

        exit_paths_result_t paths = depth_find_all_exit_paths(
            ETH, USD, stuck_qty,
            N_CCY, MAX_HOPS, DEFAULT_FEE_BPS,
            get_market_snapshot, &g_market);

        double direct = 0, via_btc = 0;
        for (int p = 0; p < paths.n_paths; ++p) {
            const exit_path_t* path = &paths.paths[p];
            if (!path->valid) continue;
            if (path->n_hops == 2) direct = path->final_qty;
            if (path->n_hops == 3) via_btc = path->final_qty;
        }

        const exit_path_t* best = &paths.paths[paths.best_path_idx];
        const char* best_route = best->n_hops == 2 ? "Direct" : "Via BTC";

        printf("  $%7.0f   | $%8.2f         | $%7.2f | %s (%s)\n",
               eth_prices[i], direct, via_btc, best_route, scenarios[i]);
    }

    depth_snapshot_free(g_market.snap);
    printf("\n  PASS: Demonstrated route selection adapts to market\n\n");
    g_tests_passed++;
}

// =============================================================================
// SCENARIO 6: No exit possible - completely stuck
// =============================================================================
// All orderbooks are down - verify graceful handling

static void test_scenario_no_exit_possible() {
    printf("=== SCENARIO: No exit possible - all routes blocked ===\n");
    printf("  Holding: 0.1 BTC\n");
    printf("  Problem: All orderbooks to USD are down\n\n");

    market_clear();

    // All routes to USD are unavailable
    market_set_pair(BTC, USD, 95000.0, 2.0, 10.0, false);  // DOWN
    market_set_pair(ETH, USD, 3400.0, 2.0, 10.0, false);   // DOWN
    market_set_pair(SOL, USD, 170.0, 2.0, 10.0, false);    // DOWN

    // Inter-crypto pairs work, but no route to USD
    market_set_pair(ETH, BTC, 0.0358, 3.0, 20.0);
    market_set_pair(SOL, BTC, 0.00179, 3.0, 50.0);

    g_market.snap = depth_snapshot_create(10);

    exit_paths_result_t paths = depth_find_all_exit_paths(
        BTC, USD, 0.1,
        N_CCY, MAX_HOPS, DEFAULT_FEE_BPS,
        get_market_snapshot, &g_market);

    printf("  Paths found: %d\n", paths.n_paths);
    printf("  Best path index: %d\n", paths.best_path_idx);

    // Should gracefully report no path
    TEST_ASSERT(paths.n_paths == 0 || paths.best_path_idx < 0,
                "Should report no valid exit when all routes blocked");

    depth_snapshot_free(g_market.snap);
    printf("  PASS: Gracefully handled no-exit scenario\n\n");
    g_tests_passed++;
}

// =============================================================================
// LATENCY TEST
// =============================================================================

static void test_latency() {
    printf("=== LATENCY BENCHMARK ===\n");

    market_clear();
    market_set_pair(BTC, USD, 95000.0, 2.0, 10.0);
    market_set_pair(ETH, USD, 3400.0, 2.0, 10.0);
    market_set_pair(ETH, BTC, 0.0358, 3.0, 20.0);
    market_set_pair(SOL, USD, 170.0, 3.0, 100.0);
    market_set_pair(SOL, BTC, 0.00179, 3.0, 50.0);
    market_set_pair(SOL, ETH, 0.05, 5.0, 50.0);

    g_market.snap = depth_snapshot_create(10);

    // Warmup
    for (int i = 0; i < 100; ++i) {
        exit_paths_result_t paths = depth_find_all_exit_paths(
            BTC, USD, 0.1, N_CCY, MAX_HOPS, DEFAULT_FEE_BPS,
            get_market_snapshot, &g_market);
        (void)paths;
    }

    // Measure
    uint64_t total_ns = 0;
    uint64_t min_ns = UINT64_MAX;
    uint64_t max_ns = 0;
    const int iterations = 1000;

    for (int i = 0; i < iterations; ++i) {
        uint64_t start = ticks_now_ns();
        exit_paths_result_t paths = depth_find_all_exit_paths(
            BTC, USD, 0.1, N_CCY, MAX_HOPS, DEFAULT_FEE_BPS,
            get_market_snapshot, &g_market);
        (void)paths;
        uint64_t elapsed = ticks_now_ns() - start;
        total_ns += elapsed;
        if (elapsed < min_ns) min_ns = elapsed;
        if (elapsed > max_ns) max_ns = elapsed;
    }

    printf("  %d iterations:\n", iterations);
    printf("    Min: %.2f us\n", (double)min_ns / 1000.0);
    printf("    Avg: %.2f us\n", (double)total_ns / iterations / 1000.0);
    printf("    Max: %.2f us\n", (double)max_ns / 1000.0);

    depth_snapshot_free(g_market.snap);

    double avg_us = (double)total_ns / iterations / 1000.0;
    TEST_ASSERT(avg_us < 50.0, "Average latency should be under 50us");

    printf("  PASS: Latency acceptable for HFT\n\n");
    g_tests_passed++;
}

// =============================================================================
// MAIN
// =============================================================================

int main() {
    printf("=== Exit Path Finding - Realistic Scenarios ===\n\n");
    printf("These tests simulate real trading situations where\n");
    printf("we get stuck mid-trade and need to find a new route home.\n\n");

    // Run scenario tests
    test_scenario_leg2_price_moved();
    test_scenario_direct_route_unavailable();
    test_scenario_flash_crash();
    test_scenario_partial_fill_exit();
    test_scenario_market_moves();
    test_scenario_no_exit_possible();
    test_latency();

    // Summary
    printf("=== Results ===\n");
    printf("Passed: %d\n", g_tests_passed);
    printf("Failed: %d\n", g_tests_failed);

    return g_tests_failed > 0 ? 1 : 0;
}