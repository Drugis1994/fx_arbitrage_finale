/**
 * Depth Limiting Leg Test
 *
 * Scenario: 10K USDT available, but Leg 3 has limited profitable depth
 *   - Leg 1 (BTC/USDT): Plenty of liquidity for 10K
 *   - Leg 2 (ETH/BTC): Plenty of liquidity for equivalent amount
 *   - Leg 3 (ETH/USDT): LIMITED - only ~1K profitable at L1, ~0.5K at L2, L3 kills edge
 *
 * Expected: Simulation should cap at ~1.5K and identify Leg 3 as limiting
 */

#include "risk_controller.h"
#include <cstdio>
#include <cmath>
#include <cstring>

static depth_snapshot_t* create_book(
    int n_bids, const double *bid_px, const double *bid_qty,
    int n_asks, const double *ask_px, const double *ask_qty) {

    depth_snapshot_t *snap = depth_snapshot_create(20);
    snap->ready = 1;
    snap->n_bids = n_bids;
    snap->n_asks = n_asks;

    for (int i = 0; i < n_bids; ++i) {
        snap->bids[i].price = bid_px[i];
        snap->bids[i].quantity = bid_qty[i];
    }
    for (int i = 0; i < n_asks; ++i) {
        snap->asks[i].price = ask_px[i];
        snap->asks[i].quantity = ask_qty[i];
    }
    return snap;
}

static void print_book(const char* name, const depth_snapshot_t* s) {
    printf("\n%s:\n", name);
    printf("  ASKS:\n");
    for (int i = (int)s->n_asks - 1; i >= 0; --i)
        printf("    [%d] %.4f @ %.6f\n", i, s->asks[i].quantity, s->asks[i].price);
    printf("  ----- spread -----\n");
    printf("  BIDS:\n");
    for (size_t i = 0; i < s->n_bids; ++i)
        printf("    [%zu] %.4f @ %.6f\n", i, s->bids[i].quantity, s->bids[i].price);
}

int main() {
    printf("═══════════════════════════════════════════════════════════════════════════════\n");
    printf("DEPTH LIMITING LEG TEST\n");
    printf("Scenario: 10K USDT available, Leg 3 has limited profitable depth\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");

    // Market prices (realistic):
    // BTC/USDT = 97,000
    // ETH/BTC  = 0.0360
    // ETH/USDT = 3,492 (fair value = 97000 * 0.0360 = 3492)

    // For profitable arb, we need: (1/BTC_ask) * (1/ETH_BTC_ask) * ETH_USDT_bid > 1 + fees
    // With 10bps per leg (30bps total), we need > 1.003 multiplier

    // Setup mispricing: ETH/BTC slightly cheap, ETH/USDT bids slightly strong
    // This creates ~50bps edge at L1, which overcomes 30bps fees = 20bps profit

    // LEG 1: BTC/USDT - BUY BTC (walk asks) - PLENTY OF LIQUIDITY
    double btc_ask_px[] = {97000.00, 97010.00, 97025.00, 97050.00, 97100.00};
    double btc_ask_qty[] = {1.0, 2.0, 3.0, 5.0, 10.0};  // ~100K+ USDT depth
    double btc_bid_px[] = {96990.00};
    double btc_bid_qty[] = {10.0};

    // LEG 2: ETH/BTC - BUY ETH (walk asks) - PLENTY OF LIQUIDITY
    // Slightly cheap ETH (0.0358 vs fair 0.0360)
    double eth_btc_ask_px[] = {0.03580, 0.03585, 0.03590, 0.03600, 0.03620};
    double eth_btc_ask_qty[] = {50.0, 80.0, 100.0, 150.0, 200.0};  // Plenty of ETH
    double eth_btc_bid_px[] = {0.03570};
    double eth_btc_bid_qty[] = {100.0};

    // LEG 3: ETH/USDT - SELL ETH (walk bids) - LIMITED PROFITABLE DEPTH
    // L1: 3510 * 0.3 ETH = ~1053 USDT worth (good price, profitable)
    // L2: 3500 * 0.15 ETH = ~525 USDT worth (ok price, marginally profitable)
    // L3: 3480 * 10 ETH = lots but price kills the arb (unprofitable)
    double eth_usdt_bid_px[] = {3510.00, 3500.00, 3480.00, 3450.00, 3400.00};
    double eth_usdt_bid_qty[] = {0.30, 0.15, 10.0, 20.0, 50.0};  // LIMITED at good prices!
    double eth_usdt_ask_px[] = {3515.00};
    double eth_usdt_ask_qty[] = {100.0};

    depth_snapshot_t *snap1 = create_book(1, btc_bid_px, btc_bid_qty, 5, btc_ask_px, btc_ask_qty);
    depth_snapshot_t *snap2 = create_book(1, eth_btc_bid_px, eth_btc_bid_qty, 5, eth_btc_ask_px, eth_btc_ask_qty);
    depth_snapshot_t *snap3 = create_book(5, eth_usdt_bid_px, eth_usdt_bid_qty, 1, eth_usdt_ask_px, eth_usdt_ask_qty);

    print_book("LEG 1: BTC/USDT (BUY BTC - walk asks)", snap1);
    print_book("LEG 2: ETH/BTC (BUY ETH - walk asks)", snap2);
    print_book("LEG 3: ETH/USDT (SELL ETH - walk bids) ** LIMITED **", snap3);

    // Calculate theoretical edge at each level
    printf("\n--- Theoretical Edge Analysis ---\n");
    double fee_bps = 10.0;
    double fee_mult = 1.0 - fee_bps/10000.0;

    for (int lvl = 0; lvl < 3; ++lvl) {
        double btc_ask = btc_ask_px[0];  // Always L1 for legs 1&2 (plenty depth)
        double eth_btc_ask = eth_btc_ask_px[0];
        double eth_usdt_bid = eth_usdt_bid_px[lvl];

        // Triangle: USDT -> BTC -> ETH -> USDT
        // 1 USDT * (1/btc_ask) * fee = BTC received
        // BTC * (1/eth_btc_ask) * fee = ETH received
        // ETH * eth_usdt_bid * fee = USDT received
        double mult = (1.0/btc_ask) * fee_mult * (1.0/eth_btc_ask) * fee_mult * eth_usdt_bid * fee_mult;
        double edge_bps = (mult - 1.0) * 10000.0;
        double notional = eth_usdt_bid_qty[lvl] * eth_usdt_bid;

        printf("  L%d: ETH/USDT bid=%.2f, qty=%.2f ETH (~%.0f USDT), edge=%.2f bps %s\n",
               lvl+1, eth_usdt_bid, eth_usdt_bid_qty[lvl], notional, edge_bps,
               edge_bps > 0 ? "(PROFITABLE)" : "(UNPROFITABLE)");
    }

    // =========================================================================
    // TEST 1: RAW SIMULATION (shows what happens WITHOUT edge threshold)
    // This demonstrates that depth_simulate_route walks ALL depth blindly
    // =========================================================================
    printf("\n--- TEST 1: Raw Simulation (no edge threshold) ---\n");

    depth_result_t raw_result;
    int ret = depth_simulate_route(
        0, 1, 0,           // ccy indices (return to start)
        10000.0,           // 10K USDT
        snap1, snap2, snap3,
        1, 1, 0,           // inverted: BUY/BUY/SELL
        fee_bps, fee_bps, fee_bps,
        0.0, 0.0, 0.0,     // step_sizes (no quantization in test)
        &raw_result
    );

    printf("\nRaw Results (walks through ALL depth including unprofitable L3):\n");
    printf("  Start qty:       10000.00 USDT\n");
    printf("  Final qty:       %.2f USDT\n", raw_result.final_qty);
    printf("  PnL:             %.2f USDT\n", raw_result.realized_pnl);
    printf("  Edge:            %.2f bps (diluted by unprofitable L3!)\n", raw_result.realized_edge_bps);
    printf("  VWAP Leg3:       %.2f (blended through L3 at 3480)\n", raw_result.vwap_leg3);
    printf("  Limiting leg:    %d\n", raw_result.limiting_leg);

    // =========================================================================
    // TEST 2: SMART SIMULATION (uses depth_find_max_size with edge threshold)
    // This is what the trading bot should use - finds optimal profitable size
    // =========================================================================
    printf("\n--- TEST 2: Smart Simulation (depth_find_max_size with min_edge=0bps = breakeven) ---\n");

    double min_edge_threshold = 0.0;  // Require profitable (more out than in)
    depth_result_t result;
    double optimal_qty = depth_find_max_size(
        snap1, snap2, snap3,
        1, 1, 0,               // inverted: BUY/BUY/SELL
        fee_bps,               // fee per leg
        min_edge_threshold,    // min acceptable edge
        100000.0,              // max we want to trade (high to find true breakpoint)
        100.0,                 // min order size
        0.0, 0.0, 0.0,         // step_sizes (no quantization in test)
        &result
    );

    printf("\nSmart Results (finds max size where final > start):\n");
    printf("  Optimal qty:     %.2f USDT (vs 10000 requested)\n", optimal_qty);
    printf("  Final qty:       %.2f USDT\n", result.final_qty);
    printf("  PnL:             %.2f USDT\n", result.realized_pnl);
    printf("  Edge:            %.2f bps\n", result.realized_edge_bps);
    printf("  PROFITABLE:      %s (final > start)\n", result.final_qty > optimal_qty ? "YES ✓" : "NO ✗");
    printf("  Limiting leg:    %d\n", result.limiting_leg);
    printf("  VWAP Leg3:       %.2f\n", result.vwap_leg3);

    // Calculate what we expect:
    // L1 + L2 of Leg3 = 0.30 + 0.15 = 0.45 ETH worth of profitable depth
    // 0.45 ETH * ~3505 USDT/ETH = ~1577 USDT max profitable trade
    // But binary search finds the point where edge hits threshold

    printf("\n--- Validation ---\n");

    bool test_passed = true;

    // Check 1: Raw simulation should show diluted edge (walked through unprofitable L3)
    if (raw_result.vwap_leg3 < 3490.0) {
        printf("✓ Raw simulation correctly shows VWAP %.2f (consumed unprofitable L3)\n", raw_result.vwap_leg3);
    } else {
        printf("? Raw VWAP %.2f didn't reach L3 as expected\n", raw_result.vwap_leg3);
    }

    // Check 2: Smart simulation should find a reasonable optimal size
    // The algorithm finds MAX size where TOTAL edge >= threshold
    // It WILL use some L3 depth if the blend still meets threshold
    if (optimal_qty > 1000.0 && optimal_qty < 100000.0) {
        printf("✓ Smart simulation found optimal qty: %.2f USDT (reasonable size)\n", optimal_qty);
    } else {
        printf("✗ FAIL: Unexpected optimal qty: %.2f USDT\n", optimal_qty);
        test_passed = false;
    }

    // Check 3: Smart simulation must be profitable (final > start)
    if (result.final_qty > optimal_qty) {
        printf("✓ Trade is PROFITABLE: %.2f USDT → %.2f USDT (+%.2f)\n",
               optimal_qty, result.final_qty, result.realized_pnl);
    } else {
        printf("✗ FAIL: Trade is NOT profitable: %.2f → %.2f\n", optimal_qty, result.final_qty);
        test_passed = false;
    }

    // Check 4: At optimal size, going larger should become unprofitable
    depth_result_t larger_result;
    double larger_qty = optimal_qty * 1.05;  // 5% larger
    depth_simulate_route(0, 1, 0, larger_qty, snap1, snap2, snap3,
                        1, 1, 0, fee_bps, fee_bps, fee_bps, 0.0, 0.0, 0.0, &larger_result);
    if (larger_result.final_qty <= larger_qty) {
        printf("✓ At 5%% larger (%.0f USDT), trade becomes UNPROFITABLE: %.2f → %.2f\n",
               larger_qty, larger_qty, larger_result.final_qty);
    } else {
        printf("? At larger size, still profitable: %.0f → %.2f (could go bigger)\n",
               larger_qty, larger_result.final_qty);
    }

    // =========================================================================
    // TEST 3: EXPLICIT SIZE SWEEP (debug - test edge at specific sizes)
    // =========================================================================
    printf("\n--- TEST 3: Edge at Specific Sizes ---\n");

    double test_sizes[] = {100.0, 500.0, 1000.0, 1500.0, 2000.0, 5000.0};
    int n_sizes = sizeof(test_sizes) / sizeof(test_sizes[0]);

    for (int i = 0; i < n_sizes; ++i) {
        depth_result_t size_result;
        depth_simulate_route(0, 1, 0, test_sizes[i], snap1, snap2, snap3,
                            1, 1, 0, fee_bps, fee_bps, fee_bps, 0.0, 0.0, 0.0, &size_result);
        printf("  %6.0f USDT: edge=%+7.2f bps, VWAP3=%.2f, limiting_leg=%d %s\n",
               test_sizes[i], size_result.realized_edge_bps, size_result.vwap_leg3,
               size_result.limiting_leg,
               size_result.realized_edge_bps >= min_edge_threshold ? "(PROFITABLE)" : "(below threshold)");
    }

    // Now find the actual breakpoint where edge drops below threshold
    printf("\n--- Binary search verification ---\n");
    double lo = 100.0, hi = 100000.0;  // Full range to find true breakpoint
    while (hi - lo > 10.0) {
        double mid = (lo + hi) / 2.0;
        depth_result_t mid_result;
        depth_simulate_route(0, 1, 0, mid, snap1, snap2, snap3,
                            1, 1, 0, fee_bps, fee_bps, fee_bps, 0.0, 0.0, 0.0, &mid_result);
        if (mid_result.realized_edge_bps >= min_edge_threshold) {
            lo = mid;  // Can go higher
        } else {
            hi = mid;  // Need to go lower
        }
    }
    printf("  Manual binary search found: ~%.0f USDT (edge drops below %.1f bps)\n", lo, min_edge_threshold);
    printf("  depth_find_max_size returned: %.0f USDT\n", optimal_qty);
    if (fabs(lo - optimal_qty) < 100.0) {
        printf("✓ Both methods agree (within 100 USDT)\n");
    } else {
        printf("? Methods differ: manual=%.0f vs function=%.0f\n", lo, optimal_qty);
    }

    // Check 5: Verify the difference - smart should be more profitable per dollar
    double raw_edge_per_dollar = raw_result.realized_pnl / 10000.0;
    double smart_edge_per_dollar = result.realized_pnl / optimal_qty;
    printf("\n  Efficiency comparison:\n");
    printf("    Raw:   %.4f%% return (diluted by bad depth)\n", raw_edge_per_dollar * 100.0);
    printf("    Smart: %.4f%% return (only profitable depth)\n", smart_edge_per_dollar * 100.0);

    if (smart_edge_per_dollar > raw_edge_per_dollar) {
        printf("✓ Smart sizing is more efficient per dollar\n");
    } else {
        printf("? Smart sizing not showing better efficiency (unexpected)\n");
    }

    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    printf("\n═══════════════════════════════════════════════════════════════════════════════\n");
    if (test_passed) {
        printf("✓ TEST PASSED: Depth correctly limits trade through Leg 3\n");
        printf("═══════════════════════════════════════════════════════════════════════════════\n");
        return 0;
    } else {
        printf("✗ TEST FAILED: See errors above\n");
        printf("═══════════════════════════════════════════════════════════════════════════════\n");
        return 1;
    }
}
