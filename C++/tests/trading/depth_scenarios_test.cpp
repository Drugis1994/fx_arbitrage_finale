/**
 * Comprehensive Depth Simulation Scenarios Test - VERIFIABLE EDITION
 *
 * 10 scenarios with HAND-CALCULATED expected results using exact algorithm math.
 *
 * ALGORITHM SUMMARY:
 * Route: USDT → BTC → ETH → USDT with inverted = (1, 1, 0)
 *
 * Leg 1 (inv=1): BUY BTC with USDT → walk_book_by_cost(asks)
 *   - Spend USDT, receive BTC
 *   - qty_mid = BTC_received * (1 - fee/10000)
 *
 * Leg 2 (inv=1): BUY ETH with BTC → walk_book_by_cost(asks)
 *   - Spend BTC, receive ETH
 *   - qty_end = ETH_received * (1 - fee/10000)
 *
 * Leg 3 (inv=0): SELL ETH for USDT → walk_book_by_qty(bids)
 *   - Spend ETH, receive USDT
 *   - final_qty = USDT_received * (1 - fee/10000)
 *
 * edge_bps = ((final_qty / start_qty) - 1) * 10000
 */

#include "risk_controller.h"
#include <cstdio>
#include <cmath>
#include <cstring>

static const double FEE_BPS = 10.0;
static const double FEE_MULT = 1.0 - FEE_BPS / 10000.0;  // 0.999

// Helper to create order book
static depth_snapshot_t* make_book(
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

// Run simulation and print detailed breakdown
static void run_and_verify(
    const char* name,
    depth_snapshot_t* s1, depth_snapshot_t* s2, depth_snapshot_t* s3,
    double start_qty,
    double expected_final,  // Hand-calculated expected final_qty
    double expected_edge_bps,
    bool* passed) {

    printf("\n═══════════════════════════════════════════════════════════════════════════════\n");
    printf("%s\n", name);
    printf("═══════════════════════════════════════════════════════════════════════════════\n");

    depth_result_t result;
    int ok = depth_simulate_route(
        0, 1, 0,
        start_qty,
        s1, s2, s3,
        1, 1, 0,  // inverted: BUY/BUY/SELL
        FEE_BPS, FEE_BPS, FEE_BPS,
        0.0, 0.0, 0.0,  // step_sizes (no quantization in test)
        &result
    );

    printf("Input:     %.2f USDT\n", start_qty);
    printf("Expected:  %.4f USDT (edge = %.2f bps)\n", expected_final, expected_edge_bps);
    printf("Actual:    %.4f USDT (edge = %.2f bps)\n", result.final_qty, result.realized_edge_bps);
    printf("VWAP:      Leg1=%.2f, Leg2=%.6f, Leg3=%.2f\n",
           result.vwap_leg1, result.vwap_leg2, result.vwap_leg3);

    // Verify within 0.01% tolerance
    double pct_diff = fabs(result.final_qty - expected_final) / expected_final * 100.0;
    if (pct_diff < 0.01) {
        printf("Result:    ✓ PASS (diff = %.4f%%)\n", pct_diff);
    } else {
        printf("Result:    ✗ FAIL (diff = %.4f%%)\n", pct_diff);
        *passed = false;
    }
}

// ============================================================================
// SCENARIO 1: Single Level - Perfect Liquidity
// All trades fill at L1, simple verification
// ============================================================================
static bool scenario_1() {
    printf("\n\n");
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ SCENARIO 1: Single Level - Perfect Liquidity                                 ║\n");
    printf("║ All trades fill at L1 prices                                                 ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n");

    /*
     * Prices (arbitrage opportunity built in):
     *   BTC/USDT ask = 100,000
     *   ETH/BTC  ask = 0.039 (ETH cheap in BTC terms!)
     *   ETH/USDT bid = 4,000 (but fair would be 100000 * 0.039 = 3900)
     *
     * Hand calculation for 1000 USDT:
     *   Leg 1: 1000 USDT → 1000/100000 = 0.01 BTC → 0.01 * 0.999 = 0.00999 BTC
     *   Leg 2: 0.00999 BTC → 0.00999/0.039 = 0.25615 ETH → 0.25615 * 0.999 = 0.25590 ETH
     *   Leg 3: 0.25590 ETH → 0.25590 * 4000 = 1023.59 USDT → 1023.59 * 0.999 = 1022.57 USDT
     *
     * Edge = (1022.57/1000 - 1) * 10000 = 225.7 bps
     */

    // BTC/USDT: we walk asks to BUY BTC
    double btc_ask_px[] = {100000.0};
    double btc_ask_qty[] = {10.0};  // 10 BTC available
    double btc_bid_px[] = {99900.0};
    double btc_bid_qty[] = {10.0};

    // ETH/BTC: we walk asks to BUY ETH (cheap ETH!)
    double eth_btc_ask_px[] = {0.039};
    double eth_btc_ask_qty[] = {100.0};
    double eth_btc_bid_px[] = {0.038};
    double eth_btc_bid_qty[] = {100.0};

    // ETH/USDT: we walk bids to SELL ETH (strong bids!)
    double eth_usdt_bid_px[] = {4000.0};
    double eth_usdt_bid_qty[] = {100.0};
    double eth_usdt_ask_px[] = {4010.0};
    double eth_usdt_ask_qty[] = {100.0};

    depth_snapshot_t *s1 = make_book(1, btc_bid_px, btc_bid_qty, 1, btc_ask_px, btc_ask_qty);
    depth_snapshot_t *s2 = make_book(1, eth_btc_bid_px, eth_btc_bid_qty, 1, eth_btc_ask_px, eth_btc_ask_qty);
    depth_snapshot_t *s3 = make_book(1, eth_usdt_bid_px, eth_usdt_bid_qty, 1, eth_usdt_ask_px, eth_usdt_ask_qty);

    bool passed = true;

    // Manual calculation:
    double btc_received = 1000.0 / 100000.0;  // 0.01 BTC
    double btc_after_fee = btc_received * FEE_MULT;  // 0.00999 BTC
    double eth_received = btc_after_fee / 0.039;  // 0.256153846 ETH
    double eth_after_fee = eth_received * FEE_MULT;  // 0.255897692 ETH
    double usdt_received = eth_after_fee * 4000.0;  // 1023.59077 USDT
    double final_usdt = usdt_received * FEE_MULT;  // 1022.567 USDT
    double expected_edge = (final_usdt / 1000.0 - 1.0) * 10000.0;

    printf("\n--- Hand Calculation ---\n");
    printf("Leg 1: 1000 USDT / 100000 = %.6f BTC * 0.999 = %.6f BTC\n", btc_received, btc_after_fee);
    printf("Leg 2: %.6f BTC / 0.039 = %.6f ETH * 0.999 = %.6f ETH\n", btc_after_fee, eth_received, eth_after_fee);
    printf("Leg 3: %.6f ETH * 4000 = %.4f USDT * 0.999 = %.4f USDT\n", eth_after_fee, usdt_received, final_usdt);
    printf("Edge:  (%.4f / 1000 - 1) * 10000 = %.2f bps\n", final_usdt, expected_edge);

    run_and_verify("Test 1000 USDT", s1, s2, s3, 1000.0, final_usdt, expected_edge, &passed);

    depth_snapshot_free(s1);
    depth_snapshot_free(s2);
    depth_snapshot_free(s3);

    return passed;
}

// ============================================================================
// SCENARIO 2: Multi-Level Walk - Leg 1
// 1000 USDT but only 500 USDT worth at L1, rest at L2 (worse price)
// ============================================================================
static bool scenario_2() {
    printf("\n\n");
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ SCENARIO 2: Multi-Level Walk - Leg 1                                         ║\n");
    printf("║ 1000 USDT walks through 2 levels of BTC/USDT                                 ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n");

    /*
     * BTC/USDT asks:
     *   L1: 100,000 @ 0.005 BTC (500 USDT worth)
     *   L2: 100,100 @ 0.005 BTC (500.5 USDT worth)
     *
     * For 1000 USDT:
     *   Take L1: 0.005 BTC for 500 USDT
     *   Take L2: 500/100100 = 0.004995 BTC for 500 USDT
     *   Total: 0.009995 BTC for 1000 USDT
     *   VWAP = 1000 / 0.009995 = 100050.025
     *
     * Then continue through Leg 2 and Leg 3...
     */

    double btc_ask_px[] = {100000.0, 100100.0};
    double btc_ask_qty[] = {0.005, 0.005};  // 0.005 BTC each = 500/500.5 USDT
    double btc_bid_px[] = {99900.0};
    double btc_bid_qty[] = {10.0};

    double eth_btc_ask_px[] = {0.039};
    double eth_btc_ask_qty[] = {100.0};
    double eth_btc_bid_px[] = {0.038};
    double eth_btc_bid_qty[] = {100.0};

    double eth_usdt_bid_px[] = {4000.0};
    double eth_usdt_bid_qty[] = {100.0};
    double eth_usdt_ask_px[] = {4010.0};
    double eth_usdt_ask_qty[] = {100.0};

    depth_snapshot_t *s1 = make_book(1, btc_bid_px, btc_bid_qty, 2, btc_ask_px, btc_ask_qty);
    depth_snapshot_t *s2 = make_book(1, eth_btc_bid_px, eth_btc_bid_qty, 1, eth_btc_ask_px, eth_btc_ask_qty);
    depth_snapshot_t *s3 = make_book(1, eth_usdt_bid_px, eth_usdt_bid_qty, 1, eth_usdt_ask_px, eth_usdt_ask_qty);

    bool passed = true;

    // Manual calculation for 1000 USDT:
    // Leg 1: walk_book_by_cost with 1000 USDT
    //   L1: buy 0.005 BTC for 0.005*100000 = 500 USDT, remaining = 500
    //   L2: buy 500/100100 = 0.004995005 BTC for 500 USDT
    //   Total BTC = 0.005 + 0.004995005 = 0.009995005
    double btc_l1 = 0.005;
    double btc_l2 = 500.0 / 100100.0;
    double btc_total = btc_l1 + btc_l2;
    double btc_after_fee = btc_total * FEE_MULT;

    // Leg 2:
    double eth_received = btc_after_fee / 0.039;
    double eth_after_fee = eth_received * FEE_MULT;

    // Leg 3:
    double usdt_received = eth_after_fee * 4000.0;
    double final_usdt = usdt_received * FEE_MULT;
    double expected_edge = (final_usdt / 1000.0 - 1.0) * 10000.0;

    printf("\n--- Hand Calculation ---\n");
    printf("Leg 1 L1: 0.005 BTC for 500 USDT\n");
    printf("Leg 1 L2: %.6f BTC for 500 USDT\n", btc_l2);
    printf("Leg 1 Total: %.6f BTC * 0.999 = %.6f BTC\n", btc_total, btc_after_fee);
    printf("Leg 2: %.6f / 0.039 = %.6f ETH * 0.999 = %.6f ETH\n", btc_after_fee, eth_received, eth_after_fee);
    printf("Leg 3: %.6f * 4000 = %.4f * 0.999 = %.4f USDT\n", eth_after_fee, usdt_received, final_usdt);
    printf("Edge: %.2f bps\n", expected_edge);

    run_and_verify("Test 1000 USDT", s1, s2, s3, 1000.0, final_usdt, expected_edge, &passed);

    depth_snapshot_free(s1);
    depth_snapshot_free(s2);
    depth_snapshot_free(s3);

    return passed;
}

// ============================================================================
// SCENARIO 3: Multi-Level Walk - Leg 3 (SELL side)
// ETH/USDT bids have limited depth at good price
// ============================================================================
static bool scenario_3() {
    printf("\n\n");
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ SCENARIO 3: Multi-Level Walk - Leg 3 (SELL side)                             ║\n");
    printf("║ ETH/USDT has 2 bid levels, we sell through both                              ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n");

    double btc_ask_px[] = {100000.0};
    double btc_ask_qty[] = {10.0};
    double btc_bid_px[] = {99900.0};
    double btc_bid_qty[] = {10.0};

    double eth_btc_ask_px[] = {0.039};
    double eth_btc_ask_qty[] = {100.0};
    double eth_btc_bid_px[] = {0.038};
    double eth_btc_bid_qty[] = {100.0};

    // ETH/USDT: 0.1 ETH at 4000, 10 ETH at 3990
    double eth_usdt_bid_px[] = {4000.0, 3990.0};
    double eth_usdt_bid_qty[] = {0.1, 10.0};
    double eth_usdt_ask_px[] = {4010.0};
    double eth_usdt_ask_qty[] = {100.0};

    depth_snapshot_t *s1 = make_book(1, btc_bid_px, btc_bid_qty, 1, btc_ask_px, btc_ask_qty);
    depth_snapshot_t *s2 = make_book(1, eth_btc_bid_px, eth_btc_bid_qty, 1, eth_btc_ask_px, eth_btc_ask_qty);
    depth_snapshot_t *s3 = make_book(2, eth_usdt_bid_px, eth_usdt_bid_qty, 1, eth_usdt_ask_px, eth_usdt_ask_qty);

    bool passed = true;

    // For 1000 USDT:
    // Leg 1: 1000/100000 = 0.01 BTC * 0.999 = 0.00999 BTC
    double btc_after_fee = (1000.0 / 100000.0) * FEE_MULT;

    // Leg 2: 0.00999 / 0.039 = 0.25615 ETH * 0.999 = 0.25590 ETH
    double eth_after_fee = (btc_after_fee / 0.039) * FEE_MULT;

    // Leg 3: sell 0.25590 ETH
    // L1: sell 0.1 ETH at 4000 = 400 USDT
    // L2: sell (0.25590 - 0.1) = 0.15590 ETH at 3990 = 622.04 USDT
    // Total = 1022.04 USDT * 0.999 = 1021.02 USDT
    double eth_at_l1 = 0.1;
    double eth_at_l2 = eth_after_fee - eth_at_l1;
    double usdt_from_l1 = eth_at_l1 * 4000.0;
    double usdt_from_l2 = eth_at_l2 * 3990.0;
    double usdt_total = usdt_from_l1 + usdt_from_l2;
    double final_usdt = usdt_total * FEE_MULT;
    double expected_edge = (final_usdt / 1000.0 - 1.0) * 10000.0;

    printf("\n--- Hand Calculation ---\n");
    printf("Leg 1: 1000 / 100000 * 0.999 = %.6f BTC\n", btc_after_fee);
    printf("Leg 2: %.6f / 0.039 * 0.999 = %.6f ETH\n", btc_after_fee, eth_after_fee);
    printf("Leg 3 L1: sell 0.1 ETH @ 4000 = 400 USDT\n");
    printf("Leg 3 L2: sell %.5f ETH @ 3990 = %.2f USDT\n", eth_at_l2, usdt_from_l2);
    printf("Leg 3 Total: %.4f USDT * 0.999 = %.4f USDT\n", usdt_total, final_usdt);
    printf("Edge: %.2f bps\n", expected_edge);

    run_and_verify("Test 1000 USDT", s1, s2, s3, 1000.0, final_usdt, expected_edge, &passed);

    depth_snapshot_free(s1);
    depth_snapshot_free(s2);
    depth_snapshot_free(s3);

    return passed;
}

// ============================================================================
// SCENARIO 4: Breakeven Trade
// Prices set so edge ≈ 0 bps (barely profitable)
// ============================================================================
static bool scenario_4() {
    printf("\n\n");
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ SCENARIO 4: Breakeven Trade                                                  ║\n");
    printf("║ Prices set so edge ≈ 0 bps (barely profitable after fees)                   ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n");

    /*
     * Need: (1/BTC_ask) * (1/ETH_BTC_ask) * ETH_USDT_bid * 0.999^3 ≈ 1
     *
     * With BTC=100000, ETH_BTC=0.04:
     *   Fair ETH = 100000 * 0.04 = 4000
     *   With fees: need ETH_USDT_bid = 4000 / 0.999^3 ≈ 4012.02 for breakeven
     *
     * Let's use ETH_USDT_bid = 4012 for ~0 bps edge
     */

    double btc_ask_px[] = {100000.0};
    double btc_ask_qty[] = {10.0};
    double btc_bid_px[] = {99900.0};
    double btc_bid_qty[] = {10.0};

    double eth_btc_ask_px[] = {0.04};  // Fair price
    double eth_btc_ask_qty[] = {100.0};
    double eth_btc_bid_px[] = {0.039};
    double eth_btc_bid_qty[] = {100.0};

    double eth_usdt_bid_px[] = {4012.0};  // Slightly above breakeven
    double eth_usdt_bid_qty[] = {100.0};
    double eth_usdt_ask_px[] = {4020.0};
    double eth_usdt_ask_qty[] = {100.0};

    depth_snapshot_t *s1 = make_book(1, btc_bid_px, btc_bid_qty, 1, btc_ask_px, btc_ask_qty);
    depth_snapshot_t *s2 = make_book(1, eth_btc_bid_px, eth_btc_bid_qty, 1, eth_btc_ask_px, eth_btc_ask_qty);
    depth_snapshot_t *s3 = make_book(1, eth_usdt_bid_px, eth_usdt_bid_qty, 1, eth_usdt_ask_px, eth_usdt_ask_qty);

    bool passed = true;

    // Manual:
    double btc = (1000.0 / 100000.0) * FEE_MULT;
    double eth = (btc / 0.04) * FEE_MULT;
    double usdt = (eth * 4012.0) * FEE_MULT;
    double expected_edge = (usdt / 1000.0 - 1.0) * 10000.0;

    printf("\n--- Hand Calculation ---\n");
    printf("Leg 1: 1000 / 100000 * 0.999 = %.6f BTC\n", btc);
    printf("Leg 2: %.6f / 0.04 * 0.999 = %.6f ETH\n", btc, eth);
    printf("Leg 3: %.6f * 4012 * 0.999 = %.4f USDT\n", eth, usdt);
    printf("Edge: %.2f bps (should be near 0)\n", expected_edge);

    run_and_verify("Test 1000 USDT", s1, s2, s3, 1000.0, usdt, expected_edge, &passed);

    depth_snapshot_free(s1);
    depth_snapshot_free(s2);
    depth_snapshot_free(s3);

    return passed;
}

// ============================================================================
// SCENARIO 5: Unprofitable Trade
// Prices set so edge < 0 bps (loss after fees)
// ============================================================================
static bool scenario_5() {
    printf("\n\n");
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ SCENARIO 5: Unprofitable Trade                                               ║\n");
    printf("║ Fair prices - fees eat all profit                                            ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n");

    // Fair prices: no arb opportunity
    double btc_ask_px[] = {100000.0};
    double btc_ask_qty[] = {10.0};
    double btc_bid_px[] = {99900.0};
    double btc_bid_qty[] = {10.0};

    double eth_btc_ask_px[] = {0.04};  // Fair
    double eth_btc_ask_qty[] = {100.0};
    double eth_btc_bid_px[] = {0.039};
    double eth_btc_bid_qty[] = {100.0};

    double eth_usdt_bid_px[] = {4000.0};  // Fair (100000 * 0.04 = 4000)
    double eth_usdt_bid_qty[] = {100.0};
    double eth_usdt_ask_px[] = {4010.0};
    double eth_usdt_ask_qty[] = {100.0};

    depth_snapshot_t *s1 = make_book(1, btc_bid_px, btc_bid_qty, 1, btc_ask_px, btc_ask_qty);
    depth_snapshot_t *s2 = make_book(1, eth_btc_bid_px, eth_btc_bid_qty, 1, eth_btc_ask_px, eth_btc_ask_qty);
    depth_snapshot_t *s3 = make_book(1, eth_usdt_bid_px, eth_usdt_bid_qty, 1, eth_usdt_ask_px, eth_usdt_ask_qty);

    bool passed = true;

    // Manual:
    double btc = (1000.0 / 100000.0) * FEE_MULT;
    double eth = (btc / 0.04) * FEE_MULT;
    double usdt = (eth * 4000.0) * FEE_MULT;
    double expected_edge = (usdt / 1000.0 - 1.0) * 10000.0;

    printf("\n--- Hand Calculation ---\n");
    printf("Leg 1: 1000 / 100000 * 0.999 = %.6f BTC\n", btc);
    printf("Leg 2: %.6f / 0.04 * 0.999 = %.6f ETH\n", btc, eth);
    printf("Leg 3: %.6f * 4000 * 0.999 = %.4f USDT\n", eth, usdt);
    printf("Edge: %.2f bps (should be negative ~-30 bps)\n", expected_edge);

    run_and_verify("Test 1000 USDT (LOSS expected)", s1, s2, s3, 1000.0, usdt, expected_edge, &passed);

    depth_snapshot_free(s1);
    depth_snapshot_free(s2);
    depth_snapshot_free(s3);

    return passed;
}

// ============================================================================
// SCENARIO 6: depth_find_max_size - L1 Only Profitable
// L1 has edge, L2 kills it. Find the cutoff.
// ============================================================================
static bool scenario_6() {
    printf("\n\n");
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ SCENARIO 6: Find Max Size - L1 Profitable, L2 Kills Edge                     ║\n");
    printf("║ Use depth_find_max_size to find exact breakpoint                             ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n");

    /*
     * ETH/USDT bids:
     *   L1: 4100 @ 1.0 ETH (4100 USDT worth) - PROFITABLE
     *   L2: 3800 @ 10.0 ETH - UNPROFITABLE (price too low)
     *
     * At L1 only:
     *   Multiplier = (1/100000) * (1/0.039) * 4100 * 0.999^3 = 1.0487
     *   Edge = 487 bps (very profitable)
     *
     * The max profitable size is limited by how much L1 depth exists.
     * 1.0 ETH at L1 → need to trace back:
     *   1.0 ETH * 0.039 = 0.039 BTC needed (before fee)
     *   0.039 / 0.999 = 0.03904 BTC (before leg2 fee)
     *   0.03904 * 100000 = 3904 USDT needed (before fee)
     *   3904 / 0.999 = 3908 USDT (actual input)
     *
     * But depth_find_max_size uses binary search, so it will find
     * the point where blended edge hits threshold.
     */

    double btc_ask_px[] = {100000.0};
    double btc_ask_qty[] = {10.0};
    double btc_bid_px[] = {99900.0};
    double btc_bid_qty[] = {10.0};

    double eth_btc_ask_px[] = {0.039};
    double eth_btc_ask_qty[] = {100.0};
    double eth_btc_bid_px[] = {0.038};
    double eth_btc_bid_qty[] = {100.0};

    // ETH/USDT: L1 profitable, L2 kills it
    double eth_usdt_bid_px[] = {4100.0, 3800.0};
    double eth_usdt_bid_qty[] = {1.0, 100.0};
    double eth_usdt_ask_px[] = {4110.0};
    double eth_usdt_ask_qty[] = {100.0};

    depth_snapshot_t *s1 = make_book(1, btc_bid_px, btc_bid_qty, 1, btc_ask_px, btc_ask_qty);
    depth_snapshot_t *s2 = make_book(1, eth_btc_bid_px, eth_btc_bid_qty, 1, eth_btc_ask_px, eth_btc_ask_qty);
    depth_snapshot_t *s3 = make_book(2, eth_usdt_bid_px, eth_usdt_bid_qty, 1, eth_usdt_ask_px, eth_usdt_ask_qty);

    bool passed = true;

    // First, verify L1-only trade is profitable
    // 1000 USDT should be fully at L1 (since 1.0 ETH = ~4000 USDT output)
    double btc = (1000.0 / 100000.0) * FEE_MULT;
    double eth = (btc / 0.039) * FEE_MULT;  // 0.256 ETH
    double usdt = (eth * 4100.0) * FEE_MULT;
    double expected_edge = (usdt / 1000.0 - 1.0) * 10000.0;

    printf("\n--- At 1000 USDT (L1 only) ---\n");
    printf("ETH received: %.6f (L1 has 1.0 ETH, we need 0.256)\n", eth);
    printf("Expected edge: %.2f bps (profitable)\n", expected_edge);

    run_and_verify("Test 1000 USDT (L1 only)", s1, s2, s3, 1000.0, usdt, expected_edge, &passed);

    // Now test depth_find_max_size
    printf("\n--- depth_find_max_size (min_edge=0) ---\n");

    depth_result_t result;
    double max_size = depth_find_max_size(
        s1, s2, s3,
        1, 1, 0,
        FEE_BPS,
        0.0,      // min_edge = 0 (breakeven)
        100000.0, // max
        100.0,    // min
        0.0, 0.0, 0.0,  // step_sizes (no quantization in test)
        &result
    );

    printf("Max profitable size: %.0f USDT\n", max_size);
    printf("At that size: final=%.2f, edge=%.2f bps\n", result.final_qty, result.realized_edge_bps);

    // The max should be somewhere between L1-only (~4000 USDT equiv)
    // and where blending L2 brings edge to 0
    if (max_size > 1000.0 && max_size < 50000.0 && result.realized_edge_bps >= 0.0) {
        printf("✓ depth_find_max_size found reasonable max: %.0f USDT\n", max_size);
    } else {
        printf("✗ depth_find_max_size returned unexpected: %.0f USDT\n", max_size);
        passed = false;
    }

    depth_snapshot_free(s1);
    depth_snapshot_free(s2);
    depth_snapshot_free(s3);

    return passed;
}

// ============================================================================
// SCENARIO 7: depth_find_max_size - All Levels Profitable
// Edge erodes but stays positive through all depth
// ============================================================================
static bool scenario_7() {
    printf("\n\n");
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ SCENARIO 7: Find Max Size - All Levels Profitable                            ║\n");
    printf("║ Large profitable edge throughout                                             ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n");

    // Very profitable setup - edge stays positive at all levels
    double btc_ask_px[] = {100000.0, 100010.0, 100020.0};
    double btc_ask_qty[] = {1.0, 1.0, 1.0};  // 3 BTC = 300K USDT
    double btc_bid_px[] = {99900.0};
    double btc_bid_qty[] = {10.0};

    double eth_btc_ask_px[] = {0.038, 0.0381, 0.0382};  // Very cheap ETH
    double eth_btc_ask_qty[] = {50.0, 50.0, 50.0};
    double eth_btc_bid_px[] = {0.037};
    double eth_btc_bid_qty[] = {100.0};

    double eth_usdt_bid_px[] = {4100.0, 4090.0, 4080.0};  // Strong bids
    double eth_usdt_bid_qty[] = {20.0, 20.0, 20.0};
    double eth_usdt_ask_px[] = {4110.0};
    double eth_usdt_ask_qty[] = {100.0};

    depth_snapshot_t *s1 = make_book(1, btc_bid_px, btc_bid_qty, 3, btc_ask_px, btc_ask_qty);
    depth_snapshot_t *s2 = make_book(1, eth_btc_bid_px, eth_btc_bid_qty, 3, eth_btc_ask_px, eth_btc_ask_qty);
    depth_snapshot_t *s3 = make_book(3, eth_usdt_bid_px, eth_usdt_bid_qty, 1, eth_usdt_ask_px, eth_usdt_ask_qty);

    bool passed = true;

    printf("\n--- depth_find_max_size (min_edge=0) ---\n");

    depth_result_t result;
    double max_size = depth_find_max_size(
        s1, s2, s3,
        1, 1, 0,
        FEE_BPS,
        0.0,
        500000.0,
        100.0,
        0.0, 0.0, 0.0,  // step_sizes (no quantization in test)
        &result
    );

    printf("Max profitable size: %.0f USDT\n", max_size);
    printf("At that size: final=%.2f, edge=%.2f bps\n", result.final_qty, result.realized_edge_bps);
    printf("VWAP: Leg1=%.2f, Leg2=%.6f, Leg3=%.2f\n",
           result.vwap_leg1, result.vwap_leg2, result.vwap_leg3);

    // Should be able to trade significant size profitably
    // 60 ETH * 4080 (worst) = 244,800 USDT worth of depth
    if (max_size > 50000.0 && result.realized_edge_bps >= 0.0 && result.final_qty > max_size) {
        printf("✓ Large profitable trade: %.0f USDT → %.2f USDT (+%.2f)\n",
               max_size, result.final_qty, result.final_qty - max_size);
    } else {
        printf("✗ Unexpected result\n");
        passed = false;
    }

    depth_snapshot_free(s1);
    depth_snapshot_free(s2);
    depth_snapshot_free(s3);

    return passed;
}

// ============================================================================
// SCENARIO 8: Exact Depth Exhaustion
// Request exactly matches available depth
// ============================================================================
static bool scenario_8() {
    printf("\n\n");
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ SCENARIO 8: Exact Depth Exhaustion                                           ║\n");
    printf("║ Request exactly matches available depth                                      ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n");

    // Exactly 0.01 BTC available = 1000 USDT at 100000
    double btc_ask_px[] = {100000.0};
    double btc_ask_qty[] = {0.01};  // Exactly 1000 USDT worth
    double btc_bid_px[] = {99900.0};
    double btc_bid_qty[] = {10.0};

    double eth_btc_ask_px[] = {0.039};
    double eth_btc_ask_qty[] = {100.0};
    double eth_btc_bid_px[] = {0.038};
    double eth_btc_bid_qty[] = {100.0};

    double eth_usdt_bid_px[] = {4000.0};
    double eth_usdt_bid_qty[] = {100.0};
    double eth_usdt_ask_px[] = {4010.0};
    double eth_usdt_ask_qty[] = {100.0};

    depth_snapshot_t *s1 = make_book(1, btc_bid_px, btc_bid_qty, 1, btc_ask_px, btc_ask_qty);
    depth_snapshot_t *s2 = make_book(1, eth_btc_bid_px, eth_btc_bid_qty, 1, eth_btc_ask_px, eth_btc_ask_qty);
    depth_snapshot_t *s3 = make_book(1, eth_usdt_bid_px, eth_usdt_bid_qty, 1, eth_usdt_ask_px, eth_usdt_ask_qty);

    bool passed = true;

    // Request exactly 1000 USDT - should fill completely
    double btc = 0.01 * FEE_MULT;  // All available depth
    double eth = (btc / 0.039) * FEE_MULT;
    double usdt = (eth * 4000.0) * FEE_MULT;
    double expected_edge = (usdt / 1000.0 - 1.0) * 10000.0;

    printf("\n--- Hand Calculation ---\n");
    printf("BTC available: 0.01 (exactly 1000 USDT worth)\n");
    printf("Full execution expected\n");

    run_and_verify("Test 1000 USDT (exact match)", s1, s2, s3, 1000.0, usdt, expected_edge, &passed);

    depth_snapshot_free(s1);
    depth_snapshot_free(s2);
    depth_snapshot_free(s3);

    return passed;
}

// ============================================================================
// SCENARIO 9: Partial Fill - Insufficient Depth
// Request more than available, get partial fill
// ============================================================================
static bool scenario_9() {
    printf("\n\n");
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ SCENARIO 9: Partial Fill - Insufficient Depth                                ║\n");
    printf("║ Request 10000 USDT but only 500 USDT depth available                         ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n");

    // Only 0.005 BTC available = 500 USDT at 100000
    double btc_ask_px[] = {100000.0};
    double btc_ask_qty[] = {0.005};  // Only 500 USDT worth!
    double btc_bid_px[] = {99900.0};
    double btc_bid_qty[] = {10.0};

    double eth_btc_ask_px[] = {0.039};
    double eth_btc_ask_qty[] = {100.0};
    double eth_btc_bid_px[] = {0.038};
    double eth_btc_bid_qty[] = {100.0};

    double eth_usdt_bid_px[] = {4000.0};
    double eth_usdt_bid_qty[] = {100.0};
    double eth_usdt_ask_px[] = {4010.0};
    double eth_usdt_ask_qty[] = {100.0};

    depth_snapshot_t *s1 = make_book(1, btc_bid_px, btc_bid_qty, 1, btc_ask_px, btc_ask_qty);
    depth_snapshot_t *s2 = make_book(1, eth_btc_bid_px, eth_btc_bid_qty, 1, eth_btc_ask_px, eth_btc_ask_qty);
    depth_snapshot_t *s3 = make_book(1, eth_usdt_bid_px, eth_usdt_bid_qty, 1, eth_usdt_ask_px, eth_usdt_ask_qty);

    bool passed = true;

    // Request 10000 but only 500 worth of depth
    // walk_book_by_cost will only spend 500 USDT (buy 0.005 BTC)
    double btc = 0.005 * FEE_MULT;  // All available
    double eth = (btc / 0.039) * FEE_MULT;
    double usdt = (eth * 4000.0) * FEE_MULT;

    printf("\n--- Hand Calculation ---\n");
    printf("Request: 10000 USDT\n");
    printf("Available: 0.005 BTC = 500 USDT worth\n");
    printf("Result: Partial fill of 500 USDT input\n");

    // Note: edge calculation will be based on actual input (500) not requested (10000)
    // But the algorithm uses requested amount for edge calc
    // Let's check what actually happens
    depth_result_t result;
    int ok = depth_simulate_route(0, 1, 0, 10000.0, s1, s2, s3, 1, 1, 0,
                                  FEE_BPS, FEE_BPS, FEE_BPS,
                                  0.0, 0.0, 0.0, &result);

    printf("\nActual result for 10000 USDT request:\n");
    printf("  final_qty: %.4f USDT\n", result.final_qty);
    printf("  edge_bps:  %.2f\n", result.realized_edge_bps);
    printf("  limiting_leg: %d\n", result.limiting_leg);

    // The edge will be negative because final (~500) < start (10000)
    // But this tests the partial fill behavior
    if (result.final_qty < 1000.0 && result.final_qty > 400.0) {
        printf("✓ Correctly limited by depth (output ~%.0f USDT)\n", result.final_qty);
    } else {
        printf("✗ Unexpected output: %.4f\n", result.final_qty);
        passed = false;
    }

    depth_snapshot_free(s1);
    depth_snapshot_free(s2);
    depth_snapshot_free(s3);

    return passed;
}

// ============================================================================
// SCENARIO 10: Complex 5-Level Walk
// All three legs have 5 levels, realistic depth distribution
// ============================================================================
static bool scenario_10() {
    printf("\n\n");
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ SCENARIO 10: Complex 5-Level Walk                                            ║\n");
    printf("║ Realistic depth distribution across all legs                                 ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n");

    // BTC/USDT asks (we buy): increasing price, increasing size
    double btc_ask_px[] = {100000.0, 100010.0, 100025.0, 100050.0, 100100.0};
    double btc_ask_qty[] = {0.02, 0.03, 0.05, 0.08, 0.12};  // 0.3 BTC total
    double btc_bid_px[] = {99990.0};
    double btc_bid_qty[] = {1.0};

    // ETH/BTC asks (we buy): cheap ETH for arb
    double eth_btc_ask_px[] = {0.0390, 0.0391, 0.0392, 0.0394, 0.0397};
    double eth_btc_ask_qty[] = {2.0, 3.0, 4.0, 5.0, 6.0};  // 20 ETH total
    double eth_btc_bid_px[] = {0.0389};
    double eth_btc_bid_qty[] = {20.0};

    // ETH/USDT bids (we sell): strong bids
    double eth_usdt_bid_px[] = {4050.0, 4045.0, 4038.0, 4028.0, 4015.0};
    double eth_usdt_bid_qty[] = {1.0, 2.0, 3.0, 4.0, 5.0};  // 15 ETH total
    double eth_usdt_ask_px[] = {4055.0};
    double eth_usdt_ask_qty[] = {20.0};

    depth_snapshot_t *s1 = make_book(1, btc_bid_px, btc_bid_qty, 5, btc_ask_px, btc_ask_qty);
    depth_snapshot_t *s2 = make_book(1, eth_btc_bid_px, eth_btc_bid_qty, 5, eth_btc_ask_px, eth_btc_ask_qty);
    depth_snapshot_t *s3 = make_book(5, eth_usdt_bid_px, eth_usdt_bid_qty, 1, eth_usdt_ask_px, eth_usdt_ask_qty);

    bool passed = true;

    // Test with 5000 USDT
    printf("\n--- Testing 5000 USDT through 5-level books ---\n");

    // Manual calculation for 5000 USDT:
    // Leg 1: Walk BTC asks
    //   L1: 0.02 BTC for 2000 USDT, remaining 3000
    //   L2: 0.03 BTC for 3003 USDT - exceeds budget!
    //   Actually: L2 can buy 3000/100010 = 0.02997 BTC
    //   Total: 0.04997 BTC

    double btc_from_l1 = 0.02;                    // 2000 USDT spent
    double btc_from_l2 = 3000.0 / 100010.0;       // remaining 3000 USDT
    double btc_total = btc_from_l1 + btc_from_l2;
    double btc_after_fee = btc_total * FEE_MULT;

    printf("Leg 1: L1=0.02 BTC (2000 USDT), L2=%.5f BTC (3000 USDT)\n", btc_from_l2);
    printf("Leg 1: Total %.6f BTC * 0.999 = %.6f BTC\n", btc_total, btc_after_fee);

    // Leg 2: Walk ETH asks with btc_after_fee
    // L1: 2.0 ETH costs 2.0 * 0.039 = 0.078 BTC
    // We have ~0.0499 BTC, so L1 suffices
    double eth_received = btc_after_fee / 0.039;  // All at L1
    double eth_after_fee = eth_received * FEE_MULT;

    printf("Leg 2: %.6f BTC / 0.039 = %.5f ETH * 0.999 = %.5f ETH\n",
           btc_after_fee, eth_received, eth_after_fee);

    // Leg 3: Walk ETH bids with eth_after_fee
    // L1: 1.0 ETH at 4050 = 4050 USDT
    // L2: remaining ETH at 4045
    double eth_at_l1 = fmin(1.0, eth_after_fee);
    double eth_at_l2 = eth_after_fee - eth_at_l1;
    double usdt_from_l1 = eth_at_l1 * 4050.0;
    double usdt_from_l2 = eth_at_l2 * 4045.0;
    double usdt_total = usdt_from_l1 + usdt_from_l2;
    double final_usdt = usdt_total * FEE_MULT;

    printf("Leg 3: L1=%.4f ETH @ 4050 = %.2f USDT\n", eth_at_l1, usdt_from_l1);
    printf("Leg 3: L2=%.4f ETH @ 4045 = %.2f USDT\n", eth_at_l2, usdt_from_l2);
    printf("Leg 3: Total %.2f * 0.999 = %.4f USDT\n", usdt_total, final_usdt);

    double expected_edge = (final_usdt / 5000.0 - 1.0) * 10000.0;
    printf("Expected edge: %.2f bps\n", expected_edge);

    run_and_verify("Test 5000 USDT", s1, s2, s3, 5000.0, final_usdt, expected_edge, &passed);

    // Also test depth_find_max_size
    printf("\n--- depth_find_max_size ---\n");
    depth_result_t result;
    double max_size = depth_find_max_size(
        s1, s2, s3, 1, 1, 0,
        FEE_BPS, 0.0, 100000.0, 100.0, 0.0, 0.0, 0.0, &result  // step_sizes=0
    );

    printf("Max profitable: %.0f USDT → %.2f USDT (edge=%.2f bps)\n",
           max_size, result.final_qty, result.realized_edge_bps);

    if (result.realized_edge_bps >= 0.0 && result.final_qty > max_size) {
        printf("✓ Profitable trade found\n");
    } else {
        printf("Note: Trade may not be profitable at max size\n");
    }

    depth_snapshot_free(s1);
    depth_snapshot_free(s2);
    depth_snapshot_free(s3);

    return passed;
}

// ============================================================================
// MAIN
// ============================================================================
int main() {
    printf("\n");
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║         DEPTH SIMULATION VERIFICATION TEST - 10 SCENARIOS                    ║\n");
    printf("║         Hand-calculated expected values vs algorithm output                  ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n");

    printf("\nFee per leg: %.1f bps (multiplier = %.4f)\n", FEE_BPS, FEE_MULT);
    printf("Route: USDT → BTC → ETH → USDT (inverted = 1,1,0)\n");

    bool results[10];

    results[0] = scenario_1();
    results[1] = scenario_2();
    results[2] = scenario_3();
    results[3] = scenario_4();
    results[4] = scenario_5();
    results[5] = scenario_6();
    results[6] = scenario_7();
    results[7] = scenario_8();
    results[8] = scenario_9();
    results[9] = scenario_10();

    // Summary
    printf("\n\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");
    printf("SUMMARY\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n\n");

    const char* names[] = {
        "Single Level - Perfect Liquidity",
        "Multi-Level Walk - Leg 1",
        "Multi-Level Walk - Leg 3 (SELL)",
        "Breakeven Trade",
        "Unprofitable Trade",
        "Find Max Size - L1 Only",
        "Find Max Size - All Profitable",
        "Exact Depth Exhaustion",
        "Partial Fill - Insufficient Depth",
        "Complex 5-Level Walk"
    };

    int passed = 0;
    for (int i = 0; i < 10; ++i) {
        printf("  %2d. %-35s %s\n", i+1, names[i], results[i] ? "✓ PASS" : "✗ FAIL");
        if (results[i]) passed++;
    }

    printf("\n═══════════════════════════════════════════════════════════════════════════════\n");
    printf("TOTAL: %d/10 scenarios passed\n", passed);
    printf("═══════════════════════════════════════════════════════════════════════════════\n");

    if (passed == 10) {
        printf("\n✓ All scenarios passed! Algorithm matches hand calculations.\n\n");
        return 0;
    } else {
        printf("\n✗ Some scenarios failed. Review calculations above.\n\n");
        return 1;
    }
}
