// Exit Logic Test - Demonstrates depth-aware exit path selection
// Scenario: We're stuck after leg 1 (holding BTC) and need to find the best exit

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "risk_controller.h"

// Helper to create orderbook
static depth_snapshot_t *create_book(int n_bids, double *bid_prices, double *bid_qtys,
                                     int n_asks, double *ask_prices, double *ask_qtys)
{
    int max_lvl = (n_bids > n_asks) ? n_bids : n_asks;
    depth_snapshot_t *snap = depth_snapshot_create((size_t)max_lvl);
    snap->n_bids = (size_t)n_bids;
    snap->n_asks = (size_t)n_asks;
    for (int i = 0; i < n_bids; i++) {
        snap->bids[i].price = bid_prices[i];
        snap->bids[i].quantity = bid_qtys[i];
    }
    for (int i = 0; i < n_asks; i++) {
        snap->asks[i].price = ask_prices[i];
        snap->asks[i].quantity = ask_qtys[i];
    }
    return snap;
}

int main()
{
    printf("═══════════════════════════════════════════════════════════════════════════════\n");
    printf("EXIT LOGIC TEST - Depth-Aware Exit Path Selection\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n\n");

    // Scenario: Triangle USDT(0) → BTC(1) → ETH(2) → USDT
    // We executed leg 1 and are now holding 0.1 BTC
    // Need to find best exit back to USDT

    int start_ccy = 0;  // USDT
    int mid_ccy = 1;    // BTC
    int end_ccy = 2;    // ETH
    double fee_bps = 10.0;
    double holding_btc = 0.1;  // We're holding 0.1 BTC
    double fee_bps = 10.0;

    printf("Scenario: Stuck after Leg 1\n");
    printf("  Route:    USDT → BTC → ETH → USDT\n");
    printf("  Holding:  %.4f BTC\n", holding_btc);
    printf("  Goal:     Return to USDT with minimal loss\n\n");

    // =========================================================================
    // TEST 1: Direct path is better (BTC/USDT has tight spread, good depth)
    // =========================================================================
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ TEST 1: Direct Path Better (BTC/USDT tight, ETH/BTC wide)                     ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n\n");

    // BTC/USDT: Tight spread, good depth (direct path)
    double btc_usdt_bids[] = {99990.0, 99980.0, 99970.0};
    double btc_usdt_bid_qty[] = {0.5, 1.0, 2.0};
    double btc_usdt_asks[] = {100000.0, 100010.0, 100020.0};
    double btc_usdt_ask_qty[] = {0.5, 1.0, 2.0};

    // ETH/BTC: Wide spread (via path would be worse)
    double eth_btc_bids[] = {0.038, 0.0375, 0.037};
    double eth_btc_bid_qty[] = {10.0, 20.0, 30.0};
    double eth_btc_asks[] = {0.040, 0.0405, 0.041};  // Wide spread!
    double eth_btc_ask_qty[] = {10.0, 20.0, 30.0};

    // ETH/USDT
    double eth_usdt_bids[] = {3800.0, 3795.0, 3790.0};
    double eth_usdt_bid_qty[] = {20.0, 30.0, 50.0};
    double eth_usdt_asks[] = {3805.0, 3810.0, 3815.0};
    double eth_usdt_ask_qty[] = {20.0, 30.0, 50.0};

    depth_snapshot_t *snap_btc_usdt = create_book(3, btc_usdt_bids, btc_usdt_bid_qty, 3, btc_usdt_asks, btc_usdt_ask_qty);
    depth_snapshot_t *snap_eth_btc = create_book(3, eth_btc_bids, eth_btc_bid_qty, 3, eth_btc_asks, eth_btc_ask_qty);
    depth_snapshot_t *snap_eth_usdt = create_book(3, eth_usdt_bids, eth_usdt_bid_qty, 3, eth_usdt_asks, eth_usdt_ask_qty);

    printf("Order Books:\n");
    printf("  BTC/USDT bid: %.2f (spread ~0.01%%)\n", btc_usdt_bids[0]);
    printf("  ETH/BTC ask:  %.5f (spread ~5%%!)\n", eth_btc_asks[0]);
    printf("  ETH/USDT bid: %.2f\n\n", eth_usdt_bids[0]);

    // Create exit plan
    triangle_exits_t plan1;
    memset(&plan1, 0, sizeof(plan1));
    plan1.start_ccy = start_ccy;
    plan1.mid_ccy = mid_ccy;
    plan1.end_ccy = end_ccy;
    plan1.valid = 1;

    // Analyze with depth
    risk_analyze_exit_with_depth(
        &plan1,
        1,  // stuck_at_leg = 1 (holding MID = BTC)
        holding_btc,
        fee_bps,
        snap_btc_usdt,   // MID→START (BTC→USDT)
        snap_eth_usdt,   // END→START (ETH→USDT)
        snap_eth_btc,    // MID→END (BTC→ETH) - need to invert for exit
        NULL             // END→MID not needed
    );

    printf("Exit Analysis:\n");
    printf("  Direct (BTC→USDT):        %.2f USDT (edge=%.2f bps)\n",
           plan1.from_mid.direct_final_qty, plan1.from_mid.direct_edge_bps);
    printf("  Via (BTC→ETH→USDT):       %.2f USDT (edge=%.2f bps)\n",
           plan1.from_mid.via_final_qty, plan1.from_mid.via_edge_bps);
    printf("  Best path:                %s\n\n",
           plan1.from_mid.best_path == 0 ? "DIRECT ✓" : "VIA");

    // Expected: Direct should be better because ETH/BTC has wide spread
    bool test1_pass = (plan1.from_mid.best_path == 0 &&
                       plan1.from_mid.direct_final_qty > plan1.from_mid.via_final_qty);
    printf("Result: %s\n\n", test1_pass ? "✓ PASS - Direct path correctly chosen" : "✗ FAIL");

    depth_snapshot_free(snap_btc_usdt);
    depth_snapshot_free(snap_eth_btc);
    depth_snapshot_free(snap_eth_usdt);

    // =========================================================================
    // TEST 2: Via path is better (BTC/USDT has thin depth, via has better VWAP)
    // =========================================================================
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ TEST 2: Via Path Better (BTC/USDT thin, ETH/BTC tight)                        ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n\n");

    // BTC/USDT: THIN depth (only 0.01 BTC at L1, then price drops)
    double btc_usdt_bids2[] = {99000.0, 95000.0, 90000.0};  // Price drops fast!
    double btc_usdt_bid_qty2[] = {0.01, 0.05, 0.1};  // Very thin!

    // ETH/BTC: Tight spread, good depth
    double eth_btc_asks2[] = {0.039, 0.0391, 0.0392};  // Tight!
    double eth_btc_ask_qty2[] = {10.0, 20.0, 30.0};

    // ETH/USDT: Good depth
    double eth_usdt_bids2[] = {3900.0, 3898.0, 3895.0};
    double eth_usdt_bid_qty2[] = {20.0, 30.0, 50.0};

    snap_btc_usdt = create_book(3, btc_usdt_bids2, btc_usdt_bid_qty2, 3, btc_usdt_asks, btc_usdt_ask_qty);
    snap_eth_btc = create_book(3, eth_btc_bids, eth_btc_bid_qty, 3, eth_btc_asks2, eth_btc_ask_qty2);
    snap_eth_usdt = create_book(3, eth_usdt_bids2, eth_usdt_bid_qty2, 3, eth_usdt_asks, eth_usdt_ask_qty);

    printf("Order Books:\n");
    printf("  BTC/USDT L1 bid: %.2f BUT only %.3f BTC available!\n", btc_usdt_bids2[0], btc_usdt_bid_qty2[0]);
    printf("  BTC/USDT L2 bid: %.2f (6%% slippage!)\n", btc_usdt_bids2[1]);
    printf("  ETH/BTC ask:     %.5f (tight spread)\n", eth_btc_asks2[0]);
    printf("  ETH/USDT bid:    %.2f\n\n", eth_usdt_bids2[0]);

    triangle_exits_t plan2;
    memset(&plan2, 0, sizeof(plan2));
    plan2.start_ccy = start_ccy;
    plan2.mid_ccy = mid_ccy;
    plan2.end_ccy = end_ccy;
    plan2.valid = 1;

    risk_analyze_exit_with_depth(
        &plan2,
        1,
        holding_btc,
        fee_bps,
        snap_btc_usdt,
        snap_eth_usdt,
        snap_eth_btc,
        NULL
    );

    printf("Exit Analysis:\n");
    printf("  Direct (BTC→USDT):        %.2f USDT (edge=%.2f bps)\n",
           plan2.from_mid.direct_final_qty, plan2.from_mid.direct_edge_bps);
    printf("  Via (BTC→ETH→USDT):       %.2f USDT (edge=%.2f bps)\n",
           plan2.from_mid.via_final_qty, plan2.from_mid.via_edge_bps);
    printf("  Best path:                %s\n\n",
           plan2.from_mid.best_path == 1 ? "VIA ✓" : "DIRECT");

    // Expected: Via should be better because BTC/USDT has thin depth
    bool test2_pass = (plan2.from_mid.best_path == 1 &&
                       plan2.from_mid.via_final_qty > plan2.from_mid.direct_final_qty);
    printf("Result: %s\n\n", test2_pass ? "✓ PASS - Via path correctly chosen" : "✗ FAIL");

    printf("  Savings: %.2f USDT by using via path!\n",
           plan2.from_mid.via_final_qty - plan2.from_mid.direct_final_qty);

    depth_snapshot_free(snap_btc_usdt);
    depth_snapshot_free(snap_eth_btc);
    depth_snapshot_free(snap_eth_usdt);

    // =========================================================================
    // SUMMARY
    // =========================================================================
    printf("\n═══════════════════════════════════════════════════════════════════════════════\n");
    printf("SUMMARY\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");
    printf("  Test 1 (Direct better): %s\n", test1_pass ? "✓ PASS" : "✗ FAIL");
    printf("  Test 2 (Via better):    %s\n", test2_pass ? "✓ PASS" : "✗ FAIL");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");

    return (test1_pass && test2_pass) ? 0 : 1;
}
