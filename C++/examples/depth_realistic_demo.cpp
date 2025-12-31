/**
 * Realistic Demo Test for Depth Simulation
 *
 * Simulates a complete triangular arbitrage: USDT → BTC → ETH → USDT
 * Using realistic market prices and order book depth as of late 2024:
 *   - BTC/USDT: ~97,000 USDT
 *   - ETH/USDT: ~3,500 USDT
 *   - ETH/BTC:  ~0.0361 BTC
 *
 * This test demonstrates:
 *   1. Realistic multi-level order books
 *   2. Correct inverted flag usage (1, 1, 0) for BUY/BUY/SELL
 *   3. VWAP calculation across depth levels
 *   4. Edge calculation with realistic fees (10bps per leg)
 *   5. Limiting leg detection
 *   6. depth_find_max_size for optimal sizing
 */

#include "risk_controller.h"
#include <cstdio>
#include <cmath>
#include <cstring>

// =============================================================================
// HELPER FUNCTIONS
// =============================================================================

static depth_snapshot_t* create_orderbook(
    int n_bids, const double *bid_prices, const double *bid_qtys,
    int n_asks, const double *ask_prices, const double *ask_qtys) {

    depth_snapshot_t *snap = depth_snapshot_create(50);
    snap->ready = 1;

    snap->n_bids = n_bids;
    for (int i = 0; i < n_bids; ++i) {
        snap->bids[i].price = bid_prices[i];
        snap->bids[i].quantity = bid_qtys[i];
    }

    snap->n_asks = n_asks;
    for (int i = 0; i < n_asks; ++i) {
        snap->asks[i].price = ask_prices[i];
        snap->asks[i].quantity = ask_qtys[i];
    }

    return snap;
}

static void print_orderbook(const char* pair, const depth_snapshot_t *snap) {
    printf("\n📊 %s Order Book:\n", pair);
    printf("   ASKS (sell orders):\n");
    for (int i = (int)snap->n_asks - 1; i >= 0; --i) {
        printf("      [%d] %.8f @ %.2f\n", i, snap->asks[i].quantity, snap->asks[i].price);
    }
    printf("   ------ spread ------\n");
    printf("   BIDS (buy orders):\n");
    for (size_t i = 0; i < snap->n_bids; ++i) {
        printf("      [%zu] %.8f @ %.2f\n", i, snap->bids[i].quantity, snap->bids[i].price);
    }
}

static void print_result(const depth_result_t *res, double start_qty, const char* start_ccy) {
    printf("\n📈 Simulation Results:\n");
    printf("   Start:          %.4f %s\n", start_qty, start_ccy);
    printf("   Final:          %.4f %s\n", res->final_qty, start_ccy);
    printf("   Realized PnL:   %.4f %s (%.2f bps)\n", res->realized_pnl, start_ccy, res->realized_edge_bps);
    printf("   VWAP Leg1:      %.4f\n", res->vwap_leg1);
    printf("   VWAP Leg2:      %.8f\n", res->vwap_leg2);
    printf("   VWAP Leg3:      %.4f\n", res->vwap_leg3);
    printf("   Max Start Qty:  %.4f (limited by leg %d)\n", res->max_start_qty, res->limiting_leg);
}

// =============================================================================
// DEMO 1: Profitable Triangle (USDT → BTC → ETH → USDT)
// =============================================================================

static bool demo_profitable_triangle() {
    printf("\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");
    printf("DEMO 1: Profitable Triangle Arbitrage (USDT → BTC → ETH → USDT)\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");

    // Scenario: Market inefficiency creates ~60bps opportunity (overcomes 30bps fees)
    // Fair value: BTC=97000, ETH=3500, ETH/BTC=0.0361
    // Mispricing: ETH/BTC is cheaper than theoretical (ETH cheaper in BTC terms)
    //             ETH/USDT bids are strong (ETH more expensive in USDT terms)
    // This creates the classic arb: buy cheap BTC→ETH leg, sell expensive ETH→USDT leg

    // LEG 1: BTC/USDT - We BUY BTC (walk asks)
    double btc_usdt_bids[] = {96990.00, 96980.00, 96970.00, 96950.00, 96900.00};
    double btc_usdt_bid_qty[] = {0.5, 0.8, 1.2, 2.0, 5.0};
    double btc_usdt_asks[] = {97000.00, 97010.00, 97025.00, 97050.00, 97100.00};
    double btc_usdt_ask_qty[] = {0.5, 0.8, 1.2, 2.0, 5.0};

    // LEG 2: ETH/BTC - We BUY ETH (walk asks)
    // MISPRICED: ETH is CHEAP in BTC terms (0.0355 vs fair 0.0361)
    double eth_btc_bids[] = {0.03540, 0.03535, 0.03530, 0.03520, 0.03500};
    double eth_btc_bid_qty[] = {5.0, 8.0, 12.0, 20.0, 50.0};
    double eth_btc_asks[] = {0.03550, 0.03555, 0.03560, 0.03570, 0.03590};  // Cheap ETH!
    double eth_btc_ask_qty[] = {5.0, 8.0, 12.0, 20.0, 50.0};

    // LEG 3: ETH/USDT - We SELL ETH (walk bids)
    // MISPRICED: Strong bids at 3550+ (vs fair 3500)
    double eth_usdt_bids[] = {3550.00, 3548.00, 3545.00, 3540.00, 3530.00};  // Strong bids!
    double eth_usdt_bid_qty[] = {10.0, 15.0, 25.0, 40.0, 100.0};
    double eth_usdt_asks[] = {3552.00, 3555.00, 3560.00, 3570.00, 3590.00};
    double eth_usdt_ask_qty[] = {10.0, 15.0, 25.0, 40.0, 100.0};

    depth_snapshot_t *snap_btc_usdt = create_orderbook(5, btc_usdt_bids, btc_usdt_bid_qty, 5, btc_usdt_asks, btc_usdt_ask_qty);
    depth_snapshot_t *snap_eth_btc = create_orderbook(5, eth_btc_bids, eth_btc_bid_qty, 5, eth_btc_asks, eth_btc_ask_qty);
    depth_snapshot_t *snap_eth_usdt = create_orderbook(5, eth_usdt_bids, eth_usdt_bid_qty, 5, eth_usdt_asks, eth_usdt_ask_qty);

    print_orderbook("BTC/USDT (Leg1: BUY BTC)", snap_btc_usdt);
    print_orderbook("ETH/BTC (Leg2: BUY ETH)", snap_eth_btc);
    print_orderbook("ETH/USDT (Leg3: SELL ETH)", snap_eth_usdt);

    printf("\n🔄 Triangle Flow: USDT → BTC → ETH → USDT\n");
    printf("   Inverted flags: (1, 1, 0) = BUY/BUY/SELL\n");
    printf("   Leg1: BUY BTC with USDT (walk asks)\n");
    printf("   Leg2: BUY ETH with BTC (walk asks)\n");
    printf("   Leg3: SELL ETH for USDT (walk bids)\n");

    // Start with 50,000 USDT
    double start_qty = 50000.0;
    double fee_bps = 10.0;  // 10bps per leg (typical Binance VIP fee)

    printf("\n💰 Starting with: %.2f USDT\n", start_qty);
    printf("   Fees: %.1f bps per leg (%.1f bps total)\n", fee_bps, fee_bps * 3);

    depth_result_t result;
    int ret = depth_simulate_route(
        0, 1, 0,           // currency indices (USDT=0, BTC=1, ETH=2) - we return to USDT
        start_qty,
        snap_btc_usdt,     // Leg1: BTC/USDT
        snap_eth_btc,      // Leg2: ETH/BTC
        snap_eth_usdt,     // Leg3: ETH/USDT
        1, 1, 0,           // inverted: BUY/BUY/SELL
        fee_bps, fee_bps, fee_bps,
        0.0, 0.0, 0.0,     // step_sizes (no quantization in demo)
        &result
    );

    print_result(&result, start_qty, "USDT");

    // Verify the math manually
    printf("\n🧮 Manual Verification:\n");
    // Leg1: 50000 USDT → BTC at ~97000 = ~0.515 BTC
    double btc_bought = (start_qty * (1.0 - fee_bps/10000.0)) / result.vwap_leg1;
    printf("   Leg1: %.2f USDT → %.6f BTC at VWAP %.2f\n", start_qty, btc_bought, result.vwap_leg1);
    // Leg2: 0.515 BTC → ETH at ~0.0361 = ~14.27 ETH
    double eth_bought = (btc_bought * (1.0 - fee_bps/10000.0)) / result.vwap_leg2;
    printf("   Leg2: %.6f BTC → %.4f ETH at VWAP %.8f\n", btc_bought, eth_bought, result.vwap_leg2);
    // Leg3: 14.27 ETH → USDT at ~3510 = ~50080 USDT
    double final_usdt = eth_bought * result.vwap_leg3 * (1.0 - fee_bps/10000.0);
    printf("   Leg3: %.4f ETH → %.2f USDT at VWAP %.2f\n", eth_bought, final_usdt, result.vwap_leg3);

    depth_snapshot_free(snap_btc_usdt);
    depth_snapshot_free(snap_eth_btc);
    depth_snapshot_free(snap_eth_usdt);

    bool passed = (ret == 1 && result.realized_edge_bps > 0);
    printf("\n%s Demo 1: %s (edge=%.2f bps)\n",
           passed ? "✓" : "✗",
           passed ? "PROFITABLE" : "FAILED",
           result.realized_edge_bps);

    return passed;
}

// =============================================================================
// DEMO 2: Depth-Limited Trade (finds optimal size)
// =============================================================================

static bool demo_find_optimal_size() {
    printf("\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");
    printf("DEMO 2: Find Optimal Trade Size (depth_find_max_size)\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");

    // Same books but we'll use depth_find_max_size to find optimal sizing

    // LEG 1: BTC/USDT
    double btc_usdt_bids[] = {96990.00, 96980.00, 96970.00};
    double btc_usdt_bid_qty[] = {0.5, 0.8, 1.2};
    double btc_usdt_asks[] = {97000.00, 97020.00, 97050.00};
    double btc_usdt_ask_qty[] = {0.3, 0.5, 1.0};  // Limited liquidity!

    // LEG 2: ETH/BTC
    double eth_btc_bids[] = {0.03600, 0.03590, 0.03580};
    double eth_btc_bid_qty[] = {5.0, 8.0, 12.0};
    double eth_btc_asks[] = {0.03605, 0.03615, 0.03630};
    double eth_btc_ask_qty[] = {3.0, 5.0, 10.0};

    // LEG 3: ETH/USDT - Good bids (arb source)
    double eth_usdt_bids[] = {3515.00, 3510.00, 3505.00};
    double eth_usdt_bid_qty[] = {8.0, 12.0, 20.0};
    double eth_usdt_asks[] = {3518.00, 3525.00, 3535.00};
    double eth_usdt_ask_qty[] = {8.0, 12.0, 20.0};

    depth_snapshot_t *snap1 = create_orderbook(3, btc_usdt_bids, btc_usdt_bid_qty, 3, btc_usdt_asks, btc_usdt_ask_qty);
    depth_snapshot_t *snap2 = create_orderbook(3, eth_btc_bids, eth_btc_bid_qty, 3, eth_btc_asks, eth_btc_ask_qty);
    depth_snapshot_t *snap3 = create_orderbook(3, eth_usdt_bids, eth_usdt_bid_qty, 3, eth_usdt_asks, eth_usdt_ask_qty);

    printf("\n📊 Order Books (limited liquidity on Leg1):\n");
    print_orderbook("BTC/USDT", snap1);
    print_orderbook("ETH/BTC", snap2);
    print_orderbook("ETH/USDT", snap3);

    double fee_bps = 10.0;
    double min_edge_bps = 5.0;    // Minimum acceptable edge
    double max_start_qty = 100000.0;  // Max we'd want to trade
    double min_start_qty = 100.0;     // Min order size

    printf("\n🎯 Finding optimal size with constraints:\n");
    printf("   Min edge:      %.1f bps\n", min_edge_bps);
    printf("   Max start qty: %.0f USDT\n", max_start_qty);
    printf("   Min start qty: %.0f USDT\n", min_start_qty);
    printf("   Fees:          %.1f bps per leg\n", fee_bps);

    depth_result_t result;
    double optimal_qty = depth_find_max_size(
        snap1, snap2, snap3,
        1, 1, 0,              // inverted: BUY/BUY/SELL
        fee_bps,
        min_edge_bps,
        max_start_qty,
        min_start_qty,
        0.0, 0.0, 0.0,        // step_sizes (no quantization in demo)
        &result
    );

    printf("\n📊 Optimal Size Found:\n");
    printf("   Optimal start qty: %.2f USDT\n", optimal_qty);
    if (optimal_qty > 0) {
        printf("   Expected final:    %.2f USDT\n", result.final_qty);
        printf("   Expected edge:     %.2f bps\n", result.realized_edge_bps);
        printf("   Expected PnL:      %.2f USDT\n", result.realized_pnl);
        printf("   Limiting leg:      %d\n", result.limiting_leg);
    }

    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    bool passed = (optimal_qty > 0 && result.realized_edge_bps >= min_edge_bps);
    printf("\n%s Demo 2: %s\n", passed ? "✓" : "✗", passed ? "PASSED" : "FAILED");

    return passed;
}

// =============================================================================
// DEMO 3: Edge Erosion (large order kills profitability)
// =============================================================================

static bool demo_edge_erosion() {
    printf("\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");
    printf("DEMO 3: Edge Erosion (large order kills profitability)\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");

    // Setup: L1 looks profitable but depth kills it

    // LEG 1: BTC/USDT - Great L1, bad depth
    double btc_usdt_bids[] = {96990.00};
    double btc_usdt_bid_qty[] = {1.0};
    double btc_usdt_asks[] = {97000.00, 97100.00, 97300.00, 97600.00};  // Sparse depth
    double btc_usdt_ask_qty[] = {0.1, 0.2, 0.3, 0.5};

    // LEG 2: ETH/BTC
    double eth_btc_bids[] = {0.03590};
    double eth_btc_bid_qty[] = {10.0};
    double eth_btc_asks[] = {0.03600, 0.03650, 0.03720, 0.03800};
    double eth_btc_ask_qty[] = {1.0, 2.0, 3.0, 5.0};

    // LEG 3: ETH/USDT - Decent bids
    double eth_usdt_bids[] = {3515.00, 3505.00, 3490.00, 3470.00};
    double eth_usdt_bid_qty[] = {2.0, 4.0, 6.0, 10.0};
    double eth_usdt_asks[] = {3520.00};
    double eth_usdt_ask_qty[] = {20.0};

    depth_snapshot_t *snap1 = create_orderbook(1, btc_usdt_bids, btc_usdt_bid_qty, 4, btc_usdt_asks, btc_usdt_ask_qty);
    depth_snapshot_t *snap2 = create_orderbook(1, eth_btc_bids, eth_btc_bid_qty, 4, eth_btc_asks, eth_btc_ask_qty);
    depth_snapshot_t *snap3 = create_orderbook(4, eth_usdt_bids, eth_usdt_bid_qty, 1, eth_usdt_asks, eth_usdt_ask_qty);

    double fee_bps = 10.0;

    // Small order (should be profitable at L1)
    printf("\n📊 Small Order (1,000 USDT) - L1 execution:\n");
    depth_result_t small_result;
    depth_simulate_route(0, 1, 0, 1000.0, snap1, snap2, snap3, 1, 1, 0, fee_bps, fee_bps, fee_bps, 0.0, 0.0, 0.0, &small_result);
    printf("   Edge: %.2f bps, PnL: %.2f USDT\n", small_result.realized_edge_bps, small_result.realized_pnl);

    // Medium order (slippage starts)
    printf("\n📊 Medium Order (10,000 USDT) - Some slippage:\n");
    depth_result_t medium_result;
    depth_simulate_route(0, 1, 0, 10000.0, snap1, snap2, snap3, 1, 1, 0, fee_bps, fee_bps, fee_bps, 0.0, 0.0, 0.0, &medium_result);
    printf("   Edge: %.2f bps, PnL: %.2f USDT\n", medium_result.realized_edge_bps, medium_result.realized_pnl);

    // Large order (depth kills it)
    printf("\n📊 Large Order (50,000 USDT) - Deep slippage:\n");
    depth_result_t large_result;
    depth_simulate_route(0, 1, 0, 50000.0, snap1, snap2, snap3, 1, 1, 0, fee_bps, fee_bps, fee_bps, 0.0, 0.0, 0.0, &large_result);
    printf("   Edge: %.2f bps, PnL: %.2f USDT\n", large_result.realized_edge_bps, large_result.realized_pnl);
    printf("   Limiting leg: %d\n", large_result.limiting_leg);

    printf("\n📉 Edge Erosion Summary:\n");
    printf("   1K USDT:  %+.2f bps\n", small_result.realized_edge_bps);
    printf("   10K USDT: %+.2f bps\n", medium_result.realized_edge_bps);
    printf("   50K USDT: %+.2f bps\n", large_result.realized_edge_bps);

    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    // Should show decreasing edge as size increases
    bool passed = (small_result.realized_edge_bps > medium_result.realized_edge_bps &&
                   medium_result.realized_edge_bps > large_result.realized_edge_bps);
    printf("\n%s Demo 3: Edge erosion %s\n", passed ? "✓" : "✗", passed ? "demonstrated" : "unexpected");

    return passed;
}

// =============================================================================
// DEMO 4: Real-World Scenario (typical Binance BTC-ETH-USDT triangle)
// =============================================================================

static bool demo_realworld_scenario() {
    printf("\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");
    printf("DEMO 4: Real-World Binance Scenario\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");

    // Actual realistic Binance depth (simplified)
    // Data resembles real order book structure

    printf("\n📋 Scenario:\n");
    printf("   Exchange:  Binance\n");
    printf("   Triangle:  USDT → BTC → ETH → USDT\n");
    printf("   Trade Size: 25,000 USDT\n");
    printf("   Fee Tier:  10 bps (VIP 1)\n");

    // BTC/USDT - Typical Binance depth
    double btc_usdt_bids[] = {96995.50, 96994.00, 96992.50, 96990.00, 96985.00, 96980.00};
    double btc_usdt_bid_qty[] = {0.234, 0.512, 0.891, 1.245, 2.100, 3.500};
    double btc_usdt_asks[] = {96996.00, 96997.50, 96999.00, 97001.00, 97005.00, 97010.00};
    double btc_usdt_ask_qty[] = {0.187, 0.423, 0.756, 1.102, 1.890, 3.200};

    // ETH/BTC - Typical cross-pair depth
    double eth_btc_bids[] = {0.036050, 0.036045, 0.036040, 0.036030, 0.036015, 0.036000};
    double eth_btc_bid_qty[] = {4.5, 8.2, 12.7, 18.9, 28.3, 45.0};
    double eth_btc_asks[] = {0.036055, 0.036060, 0.036070, 0.036085, 0.036100, 0.036120};
    double eth_btc_ask_qty[] = {3.8, 7.1, 11.2, 16.5, 25.0, 40.0};

    // ETH/USDT - Typical USD-quote depth
    double eth_usdt_bids[] = {3498.50, 3498.00, 3497.50, 3497.00, 3496.00, 3495.00};
    double eth_usdt_bid_qty[] = {5.2, 9.8, 15.3, 22.1, 35.0, 55.0};
    double eth_usdt_asks[] = {3499.00, 3499.50, 3500.00, 3500.50, 3501.50, 3503.00};
    double eth_usdt_ask_qty[] = {4.7, 8.9, 14.1, 20.5, 32.0, 50.0};

    depth_snapshot_t *snap1 = create_orderbook(6, btc_usdt_bids, btc_usdt_bid_qty, 6, btc_usdt_asks, btc_usdt_ask_qty);
    depth_snapshot_t *snap2 = create_orderbook(6, eth_btc_bids, eth_btc_bid_qty, 6, eth_btc_asks, eth_btc_ask_qty);
    depth_snapshot_t *snap3 = create_orderbook(6, eth_usdt_bids, eth_usdt_bid_qty, 6, eth_usdt_asks, eth_usdt_ask_qty);

    // Calculate theoretical edge at L1
    double l1_btc_ask = btc_usdt_asks[0];
    double l1_eth_btc_ask = eth_btc_asks[0];
    double l1_eth_usdt_bid = eth_usdt_bids[0];

    double l1_theoretical = (1.0 / l1_btc_ask) * (1.0 / l1_eth_btc_ask) * l1_eth_usdt_bid;
    double l1_edge_bps = (l1_theoretical - 1.0) * 10000.0;

    printf("\n📊 L1 Analysis:\n");
    printf("   BTC/USDT ask:   %.2f\n", l1_btc_ask);
    printf("   ETH/BTC ask:    %.6f\n", l1_eth_btc_ask);
    printf("   ETH/USDT bid:   %.2f\n", l1_eth_usdt_bid);
    printf("   L1 Theoretical: %.6f (%.2f bps before fees)\n", l1_theoretical, l1_edge_bps);

    double fee_bps = 10.0;
    double start_qty = 25000.0;

    depth_result_t result;
    int ret = depth_simulate_route(0, 1, 0, start_qty, snap1, snap2, snap3, 1, 1, 0, fee_bps, fee_bps, fee_bps, 0.0, 0.0, 0.0, &result);

    printf("\n📈 Simulation at %.0f USDT:\n", start_qty);
    printf("   Final:        %.2f USDT\n", result.final_qty);
    printf("   PnL:          %.2f USDT\n", result.realized_pnl);
    printf("   Edge:         %.2f bps\n", result.realized_edge_bps);
    printf("   VWAP Leg1:    %.2f (vs L1: %.2f, slip: %.2f bps)\n",
           result.vwap_leg1, l1_btc_ask, (result.vwap_leg1/l1_btc_ask - 1.0) * 10000.0);
    printf("   VWAP Leg2:    %.6f (vs L1: %.6f, slip: %.2f bps)\n",
           result.vwap_leg2, l1_eth_btc_ask, (result.vwap_leg2/l1_eth_btc_ask - 1.0) * 10000.0);
    printf("   VWAP Leg3:    %.2f (vs L1: %.2f, slip: %.2f bps)\n",
           result.vwap_leg3, l1_eth_usdt_bid, (l1_eth_usdt_bid/result.vwap_leg3 - 1.0) * 10000.0);
    printf("   Limiting leg: %d\n", result.limiting_leg);

    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    bool passed = (ret == 1);
    printf("\n%s Demo 4: Real-world simulation %s\n", passed ? "✓" : "✗", passed ? "completed" : "failed");

    return passed;
}

// =============================================================================
// MAIN
// =============================================================================

int main() {
    printf("\n");
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║           DEPTH SIMULATION REALISTIC DEMO TEST                               ║\n");
    printf("║           Triangle: USDT → BTC → ETH → USDT                                  ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n");

    int passed = 0;
    int total = 0;

    total++; if (demo_profitable_triangle()) passed++;
    total++; if (demo_find_optimal_size()) passed++;
    total++; if (demo_edge_erosion()) passed++;
    total++; if (demo_realworld_scenario()) passed++;

    printf("\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");
    printf("SUMMARY: %d/%d demos passed\n", passed, total);
    printf("═══════════════════════════════════════════════════════════════════════════════\n");

    if (passed == total) {
        printf("\n✓ All demos passed! Depth simulation is working correctly.\n\n");
        return 0;
    } else {
        printf("\n✗ Some demos failed. Review output above.\n\n");
        return 1;
    }
}
