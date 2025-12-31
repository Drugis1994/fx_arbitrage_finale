// Test for pair arb depth verification
// Ensures verify_pair_arb_depth() correctly simulates execution through order book
// and rejects false positives from illiquid markets

#include <cstdio>
#include <cstring>
#include <cstdlib>
#include <cassert>
#include "planning/pair_arb_planner.h"

// Helper to create a depth snapshot with given levels
static depth_snapshot_t* create_depth(size_t n_levels) {
    depth_snapshot_t* snap = depth_snapshot_create(n_levels);
    snap->ready = 1;
    return snap;
}

// Test 1: Verify profitable opportunity with good liquidity
static void test_profitable_with_liquidity() {
    printf("Test 1: Profitable opportunity with good liquidity... ");

    // Create buy venue depth (asks) - we want to BUY at 3000
    depth_snapshot_t* buy_depth = create_depth(10);
    buy_depth->asks[0] = {3000.0, 2.0};  // 2 ETH at 3000
    buy_depth->asks[1] = {3001.0, 3.0};  // 3 ETH at 3001
    buy_depth->asks[2] = {3002.0, 5.0};  // 5 ETH at 3002
    buy_depth->n_asks = 3;

    // Create sell venue depth (bids) - we want to SELL at 3050
    depth_snapshot_t* sell_depth = create_depth(10);
    sell_depth->bids[0] = {3050.0, 2.0};  // 2 ETH at 3050
    sell_depth->bids[1] = {3049.0, 3.0};  // 3 ETH at 3049
    sell_depth->bids[2] = {3048.0, 5.0};  // 5 ETH at 3048
    sell_depth->n_bids = 3;

    // Create result (as if from plan_pair_arbitrage)
    pair_arb_result result{};
    snprintf(result.pair, sizeof(result.pair), "ETH/USDT");
    result.buy_venue_id = 1;
    result.sell_venue_id = 2;
    result.buy_price = 3000.0;  // top-of-book
    result.sell_price = 3050.0;
    result.quantity = 1.0;  // Buy/sell 1 ETH
    result.buy_fee_bps = 10.0;  // 0.1% fee
    result.sell_fee_bps = 10.0;
    result.depth_verified = 0;

    // Verify - should pass
    int rc = verify_pair_arb_depth(&result, buy_depth, sell_depth, 5.0);
    (void)rc;  // Suppress unused warning in release builds

    assert(rc == 1);  // Should be profitable
    assert(result.depth_verified == 1);
    assert(result.buy_vwap == 3000.0);  // Should fill entirely at first level
    assert(result.sell_vwap == 3050.0);
    assert(result.buy_filled == 1.0);
    assert(result.sell_filled >= 0.95);  // At least 95% filled
    assert(result.depth_pnl > 0);
    printf("PASS (pnl=%.2f, spread=%.1f bps)\n", result.depth_pnl, result.depth_net_spread_bps);

    depth_snapshot_free(buy_depth);
    depth_snapshot_free(sell_depth);
}

// Test 2: Reject opportunity with insufficient liquidity (like ETH/DAI on Coinbase)
static void test_insufficient_liquidity() {
    printf("Test 2: Insufficient liquidity should fail... ");

    // Buy venue has very thin order book
    depth_snapshot_t* buy_depth = create_depth(10);
    buy_depth->asks[0] = {3000.0, 0.01};  // Only 0.01 ETH available
    buy_depth->n_asks = 1;

    // Sell venue is fine
    depth_snapshot_t* sell_depth = create_depth(10);
    sell_depth->bids[0] = {3500.0, 10.0};  // 10 ETH at great price
    sell_depth->n_bids = 1;

    pair_arb_result result{};
    snprintf(result.pair, sizeof(result.pair), "ETH/DAI");
    result.quantity = 1.0;  // Want 1 ETH but only 0.01 available
    result.buy_fee_bps = 10.0;
    result.sell_fee_bps = 10.0;

    int rc = verify_pair_arb_depth(&result, buy_depth, sell_depth, 5.0);
    (void)rc;

    assert(rc == -1);  // Should fail - insufficient liquidity
    assert(result.depth_verified == -1);
    printf("PASS (correctly rejected)\n");

    depth_snapshot_free(buy_depth);
    depth_snapshot_free(sell_depth);
}

// Test 3: Opportunity looks profitable top-of-book but unprofitable after walking depth
static void test_slippage_kills_profit() {
    printf("Test 3: Slippage makes opportunity unprofitable... ");

    // Buy venue - price degrades quickly
    depth_snapshot_t* buy_depth = create_depth(10);
    buy_depth->asks[0] = {3000.0, 0.1};   // 0.1 ETH at 3000
    buy_depth->asks[1] = {3050.0, 0.2};   // 0.2 ETH at 3050
    buy_depth->asks[2] = {3100.0, 0.3};   // 0.3 ETH at 3100
    buy_depth->asks[3] = {3150.0, 0.4};   // 0.4 ETH at 3150 (total: 1.0 ETH)
    buy_depth->n_asks = 4;

    // Sell venue - price also degrades
    depth_snapshot_t* sell_depth = create_depth(10);
    sell_depth->bids[0] = {3080.0, 0.1};  // 0.1 ETH at 3080
    sell_depth->bids[1] = {3070.0, 0.2};  // 0.2 ETH at 3070
    sell_depth->bids[2] = {3060.0, 0.3};  // 0.3 ETH at 3060
    sell_depth->bids[3] = {3050.0, 0.4};  // 0.4 ETH at 3050
    sell_depth->n_bids = 4;

    pair_arb_result result{};
    snprintf(result.pair, sizeof(result.pair), "ETH/USD");
    result.buy_venue_id = 1;
    result.sell_venue_id = 2;
    result.buy_price = 3000.0;   // top-of-book ask
    result.sell_price = 3080.0;  // top-of-book bid - looks profitable!
    result.quantity = 1.0;
    result.buy_fee_bps = 10.0;
    result.sell_fee_bps = 10.0;
    result.gross_spread_bps = 266.0;  // (3080/3000 - 1) * 10000

    int rc = verify_pair_arb_depth(&result, buy_depth, sell_depth, 100.0);  // Need 100 bps min
    (void)rc;

    // VWAP buy = (0.1*3000 + 0.2*3050 + 0.3*3100 + 0.4*3150) / 1.0 = 3100
    // VWAP sell = (0.1*3080 + 0.2*3070 + 0.3*3060 + 0.4*3050) / 1.0 = 3058
    // Net spread = (3058/3100 - 1) * 10000 = -135 bps (LOSS!)

    printf("VWAP buy=%.2f, sell=%.2f, depth_bps=%.1f... ",
           result.buy_vwap, result.sell_vwap, result.depth_net_spread_bps);

    assert(rc == 0);  // Not profitable after depth
    assert(result.depth_verified == 0);
    assert(result.depth_net_spread_bps < 100.0);  // Below threshold
    printf("PASS (correctly rejected - slippage too high)\n");

    depth_snapshot_free(buy_depth);
    depth_snapshot_free(sell_depth);
}

// Test 4: Empty order book
static void test_empty_book() {
    printf("Test 4: Empty order book should fail... ");

    depth_snapshot_t* buy_depth = create_depth(10);
    buy_depth->n_asks = 0;  // No asks

    depth_snapshot_t* sell_depth = create_depth(10);
    sell_depth->bids[0] = {3050.0, 1.0};
    sell_depth->n_bids = 1;

    pair_arb_result result{};
    result.quantity = 1.0;
    result.buy_fee_bps = 10.0;
    result.sell_fee_bps = 10.0;

    int rc = verify_pair_arb_depth(&result, buy_depth, sell_depth, 5.0);
    (void)rc;

    assert(rc == -1);
    assert(result.depth_verified == -1);
    printf("PASS\n");

    depth_snapshot_free(buy_depth);
    depth_snapshot_free(sell_depth);
}

int main() {
    printf("=== Pair Arb Depth Verification Tests ===\n\n");

    test_profitable_with_liquidity();
    test_insufficient_liquidity();
    test_slippage_kills_profit();
    test_empty_book();

    printf("\n=== All tests passed! ===\n");
    return 0;
}
