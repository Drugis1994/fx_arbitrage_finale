/**
 * Unit tests for depth_model.cpp depth simulation
 *
 * Tests:
 * 1. VWAP calculation correctness
 * 2. Partial liquidity detection
 * 3. Edge erosion under size
 * 4. Limiting leg identification
 * 5. Fee impact on multi-leg routes
 * 6. Empty book handling
 */

#include "risk_controller.h"
#include <cstdio>
#include <cmath>
#include <cstring>

// Test result tracking
typedef struct {
    int passed;
    int failed;
    char last_error[256];
} TestResult;

static void test_pass(TestResult &tr, const char *name) {
    tr.passed++;
    fprintf(stdout, "✓ %s\n", name);
}

static void test_fail(TestResult &tr, const char *name, const char *reason) {
    tr.failed++;
    snprintf(tr.last_error, sizeof(tr.last_error), "%s", reason);
    fprintf(stderr, "✗ %s: %s\n", name, reason);
}

// Helper: Create depth snapshot with synthetic data
static depth_snapshot_t* create_test_snapshot(
    int n_bids, const double *bid_prices, const double *bid_qtys,
    int n_asks, const double *ask_prices, const double *ask_qtys) {

    depth_snapshot_t *snap = depth_snapshot_create(100);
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

// Test 1: VWAP calculation correctness
static bool test_vwap_calculation(TestResult &tr) {
    // Scenario: BUY 15 BTC at prices: 50000 (10 BTC), 50100 (10 BTC)
    // Expected VWAP: (10*50000 + 5*50100) / 15 = 50033.33
    // For inverted=1 (BUY), start_qty is QUOTE amount to spend
    // To buy 15 BTC: need 10*50000 + 5*50100 = 750500 USDT

    double bid_prices[] = {49900};
    double bid_qtys[] = {100.0};
    double ask_prices[] = {50000, 50100, 50200};
    double ask_qtys[] = {10.0, 10.0, 10.0};

    depth_snapshot_t *snap1 = create_test_snapshot(1, bid_prices, bid_qtys, 3, ask_prices, ask_qtys);

    // Leg2/Leg3: Create trivial books (not testing these)
    double trivial_bid[] = {1.0};
    double trivial_bid_qty[] = {1000000.0};  // Plenty of liquidity
    double trivial_ask[] = {1.0};
    double trivial_ask_qty[] = {1000000.0};
    depth_snapshot_t *snap2 = create_test_snapshot(1, trivial_bid, trivial_bid_qty, 1, trivial_ask, trivial_ask_qty);
    depth_snapshot_t *snap3 = create_test_snapshot(1, trivial_bid, trivial_bid_qty, 1, trivial_ask, trivial_ask_qty);

    depth_result_t res;
    // inverted flags: 1,1,0 = BUY/BUY/SELL (asks/asks/bids)
    // inverted=1 means BUY (walk asks), inverted=0 means SELL (walk bids)
    // start_qty = 750500 USDT to buy ~15 BTC across multiple levels
    int ret = depth_simulate_route(0, 1, 0, 750500.0, snap1, snap2, snap3, 1, 1, 0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &res);

    // Expected VWAP1: (10*50000 + 5*50100) / 15 = 50033.33
    double expected_vwap = (10.0 * 50000.0 + 5.0 * 50100.0) / 15.0;
    double vwap_diff = fabs(res.vwap_leg1 - expected_vwap);

    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    if (vwap_diff < 0.01) {
        test_pass(tr, "VWAP calculation correctness");
        return true;
    } else {
        char err[256];
        snprintf(err, sizeof(err), "Expected VWAP %.2f, got %.2f", expected_vwap, res.vwap_leg1);
        test_fail(tr, "VWAP calculation correctness", err);
        return false;
    }
}

// Test 2: Partial liquidity detection (insufficient depth on leg2)
static bool test_partial_liquidity(TestResult &tr) {
    // Scenario: Triangle USD → BTC → ETH → USD
    // Leg1: Buy 10 BTC at 1.0 USD/BTC (spend 10 USD, get 10 BTC)
    // Leg2: Buy ETH with 10 BTC at 0.1 BTC/ETH (need 10 BTC, but only 5 ETH available = can only spend 0.5 BTC)
    // This makes leg2 the limiting factor

    double bid_prices1[] = {0.99};
    double bid_qtys1[] = {100.0};
    double ask_prices1[] = {1.0};      // 1.0 USD per BTC
    double ask_qtys1[] = {100.0};      // Plenty of BTC available

    double bid_prices2[] = {0.09};
    double bid_qtys2[] = {100.0};
    double ask_prices2[] = {0.1};      // 0.1 BTC per ETH
    double ask_qtys2[] = {5.0};        // LIMITED: only 5 ETH available (= 0.5 BTC worth)

    double bid_prices3[] = {10.0};     // 10 USD per ETH (when selling ETH)
    double bid_qtys3[] = {100.0};
    double ask_prices3[] = {10.1};
    double ask_qtys3[] = {100.0};

    depth_snapshot_t *snap1 = create_test_snapshot(1, bid_prices1, bid_qtys1, 1, ask_prices1, ask_qtys1);
    depth_snapshot_t *snap2 = create_test_snapshot(1, bid_prices2, bid_qtys2, 1, ask_prices2, ask_qtys2);
    depth_snapshot_t *snap3 = create_test_snapshot(1, bid_prices3, bid_qtys3, 1, ask_prices3, ask_qtys3);

    depth_result_t res;
    // Start with 10 USD, buy BTC, then try to buy ETH (but leg2 limited to 5 ETH)
    // inverted=1 means BUY (walk asks), inverted=0 means SELL (walk bids)
    int ret = depth_simulate_route(0, 1, 2, 10.0, snap1, snap2, snap3, 1, 1, 0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &res);

    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    // Leg2 should be limiting leg (leg2 only has 5 ETH, needs more)
    if (res.limiting_leg == 2) {
        test_pass(tr, "Partial liquidity detection");
        return true;
    } else {
        char err[256];
        snprintf(err, sizeof(err), "Expected limiting_leg=2, got %d (vwap2=%.4f, filled qty_mid should be limited)",
                 res.limiting_leg, res.vwap_leg2);
        test_fail(tr, "Partial liquidity detection", err);
        return false;
    }
}

// Test 3: Edge erosion under size (L1 looks good, depth kills edge)
static bool test_edge_erosion(TestResult &tr) {
    // Scenario:
    // L1: BTC/USD ask=50000, ETH/USD ask=3000, BTC/ETH bid=16.8
    // Triangle: USD → BTC → ETH → USD
    // L1 edge: (1/50000) * (1/3000) * 16.8 = 1.12e-7 * 16.8 = 1.88e-6 (break-even)
    // But with slippage in depth, should lose money

    // Leg1: BUY BTC with USD (asks ascending)
    double ask_prices1[] = {50000, 51000, 52000};
    double ask_qtys1[] = {0.1, 0.1, 10.0};
    double bid_prices1[] = {49900};
    double bid_qtys1[] = {10.0};

    // Leg2: BUY ETH with BTC (asks ascending)
    double ask_prices2[] = {0.06, 0.061, 0.062};  // ETH price in BTC
    double ask_qtys2[] = {1.0, 1.0, 10.0};
    double bid_prices2[] = {0.059};
    double bid_qtys2[] = {10.0};

    // Leg3: SELL ETH for USD (bids descending)
    double bid_prices3[] = {3000, 2990, 2980};
    double bid_qtys3[] = {1.0, 1.0, 10.0};
    double ask_prices3[] = {3010};
    double ask_qtys3[] = {10.0};

    depth_snapshot_t *snap1 = create_test_snapshot(1, bid_prices1, bid_qtys1, 3, ask_prices1, ask_qtys1);
    depth_snapshot_t *snap2 = create_test_snapshot(1, bid_prices2, bid_qtys2, 3, ask_prices2, ask_qtys2);
    depth_snapshot_t *snap3 = create_test_snapshot(1, bid_prices3, bid_qtys3, 3, ask_prices3, ask_qtys3);

    depth_result_t res;
    // inverted=1 means BUY (walk asks), inverted=0 means SELL (walk bids)
    int ret = depth_simulate_route(0, 1, 0, 1000.0, snap1, snap2, snap3, 1, 1, 0, 10.0, 10.0, 10.0, 0.0, 0.0, 0.0, &res);  // 10bps fees per leg

    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    // Should show negative edge (edge erosion from depth + fees)
    if (res.realized_edge_bps < 0.0) {
        test_pass(tr, "Edge erosion under size");
        return true;
    } else {
        char err[256];
        snprintf(err, sizeof(err), "Expected negative edge, got %.2f bps", res.realized_edge_bps);
        test_fail(tr, "Edge erosion under size", err);
        return false;
    }
}

// Test 4: Limiting leg identification (leg 1 runs out first)
static bool test_limiting_leg_identification(TestResult &tr) {
    // Scenario: Leg1 has only 10 units, others have 100

    double bid_prices1[] = {49900};
    double bid_qtys1[] = {100.0};
    double ask_prices1[] = {50000};
    double ask_qtys1[] = {10.0};  // LIMITED

    double bid_prices2[] = {0.99};
    double bid_qtys2[] = {100.0};
    double ask_prices2[] = {1.01};
    double ask_qtys2[] = {100.0};  // Plenty

    double bid_prices3[] = {50000};
    double bid_qtys3[] = {100.0};  // Plenty
    double ask_prices3[] = {50100};
    double ask_qtys3[] = {100.0};

    depth_snapshot_t *snap1 = create_test_snapshot(1, bid_prices1, bid_qtys1, 1, ask_prices1, ask_qtys1);
    depth_snapshot_t *snap2 = create_test_snapshot(1, bid_prices2, bid_qtys2, 1, ask_prices2, ask_qtys2);
    depth_snapshot_t *snap3 = create_test_snapshot(1, bid_prices3, bid_qtys3, 1, ask_prices3, ask_qtys3);

    depth_result_t res;
    // inverted=1 means BUY (walk asks), inverted=0 means SELL (walk bids)
    int ret = depth_simulate_route(0, 1, 0, 100.0, snap1, snap2, snap3, 1, 1, 0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &res);

    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    if (res.limiting_leg == 1) {
        test_pass(tr, "Limiting leg identification");
        return true;
    } else {
        char err[256];
        snprintf(err, sizeof(err), "Expected limiting_leg=1, got %d", res.limiting_leg);
        test_fail(tr, "Limiting leg identification", err);
        return false;
    }
}

// Test 5: Fee impact on multi-leg routes
static bool test_fee_impact(TestResult &tr) {
    // Scenario: Perfect 1:1:1 pricing, but fees kill profitability
    // Without fees: break-even
    // With 10bps fees per leg: should lose ~30bps

    double bid_prices[] = {0.99};
    double bid_qtys[] = {100.0};
    double ask_prices[] = {1.01};
    double ask_qtys[] = {100.0};

    depth_snapshot_t *snap1 = create_test_snapshot(1, bid_prices, bid_qtys, 1, ask_prices, ask_qtys);
    depth_snapshot_t *snap2 = create_test_snapshot(1, bid_prices, bid_qtys, 1, ask_prices, ask_qtys);
    depth_snapshot_t *snap3 = create_test_snapshot(1, bid_prices, bid_qtys, 1, ask_prices, ask_qtys);

    depth_result_t res_no_fees, res_with_fees;

    // No fees - inverted=1 means BUY (walk asks), inverted=0 means SELL (walk bids)
    depth_simulate_route(0, 1, 0, 100.0, snap1, snap2, snap3, 1, 1, 0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &res_no_fees);

    // With 10bps fees per leg (30bps total)
    depth_simulate_route(0, 1, 0, 100.0, snap1, snap2, snap3, 1, 1, 0, 10.0, 10.0, 10.0, 0.0, 0.0, 0.0, &res_with_fees);

    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    // Fee impact should be ~30bps (3 legs * 10bps)
    double fee_impact_bps = res_no_fees.realized_edge_bps - res_with_fees.realized_edge_bps;

    if (fabs(fee_impact_bps - 30.0) < 5.0) {  // Allow 5bps tolerance for rounding
        test_pass(tr, "Fee impact on multi-leg routes");
        return true;
    } else {
        char err[256];
        snprintf(err, sizeof(err), "Expected ~30bps fee impact, got %.2f bps", fee_impact_bps);
        test_fail(tr, "Fee impact on multi-leg routes", err);
        return false;
    }
}

// Test 6: Empty book handling (should fail gracefully)
static bool test_empty_book_handling(TestResult &tr) {
    // Scenario: Leg2 has empty order book (should return 0 = failure)

    double bid_prices1[] = {49900};
    double bid_qtys1[] = {100.0};
    double ask_prices1[] = {50000};
    double ask_qtys1[] = {100.0};

    depth_snapshot_t *snap1 = create_test_snapshot(1, bid_prices1, bid_qtys1, 1, ask_prices1, ask_qtys1);
    depth_snapshot_t *snap2 = depth_snapshot_create(100);  // EMPTY BOOK
    snap2->ready = 1;
    snap2->n_bids = 0;
    snap2->n_asks = 0;

    double bid_prices3[] = {50000};
    double bid_qtys3[] = {100.0};
    double ask_prices3[] = {50100};
    double ask_qtys3[] = {100.0};
    depth_snapshot_t *snap3 = create_test_snapshot(1, bid_prices3, bid_qtys3, 1, ask_prices3, ask_qtys3);

    depth_result_t res;
    // inverted=1 means BUY (walk asks), inverted=0 means SELL (walk bids)
    int ret = depth_simulate_route(0, 1, 0, 100.0, snap1, snap2, snap3, 1, 1, 0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &res);

    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    if (ret == 0) {
        test_pass(tr, "Empty book handling");
        return true;
    } else {
        char err[256];
        snprintf(err, sizeof(err), "Expected failure (ret=0), got ret=%d", ret);
        test_fail(tr, "Empty book handling", err);
        return false;
    }
}

// Test 7: Large order consuming multiple depth levels
static bool test_large_order_multiple_levels(TestResult &tr) {
    // Scenario: Order consumes 3 depth levels
    // Asks: 50000 (10 BTC), 50100 (10 BTC), 50200 (10 BTC)
    // Order: 25 BTC
    // Expected VWAP: (10*50000 + 10*50100 + 5*50200) / 25 = 50080
    // For inverted=1 (BUY), start_qty is QUOTE amount to spend
    // To buy 25 BTC: need 10*50000 + 10*50100 + 5*50200 = 1252000 USDT

    double bid_prices[] = {49900};
    double bid_qtys[] = {100.0};
    double ask_prices[] = {50000, 50100, 50200, 50300};
    double ask_qtys[] = {10.0, 10.0, 10.0, 10.0};

    depth_snapshot_t *snap1 = create_test_snapshot(1, bid_prices, bid_qtys, 4, ask_prices, ask_qtys);

    // Trivial books for leg2/leg3
    double trivial_bid[] = {1.0};
    double trivial_bid_qty[] = {10000000.0};  // Plenty of liquidity
    double trivial_ask[] = {1.0};
    double trivial_ask_qty[] = {10000000.0};
    depth_snapshot_t *snap2 = create_test_snapshot(1, trivial_bid, trivial_bid_qty, 1, trivial_ask, trivial_ask_qty);
    depth_snapshot_t *snap3 = create_test_snapshot(1, trivial_bid, trivial_bid_qty, 1, trivial_ask, trivial_ask_qty);

    depth_result_t res;
    // inverted=1 means BUY (walk asks), inverted=0 means SELL (walk bids)
    // start_qty = 1252000 USDT to buy ~25 BTC across multiple levels
    int ret = depth_simulate_route(0, 1, 0, 1252000.0, snap1, snap2, snap3, 1, 1, 0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &res);

    // Expected VWAP: (10*50000 + 10*50100 + 5*50200) / 25 = 50080
    double expected_vwap = (10.0 * 50000.0 + 10.0 * 50100.0 + 5.0 * 50200.0) / 25.0;
    double vwap_diff = fabs(res.vwap_leg1 - expected_vwap);

    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    if (vwap_diff < 1.0) {
        test_pass(tr, "Large order consuming multiple depth levels");
        return true;
    } else {
        char err[256];
        snprintf(err, sizeof(err), "Expected VWAP %.2f, got %.2f", expected_vwap, res.vwap_leg1);
        test_fail(tr, "Large order consuming multiple depth levels", err);
        return false;
    }
}

int main() {
    TestResult tr = {0, 0, ""};

    fprintf(stdout, "\n=== Depth Simulation Unit Tests ===\n\n");

    test_vwap_calculation(tr);
    test_partial_liquidity(tr);
    test_edge_erosion(tr);
    test_limiting_leg_identification(tr);
    test_fee_impact(tr);
    test_empty_book_handling(tr);
    test_large_order_multiple_levels(tr);

    fprintf(stdout, "\n=== Test Summary ===\n");
    fprintf(stdout, "Passed: %d\n", tr.passed);
    fprintf(stdout, "Failed: %d\n", tr.failed);

    if (tr.failed > 0) {
        fprintf(stdout, "\nLast error: %s\n", tr.last_error);
        return 1;
    }

    fprintf(stdout, "\n✓ All tests passed!\n");
    return 0;
}
