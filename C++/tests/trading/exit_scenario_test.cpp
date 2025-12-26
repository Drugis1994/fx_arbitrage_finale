/**
 * Exit Scenario Test
 *
 * Sets up various market conditions, predicts algorithm behavior,
 * runs the actual algorithm, and compares prediction vs reality.
 *
 * Currencies: USDT(0), BTC(1), ETH(2)
 *
 * Scenarios test different orderbook depths and price configurations
 * to verify the exit path finding chooses correctly.
 */

#include <stdio.h>
#include <string.h>
#include <math.h>
#include "risk/risk_controller.h"
#include "utils/ticks.h"

// ============================================================================
// TEST FRAMEWORK
// ============================================================================

static int g_tests_passed = 0;
static int g_tests_total = 0;
static int g_predictions_correct = 0;

#define SCENARIO(name) printf("\n┌─────────────────────────────────────────────────────────────────────────────┐\n│ SCENARIO: %-67s │\n└─────────────────────────────────────────────────────────────────────────────┘\n", name); g_tests_total++

#define PREDICT(desc) printf("  📊 PREDICTION: %s\n", desc)
#define RESULT(desc) printf("  ✅ RESULT: %s\n", desc)
#define MISMATCH(desc) printf("  ❌ MISMATCH: %s\n", desc)

// Currency indices
#define USDT 0
#define BTC  1
#define ETH  2
#define N_CCY 3

// ============================================================================
// MOCK ORDERBOOK SETUP
// ============================================================================

// Simulated orderbook for each currency pair
typedef struct {
    int from_ccy;
    int to_ccy;
    int inverted;  // 0=sell from_ccy, 1=buy to_ccy
    depth_snapshot_t snap;
    depth_level_t bids[20];
    depth_level_t asks[20];
} mock_book_t;

static mock_book_t g_books[10];
static int g_n_books = 0;

static void clear_books() {
    for (int i = 0; i < g_n_books; ++i) {
        memset(&g_books[i], 0, sizeof(mock_book_t));
    }
    g_n_books = 0;
}

static mock_book_t* add_book(int from_ccy, int to_ccy, int inverted) {
    if (g_n_books >= 10) return NULL;
    mock_book_t *b = &g_books[g_n_books++];
    b->from_ccy = from_ccy;
    b->to_ccy = to_ccy;
    b->inverted = inverted;
    b->snap.bids = b->bids;
    b->snap.asks = b->asks;
    b->snap.max_bids = 20;
    b->snap.max_asks = 20;
    b->snap.ready = 1;
    b->snap.ts_ns = ticks_now_ns();
    return b;
}

static void set_bid(mock_book_t *b, size_t level, double price, double qty) {
    if (level < 20) {
        b->bids[level].price = price;
        b->bids[level].quantity = qty;
        if (level >= b->snap.n_bids) b->snap.n_bids = level + 1;
    }
}

static void set_ask(mock_book_t *b, size_t level, double price, double qty) {
    if (level < 20) {
        b->asks[level].price = price;
        b->asks[level].quantity = qty;
        if (level >= b->snap.n_asks) b->snap.n_asks = level + 1;
    }
}

// Callback for risk_find_all_exit_paths
static exit_snapshot_t mock_get_snap(int from_ccy, int to_ccy, void *user_data) {
    exit_snapshot_t es = {NULL, 0};

    for (int i = 0; i < g_n_books; ++i) {
        if (g_books[i].from_ccy == from_ccy && g_books[i].to_ccy == to_ccy) {
            es.snap = &g_books[i].snap;
            es.inverted = g_books[i].inverted;
            return es;
        }
    }
    return es;  // No book = no path
}

// ============================================================================
// SCENARIO RUNNER
// ============================================================================

typedef struct {
    const char *name;
    int stuck_ccy;
    double holding_qty;

    // Prediction
    int expected_best_path_len;     // 2=direct, 3=via
    int expected_path[4];           // Expected currency sequence
    double expected_final_qty_min;  // Minimum acceptable final qty
    double expected_final_qty_max;  // Maximum expected final qty
    const char *prediction_reason;
} scenario_t;

static void run_scenario(const scenario_t *s) {
    SCENARIO(s->name);

    printf("  Setup: Stuck at CCY %d with %.4f units\n", s->stuck_ccy, s->holding_qty);
    printf("  Available books:\n");
    for (int i = 0; i < g_n_books; ++i) {
        mock_book_t *b = &g_books[i];
        printf("    %d→%d: %zu bids, %zu asks, inverted=%d\n",
               b->from_ccy, b->to_ccy, b->snap.n_bids, b->snap.n_asks, b->inverted);
        if (b->snap.n_bids > 0)
            printf("      Best bid: %.2f @ %.4f\n", b->bids[0].price, b->bids[0].quantity);
        if (b->snap.n_asks > 0)
            printf("      Best ask: %.2f @ %.4f\n", b->asks[0].price, b->asks[0].quantity);
    }

    PREDICT(s->prediction_reason);
    printf("  Expected: %d-leg path, final_qty in [%.4f, %.4f]\n",
           s->expected_best_path_len - 1,
           s->expected_final_qty_min,
           s->expected_final_qty_max);

    // Run algorithm
    double fee_bps = 10.0;  // 0.1% per leg
    exit_paths_result_t result = risk_find_all_exit_paths(
        s->stuck_ccy,
        USDT,  // Always exit to USDT
        s->holding_qty,
        N_CCY,
        3,     // max_hops
        fee_bps,
        mock_get_snap,
        NULL
    );

    printf("\n  ALGORITHM OUTPUT:\n");
    printf("    Paths found: %d\n", result.n_paths);
    printf("    Best path idx: %d\n", result.best_path_idx);
    printf("    Best final qty: %.6f\n", result.best_final_qty);

    if (result.n_paths > 0 && result.best_path_idx >= 0) {
        exit_path_t *best = &result.paths[result.best_path_idx];
        printf("    Best path: ");
        for (int i = 0; i < best->n_hops; ++i) {
            printf("%d%s", best->hops[i], i < best->n_hops - 1 ? " → " : "\n");
        }
        printf("    Edge: %.2f bps\n", best->edge_bps);

        // Compare with prediction
        int path_len_match = (best->n_hops == s->expected_best_path_len);
        int final_qty_in_range = (result.best_final_qty >= s->expected_final_qty_min &&
                                  result.best_final_qty <= s->expected_final_qty_max);

        int path_match = 1;
        for (int i = 0; i < s->expected_best_path_len && i < best->n_hops; ++i) {
            if (best->hops[i] != s->expected_path[i]) {
                path_match = 0;
                break;
            }
        }

        if (path_len_match && path_match && final_qty_in_range) {
            RESULT("Prediction correct!");
            g_predictions_correct++;
            g_tests_passed++;
        } else {
            if (!path_len_match) {
                char buf[128];
                snprintf(buf, sizeof(buf), "Path length: expected %d, got %d",
                         s->expected_best_path_len, best->n_hops);
                MISMATCH(buf);
            }
            if (!path_match) {
                MISMATCH("Path sequence doesn't match expected");
            }
            if (!final_qty_in_range) {
                char buf[128];
                snprintf(buf, sizeof(buf), "Final qty %.6f not in [%.4f, %.4f]",
                         result.best_final_qty, s->expected_final_qty_min, s->expected_final_qty_max);
                MISMATCH(buf);
            }
        }
    } else {
        MISMATCH("No valid paths found");
    }
}

// ============================================================================
// SCENARIOS
// ============================================================================

void scenario_1_direct_best() {
    clear_books();

    // BTC → USDT direct: deep liquidity, good price
    mock_book_t *btc_usdt = add_book(BTC, USDT, 0);  // Sell BTC for USDT
    set_bid(btc_usdt, 0, 50000.0, 10.0);   // Deep: 10 BTC @ 50000
    set_bid(btc_usdt, 1, 49990.0, 10.0);
    set_bid(btc_usdt, 2, 49980.0, 10.0);

    // BTC → ETH → USDT via path: exists but worse
    mock_book_t *btc_eth = add_book(BTC, ETH, 0);   // Sell BTC for ETH
    set_bid(btc_eth, 0, 15.0, 5.0);  // 1 BTC = 15 ETH

    mock_book_t *eth_usdt = add_book(ETH, USDT, 0);  // Sell ETH for USDT
    set_bid(eth_usdt, 0, 3300.0, 100.0);  // 1 ETH = 3300 USDT
    // Via path: 1 BTC → 15 ETH → 49500 USDT (before fees)
    // Direct:   1 BTC → 50000 USDT (before fees)

    scenario_t s = {
        .name = "Direct path beats via path (deeper liquidity)",
        .stuck_ccy = BTC,
        .holding_qty = 1.0,
        .expected_best_path_len = 2,
        .expected_path = {BTC, USDT, 0, 0},
        .expected_final_qty_min = 49800.0,  // ~50000 - fees
        .expected_final_qty_max = 50000.0,
        .prediction_reason = "Direct BTC→USDT has deeper book and better effective price"
    };

    run_scenario(&s);
}

void scenario_2_via_better_due_to_thin_direct() {
    clear_books();

    // BTC → USDT direct: thin liquidity!
    mock_book_t *btc_usdt = add_book(BTC, USDT, 0);
    set_bid(btc_usdt, 0, 50000.0, 0.1);    // Only 0.1 BTC available
    set_bid(btc_usdt, 1, 45000.0, 0.2);    // Next level: 10% worse
    set_bid(btc_usdt, 2, 40000.0, 0.5);    // Even worse
    // For 1 BTC: 0.1*50000 + 0.2*45000 + 0.5*40000 + slippage...

    // BTC → ETH → USDT via: deep liquidity
    mock_book_t *btc_eth = add_book(BTC, ETH, 0);
    set_bid(btc_eth, 0, 15.0, 10.0);  // Deep: 10 BTC available

    mock_book_t *eth_usdt = add_book(ETH, USDT, 0);
    set_bid(eth_usdt, 0, 3320.0, 200.0);  // Deep: 200 ETH available
    // Via: 1 BTC → 15 ETH → 49800 USDT (before fees)

    scenario_t s = {
        .name = "Via path beats thin direct book",
        .stuck_ccy = BTC,
        .holding_qty = 1.0,
        .expected_best_path_len = 3,
        .expected_path = {BTC, ETH, USDT, 0},
        .expected_final_qty_min = 49000.0,  // Via path with 2x fees
        .expected_final_qty_max = 49800.0,
        .prediction_reason = "Direct book too thin - via path avoids slippage"
    };

    run_scenario(&s);
}

void scenario_3_inverted_pair_handling() {
    clear_books();

    // ETH stuck, need to get USDT
    // But we only have USDT/ETH book (inverted = 1)
    //
    // When inverted=1 for ETH→USDT:
    //   - The actual pair is USDT/ETH (base=USDT, quote=ETH)
    //   - Price in book = ETH per USDT (reciprocal!)
    //   - Qty in book = USDT (base currency)
    //   - To sell 10 ETH at "3300 USDT/ETH":
    //     - Set price = 1/3300 = 0.000303 (ETH per USDT)
    //     - Set qty = enough USDT to absorb (e.g., 50000)
    //     - Algorithm: max_buy = 10 / 0.000303 = 33000 USDT

    mock_book_t *eth_usdt = add_book(ETH, USDT, 1);  // Inverted! Pair is USDT/ETH
    // Price = ETH per USDT = 1/3300 (someone selling USDT for ETH)
    // Qty = USDT available (base currency)
    set_ask(eth_usdt, 0, 1.0/3300.0, 50000.0);  // 50k USDT @ 0.000303 ETH/USDT
    set_ask(eth_usdt, 1, 1.0/3290.0, 50000.0);  // Worse level

    scenario_t s = {
        .name = "Inverted pair (USDT/ETH book, need to sell ETH)",
        .stuck_ccy = ETH,
        .holding_qty = 10.0,
        .expected_best_path_len = 2,
        .expected_path = {ETH, USDT, 0, 0},
        .expected_final_qty_min = 32000.0,  // ~10 * 3300 - fees
        .expected_final_qty_max = 33000.0,
        .prediction_reason = "Uses inverted book (walks asks instead of bids)"
    };

    run_scenario(&s);
}

void scenario_4_all_paths_negative_choose_least_bad() {
    clear_books();

    // BTC dropped - all exits are losses, but we must exit

    // Direct: BTC→USDT at terrible price
    mock_book_t *btc_usdt = add_book(BTC, USDT, 0);
    set_bid(btc_usdt, 0, 40000.0, 1.0);  // 20% below "fair value"

    // Via: Even worse
    mock_book_t *btc_eth = add_book(BTC, ETH, 0);
    set_bid(btc_eth, 0, 12.0, 1.0);  // Poor rate

    mock_book_t *eth_usdt = add_book(ETH, USDT, 0);
    set_bid(eth_usdt, 0, 3000.0, 50.0);  // Also poor
    // Via: 1 BTC → 12 ETH → 36000 USDT (worse than direct)

    scenario_t s = {
        .name = "All paths are losses - choose least bad",
        .stuck_ccy = BTC,
        .holding_qty = 0.5,
        .expected_best_path_len = 2,
        .expected_path = {BTC, USDT, 0, 0},
        .expected_final_qty_min = 19800.0,  // 0.5 * 40000 - fees
        .expected_final_qty_max = 20000.0,
        .prediction_reason = "Direct at 40k beats via at 36k - minimize loss"
    };

    run_scenario(&s);
}

void scenario_5_depth_limiting_leg() {
    clear_books();

    // Trying to exit 5 BTC, but books have different depths

    // Direct: only 2 BTC available at good price
    mock_book_t *btc_usdt = add_book(BTC, USDT, 0);
    set_bid(btc_usdt, 0, 50000.0, 2.0);   // 2 BTC @ 50k
    set_bid(btc_usdt, 1, 48000.0, 3.0);   // 3 BTC @ 48k (slippage)
    // Total: 2*50k + 3*48k = 244k for 5 BTC = 48.8k avg

    // Via: deeper books
    mock_book_t *btc_eth = add_book(BTC, ETH, 0);
    set_bid(btc_eth, 0, 15.0, 10.0);  // Can handle 10 BTC easily

    mock_book_t *eth_usdt = add_book(ETH, USDT, 0);
    set_bid(eth_usdt, 0, 3320.0, 200.0);  // Deep
    // Via: 5 BTC → 75 ETH → 249k USDT = 49.8k avg (before fees)

    scenario_t s = {
        .name = "Large order - depth matters more than L1 price",
        .stuck_ccy = BTC,
        .holding_qty = 5.0,
        .expected_best_path_len = 3,
        .expected_path = {BTC, ETH, USDT, 0},
        .expected_final_qty_min = 245000.0,
        .expected_final_qty_max = 250000.0,
        .prediction_reason = "Via path avoids slippage on thin direct book"
    };

    run_scenario(&s);
}

void scenario_6_no_direct_path() {
    clear_books();

    // ETH stuck, no direct ETH→USDT book
    // Must go ETH → BTC → USDT

    mock_book_t *eth_btc = add_book(ETH, BTC, 0);  // Sell ETH for BTC
    set_bid(eth_btc, 0, 0.066, 100.0);  // 1 ETH = 0.066 BTC

    mock_book_t *btc_usdt = add_book(BTC, USDT, 0);  // Sell BTC for USDT
    set_bid(btc_usdt, 0, 50000.0, 10.0);
    // 10 ETH → 0.66 BTC → 33000 USDT

    scenario_t s = {
        .name = "No direct path - forced to use via",
        .stuck_ccy = ETH,
        .holding_qty = 10.0,
        .expected_best_path_len = 3,
        .expected_path = {ETH, BTC, USDT, 0},
        .expected_final_qty_min = 32000.0,
        .expected_final_qty_max = 33000.0,
        .prediction_reason = "No ETH→USDT book exists - must route via BTC"
    };

    run_scenario(&s);
}

void scenario_7_multiple_via_paths() {
    clear_books();

    // BTC stuck, multiple via options

    // Direct
    mock_book_t *btc_usdt = add_book(BTC, USDT, 0);
    set_bid(btc_usdt, 0, 49000.0, 0.5);  // Thin
    set_bid(btc_usdt, 1, 47000.0, 0.5);

    // Via ETH (good)
    mock_book_t *btc_eth = add_book(BTC, ETH, 0);
    set_bid(btc_eth, 0, 15.5, 5.0);  // 1 BTC = 15.5 ETH

    mock_book_t *eth_usdt = add_book(ETH, USDT, 0);
    set_bid(eth_usdt, 0, 3200.0, 100.0);
    // Via ETH: 1 BTC → 15.5 ETH → 49600 USDT

    // Via some other path could exist...

    scenario_t s = {
        .name = "Multiple via paths - algorithm explores all",
        .stuck_ccy = BTC,
        .holding_qty = 1.0,
        .expected_best_path_len = 3,
        .expected_path = {BTC, ETH, USDT, 0},
        .expected_final_qty_min = 48500.0,
        .expected_final_qty_max = 49600.0,
        .prediction_reason = "Via ETH gives better effective price than thin direct"
    };

    run_scenario(&s);
}

void scenario_8_small_qty_direct_fine() {
    clear_books();

    // Small quantity - even thin book is fine

    mock_book_t *btc_usdt = add_book(BTC, USDT, 0);
    set_bid(btc_usdt, 0, 50000.0, 0.1);  // Only 0.1 BTC, but we only need 0.05

    mock_book_t *btc_eth = add_book(BTC, ETH, 0);
    set_bid(btc_eth, 0, 15.0, 1.0);

    mock_book_t *eth_usdt = add_book(ETH, USDT, 0);
    set_bid(eth_usdt, 0, 3300.0, 20.0);

    scenario_t s = {
        .name = "Small order - direct works even on thin book",
        .stuck_ccy = BTC,
        .holding_qty = 0.05,
        .expected_best_path_len = 2,
        .expected_path = {BTC, USDT, 0, 0},
        .expected_final_qty_min = 2475.0,   // 0.05 * 50000 - fees
        .expected_final_qty_max = 2500.0,
        .prediction_reason = "Order fits in L1 depth - direct is best (1 fee vs 2)"
    };

    run_scenario(&s);
}

// ============================================================================
// MAIN
// ============================================================================

int main() {
    printf("\n");
    printf("╔═════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║              EXIT PATH SCENARIO TEST - PREDICTIONS VS REALITY               ║\n");
    printf("╠═════════════════════════════════════════════════════════════════════════════╣\n");
    printf("║ Tests set up market conditions, predict algorithm behavior, then verify.    ║\n");
    printf("║ Currencies: USDT(0), BTC(1), ETH(2)                                         ║\n");
    printf("║ Fee: 10 bps per leg                                                         ║\n");
    printf("╚═════════════════════════════════════════════════════════════════════════════╝\n");

    // Run scenarios
    scenario_1_direct_best();
    scenario_2_via_better_due_to_thin_direct();
    scenario_3_inverted_pair_handling();
    scenario_4_all_paths_negative_choose_least_bad();
    scenario_5_depth_limiting_leg();
    scenario_6_no_direct_path();
    scenario_7_multiple_via_paths();
    scenario_8_small_qty_direct_fine();

    // Summary
    printf("\n╔═════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║                                  SUMMARY                                     ║\n");
    printf("╠═════════════════════════════════════════════════════════════════════════════╣\n");
    printf("║  Scenarios run:        %2d                                                   ║\n", g_tests_total);
    printf("║  Predictions correct:  %2d                                                   ║\n", g_predictions_correct);
    printf("║  Tests passed:         %2d                                                   ║\n", g_tests_passed);
    printf("║  Accuracy:             %5.1f%%                                               ║\n",
           g_tests_total > 0 ? 100.0 * g_predictions_correct / g_tests_total : 0.0);
    printf("╚═════════════════════════════════════════════════════════════════════════════╝\n\n");

    return (g_tests_passed == g_tests_total) ? 0 : 1;
}
