/**
 * All Paths Exit Test
 *
 * Tests the generalized exit path finding that considers ALL routes home,
 * not just direct and single-via paths.
 *
 * Scenario: 4-currency system (USDT=0, BTC=1, ETH=2, SOL=3)
 * When stuck holding BTC, we should evaluate:
 *   - BTC → USDT (1 leg)
 *   - BTC → ETH → USDT (2 legs)
 *   - BTC → SOL → USDT (2 legs)
 *   - BTC → ETH → SOL → USDT (3 legs)
 *   - BTC → SOL → ETH → USDT (3 legs)
 * And choose the one with highest final_qty
 */

#include "risk_controller.h"
#include <cstdio>
#include <cstring>
#include <cmath>

// Currency indices
enum { USDT = 0, BTC = 1, ETH = 2, SOL = 3, N_CCY = 4 };

// Static orderbooks for test
static depth_snapshot_t* g_books[N_CCY][N_CCY];

static depth_snapshot_t* create_book(int n_bids, const double *bid_px, const double *bid_qty,
                                      int n_asks, const double *ask_px, const double *ask_qty)
{
    int max_lvl = (n_bids > n_asks) ? n_bids : n_asks;
    if (max_lvl == 0) return NULL;

    depth_snapshot_t *snap = depth_snapshot_create((size_t)max_lvl);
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

// Callback for risk_find_all_exit_paths
// Returns exit_snapshot_t with inverted=0 (normal orientation for all test books)
static exit_snapshot_t get_snapshot_cb(int from_ccy, int to_ccy, void *user_data)
{
    (void)user_data;
    exit_snapshot_t es = {NULL, 0};
    if (from_ccy < 0 || from_ccy >= N_CCY || to_ccy < 0 || to_ccy >= N_CCY)
        return es;
    es.snap = g_books[from_ccy][to_ccy];
    es.inverted = 0;  // All test orderbooks are in normal orientation
    return es;
}

static void print_path(const exit_path_t *p, const char *ccy_names[])
{
    printf("    ");
    for (int i = 0; i < p->n_hops; ++i) {
        printf("%s", ccy_names[p->hops[i]]);
        if (i < p->n_hops - 1) printf(" → ");
    }
    printf(" : %.2f (edge=%.2f bps) %s\n",
           p->final_qty, p->edge_bps, p->valid ? "" : "[INVALID]");
}

int main()
{
    printf("═══════════════════════════════════════════════════════════════════════════════\n");
    printf("ALL PATHS EXIT TEST - Generalized Exit Path Finding\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n\n");

    const char *ccy_names[] = {"USDT", "BTC", "ETH", "SOL"};

    // Initialize all books to NULL
    memset(g_books, 0, sizeof(g_books));

    // =========================================================================
    // TEST 1: Direct path is best (good liquidity BTC→USDT)
    // =========================================================================
    printf("╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ TEST 1: Direct Path Best (BTC→USDT has good depth)                            ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n\n");

    // BTC→USDT: Great depth, tight spread
    double btc_usdt_bid[] = {100000.0, 99990.0, 99980.0};
    double btc_usdt_qty[] = {1.0, 2.0, 5.0};
    g_books[BTC][USDT] = create_book(3, btc_usdt_bid, btc_usdt_qty, 0, NULL, NULL);

    // BTC→ETH: Available but worse
    double btc_eth_bid[] = {25.0, 24.9, 24.8};  // 1 BTC = 25 ETH
    double btc_eth_qty[] = {5.0, 10.0, 20.0};
    g_books[BTC][ETH] = create_book(3, btc_eth_bid, btc_eth_qty, 0, NULL, NULL);

    // ETH→USDT: Available
    double eth_usdt_bid[] = {3900.0, 3895.0, 3890.0};
    double eth_usdt_qty[] = {10.0, 20.0, 30.0};
    g_books[ETH][USDT] = create_book(3, eth_usdt_bid, eth_usdt_qty, 0, NULL, NULL);

    // BTC→SOL: Available but worse
    double btc_sol_bid[] = {500.0, 498.0, 495.0};  // 1 BTC = 500 SOL
    double btc_sol_qty[] = {20.0, 40.0, 100.0};
    g_books[BTC][SOL] = create_book(3, btc_sol_bid, btc_sol_qty, 0, NULL, NULL);

    // SOL→USDT: Available
    double sol_usdt_bid[] = {195.0, 194.5, 194.0};
    double sol_usdt_qty[] = {100.0, 200.0, 500.0};
    g_books[SOL][USDT] = create_book(3, sol_usdt_bid, sol_usdt_qty, 0, NULL, NULL);

    double holding = 0.1;  // 0.1 BTC
    double fee_bps = 10.0;

    printf("Holding: %.2f BTC (valued at ~$10,000)\n", holding);
    printf("Fee: %.0f bps per leg\n\n", fee_bps);

    exit_paths_result_t result1 = risk_find_all_exit_paths(
        BTC, USDT, holding, N_CCY, 3, fee_bps, get_snapshot_cb, NULL);

    printf("Found %d paths:\n", result1.n_paths);
    for (int i = 0; i < result1.n_paths; ++i) {
        print_path(&result1.paths[i], ccy_names);
    }

    printf("\nBest path: ");
    if (result1.best_path_idx >= 0) {
        print_path(&result1.paths[result1.best_path_idx], ccy_names);
    } else {
        printf("NONE FOUND\n");
    }

    // Expected: Direct BTC→USDT should give ~9990 USDT (100000 * 0.1 * 0.999)
    // Via BTC→ETH→USDT: 25 * 0.1 * 0.999 = 2.4975 ETH → 2.4975 * 3900 * 0.999 = ~9731 USDT
    bool test1_pass = (result1.n_paths >= 2 &&
                       result1.paths[0].n_hops == 2 &&  // Direct is best
                       result1.paths[0].hops[0] == BTC &&
                       result1.paths[0].hops[1] == USDT);
    printf("\nResult: %s\n", test1_pass ? "✓ PASS - Direct path correctly chosen" : "✗ FAIL");

    // Cleanup test 1
    for (int i = 0; i < N_CCY; ++i)
        for (int j = 0; j < N_CCY; ++j)
            if (g_books[i][j]) { depth_snapshot_free(g_books[i][j]); g_books[i][j] = NULL; }

    // =========================================================================
    // TEST 2: Via path is best (thin BTC/USDT, good BTC→ETH→USDT)
    // =========================================================================
    printf("\n╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ TEST 2: Via Path Best (BTC→USDT thin, BTC→ETH→USDT better)                    ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n\n");

    // BTC→USDT: THIN depth, bad price at L2+
    double btc_usdt_bid2[] = {100000.0, 90000.0, 80000.0};  // Huge slippage!
    double btc_usdt_qty2[] = {0.01, 0.05, 0.1};  // Only 0.01 BTC at good price
    g_books[BTC][USDT] = create_book(3, btc_usdt_bid2, btc_usdt_qty2, 0, NULL, NULL);

    // BTC→ETH: Good depth, good price
    double btc_eth_bid2[] = {26.0, 25.95, 25.90};  // 1 BTC = 26 ETH (better!)
    double btc_eth_qty2[] = {5.0, 10.0, 20.0};
    g_books[BTC][ETH] = create_book(3, btc_eth_bid2, btc_eth_qty2, 0, NULL, NULL);

    // ETH→USDT: Good depth
    double eth_usdt_bid2[] = {3950.0, 3948.0, 3945.0};
    double eth_usdt_qty2[] = {20.0, 40.0, 80.0};
    g_books[ETH][USDT] = create_book(3, eth_usdt_bid2, eth_usdt_qty2, 0, NULL, NULL);

    printf("Holding: %.2f BTC\n", holding);
    printf("BTC→USDT: Only 0.01 BTC at $100k, rest at $90k-$80k (huge slippage!)\n");
    printf("BTC→ETH→USDT: Good depth at fair prices\n\n");

    exit_paths_result_t result2 = risk_find_all_exit_paths(
        BTC, USDT, holding, N_CCY, 3, fee_bps, get_snapshot_cb, NULL);

    printf("Found %d paths:\n", result2.n_paths);
    for (int i = 0; i < result2.n_paths; ++i) {
        print_path(&result2.paths[i], ccy_names);
    }

    printf("\nBest path: ");
    if (result2.best_path_idx >= 0) {
        print_path(&result2.paths[result2.best_path_idx], ccy_names);
    }

    // Expected: BTC→ETH→USDT should be better due to thin BTC/USDT
    bool test2_pass = (result2.n_paths >= 2 &&
                       result2.paths[0].n_hops == 3 &&  // Via is best
                       result2.paths[0].hops[0] == BTC &&
                       result2.paths[0].hops[1] == ETH &&
                       result2.paths[0].hops[2] == USDT);
    printf("\nResult: %s\n", test2_pass ? "✓ PASS - Via path correctly chosen" : "✗ FAIL");

    if (result2.n_paths >= 2) {
        printf("Savings: %.2f USDT by using via path!\n",
               result2.paths[0].final_qty - result2.paths[1].final_qty);
    }

    // Cleanup test 2
    for (int i = 0; i < N_CCY; ++i)
        for (int j = 0; j < N_CCY; ++j)
            if (g_books[i][j]) { depth_snapshot_free(g_books[i][j]); g_books[i][j] = NULL; }

    // =========================================================================
    // TEST 3: 3-leg path is best (both direct and 2-leg have issues)
    // =========================================================================
    printf("\n╔═══════════════════════════════════════════════════════════════════════════════╗\n");
    printf("║ TEST 3: 3-Leg Path Best (BTC→SOL→ETH→USDT beats shorter paths)                ║\n");
    printf("╚═══════════════════════════════════════════════════════════════════════════════╝\n\n");

    // BTC→USDT: Very thin
    double btc_usdt_bid3[] = {85000.0};  // Bad price
    double btc_usdt_qty3[] = {1.0};
    g_books[BTC][USDT] = create_book(1, btc_usdt_bid3, btc_usdt_qty3, 0, NULL, NULL);

    // BTC→ETH: Poor rate
    double btc_eth_bid3[] = {23.0};  // Low ETH per BTC
    double btc_eth_qty3[] = {10.0};
    g_books[BTC][ETH] = create_book(1, btc_eth_bid3, btc_eth_qty3, 0, NULL, NULL);

    // ETH→USDT: Okay
    double eth_usdt_bid3[] = {3800.0};
    double eth_usdt_qty3[] = {50.0};
    g_books[ETH][USDT] = create_book(1, eth_usdt_bid3, eth_usdt_qty3, 0, NULL, NULL);

    // BTC→SOL: Good rate!
    double btc_sol_bid3[] = {600.0};  // High SOL per BTC
    double btc_sol_qty3[] = {100.0};
    g_books[BTC][SOL] = create_book(1, btc_sol_bid3, btc_sol_qty3, 0, NULL, NULL);

    // SOL→ETH: Good rate!
    double sol_eth_bid3[] = {0.052};  // 1 SOL = 0.052 ETH
    double sol_eth_qty3[] = {1000.0};
    g_books[SOL][ETH] = create_book(1, sol_eth_bid3, sol_eth_qty3, 0, NULL, NULL);

    // SOL→USDT: Okay but not as good as SOL→ETH→USDT path
    double sol_usdt_bid3[] = {180.0};
    double sol_usdt_qty3[] = {500.0};
    g_books[SOL][USDT] = create_book(1, sol_usdt_bid3, sol_usdt_qty3, 0, NULL, NULL);

    printf("Holding: %.2f BTC\n", holding);
    printf("Direct BTC→USDT: $85,000 (bad)\n");
    printf("BTC→ETH→USDT: 23 ETH/BTC * $3,800 = ~$87,400 equiv (okay)\n");
    printf("BTC→SOL→USDT: 600 SOL/BTC * $180 = ~$108,000 equiv (better!)\n");
    printf("BTC→SOL→ETH→USDT: 600 * 0.052 * $3,800 = ~$118,560 equiv (BEST!)\n\n");

    exit_paths_result_t result3 = risk_find_all_exit_paths(
        BTC, USDT, holding, N_CCY, 4, fee_bps, get_snapshot_cb, NULL);

    printf("Found %d paths:\n", result3.n_paths);
    for (int i = 0; i < result3.n_paths; ++i) {
        print_path(&result3.paths[i], ccy_names);
    }

    printf("\nBest path: ");
    if (result3.best_path_idx >= 0) {
        print_path(&result3.paths[result3.best_path_idx], ccy_names);
    }

    // Expected: BTC→SOL→ETH→USDT (3-leg) should be best
    bool test3_pass = (result3.n_paths >= 3 &&
                       result3.paths[0].n_hops == 4 &&  // 3-leg path
                       result3.paths[0].hops[0] == BTC &&
                       result3.paths[0].hops[1] == SOL &&
                       result3.paths[0].hops[2] == ETH &&
                       result3.paths[0].hops[3] == USDT);
    printf("\nResult: %s\n", test3_pass ? "✓ PASS - 3-leg path correctly chosen" : "✗ FAIL");

    // Cleanup test 3
    for (int i = 0; i < N_CCY; ++i)
        for (int j = 0; j < N_CCY; ++j)
            if (g_books[i][j]) { depth_snapshot_free(g_books[i][j]); g_books[i][j] = NULL; }

    // =========================================================================
    // SUMMARY
    // =========================================================================
    printf("\n═══════════════════════════════════════════════════════════════════════════════\n");
    printf("SUMMARY\n");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");
    printf("  Test 1 (Direct best):  %s\n", test1_pass ? "✓ PASS" : "✗ FAIL");
    printf("  Test 2 (2-leg best):   %s\n", test2_pass ? "✓ PASS" : "✗ FAIL");
    printf("  Test 3 (3-leg best):   %s\n", test3_pass ? "✓ PASS" : "✗ FAIL");
    printf("═══════════════════════════════════════════════════════════════════════════════\n");

    return (test1_pass && test2_pass && test3_pass) ? 0 : 1;
}
