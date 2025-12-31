#include <cstdio>
#include <cmath>
#include <cstdint>

#include "runtime/runtime.h"
#include "utils/fast_math.h"
#include "utils/math_utils.h"

static int g_tests_passed = 0;
static int g_tests_failed = 0;

static void expect_true(bool cond, const char *msg) {
    if (cond) {
        printf("  [PASS] %s\n", msg);
        g_tests_passed++;
    } else {
        printf("  [FAIL] %s\n", msg);
        g_tests_failed++;
    }
}

static void expect_near(double actual, double expected, double tol, const char *msg) {
    double diff = std::fabs(actual - expected);
    if (diff <= tol) {
        printf("  [PASS] %s (%.12f)\n", msg, actual);
        g_tests_passed++;
    } else {
        printf("  [FAIL] %s: expected %.12f got %.12f (diff=%.12f)\n",
               msg, expected, actual, diff);
        g_tests_failed++;
    }
}

int main() {
    printf("Matrix convention + spread/edge math tests\n");

    const char *instruments[] = {"AAA/BBB", "BBB/CCC", "CCC/AAA"};
    runtime_ctx *ctx = runtime_create(instruments, 3, "AAA");
    if (!ctx) {
        fprintf(stderr, "FAIL: runtime_create\n");
        return 1;
    }
    if (!runtime_register_venue(ctx, 0)) {
        fprintf(stderr, "FAIL: runtime_register_venue\n");
        runtime_destroy(ctx);
        return 1;
    }
    runtime_set_fee_bps_for_venue(ctx, 0, 10.0);
    runtime_seal_venues(ctx);

    resolved_pair_t rp{};
    runtime_resolve_pair(ctx, "AAA/BBB", &rp);

    result_t results[8];
    size_t n = 0;
    int rc = runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0, 9.0, 11.0, 1, results, 8, &n);
    expect_true(rc == 1, "push_tick_sync accepts valid bid/ask");

    int idx_a = runtime_get_ccy_index(ctx, "AAA");
    int idx_b = runtime_get_ccy_index(ctx, "BBB");

    double bid = 0.0, ask = 0.0;
    uint64_t ts = 0;
    expect_true(runtime_venue_best(ctx, 0, idx_a, idx_b, &bid, &ask, &ts) == 1,
                "venue_best returns direct pair");
    expect_near(bid, 9.0, 1e-12, "direct bid = exchange bid");
    expect_near(ask, 1.0 / 11.0, 1e-12, "direct ask = 1/exchange_ask");

    double bid_inv = 0.0, ask_inv = 0.0;
    expect_true(runtime_venue_best(ctx, 0, idx_b, idx_a, &bid_inv, &ask_inv, &ts) == 1,
                "venue_best returns inverse pair");
    expect_near(bid_inv, 1.0 / 11.0, 1e-12, "inverse bid = 1/exchange_ask");
    expect_near(ask_inv, 11.0, 1e-12, "inverse ask = exchange_ask");

    double exchange_ask = fast_recip(ask);
    double mid = (bid + exchange_ask) / 2.0;
    double spread_bps = ((exchange_ask - bid) / mid) * BPS_SCALE;
    expect_near(spread_bps, 2000.0, 1e-6, "spread_bps with exchange ask");

    double edge_bps = calc_edge_bps(110.0, 100.0);
    expect_near(edge_bps, 1000.0, 1e-12, "calc_edge_bps");

    runtime_destroy(ctx);

    printf("\nResults: %d passed, %d failed\n", g_tests_passed, g_tests_failed);
    return g_tests_failed > 0 ? 1 : 0;
}
