#include <cstdio>
#include <cmath>
#include <cstdint>
#include <limits>
#include <random>

#include "runtime/runtime.h"

static int g_tests_passed = 0;
static int g_tests_failed = 0;

static void expect_true(bool cond, const char *msg) {
    if (cond) {
        g_tests_passed++;
    } else {
        g_tests_failed++;
        printf("  [FAIL] %s\n", msg);
    }
}

int main() {
    printf("Math fuzz test: invalid quote filtering\n");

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
    runtime_set_fee_bps_for_venue(ctx, 0, 0.0);
    runtime_seal_venues(ctx);

    resolved_pair_t rp{};
    runtime_resolve_pair(ctx, "AAA/BBB", &rp);

    result_t results[8];
    size_t n = 0;
    int rc = runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0, 10.0, 12.0, 1, results, 8, &n);
    expect_true(rc == 1, "seed tick accepted");

    int idx_a = runtime_get_ccy_index(ctx, "AAA");
    int idx_b = runtime_get_ccy_index(ctx, "BBB");
    double base_bid = 0.0, base_ask = 0.0;
    uint64_t ts = 0;
    runtime_venue_best(ctx, 0, idx_a, idx_b, &base_bid, &base_ask, &ts);

    const double nan = std::numeric_limits<double>::quiet_NaN();
    const double inf = std::numeric_limits<double>::infinity();
    const double ninf = -std::numeric_limits<double>::infinity();
    const double bad_vals[] = {nan, inf, ninf, -1.0, 0.0};

    uint64_t bad_ts = 2;
    for (double bid : bad_vals) {
        for (double ask : bad_vals) {
            size_t out_n = 0;
            int ok = runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0,
                                                       bid, ask, bad_ts++, results, 8, &out_n);
            expect_true(ok == 0, "invalid bid/ask rejected");

            double chk_bid = 0.0, chk_ask = 0.0;
            runtime_venue_best(ctx, 0, idx_a, idx_b, &chk_bid, &chk_ask, &ts);
            expect_true(std::fabs(chk_bid - base_bid) < 1e-12, "invalid tick did not update bid");
            expect_true(std::fabs(chk_ask - base_ask) < 1e-12, "invalid tick did not update ask");
        }
    }

    std::mt19937_64 rng(0x12345ULL);
    std::uniform_real_distribution<double> dist(-1000.0, 1000.0);
    uint64_t fuzz_ts = 1000;

    for (int i = 0; i < 2000; ++i) {
        double bid = dist(rng);
        double ask = dist(rng);
        bool valid = std::isfinite(bid) && std::isfinite(ask) &&
                     bid > 0.0 && ask > 0.0 && bid <= ask;

        size_t out_n = 0;
        int ok = runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0,
                                                   bid, ask, fuzz_ts++, results, 8, &out_n);
        if (valid) {
            expect_true(ok == 1, "valid bid/ask accepted");
        } else {
            expect_true(ok == 0, "invalid bid/ask rejected");
        }
    }

    runtime_destroy(ctx);

    printf("\nResults: %d passed, %d failed\n", g_tests_passed, g_tests_failed);
    return g_tests_failed > 0 ? 1 : 0;
}
