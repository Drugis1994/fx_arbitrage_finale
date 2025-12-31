#include <cstdio>
#include <cmath>
#include <cstdint>
#include <random>
#include <string>
#include <array>

#include "runtime/runtime.h"
#include "engine/engine.h"
#include "engine/results.h"
#include "utils/math_utils.h"

static int g_tests_passed = 0;
static int g_tests_failed = 0;

static void test_pass(const char *msg) {
    g_tests_passed++;
    (void)msg;
}

static void test_fail(const char *msg) {
    g_tests_failed++;
    printf("  [FAIL] %s\n", msg);
}

static bool compute_expected_edge(runtime_ctx *ctx,
                                  int venue_id,
                                  int start_idx,
                                  int mid_idx,
                                  int end_idx,
                                  double fee_bps,
                                  double *out_edge) {
    double bid = 0.0, ask = 0.0;
    uint64_t ts = 0;

    if (!runtime_venue_best(ctx, venue_id, start_idx, mid_idx, &bid, &ask, &ts))
        return false;
    double p1 = bid;
    if (!runtime_venue_best(ctx, venue_id, mid_idx, end_idx, &bid, &ask, &ts))
        return false;
    double p2 = bid;
    if (!runtime_venue_best(ctx, venue_id, end_idx, start_idx, &bid, &ask, &ts))
        return false;
    double p3 = bid;

    double fee_mult = fee_multiplier(fee_bps);
    double tri_fee = fee_mult * fee_mult * fee_mult;
    *out_edge = (p1 * p2 * p3 * tri_fee) - 1.0;
    return true;
}

int main() {
    printf("Engine property test: random quotes/fees/inversions\n");

    const char *ccy_a = "AAA";
    const char *ccy_b = "BBB";
    const char *ccy_c = "CCC";
    const char *start_ccy = ccy_a;

    std::mt19937_64 rng(0xC0FFEEULL);
    std::uniform_real_distribution<double> price_dist(1.0, 50000.0);
    std::uniform_real_distribution<double> spread_bps_dist(1.0, 50.0);
    std::uniform_real_distribution<double> fee_dist(0.0, 20.0);
    std::bernoulli_distribution invert_dist(0.5);

    const int kIters = 200;
    const double abs_tol_edge = 1e-5; // ~0.1 bps in edge units
    const double rel_tol = 1e-12;
    int log_count = 0;

    for (int iter = 0; iter < kIters; ++iter) {
        std::array<std::string, 3> pairs;
        pairs[0] = invert_dist(rng) ? std::string(ccy_b) + "/" + ccy_a
                                    : std::string(ccy_a) + "/" + ccy_b;
        pairs[1] = invert_dist(rng) ? std::string(ccy_c) + "/" + ccy_b
                                    : std::string(ccy_b) + "/" + ccy_c;
        pairs[2] = invert_dist(rng) ? std::string(ccy_a) + "/" + ccy_c
                                    : std::string(ccy_c) + "/" + ccy_a;

        const char *instruments[] = {pairs[0].c_str(), pairs[1].c_str(), pairs[2].c_str()};
        runtime_ctx *ctx = runtime_create(instruments, 3, start_ccy);
        if (!ctx) {
            test_fail("runtime_create failed");
            continue;
        }
        if (!runtime_register_venue(ctx, 0)) {
            runtime_destroy(ctx);
            test_fail("runtime_register_venue failed");
            continue;
        }

        double fee_bps = fee_dist(rng);
        runtime_set_fee_bps_for_venue(ctx, 0, fee_bps);
        runtime_seal_venues(ctx);

        resolved_pair_t rp[3];
        runtime_resolve_pair(ctx, pairs[0].c_str(), &rp[0]);
        runtime_resolve_pair(ctx, pairs[1].c_str(), &rp[1]);
        runtime_resolve_pair(ctx, pairs[2].c_str(), &rp[2]);

        result_t results[64];
        size_t total = 0;
        uint64_t ts = 1000 + static_cast<uint64_t>(iter) * 10;

        for (int i = 0; i < 3; ++i) {
            double mid = price_dist(rng);
            double spread_bps = spread_bps_dist(rng);
            double half = mid * (spread_bps / 2.0 / BPS_SCALE);
            double bid = mid - half;
            double ask = mid + half;

            size_t n = 0;
            size_t cap = (total < 64) ? (64 - total) : 0;
            if (cap == 0) break;
            runtime_push_tick_sync_by_indices(ctx, rp[i].i0, rp[i].j0, 0,
                                              bid, ask, ts++, results + total, cap, &n);
            total += n;
        }

        int idx_a = runtime_get_ccy_index(ctx, ccy_a);
        int idx_b = runtime_get_ccy_index(ctx, ccy_b);
        int idx_c = runtime_get_ccy_index(ctx, ccy_c);

        struct RouteEdge {
            bool found;
            double edge;
            uint64_t snap_ts;
        };
        RouteEdge edge_bc{false, -1e9, 0};
        RouteEdge edge_cb{false, -1e9, 0};

        for (size_t i = 0; i < total; ++i) {
            int mid = results[i].mid_i - 1;
            int end = results[i].end_i - 1;
            if (mid == idx_b && end == idx_c) {
                // Use ts_ns as freshness indicator (snap_tick_ts_ns was removed)
                if (!edge_bc.found || results[i].ts_ns > edge_bc.snap_ts) {
                    edge_bc.found = true;
                    edge_bc.edge = results[i].edge;
                    edge_bc.snap_ts = results[i].ts_ns;
                }
            } else if (mid == idx_c && end == idx_b) {
                if (!edge_cb.found || results[i].ts_ns > edge_cb.snap_ts) {
                    edge_cb.found = true;
                    edge_cb.edge = results[i].edge;
                    edge_cb.snap_ts = results[i].ts_ns;
                }
            }
        }

        double expected = 0.0;
        if (!compute_expected_edge(ctx, 0, idx_a, idx_b, idx_c, fee_bps, &expected)) {
            test_fail("compute edge failed for A->B->C->A");
        } else if (expected > MIN_EDGE_THRESHOLD) {
            if (!edge_bc.found) {
                test_fail("missing expected route A->B->C->A");
            } else {
                double diff = std::fabs(edge_bc.edge - expected);
                double diff_bps = diff * BPS_SCALE;
                double tol_edge = abs_tol_edge + rel_tol * std::fabs(expected);
                if (diff > tol_edge) {
                    if (log_count < 5) {
                        double p1_bid = 0.0, p1_ask = 0.0;
                        double p2_bid = 0.0, p2_ask = 0.0;
                        double p3_bid = 0.0, p3_ask = 0.0;
                        uint64_t ts = 0;
                        runtime_venue_best(ctx, 0, idx_a, idx_b, &p1_bid, &p1_ask, &ts);
                        runtime_venue_best(ctx, 0, idx_b, idx_c, &p2_bid, &p2_ask, &ts);
                        runtime_venue_best(ctx, 0, idx_c, idx_a, &p3_bid, &p3_ask, &ts);
                        printf("  [DBG] A->B->C->A exp=%.12f got=%.12f diff_bps=%.6f fee=%.6f\n",
                               expected, edge_bc.edge, diff_bps, fee_bps);
                        printf("        p1=%.12f p2=%.12f p3=%.12f pairs=[%s,%s,%s]\n",
                               p1_bid, p2_bid, p3_bid, pairs[0].c_str(), pairs[1].c_str(), pairs[2].c_str());
                        log_count++;
                    }
                    test_fail("edge mismatch for A->B->C->A");
                } else {
                    test_pass("A->B->C->A edge matches");
                }
            }
        } else if (edge_bc.found && edge_bc.edge > MIN_EDGE_THRESHOLD) {
            test_fail("unexpected positive route A->B->C->A");
        } else {
            test_pass("A->B->C->A negative edge filtered");
        }

        if (!compute_expected_edge(ctx, 0, idx_a, idx_c, idx_b, fee_bps, &expected)) {
            test_fail("compute edge failed for A->C->B->A");
        } else if (expected > MIN_EDGE_THRESHOLD) {
            if (!edge_cb.found) {
                test_fail("missing expected route A->C->B->A");
            } else {
                double diff = std::fabs(edge_cb.edge - expected);
                double diff_bps = diff * BPS_SCALE;
                double tol_edge = abs_tol_edge + rel_tol * std::fabs(expected);
                if (diff > tol_edge) {
                    if (log_count < 5) {
                        double p1_bid = 0.0, p1_ask = 0.0;
                        double p2_bid = 0.0, p2_ask = 0.0;
                        double p3_bid = 0.0, p3_ask = 0.0;
                        uint64_t ts = 0;
                        runtime_venue_best(ctx, 0, idx_a, idx_c, &p1_bid, &p1_ask, &ts);
                        runtime_venue_best(ctx, 0, idx_c, idx_b, &p2_bid, &p2_ask, &ts);
                        runtime_venue_best(ctx, 0, idx_b, idx_a, &p3_bid, &p3_ask, &ts);
                        printf("  [DBG] A->C->B->A exp=%.12f got=%.12f diff_bps=%.6f fee=%.6f\n",
                               expected, edge_cb.edge, diff_bps, fee_bps);
                        printf("        p1=%.12f p2=%.12f p3=%.12f pairs=[%s,%s,%s]\n",
                               p1_bid, p2_bid, p3_bid, pairs[0].c_str(), pairs[1].c_str(), pairs[2].c_str());
                        log_count++;
                    }
                    test_fail("edge mismatch for A->C->B->A");
                } else {
                    test_pass("A->C->B->A edge matches");
                }
            }
        } else if (edge_cb.found && edge_cb.edge > MIN_EDGE_THRESHOLD) {
            test_fail("unexpected positive route A->C->B->A");
        } else {
            test_pass("A->C->B->A negative edge filtered");
        }

        runtime_destroy(ctx);
    }

    printf("\nResults: %d passed, %d failed\n", g_tests_passed, g_tests_failed);
    return g_tests_failed > 0 ? 1 : 0;
}
