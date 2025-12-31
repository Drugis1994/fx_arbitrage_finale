#include <cstdio>
#include <cmath>
#include <cstring>

#include "execution/depth_simulator.h"
#include "utils/math_utils.h"

typedef struct {
    int passed;
    int failed;
} TestResult;

static void test_pass(TestResult &tr, const char *name) {
    tr.passed++;
    printf("✓ %s\n", name);
}

static void test_fail(TestResult &tr, const char *name, const char *reason) {
    tr.failed++;
    printf("✗ %s: %s\n", name, reason);
}

static depth_snapshot_t *make_snapshot(double bid, double bid_qty, double ask, double ask_qty) {
    depth_snapshot_t *snap = depth_snapshot_create(4);
    snap->ready = 1;
    snap->n_bids = 1;
    snap->n_asks = 1;
    snap->bids[0].price = bid;
    snap->bids[0].quantity = bid_qty;
    snap->asks[0].price = ask;
    snap->asks[0].quantity = ask_qty;
    return snap;
}

static double simulate_exec_single_level(double start_qty,
                                         double bid1, double ask1, int inv1, double step1,
                                         double bid2, double ask2, int inv2, double step2,
                                         double bid3, double ask3, int inv3, double step3,
                                         double fee_bps) {
    double fee_mult = fee_multiplier(fee_bps);
    double qty = start_qty;

    auto apply_leg = [&](double bid, double ask, int inv, double step) {
        if (inv == 0) {
            double sell_qty = round_qty_down(qty, step);
            if (!(sell_qty > 0.0)) {
                qty = 0.0;
                return;
            }
            double recv = sell_qty * bid;
            qty = recv * fee_mult;
        } else {
            double buy_qty = round_qty_down(qty / ask, step);
            if (!(buy_qty > 0.0)) {
                qty = 0.0;
                return;
            }
            double recv = buy_qty;
            qty = recv * fee_mult;
        }
    };

    apply_leg(bid1, ask1, inv1, step1);
    if (!(qty > 0.0)) return 0.0;
    apply_leg(bid2, ask2, inv2, step2);
    if (!(qty > 0.0)) return 0.0;
    apply_leg(bid3, ask3, inv3, step3);
    return qty;
}

static bool test_single_level_rounding(TestResult &tr,
                                       const char *name,
                                       double start_qty,
                                       int inv1, int inv2, int inv3,
                                       double bid1, double ask1,
                                       double bid2, double ask2,
                                       double bid3, double ask3,
                                       double step1, double step2, double step3,
                                       double fee_bps) {
    depth_snapshot_t *s1 = make_snapshot(bid1, 1e9, ask1, 1e9);
    depth_snapshot_t *s2 = make_snapshot(bid2, 1e9, ask2, 1e9);
    depth_snapshot_t *s3 = make_snapshot(bid3, 1e9, ask3, 1e9);

    depth_result_t res{};
    int ok = depth_simulate_route(0, 1, 2, start_qty,
                                  s1, s2, s3,
                                  inv1, inv2, inv3,
                                  fee_bps, fee_bps, fee_bps,
                                  step1, step2, step3,
                                  &res);

    double exec_final = simulate_exec_single_level(start_qty,
                                                   bid1, ask1, inv1, step1,
                                                   bid2, ask2, inv2, step2,
                                                   bid3, ask3, inv3, step3,
                                                   fee_bps);

    depth_snapshot_free(s1);
    depth_snapshot_free(s2);
    depth_snapshot_free(s3);

    if (!ok && exec_final == 0.0) {
        test_pass(tr, name);
        return true;
    }
    if (!ok && exec_final > 0.0) {
        test_fail(tr, name, "depth_simulate_route returned 0 but exec had size");
        return false;
    }
    if (ok && std::fabs(res.final_qty - exec_final) > 1e-8) {
        char err[128];
        snprintf(err, sizeof(err), "final_qty %.10f vs exec %.10f", res.final_qty, exec_final);
        test_fail(tr, name, err);
        return false;
    }

    test_pass(tr, name);
    return true;
}

int main() {
    TestResult tr{0, 0};

    test_single_level_rounding(tr,
                               "BUY/BUY/SELL rounding",
                               1000.0,
                               1, 1, 0,
                               99.0, 100.0,
                               0.0099, 0.0100,
                               10000.0, 10010.0,
                               0.01, 0.001, 0.1,
                               10.0);

    test_single_level_rounding(tr,
                               "SELL/BUY/SELL rounding",
                               250.0,
                               0, 1, 0,
                               1.99, 2.01,
                               0.49, 0.50,
                               1.49, 1.51,
                               0.05, 0.02, 0.1,
                               5.0);

    test_single_level_rounding(tr,
                               "Rounds to zero",
                               1.0,
                               0, 0, 0,
                               10.0, 10.5,
                               10.0, 10.5,
                               10.0, 10.5,
                               10.0, 1.0, 1.0,
                               10.0);

    printf("\nResults: %d passed, %d failed\n", tr.passed, tr.failed);
    return tr.failed > 0 ? 1 : 0;
}
