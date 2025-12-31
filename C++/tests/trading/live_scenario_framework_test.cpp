#include <cstdio>
#include <cstring>
#include <cmath>

#include "trading/execution/depth_simulator.h"
#include "utils/ticks.h"

enum {
    USDT = 0,
    BTC = 1,
    ETH = 2,
    USDC = 3,
    N_CCY = 4
};

struct book_t {
    depth_snapshot_t snap;
    depth_level_t bids[8];
    depth_level_t asks[8];
    int inverted;
    int active;
};

static book_t g_books[N_CCY][N_CCY];

static void reset_books() {
    memset(g_books, 0, sizeof(g_books));
    for (int i = 0; i < N_CCY; ++i) {
        for (int j = 0; j < N_CCY; ++j) {
            book_t *b = &g_books[i][j];
            b->snap.bids = b->bids;
            b->snap.asks = b->asks;
            b->snap.max_bids = 8;
            b->snap.max_asks = 8;
        }
    }
}

static void set_book(int from, int to, int inverted,
                     const depth_level_t *bids, size_t n_bids,
                     const depth_level_t *asks, size_t n_asks) {
    book_t *b = &g_books[from][to];
    b->active = 1;
    b->inverted = inverted;
    b->snap.ready = 1;
    b->snap.ts_ns = ticks_now_ns();
    b->snap.n_bids = n_bids;
    b->snap.n_asks = n_asks;
    if (n_bids > 0)
        memcpy(b->bids, bids, n_bids * sizeof(depth_level_t));
    if (n_asks > 0)
        memcpy(b->asks, asks, n_asks * sizeof(depth_level_t));
}

static exit_snapshot_t get_snapshot_cb(int from_ccy, int to_ccy, void *user_data) {
    (void)user_data;
    exit_snapshot_t out = {NULL, 0};
    if (from_ccy < 0 || from_ccy >= N_CCY || to_ccy < 0 || to_ccy >= N_CCY)
        return out;
    book_t *b = &g_books[from_ccy][to_ccy];
    if (!b->active || !b->snap.ready)
        return out;
    out.snap = &b->snap;
    out.inverted = b->inverted;
    return out;
}

static int check_best_path(const exit_paths_result_t *res,
                           const int *expected, int expected_hops,
                           double min_final, double max_final) {
    if (!res || res->n_paths <= 0 || res->best_path_idx < 0)
        return 0;
    const exit_path_t *best = &res->paths[res->best_path_idx];
    if (best->n_hops != expected_hops)
        return 0;
    for (int i = 0; i < expected_hops; ++i) {
        if (best->hops[i] != expected[i])
            return 0;
    }
    if (!(res->best_final_qty >= min_final && res->best_final_qty <= max_final))
        return 0;
    return 1;
}

static void print_path(const exit_path_t *p) {
    if (!p) return;
    for (int i = 0; i < p->n_hops; ++i) {
        printf("%d%s", p->hops[i], (i + 1) < p->n_hops ? "->" : "");
    }
}

struct frame_t {
    const char *name;
    void (*setup)();
    int stuck_ccy;
    double holding_qty;
    int expected_path[EXIT_MAX_HOPS];
    int expected_hops;
    double min_final;
    double max_final;
};

static void setup_frame_direct_deep() {
    reset_books();
    depth_level_t btc_usdt_bids[] = {{50000.0, 10.0}, {49950.0, 10.0}};
    depth_level_t btc_eth_bids[] = {{15.0, 10.0}};
    depth_level_t eth_usdt_bids[] = {{3300.0, 200.0}};
    set_book(BTC, USDT, 0, btc_usdt_bids, 2, NULL, 0);
    set_book(BTC, ETH, 0, btc_eth_bids, 1, NULL, 0);
    set_book(ETH, USDT, 0, eth_usdt_bids, 1, NULL, 0);
}

static void setup_frame_direct_thin() {
    reset_books();
    depth_level_t btc_usdt_bids[] = {{50000.0, 0.1}, {45000.0, 0.2}, {40000.0, 0.5}};
    depth_level_t btc_eth_bids[] = {{15.0, 10.0}};
    depth_level_t eth_usdt_bids[] = {{3320.0, 200.0}};
    set_book(BTC, USDT, 0, btc_usdt_bids, 3, NULL, 0);
    set_book(BTC, ETH, 0, btc_eth_bids, 1, NULL, 0);
    set_book(ETH, USDT, 0, eth_usdt_bids, 1, NULL, 0);
}

static void setup_frame_inverted_only() {
    reset_books();
    depth_level_t usdt_btc_asks[] = {{1.0 / 50000.0, 50000.0}};
    set_book(BTC, USDT, 1, NULL, 0, usdt_btc_asks, 1);
}

static int run_exit_frames() {
    int passed = 0;
    int total = 0;
    const double fee_bps = 10.0;
    frame_t frames[] = {
        {
            "direct path dominates",
            setup_frame_direct_deep,
            BTC,
            1.0,
            {BTC, USDT, 0, 0},
            2,
            49800.0,
            50000.0
        },
        {
            "thin direct, via path wins",
            setup_frame_direct_thin,
            BTC,
            1.0,
            {BTC, ETH, USDT, 0},
            3,
            49000.0,
            49800.0
        },
        {
            "inverted book still exits",
            setup_frame_inverted_only,
            BTC,
            1.0,
            {BTC, USDT, 0, 0},
            2,
            49000.0,
            50000.0
        }
    };

    for (size_t i = 0; i < sizeof(frames) / sizeof(frames[0]); ++i) {
        const frame_t *f = &frames[i];
        f->setup();
        exit_paths_result_t res = depth_find_all_exit_paths(
            f->stuck_ccy,
            USDT,
            f->holding_qty,
            N_CCY,
            3,
            fee_bps,
            get_snapshot_cb,
            NULL
        );

        printf("\n[EXIT FRAME] %s\n", f->name);
        printf("  best_final_qty=%.6f best_path=", res.best_final_qty);
        if (res.best_path_idx >= 0)
            print_path(&res.paths[res.best_path_idx]);
        printf("\n");

        total++;
        if (check_best_path(&res, f->expected_path, f->expected_hops, f->min_final, f->max_final)) {
            passed++;
        } else {
            printf("  FAIL: unexpected best exit path or final qty\n");
        }
    }
    printf("\nExit frames: %d/%d passed\n", passed, total);
    return (passed == total) ? 1 : 0;
}

static int run_depth_frames() {
    int passed = 0;
    int total = 0;

    depth_snapshot_t *leg1 = depth_snapshot_create(4);
    depth_snapshot_t *leg2 = depth_snapshot_create(4);
    depth_snapshot_t *leg3 = depth_snapshot_create(4);
    leg1->ready = leg2->ready = leg3->ready = 1;

    depth_level_t l1_bids[] = {{2.0, 10.0}};
    depth_level_t l2_bids[] = {{2.0, 5.0}};
    depth_level_t l3_bids[] = {{0.3, 100.0}};
    leg1->n_bids = 1; leg1->bids[0] = l1_bids[0];
    leg2->n_bids = 1; leg2->bids[0] = l2_bids[0];
    leg3->n_bids = 1; leg3->bids[0] = l3_bids[0];

    depth_result_t out = {};
    double qty = depth_find_max_size(leg1, leg2, leg3,
                                     0, 0, 0,
                                     0.0, 0.0,
                                     10.0, 0.1,
                                     0.0, 0.0, 0.0,
                                     &out);
    total++;
    if (qty > 0.0 && out.limiting_leg == 2) {
        passed++;
    } else {
        printf("Depth frame 1 FAIL: qty=%.6f limiting_leg=%d\n", qty, out.limiting_leg);
    }

    leg2->bids[0].quantity = 20.0;
    leg1->bids[0].quantity = 3.0;
    memset(&out, 0, sizeof(out));
    qty = depth_find_max_size(leg1, leg2, leg3,
                              0, 0, 0,
                              0.0, 0.0,
                              10.0, 0.1,
                              0.0, 0.0, 0.0,
                              &out);
    total++;
    if (qty > 0.0 && out.limiting_leg == 1) {
        passed++;
    } else {
        printf("Depth frame 2 FAIL: qty=%.6f limiting_leg=%d\n", qty, out.limiting_leg);
    }

    depth_snapshot_free(leg1);
    depth_snapshot_free(leg2);
    depth_snapshot_free(leg3);

    printf("Depth frames: %d/%d passed\n", passed, total);
    return (passed == total) ? 1 : 0;
}

int main() {
    printf("Live scenario framework test\n");
    int ok_exit = run_exit_frames();
    int ok_depth = run_depth_frames();
    printf("\nResult: %s\n", (ok_exit && ok_depth) ? "PASS" : "FAIL");
    return (ok_exit && ok_depth) ? 0 : 1;
}
