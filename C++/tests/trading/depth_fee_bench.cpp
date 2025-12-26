/**
 * Quick benchmark for depth_simulate_route fee optimization
 * Measures performance before/after the uniform fee optimization
 */

#include "risk_controller.h"
#include <cstdio>
#include <cstring>
#include <chrono>

static depth_snapshot_t* create_snap(int n_levels, double base_price) {
    depth_snapshot_t *snap = depth_snapshot_create(100);
    snap->ready = 1;
    snap->n_bids = n_levels;
    snap->n_asks = n_levels;
    for (int i = 0; i < n_levels; ++i) {
        snap->bids[i].price = base_price * (1.0 - 0.001 * (i + 1));
        snap->bids[i].quantity = 10.0;
        snap->asks[i].price = base_price * (1.0 + 0.001 * (i + 1));
        snap->asks[i].quantity = 10.0;
    }
    return snap;
}

int main() {
    printf("=== depth_simulate_route Fee Optimization Benchmark ===\n\n");

    // Create test snapshots
    depth_snapshot_t *snap1 = create_snap(20, 50000.0);  // BTC/USDT
    depth_snapshot_t *snap2 = create_snap(20, 0.04);      // ETH/BTC
    depth_snapshot_t *snap3 = create_snap(20, 4000.0);    // ETH/USDT

    const int ITERS = 100000;
    depth_result_t res;
    double total_edge = 0.0;

    // Warmup
    for (int i = 0; i < 1000; ++i) {
        depth_simulate_route(0, 1, 2, 1000.0, snap1, snap2, snap3,
                             1, 1, 0, 10.0, 10.0, 10.0, 0.0, 0.0, 0.0, &res);
    }

    // Benchmark with UNIFORM fees (10, 10, 10)
    auto t0 = std::chrono::high_resolution_clock::now();
    for (int i = 0; i < ITERS; ++i) {
        depth_simulate_route(0, 1, 2, 1000.0, snap1, snap2, snap3,
                             1, 1, 0, 10.0, 10.0, 10.0, 0.0, 0.0, 0.0, &res);
        total_edge += res.realized_edge_bps;
    }
    auto t1 = std::chrono::high_resolution_clock::now();
    double uniform_ns = std::chrono::duration<double, std::nano>(t1 - t0).count() / ITERS;
    double uniform_edge = res.realized_edge_bps;

    // Benchmark with MIXED fees (10, 12, 8)
    total_edge = 0.0;
    auto t2 = std::chrono::high_resolution_clock::now();
    for (int i = 0; i < ITERS; ++i) {
        depth_simulate_route(0, 1, 2, 1000.0, snap1, snap2, snap3,
                             1, 1, 0, 10.0, 12.0, 8.0, 0.0, 0.0, 0.0, &res);
        total_edge += res.realized_edge_bps;
    }
    auto t3 = std::chrono::high_resolution_clock::now();
    double mixed_ns = std::chrono::duration<double, std::nano>(t3 - t2).count() / ITERS;
    double mixed_edge = res.realized_edge_bps;

    printf("Results (%d iterations each):\n", ITERS);
    printf("  Uniform fees (10,10,10): %.1f ns/call, edge=%.4f bps\n", uniform_ns, uniform_edge);
    printf("  Mixed fees   (10,12,8):  %.1f ns/call, edge=%.4f bps\n", mixed_ns, mixed_edge);
    printf("\n");

    // Verify correctness
    depth_result_t verify1, verify2;
    depth_simulate_route(0, 1, 2, 1000.0, snap1, snap2, snap3,
                         1, 1, 0, 10.0, 10.0, 10.0, 0.0, 0.0, 0.0, &verify1);
    printf("Verification (uniform 10,10,10):\n");
    printf("  final_qty=%.6f, edge=%.4f bps, pnl=%.6f\n",
           verify1.final_qty, verify1.realized_edge_bps, verify1.realized_pnl);

    depth_simulate_route(0, 1, 2, 1000.0, snap1, snap2, snap3,
                         1, 1, 0, 10.0, 12.0, 8.0, 0.0, 0.0, 0.0, &verify2);
    printf("Verification (mixed 10,12,8):\n");
    printf("  final_qty=%.6f, edge=%.4f bps, pnl=%.6f\n",
           verify2.final_qty, verify2.realized_edge_bps, verify2.realized_pnl);

    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    printf("\n=== Benchmark Complete ===\n");
    return 0;
}
