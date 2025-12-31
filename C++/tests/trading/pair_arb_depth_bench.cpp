// Benchmark for pair arb depth verification
#include <cstdio>
#include <cstring>
#include <chrono>
#include "planning/pair_arb_planner.h"

static depth_snapshot_t* create_realistic_depth(size_t n_levels, double base_price, bool is_asks) {
    depth_snapshot_t* snap = depth_snapshot_create(n_levels);
    snap->ready = 1;

    for (size_t i = 0; i < n_levels; i++) {
        double offset = is_asks ? (i * 0.5) : -(i * 0.5);  // 0.5 price increment
        double price = base_price + offset;
        double qty = 0.1 + (i * 0.05);  // Increasing liquidity deeper in book

        if (is_asks) {
            snap->asks[i] = {price, qty};
            snap->n_asks = i + 1;
        } else {
            snap->bids[i] = {price, qty};
            snap->n_bids = i + 1;
        }
    }
    return snap;
}

int main() {
    printf("=== Pair Arb Depth Verification Benchmark ===\n\n");

    constexpr int ITERATIONS = 100000;
    constexpr size_t DEPTH_LEVELS = 20;  // Realistic order book depth

    // Create realistic order books
    depth_snapshot_t* buy_depth = create_realistic_depth(DEPTH_LEVELS, 3000.0, true);   // asks
    depth_snapshot_t* sell_depth = create_realistic_depth(DEPTH_LEVELS, 3050.0, false); // bids

    pair_arb_result result{};
    snprintf(result.pair, sizeof(result.pair), "ETH/USDT");
    result.buy_venue_id = 1;
    result.sell_venue_id = 2;
    result.buy_price = 3000.0;
    result.sell_price = 3050.0;
    result.quantity = 0.5;  // Requires walking multiple levels
    result.buy_fee_bps = 10.0;
    result.sell_fee_bps = 10.0;

    // Warmup
    for (int i = 0; i < 1000; i++) {
        result.depth_verified = 0;
        verify_pair_arb_depth(&result, buy_depth, sell_depth, 5.0);
    }

    // Benchmark
    auto start = std::chrono::high_resolution_clock::now();

    int verified = 0;
    for (int i = 0; i < ITERATIONS; i++) {
        result.depth_verified = 0;
        if (verify_pair_arb_depth(&result, buy_depth, sell_depth, 5.0) == 1) {
            verified++;
        }
    }

    auto end = std::chrono::high_resolution_clock::now();
    auto elapsed_ns = std::chrono::duration_cast<std::chrono::nanoseconds>(end - start).count();

    double ns_per_call = (double)elapsed_ns / ITERATIONS;
    double calls_per_sec = 1e9 / ns_per_call;

    printf("Config: %d iterations, %zu depth levels\n", ITERATIONS, DEPTH_LEVELS);
    printf("Verified: %d / %d\n\n", verified, ITERATIONS);

    printf("╔════════════════════════════════════════════════╗\n");
    printf("║  verify_pair_arb_depth() Benchmark             ║\n");
    printf("╠════════════════════════════════════════════════╣\n");
    printf("║  Latency:     %6.1f ns/call                   ║\n", ns_per_call);
    printf("║  Throughput:  %5.2f M calls/sec               ║\n", calls_per_sec / 1e6);
    printf("╚════════════════════════════════════════════════╝\n");

    depth_snapshot_free(buy_depth);
    depth_snapshot_free(sell_depth);

    return 0;
}
