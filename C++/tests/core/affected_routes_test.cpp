#include <stdio.h>
#include <chrono>
#include <random>
#include <thread>
#include <vector>
#include "runtime/runtime.h"
#include "engine/engine.h"
#include "utils/ticks.h"

using Clock = std::chrono::high_resolution_clock;

int main() {
    printf("=== Affected-Routes Benchmark ===\n\n");

    const int N_CCY = 55;
    const int N_ITERS = 1000000;  // 1M iterations for accurate throughput

    // Build currency codes
    char* ccys[N_CCY];
    for (int i = 0; i < N_CCY; i++) {
        ccys[i] = new char[8];
        snprintf(ccys[i], 8, "C%02d", i);
    }

    // Build instrument list
    int n_pairs = 0;
    char* syms[N_CCY * N_CCY];
    for (int i = 0; i < N_CCY; i++) {
        for (int j = 0; j < N_CCY; j++) {
            if (i == j) continue;
            syms[n_pairs] = new char[16];
            snprintf(syms[n_pairs], 16, "%s/%s", ccys[i], ccys[j]);
            n_pairs++;
        }
    }

    printf("Setup: %d currencies, %d pairs\n", N_CCY, n_pairs);

    // Create runtime
    runtime_ctx* ctx = runtime_create((const char**)syms, n_pairs, ccys[0]);
    if (!ctx) {
        printf("Failed to create runtime\n");
        return 1;
    }
    if (!runtime_register_venue(ctx, 0)) {
        printf("Failed to register venue\n");
        runtime_destroy(ctx);
        return 1;
    }

    if (!runtime_start(ctx)) {
        printf("Failed to start runtime\n");
        return 1;
    }

    // Configure venue safety settings (exercising new APIs)
    engine_t* eng = runtime_engine(ctx);
    if (eng) {
        engine_set_stale_threshold_ns(eng, 1000000);  // 1ms stale threshold
        // Note: single-venue mode not enabled for benchmark testing
    }

    // Pre-resolve all pairs for zero-string hot path
    std::vector<resolved_pair_t> resolved(n_pairs);
    for (int i = 0; i < n_pairs; i++) {
        runtime_resolve_pair(ctx, syms[i], &resolved[i]);
    }

    // Initialize matrix with base rates
    std::mt19937 rng(42);
    std::uniform_real_distribution<double> rate_dist(0.99, 1.01);

    // Push initial full matrix
    double* BID = new double[N_CCY * N_CCY]();
    double* ASK = new double[N_CCY * N_CCY]();

    for (int i = 0; i < N_CCY; i++) {
        for (int j = 0; j < N_CCY; j++) {
            if (i == j) continue;
            double mid = 1.0 + (i - j) * 0.001;
            double spread = mid * 0.0001;  // 1 bp spread
            BID[i * N_CCY + j] = mid - spread/2;
            ASK[i * N_CCY + j] = mid + spread/2;
        }
    }

    runtime_push_full(ctx, BID, ASK, ticks_now_cycles());
    std::this_thread::sleep_for(std::chrono::milliseconds(100));  // Let initial eval complete

    // Drain any initial results
    result_t results[512];
    size_t n_results = 0;
    runtime_poll(ctx, results, 512, &n_results);

    printf("\n--- Single-tick update benchmark ---\n");
    printf("Updating ONE pair per iteration (simulates real WebSocket feed)\n\n");

    // Benchmark: single-tick updates
    std::uniform_int_distribution<int> pair_dist(0, n_pairs - 1);
    uint64_t total_results = 0;

    auto t0 = Clock::now();

    for (int iter = 0; iter < N_ITERS; iter++) {
        // Pick random pair to update
        int pair_idx = pair_dist(rng);
        int i = pair_idx / (N_CCY - 1);
        int j = pair_idx % (N_CCY - 1);
        if (j >= i) j++;  // Skip diagonal

        // Push single tick using pre-resolved indices
        double mid = 1.0 + (i - j) * 0.001 + rate_dist(rng) * 0.001;
        double spread = mid * 0.0001;
        const auto& rp = resolved[pair_idx];
        runtime_push_tick_by_indices(ctx, rp.i0, rp.j0, 0, mid - spread/2, mid + spread/2, ticks_now_cycles());
    }

    auto t1 = Clock::now();

    // Poll any remaining results
    size_t n = 0;
    if (runtime_poll(ctx, results, 512, &n)) {
        total_results += n;
    }

    double elapsed_ms = std::chrono::duration<double, std::milli>(t1 - t0).count();
    double ticks_per_sec = N_ITERS / (elapsed_ms / 1000.0);
    double ns_per_tick = (elapsed_ms * 1e6) / N_ITERS;

    printf("  %d single-tick updates\n", N_ITERS);
    printf("  Total elapsed: %.2f ms\n", elapsed_ms);
    printf("  Throughput: %.2fM ticks/sec\n", ticks_per_sec / 1e6);
    printf("  Latency: %.1f ns/tick\n", ns_per_tick);
    printf("  Results found: %llu\n", (unsigned long long)total_results);

    // Cleanup
    runtime_stop(ctx);
    runtime_destroy(ctx);

    for (int i = 0; i < N_CCY; i++) delete[] ccys[i];
    for (int i = 0; i < n_pairs; i++) delete[] syms[i];
    delete[] BID;
    delete[] ASK;

    printf("\n=== Done ===\n");
    return 0;
}
