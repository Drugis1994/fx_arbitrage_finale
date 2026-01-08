#include <stdio.h>
#include <chrono>
#include <random>
#include <vector>
#include <algorithm>
#include <thread>
#include "runtime/runtime.h"
#include "utils/ticks.h"

using Clock = std::chrono::high_resolution_clock;

int main() {
    printf("=== Single-Tick Path Profiler ===\n\n");

    const int N_CCY = 30;
    const int N_ITERS = 50000;

    // Build currency codes
    char* ccys[N_CCY];
    for (int i = 0; i < N_CCY; i++) {
        ccys[i] = new char[8];
        snprintf(ccys[i], 8, "C%02d", i);
    }

    // Build realistic pair structure (like crypto: X/USDT, X/BTC, X/ETH)
    std::vector<char*> syms;
    for (int i = 1; i < N_CCY; i++) {
        char* s = new char[16];
        snprintf(s, 16, "%s/%s", ccys[i], ccys[0]); // X/USDT
        syms.push_back(s);
    }
    for (int i = 2; i < N_CCY; i++) {
        char* s = new char[16];
        snprintf(s, 16, "%s/%s", ccys[i], ccys[1]); // X/BTC
        syms.push_back(s);
    }
    for (int i = 3; i < N_CCY; i++) {
        char* s = new char[16];
        snprintf(s, 16, "%s/%s", ccys[i], ccys[2]); // X/ETH
        syms.push_back(s);
    }
    int n_pairs = syms.size();

    printf("Setup: %d currencies, %d pairs\n", N_CCY, n_pairs);

    // Create runtime
    runtime_ctx* ctx = runtime_create((const char**)syms.data(), n_pairs, ccys[0]);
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
        runtime_destroy(ctx);
        return 1;
    }

    // Pre-resolve all pairs for zero-string hot path
    std::vector<resolved_pair_t> resolved(n_pairs);
    for (int i = 0; i < n_pairs; i++) {
        runtime_resolve_pair(ctx, syms[i], &resolved[i]);
    }

    // Initialize with base prices
    std::mt19937 rng(42);
    double* BID = new double[N_CCY * N_CCY]();
    double* ASK = new double[N_CCY * N_CCY]();
    for (int i = 0; i < N_CCY; i++) {
        for (int j = 0; j < N_CCY; j++) {
            if (i == j) continue;
            double mid = 1.0 + (i - j) * 0.01;
            double spread = mid * 0.0001;
            BID[i * N_CCY + j] = mid - spread/2;
            ASK[i * N_CCY + j] = mid + spread/2;
        }
    }
    runtime_push_full(ctx, BID, ASK, ticks_now_cycles());
    std::this_thread::sleep_for(std::chrono::milliseconds(50));

    // Drain initial results
    result_t results[512];
    size_t n_results;
    runtime_poll(ctx, results, 512, &n_results);

    printf("\n--- Profiling %d single-tick iterations ---\n\n", N_ITERS);

    std::uniform_int_distribution<int> pair_dist(0, n_pairs - 1);
    std::uniform_real_distribution<double> price_dist(0.9999, 1.0001);

    std::vector<int64_t> push_times;
    std::vector<int64_t> poll_times;
    std::vector<int64_t> total_times;
    push_times.reserve(N_ITERS);
    poll_times.reserve(N_ITERS);
    total_times.reserve(N_ITERS);

    for (int iter = 0; iter < N_ITERS; iter++) {
        int pair_idx = pair_dist(rng);
        const auto& rp = resolved[pair_idx];
        double mid = 1.0 + price_dist(rng);
        double spread = mid * 0.0001;

        auto t0 = Clock::now();

        // PUSH phase (zero-string hot path)
        runtime_push_tick_by_indices(ctx, rp.i0, rp.j0, 0, mid - spread/2, mid + spread/2, ticks_now_cycles());
        auto t1 = Clock::now();

        // Small delay for processing
        std::this_thread::sleep_for(std::chrono::microseconds(5));

        // POLL phase
        auto t2 = Clock::now();
        size_t n = 0;
        runtime_poll(ctx, results, 512, &n);
        auto t3 = Clock::now();

        push_times.push_back(std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count());
        poll_times.push_back(std::chrono::duration_cast<std::chrono::nanoseconds>(t3 - t2).count());
        total_times.push_back(std::chrono::duration_cast<std::chrono::nanoseconds>(t3 - t0).count());
    }

    // Sort for percentiles
    std::sort(push_times.begin(), push_times.end());
    std::sort(poll_times.begin(), poll_times.end());
    std::sort(total_times.begin(), total_times.end());

    auto percentile = [](std::vector<int64_t>& v, double p) -> double {
        int idx = (int)(v.size() * p);
        if (idx >= (int)v.size()) idx = v.size() - 1;
        return v[idx] / 1000.0; // ns to μs
    };

    printf("PUSH (runtime_push_tick_by_indices):\n");
    printf("  p50=%.2f  p95=%.2f  p99=%.2f  p999=%.2f μs\n",
           percentile(push_times, 0.5), percentile(push_times, 0.95),
           percentile(push_times, 0.99), percentile(push_times, 0.999));

    printf("\nPOLL (runtime_poll):\n");
    printf("  p50=%.2f  p95=%.2f  p99=%.2f  p999=%.2f μs\n",
           percentile(poll_times, 0.5), percentile(poll_times, 0.95),
           percentile(poll_times, 0.99), percentile(poll_times, 0.999));

    printf("\nTOTAL (push + 5μs sleep + poll):\n");
    printf("  p50=%.2f  p95=%.2f  p99=%.2f  p999=%.2f μs\n",
           percentile(total_times, 0.5), percentile(total_times, 0.95),
           percentile(total_times, 0.99), percentile(total_times, 0.999));

    // Now measure raw engine eval without runtime overhead
    printf("\n--- Raw timing breakdown ---\n");

    int64_t sum_push = 0, sum_poll = 0;
    for (auto t : push_times) sum_push += t;
    for (auto t : poll_times) sum_poll += t;

    printf("Avg push: %.2f μs\n", sum_push / (double)N_ITERS / 1000.0);
    printf("Avg poll: %.2f μs\n", sum_poll / (double)N_ITERS / 1000.0);
    printf("Sleep overhead: 5.00 μs (fixed)\n");

    // Cleanup
    runtime_stop(ctx);
    runtime_destroy(ctx);
    for (int i = 0; i < N_CCY; i++) delete[] ccys[i];
    for (auto s : syms) delete[] s;
    delete[] BID;
    delete[] ASK;

    printf("\n=== Done ===\n");
    return 0;
}
