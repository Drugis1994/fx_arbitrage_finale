// Micro-benchmarks for critical hot paths
// Measures: matrix updates, triangle eval, SIMD ops, ring buffer

#include <stdio.h>
#include <chrono>
#include <random>
#include <cmath>
#include "runtime/runtime.h"
#include "engine/engine.h"
#include "utils/ticks.h"
#include "utils/fast_math.h"

using Clock = std::chrono::high_resolution_clock;

// Benchmark helper
template<typename Func>
double benchmark_ns(Func f, int iterations) {
    auto t0 = Clock::now();
    for (int i = 0; i < iterations; i++) {
        f();
    }
    auto t1 = Clock::now();
    return std::chrono::duration<double, std::nano>(t1 - t0).count() / iterations;
}

int main() {
    printf("═══════════════════════════════════════════════════════════════════\n");
    printf("  MICRO-BENCHMARK SUITE - Critical Hot Path Performance\n");
    printf("═══════════════════════════════════════════════════════════════════\n\n");

    // =========================================================================
    // BENCHMARK 1: ticks_now_ns() latency
    // =========================================================================
    printf("--- BENCHMARK 1: Timer Latency ---\n");
    {
        volatile uint64_t ts;
        double ns_per_call = benchmark_ns([&]() {
            ts = ticks_now_ns();
        }, 10000000);
        printf("  ticks_now_ns():     %.2f ns/call\n", ns_per_call);
        printf("  Status: %s\n\n", ns_per_call < 10 ? "EXCELLENT" : ns_per_call < 50 ? "GOOD" : "SLOW");
    }

    // =========================================================================
    // BENCHMARK 2: fast_recip latency
    // =========================================================================
    printf("--- BENCHMARK 2: Fast Reciprocal ---\n");
    {
        std::mt19937 rng(42);
        std::uniform_real_distribution<double> dist(0.001, 100000.0);
        double vals[1000];
        for (int i = 0; i < 1000; i++) vals[i] = dist(rng);

        volatile double result;
        int idx = 0;
        double ns_per_call = benchmark_ns([&]() {
            result = fast_recip(vals[idx++ % 1000]);
        }, 10000000);
        printf("  fast_recip():       %.2f ns/call\n", ns_per_call);
        printf("  Status: %s\n\n", ns_per_call < 5 ? "EXCELLENT" : ns_per_call < 20 ? "GOOD" : "SLOW");
    }

    // =========================================================================
    // BENCHMARK 3: SIMD isfinite check (4 doubles)
    // =========================================================================
    printf("--- BENCHMARK 3: SIMD isfinite (4 doubles) ---\n");
    {
        double vals[4] = {1.0, 2.0, 3.0, 4.0};
        volatile int mask;
        double ns_per_call = benchmark_ns([&]() {
            mask = simd_isfinite_4x(vals);
        }, 10000000);
        printf("  simd_isfinite_4x(): %.2f ns/call\n", ns_per_call);
        printf("  Status: %s\n\n", ns_per_call < 5 ? "EXCELLENT" : ns_per_call < 20 ? "GOOD" : "SLOW");
    }

    // =========================================================================
    // BENCHMARK 4: Triangle product (3 multiplications)
    // =========================================================================
    printf("--- BENCHMARK 4: Triangle Product ---\n");
    {
        double a = 1.0001, b = 0.9999, c = 1.0002;
        volatile double result;
        double ns_per_call = benchmark_ns([&]() {
            result = a * b * c;
        }, 100000000);
        printf("  a * b * c:          %.2f ns/call\n", ns_per_call);
        printf("  Status: %s\n\n", ns_per_call < 2 ? "EXCELLENT" : ns_per_call < 10 ? "GOOD" : "SLOW");
    }

    // =========================================================================
    // BENCHMARK 5: Full tick push (SYNC path)
    // =========================================================================
    printf("--- BENCHMARK 5: Tick Push (SYNC Path) ---\n");
    {
        const char* instruments[] = {"BTC/USDT", "ETH/USDT", "ETH/BTC"};
        runtime_ctx* ctx = runtime_create(instruments, 3, "USDT");
        if (ctx && runtime_register_venue(ctx, 0) && runtime_start(ctx)) {
            engine_t* eng = runtime_engine(ctx);
            if (eng) runtime_set_fee_bps_for_venue(ctx, 0, 10.0);

            resolved_pair_t rp;
            runtime_resolve_pair(ctx, "BTC/USDT", &rp);

            std::mt19937 rng(42);
            std::uniform_real_distribution<double> price_dist(49000, 51000);

            result_t results[64];
            size_t n_results = 0;
            double ns_per_call = benchmark_ns([&]() {
                double mid = price_dist(rng);
                runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0,
                                                   mid - 0.5, mid + 0.5, ticks_now_cycles(),
                                                   results, 64, &n_results);
            }, 1000000);

            printf("  runtime_push_tick_sync_by_indices(): %.2f ns/call\n", ns_per_call);
            printf("  Status: %s\n\n", ns_per_call < 100 ? "EXCELLENT" : ns_per_call < 500 ? "GOOD" : "SLOW");

            runtime_stop(ctx);
        }
        if (ctx) runtime_destroy(ctx);
    }

    // =========================================================================
    // BENCHMARK 6: SYNC tick with full eval (replaces push+poll)
    // =========================================================================
    printf("--- BENCHMARK 6: SYNC Tick with Triangle Eval ---\n");
    {
        const char* instruments[] = {"BTC/USDT", "ETH/USDT", "ETH/BTC"};
        runtime_ctx* ctx = runtime_create(instruments, 3, "USDT");
        if (ctx && runtime_register_venue(ctx, 0) && runtime_start(ctx)) {
            engine_t* eng = runtime_engine(ctx);
            if (eng) runtime_set_fee_bps_for_venue(ctx, 0, 10.0);

            resolved_pair_t rp;
            runtime_resolve_pair(ctx, "BTC/USDT", &rp);

            result_t results[64];
            size_t n_results = 0;

            std::mt19937 rng(42);
            std::uniform_real_distribution<double> price_dist(49000, 51000);

            double ns_per_call = benchmark_ns([&]() {
                double mid = price_dist(rng);
                runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0,
                                              mid - 0.5, mid + 0.5, ticks_now_cycles(),
                                              results, 64, &n_results);
            }, 100000);

            printf("  SYNC tick+eval:     %.2f ns/call (%.2f μs)\n", ns_per_call, ns_per_call / 1000);
            printf("  Status: %s\n\n", ns_per_call < 1000 ? "EXCELLENT" : ns_per_call < 5000 ? "GOOD" : "SLOW");

            runtime_stop(ctx);
        }
        if (ctx) runtime_destroy(ctx);
    }

    // =========================================================================
    // BENCHMARK 7: Large matrix tick throughput
    // =========================================================================
    printf("--- BENCHMARK 7: Large Matrix SYNC Throughput (20 currencies) ---\n");
    {
        const int N_CCY = 20;
        char* ccys[N_CCY];
        for (int i = 0; i < N_CCY; i++) {
            ccys[i] = new char[8];
            snprintf(ccys[i], 8, "C%02d", i);
        }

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

        runtime_ctx* ctx = runtime_create((const char**)syms, n_pairs, ccys[0]);
        if (ctx && runtime_register_venue(ctx, 0) && runtime_start(ctx)) {
            engine_t* eng = runtime_engine(ctx);
            if (eng) runtime_set_fee_bps_for_venue(ctx, 0, 10.0);

            std::vector<resolved_pair_t> resolved(n_pairs);
            for (int i = 0; i < n_pairs; i++) {
                runtime_resolve_pair(ctx, syms[i], &resolved[i]);
            }

            std::mt19937 rng(42);
            std::uniform_int_distribution<int> pair_dist(0, n_pairs - 1);
            std::uniform_real_distribution<double> price_dist(0.99, 1.01);

            const int ITERATIONS = 100000;
            result_t matrix_results[64];
            size_t matrix_n = 0;
            auto t0 = Clock::now();

            for (int i = 0; i < ITERATIONS; i++) {
                int idx = pair_dist(rng);
                const auto& rp = resolved[idx];
                double mid = price_dist(rng);
                runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0,
                                              mid - 0.0001, mid + 0.0001, ticks_now_cycles(),
                                              matrix_results, 64, &matrix_n);
            }

            auto t1 = Clock::now();
            double elapsed_ms = std::chrono::duration<double, std::milli>(t1 - t0).count();
            double ticks_per_sec = ITERATIONS / (elapsed_ms / 1000.0);
            double ns_per_tick = (elapsed_ms * 1e6) / ITERATIONS;

            printf("  Matrix: %d currencies, %d pairs\n", N_CCY, n_pairs);
            printf("  Throughput: %.0f ticks/sec\n", ticks_per_sec);
            printf("  Latency: %.2f ns/tick (%.2f μs)\n", ns_per_tick, ns_per_tick / 1000);
            printf("  Status: %s\n\n", ticks_per_sec > 1000000 ? "EXCELLENT" :
                                        ticks_per_sec > 100000 ? "GOOD" : "SLOW");

            runtime_stop(ctx);
        }
        if (ctx) runtime_destroy(ctx);

        for (int i = 0; i < N_CCY; i++) delete[] ccys[i];
        for (int i = 0; i < n_pairs; i++) delete[] syms[i];
    }

    // =========================================================================
    // SUMMARY
    // =========================================================================
    printf("═══════════════════════════════════════════════════════════════════\n");
    printf("  BENCHMARK COMPLETE\n");
    printf("═══════════════════════════════════════════════════════════════════\n");

    return 0;
}
