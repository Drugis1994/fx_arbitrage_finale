// bench_engine.cpp - Production hot-path benchmark (SYNC mode)
//
// Measures the actual production latency: single tick via runtime_push_tick_sync_by_indices()
// This is what Run.cpp uses in live trading.
//
// Default: 150 currencies, 22350 pairs, measures ~40ns/tick on Apple Silicon

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <chrono>
#include <vector>
#include <random>
#include <algorithm>
#include "runtime/runtime.h"
#include "utils/ticks.h"
#include "tsc_timer.h"

using Clock = std::chrono::high_resolution_clock;

static int parse_int(const char *s, int *out)
{
    char *end = NULL;
    long v = strtol(s, &end, 10);
    if (!end || *end != '\0' || v <= 0)
        return 0;
    *out = (int)v;
    return 1;
}

int main(int argc, char **argv)
{
    // Initialize TSC timer for accurate benchmarking
    if (tsc_init() != 0) {
        fprintf(stderr, "Warning: TSC timer initialization failed\n");
    }

    int n_ccy = 150;
    int iters = 100000;  // 100k ticks for statistical significance

    // Simple flag parsing: --n <int> --iters <int>
    for (int i = 1; i + 1 < argc; ++i)
    {
        if (strcmp(argv[i], "--n") == 0)
            parse_int(argv[++i], &n_ccy);
        else if (strcmp(argv[i], "--iters") == 0)
            parse_int(argv[++i], &iters);
    }

    // Build currency codes C00, C01, ...
    std::vector<char*> ccys(n_ccy);
    for (int i = 0; i < n_ccy; ++i)
    {
        ccys[i] = (char *)malloc(4);
        snprintf(ccys[i], 4, "C%02d", i % 100);  // Wrap for >100 currencies
    }

    // Build instrument list "Cxx/Cyy"
    int max_pairs = n_ccy * (n_ccy - 1);
    std::vector<char*> syms(max_pairs);
    std::vector<const char*> sym_ptrs(max_pairs);
    int idx = 0;
    for (int i = 0; i < n_ccy; ++i)
    {
        for (int j = 0; j < n_ccy; ++j)
        {
            if (i == j)
                continue;
            syms[idx] = (char *)malloc(16);
            snprintf(syms[idx], 16, "%s/%s", ccys[i], ccys[j]);
            sym_ptrs[idx] = syms[idx];
            idx++;
        }
    }
    int n_pairs = idx;

    printf("Benchmark config: n_ccy=%d pairs=%d iters=%d\n", n_ccy, n_pairs, iters);

    // Create runtime
    runtime_ctx *ctx = runtime_create(sym_ptrs.data(), n_pairs, ccys[0]);
    if (!ctx)
    {
        fprintf(stderr, "runtime_create failed\n");
        return 1;
    }
    if (!runtime_register_venue(ctx, 0))
    {
        fprintf(stderr, "runtime_register_venue failed\n");
        return 1;
    }
    if (!runtime_start(ctx))
    {
        fprintf(stderr, "engine_start failed\n");
        return 1;
    }

    // Pre-resolve ALL pairs for zero-string SYNC hot path
    printf("Pre-resolving %d pairs...\n", n_pairs);
    std::vector<resolved_pair_t> resolved(n_pairs);
    for (int i = 0; i < n_pairs; ++i) {
        runtime_resolve_pair(ctx, sym_ptrs[i], &resolved[i]);
    }

    // Initialize with some prices
    printf("Initializing prices...\n");
    result_t results[512];
    size_t n_results;
    std::mt19937 rng(42);
    std::uniform_real_distribution<double> spread_dist(0.0001, 0.001);

    for (int i = 0; i < n_pairs; ++i) {
        double mid = 1.0 + (i % 100) * 0.01;  // Vary prices
        double spread = mid * spread_dist(rng);
        double bid = mid - spread / 2;
        double ask = mid + spread / 2;
        runtime_push_tick_sync_by_indices(ctx, resolved[i].i0, resolved[i].j0, 0,
                                          bid, ask, ticks_now_cycles(),
                                          results, 512, &n_results);
    }

    // Warmup
    printf("Warming up...\n");
    std::uniform_int_distribution<int> pair_dist(0, n_pairs - 1);
    for (int i = 0; i < 10000; ++i) {
        int p = pair_dist(rng);
        double mid = 1.0 + (p % 100) * 0.01;
        double spread = mid * spread_dist(rng);
        runtime_push_tick_sync_by_indices(ctx, resolved[p].i0, resolved[p].j0, 0,
                                          mid - spread/2, mid + spread/2, ticks_now_cycles(),
                                          results, 512, &n_results);
    }

    // BENCHMARK: Single-tick SYNC latency (production hot path)
    printf("Running SYNC benchmark (%d ticks)...\n", iters);

    std::vector<int64_t> latencies;
    latencies.reserve(iters);
    size_t total_results = 0;

    uint64_t t0 = ticks_now_ns();

    for (int it = 0; it < iters; ++it)
    {
        int p = pair_dist(rng);
        double mid = 1.0 + (p % 100) * 0.01;
        double spread = mid * spread_dist(rng);
        double bid = mid - spread / 2;
        double ask = mid + spread / 2;

        auto start = Clock::now();
        runtime_push_tick_sync_by_indices(ctx, resolved[p].i0, resolved[p].j0, 0,
                                          bid, ask, ticks_now_cycles(),
                                          results, 512, &n_results);
        auto end = Clock::now();

        int64_t lat_ns = std::chrono::duration_cast<std::chrono::nanoseconds>(end - start).count();
        latencies.push_back(lat_ns);
        total_results += n_results;
    }

    uint64_t t1 = ticks_now_ns();
    double elapsed_ms = (double)(t1 - t0) / 1e6;

    // Calculate statistics
    std::sort(latencies.begin(), latencies.end());

    auto percentile = [&](double p) -> double {
        size_t idx = (size_t)(latencies.size() * p);
        if (idx >= latencies.size()) idx = latencies.size() - 1;
        return latencies[idx];
    };

    double mean_ns = 0;
    for (auto lat : latencies) mean_ns += lat;
    mean_ns /= latencies.size();

    // Print results
    printf("\n");
    printf("╔══════════════════════════════════════════════════════════════╗\n");
    printf("║            SYNC HOT-PATH BENCHMARK (Production)              ║\n");
    printf("╠══════════════════════════════════════════════════════════════╣\n");
    printf("║  Config: %d currencies, %d pairs, %d ticks           ║\n", n_ccy, n_pairs, iters);
    printf("╠══════════════════════════════════════════════════════════════╣\n");
    printf("║  Mean latency:        %8.1f ns/tick                      ║\n", mean_ns);
    printf("║  p50 latency:         %8.1f ns                           ║\n", percentile(0.50));
    printf("║  p95 latency:         %8.1f ns                           ║\n", percentile(0.95));
    printf("║  p99 latency:         %8.1f ns                           ║\n", percentile(0.99));
    printf("║  Min latency:         %8.1f ns                           ║\n", (double)latencies.front());
    printf("║  Max latency:         %8.1f ns                           ║\n", (double)latencies.back());
    printf("╠══════════════════════════════════════════════════════════════╣\n");
    printf("║  Throughput:          %8.2f M ticks/sec                  ║\n", iters / elapsed_ms / 1000.0);
    printf("║  Total elapsed:       %8.2f ms                           ║\n", elapsed_ms);
    printf("║  Arb results:         %8zu                               ║\n", total_results);
    printf("╚══════════════════════════════════════════════════════════════╝\n");

    // Simple one-line for scripts to parse
    printf("\nSummary: %.1f ns/tick (p50=%.1f p99=%.1f) | %.2fM ticks/sec\n",
           mean_ns, percentile(0.50), percentile(0.99), iters / elapsed_ms / 1000.0);

    runtime_stop(ctx);
    runtime_destroy(ctx);

    for (int i = 0; i < n_ccy; ++i)
        free(ccys[i]);
    for (int k = 0; k < n_pairs; ++k)
        free(syms[k]);

    return 0;
}
