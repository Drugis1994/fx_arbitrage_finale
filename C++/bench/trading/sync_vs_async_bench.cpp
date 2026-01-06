// sync_vs_async_bench.cpp - Compare sync vs async tick-to-result latency
//
// This benchmark demonstrates the difference between:
// - ASYNC: push_tick_by_indices() + poll() (uses engine thread, ~9μs)
// - SYNC:  push_tick_sync_by_indices() (inline eval, ~200-800ns)
//
// Build: Add to CMakeLists.txt and build
// Run:   ./build/sync_vs_async_bench

#include <stdio.h>
#include <chrono>
#include <thread>
#include <vector>
#include <algorithm>
#include <random>
#include "core/runtime/runtime.h"
#include "core/engine/engine.h"
#include "core/utils/ticks.h"

using Clock = std::chrono::high_resolution_clock;

static const char* INSTRUMENTS[] = {
    "BTC/USDT", "ETH/USDT", "ETH/BTC",
    "SOL/USDT", "SOL/BTC", "SOL/ETH"
};
static const int N_INSTRUMENTS = 6;

// Pre-resolved pairs (filled at runtime start)
static resolved_pair_t g_resolved[N_INSTRUMENTS];

struct BenchResult {
    std::vector<int64_t> latencies_ns;
    std::vector<int> spins_per_tick;  // Track spins for diagnosis
    int64_t min_ns{INT64_MAX};
    int64_t max_ns{0};
    int64_t total_ns{0};
    size_t count{0};
    size_t opportunities{0};
    int total_spins{0};

    void add(int64_t lat_ns, size_t n_results, int spins = 0) {
        latencies_ns.push_back(lat_ns);
        spins_per_tick.push_back(spins);
        if (lat_ns < min_ns) min_ns = lat_ns;
        if (lat_ns > max_ns) max_ns = lat_ns;
        total_ns += lat_ns;
        count++;
        opportunities += n_results;
        total_spins += spins;
    }

    double percentile(double p) const {
        if (latencies_ns.empty()) return 0.0;
        auto sorted = latencies_ns;
        std::sort(sorted.begin(), sorted.end());
        size_t idx = (size_t)(sorted.size() * p);
        if (idx >= sorted.size()) idx = sorted.size() - 1;
        return sorted[idx] / 1000.0;  // ns to μs
    }

    double mean_us() const {
        if (count == 0) return 0.0;
        return (total_ns / (double)count) / 1000.0;
    }

    double avg_spins() const {
        if (count == 0) return 0.0;
        return (double)total_spins / (double)count;
    }

    int spin_percentile(double p) const {
        if (spins_per_tick.empty()) return 0;
        auto sorted = spins_per_tick;
        std::sort(sorted.begin(), sorted.end());
        size_t idx = (size_t)(sorted.size() * p);
        if (idx >= sorted.size()) idx = sorted.size() - 1;
        return sorted[idx];
    }
};

// Generate random price tick - returns pair index for zero-string path
static int random_tick(std::mt19937& rng, double* bid, double* ask) {
    static std::uniform_int_distribution<int> pair_dist(0, N_INSTRUMENTS - 1);
    static std::uniform_real_distribution<double> spread_dist(0.0001, 0.001);

    int idx = pair_dist(rng);
    const char* pair = INSTRUMENTS[idx];

    // Base prices by pair
    double base;
    if (strcmp(pair, "BTC/USDT") == 0) base = 42000.0;
    else if (strcmp(pair, "ETH/USDT") == 0) base = 2200.0;
    else if (strcmp(pair, "ETH/BTC") == 0) base = 0.052;
    else if (strcmp(pair, "SOL/USDT") == 0) base = 95.0;
    else if (strcmp(pair, "SOL/BTC") == 0) base = 0.00226;
    else base = 0.043;  // SOL/ETH

    double spread = spread_dist(rng);
    *bid = base * (1.0 - spread/2);
    *ask = base * (1.0 + spread/2);

    return idx;
}

// Benchmark async path: push_tick_by_indices() + poll()
BenchResult bench_async(runtime_ctx* ctx, int n_ticks) {
    BenchResult result;
    result.latencies_ns.reserve(n_ticks);

    std::mt19937 rng(42);
    result_t results[64];
    size_t n_results;

    // Warm up
    for (int i = 0; i < 100; i++) {
        double bid, ask;
        int idx = random_tick(rng, &bid, &ask);
        const auto& rp = g_resolved[idx];
        runtime_push_tick_by_indices(ctx, rp.i0, rp.j0, 0, bid, ask, 0);
        runtime_poll(ctx, results, 64, &n_results);
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(10));

    // Benchmark
    for (int i = 0; i < n_ticks; i++) {
        double bid, ask;
        int idx = random_tick(rng, &bid, &ask);
        const auto& rp = g_resolved[idx];

        auto t0 = Clock::now();
        runtime_push_tick_by_indices(ctx, rp.i0, rp.j0, 0, bid, ask, 0);

        // Poll to drain results (may be 0 if no arb opportunities)
        // We measure roundtrip: time for engine to process tick and make results available
        // Strategy: poll until either we get results OR we've given engine time to process
        n_results = 0;
        int spins = 0;

        // First: tight spin for immediate response (cache-hot path)
        while (n_results == 0 && spins < 100) {
            runtime_poll(ctx, results, 64, &n_results);
            spins++;
        }

        // If no results after 100 spins, engine likely processed (just no opportunities)
        // Do one more poll to be sure
        if (n_results == 0) {
            runtime_poll(ctx, results, 64, &n_results);
            spins++;
        }

        auto t1 = Clock::now();

        int64_t lat_ns = std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count();
        result.add(lat_ns, n_results, spins);
    }

    return result;
}

// Benchmark sync path: push_tick_sync_by_indices() (inline eval)
BenchResult bench_sync(runtime_ctx* ctx, int n_ticks) {
    BenchResult result;
    result.latencies_ns.reserve(n_ticks);

    std::mt19937 rng(42);  // Same seed for fair comparison
    result_t results[64];
    size_t n_results;

    // Warm up
    for (int i = 0; i < 100; i++) {
        double bid, ask;
        int idx = random_tick(rng, &bid, &ask);
        const auto& rp = g_resolved[idx];
        runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0, bid, ask, 0, results, 64, &n_results);
    }

    // Benchmark
    for (int i = 0; i < n_ticks; i++) {
        double bid, ask;
        int idx = random_tick(rng, &bid, &ask);
        const auto& rp = g_resolved[idx];

        auto t0 = Clock::now();
        runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0, bid, ask, 0, results, 64, &n_results);
        auto t1 = Clock::now();

        int64_t lat_ns = std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count();
        result.add(lat_ns, n_results);
    }

    return result;
}

int main() {
    printf("=== Sync vs Async Latency Benchmark ===\n\n");

    // Create runtime
    runtime_ctx* ctx = runtime_create(INSTRUMENTS, N_INSTRUMENTS, "USDT");
    if (!ctx) {
        fprintf(stderr, "Failed to create runtime\n");
        return 1;
    }
    if (!runtime_register_venue(ctx, 0)) {
        fprintf(stderr, "Failed to register venue\n");
        runtime_destroy(ctx);
        return 1;
    }

    // Start engine (needed for async path)
    if (!runtime_start(ctx)) {
        fprintf(stderr, "Failed to start engine\n");
        runtime_destroy(ctx);
        return 1;
    }

    // Pre-resolve all pairs for zero-string hot path
    for (int i = 0; i < N_INSTRUMENTS; i++) {
        runtime_resolve_pair(ctx, INSTRUMENTS[i], &g_resolved[i]);
    }

    // Let engine warm up
    std::this_thread::sleep_for(std::chrono::milliseconds(100));

    const int N_TICKS = 10000;

    printf("Running %d ticks each...\n\n", N_TICKS);

    // Run async benchmark
    printf("Benchmarking ASYNC path (push_tick + poll)...\n");
    auto async_result = bench_async(ctx, N_TICKS);

    // Brief pause between tests
    std::this_thread::sleep_for(std::chrono::milliseconds(100));

    // Run sync benchmark
    printf("Benchmarking SYNC path (push_tick_sync)...\n");
    auto sync_result = bench_sync(ctx, N_TICKS);

    // Print results
    printf("\n");
    printf("╔══════════════════════════════════════════════════════════════╗\n");
    printf("║                      BENCHMARK RESULTS                       ║\n");
    printf("╠═══════════════════════════╤══════════════╤════════════════════╣\n");
    printf("║ Metric                    │ ASYNC        │ SYNC (inline)      ║\n");
    printf("╠═══════════════════════════╪══════════════╪════════════════════╣\n");
    printf("║ Mean latency              │ %8.2f μs  │ %8.2f μs         ║\n",
           async_result.mean_us(), sync_result.mean_us());
    printf("║ p50 latency               │ %8.2f μs  │ %8.2f μs         ║\n",
           async_result.percentile(0.5), sync_result.percentile(0.5));
    printf("║ p95 latency               │ %8.2f μs  │ %8.2f μs         ║\n",
           async_result.percentile(0.95), sync_result.percentile(0.95));
    printf("║ p99 latency               │ %8.2f μs  │ %8.2f μs         ║\n",
           async_result.percentile(0.99), sync_result.percentile(0.99));
    printf("║ Min latency               │ %8.2f μs  │ %8.2f μs         ║\n",
           async_result.min_ns / 1000.0, sync_result.min_ns / 1000.0);
    printf("║ Max latency               │ %8.2f μs  │ %8.2f μs         ║\n",
           async_result.max_ns / 1000.0, sync_result.max_ns / 1000.0);
    printf("║ Opportunities found       │ %12zu │ %12zu       ║\n",
           async_result.opportunities, sync_result.opportunities);
    printf("╚═══════════════════════════╧══════════════╧════════════════════╝\n");

    double speedup = async_result.mean_us() / sync_result.mean_us();
    printf("\n");
    printf("⚡ SYNC is %.1fx faster than ASYNC\n", speedup);

    // Spin analysis - diagnose if latency is from scheduling
    printf("\n");
    printf("╔══════════════════════════════════════════════════════════════╗\n");
    printf("║                    SPIN ANALYSIS (ASYNC)                     ║\n");
    printf("╠═══════════════════════════════════════════════════════════════╣\n");
    printf("║ Avg spins per tick:  %8.1f                                ║\n", async_result.avg_spins());
    printf("║ Spin p50:            %8d                                ║\n", async_result.spin_percentile(0.5));
    printf("║ Spin p95:            %8d                                ║\n", async_result.spin_percentile(0.95));
    printf("║ Spin p99:            %8d                                ║\n", async_result.spin_percentile(0.99));
    printf("║ Spin max:            %8d                                ║\n", async_result.spin_percentile(1.0));
    printf("╚══════════════════════════════════════════════════════════════╝\n");

    if (async_result.avg_spins() > 100) {
        printf("\n⚠️  High spin count suggests scheduler bubbles!\n");
        printf("   Consider: QoS priority, backoff strategy, or wait/notify\n");
    } else if (async_result.avg_spins() < 10) {
        printf("\n✅ Low spin count - latency is likely from ringbuffer mechanics\n");
    }

    printf("\n");
    printf("Note: ASYNC measures cross-thread roundtrip latency (push tick -> engine\n");
    printf("      thread evaluates -> publish result -> polling receives). This metric\n");
    printf("      is scheduler/OS dominated. For hot-path compute latency, see SYNC.\n");
    printf("\n");
    printf("      In low-latency trading mode, use single-threaded SYNC compute and\n");
    printf("      keep IO/parsing in separate threads feeding pre-parsed ticks.\n");

    runtime_stop(ctx);
    runtime_destroy(ctx);

    return 0;
}
