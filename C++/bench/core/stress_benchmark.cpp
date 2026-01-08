#include <stdio.h>
#include <chrono>
#include <random>
#include <thread>
#include <algorithm>
#include <numeric>
#include <cmath>
#include <vector>
#include "runtime/runtime.h"
#include "utils/ticks.h"

using Clock = std::chrono::high_resolution_clock;

// Realistic crypto base prices (in USDT)
static const double BASE_PRICES[] = {
    100000.0,  // BTC
    3500.0,    // ETH
    600.0,     // BNB
    0.50,      // XRP
    200.0,     // SOL
    0.35,      // DOGE
    0.90,      // ADA
    40.0,      // AVAX
    22.0,      // LINK
    7.50,      // DOT
    1.10,      // MATIC
    100.0,     // LTC
    10.0,      // ATOM
    15.0,      // UNI
    28.0,      // ETC
    0.40,      // XLM
    450.0,     // BCH
    5.50,      // FIL
    6.50,      // NEAR
    12.0,      // APT
    1.20,      // ARB
    2.50,      // OP
    25.0,      // INJ
    170.0,     // AAVE
    0.25,      // GRT
    0.80,      // FTM
    0.55,      // SAND
    0.45,      // MANA
    8.50,      // AXS
    0.35,      // ALGO
};
static const int N_BASE_PRICES = sizeof(BASE_PRICES) / sizeof(BASE_PRICES[0]);

struct LatencyStats {
    std::vector<double> samples;

    void add(double us) { samples.push_back(us); }

    void compute() {
        if (samples.empty()) return;
        std::sort(samples.begin(), samples.end());
    }

    double min() const { return samples.empty() ? 0 : samples.front(); }
    double max() const { return samples.empty() ? 0 : samples.back(); }
    double mean() const {
        if (samples.empty()) return 0;
        return std::accumulate(samples.begin(), samples.end(), 0.0) / samples.size();
    }
    double percentile(double p) const {
        if (samples.empty()) return 0;
        size_t idx = (size_t)(p * (samples.size() - 1));
        return samples[idx];
    }
    double p50() const { return percentile(0.50); }
    double p95() const { return percentile(0.95); }
    double p99() const { return percentile(0.99); }
    double p999() const { return percentile(0.999); }
};

void print_stats(const char* name, const LatencyStats& stats) {
    printf("  %s:\n", name);
    printf("    min=%.2f  p50=%.2f  p95=%.2f  p99=%.2f  p999=%.2f  max=%.2f μs\n",
           stats.min(), stats.p50(), stats.p95(), stats.p99(), stats.p999(), stats.max());
    printf("    mean=%.2f μs\n", stats.mean());
}

int main(int argc, char** argv) {
    printf("╔══════════════════════════════════════════════════════════════════╗\n");
    printf("║           COMPREHENSIVE ENGINE STRESS BENCHMARK                  ║\n");
    printf("╚══════════════════════════════════════════════════════════════════╝\n\n");

    // Configuration
    int n_ccy = 30;       // Realistic: 30 currencies
    int n_warmup = 1000;
    int n_iters = 50000;  // 50k iterations for statistical significance

    if (argc > 1) n_ccy = atoi(argv[1]);
    if (argc > 2) n_iters = atoi(argv[2]);

    printf("Config: %d currencies, %d iterations\n\n", n_ccy, n_iters);

    // Build currency codes (USDT is index 0)
    const char* ccy_names[] = {
        "USDT", "BTC", "ETH", "BNB", "XRP", "SOL", "DOGE", "ADA", "AVAX", "LINK",
        "DOT", "MATIC", "LTC", "ATOM", "UNI", "ETC", "XLM", "BCH", "FIL", "NEAR",
        "APT", "ARB", "OP", "INJ", "AAVE", "GRT", "FTM", "SAND", "MANA", "AXS",
        "ALGO", "VET", "HBAR", "ICP", "EGLD", "THETA", "XMR", "NEO", "KAVA", "IMX"
    };

    if (n_ccy > 40) n_ccy = 40;  // Max supported

    char* ccys[40];
    for (int i = 0; i < n_ccy; i++) {
        ccys[i] = new char[8];
        strncpy(ccys[i], ccy_names[i], 7);
        ccys[i][7] = '\0';
    }

    // Build realistic instrument pairs
    // In crypto: most pairs are X/USDT, X/BTC, X/ETH
    std::vector<std::string> syms;
    std::vector<const char*> sym_ptrs;

    for (int i = 1; i < n_ccy; i++) {
        // X/USDT pair
        syms.push_back(std::string(ccys[i]) + "/USDT");
        // X/BTC pair (if not BTC itself)
        if (i != 1) syms.push_back(std::string(ccys[i]) + "/BTC");
        // X/ETH pair (if not ETH itself and i < 15 for top coins)
        if (i != 2 && i < 15) syms.push_back(std::string(ccys[i]) + "/ETH");
    }

    for (auto& s : syms) sym_ptrs.push_back(s.c_str());
    int n_pairs = sym_ptrs.size();

    printf("Pairs: %d (realistic X/USDT, X/BTC, X/ETH structure)\n", n_pairs);

    // Calculate expected triangles
    // Triangles are: USDT -> X -> Y -> USDT or similar
    int n_triangles_approx = 0;
    for (int i = 1; i < n_ccy; i++) {
        for (int j = i + 1; j < n_ccy; j++) {
            // USDT -> i -> j -> USDT needs pairs (USDT,i), (i,j), (j,USDT)
            // We have USDT pairs for all, but i/j pairs only for some
            n_triangles_approx++;
        }
    }
    printf("Approx triangles: ~%d\n\n", n_triangles_approx);

    // Create runtime
    runtime_ctx* ctx = runtime_create(sym_ptrs.data(), n_pairs, "USDT");
    if (!ctx) {
        printf("ERROR: Failed to create runtime\n");
        return 1;
    }
    if (!runtime_register_venue(ctx, 0)) {
        printf("ERROR: Failed to register venue\n");
        runtime_destroy(ctx);
        return 1;
    }

    if (!runtime_start(ctx)) {
        printf("ERROR: Failed to start runtime\n");
        return 1;
    }

    // Pre-resolve all pairs for zero-string hot path
    std::vector<resolved_pair_t> resolved(n_pairs);
    for (int i = 0; i < n_pairs; i++) {
        runtime_resolve_pair(ctx, sym_ptrs[i], &resolved[i]);
    }

    // Initialize with realistic prices
    std::mt19937 rng(42);
    std::uniform_real_distribution<double> spread_dist(0.0001, 0.001);  // 1-10 bps spread
    std::uniform_real_distribution<double> noise_dist(-0.0005, 0.0005); // ±5 bps noise

    printf("═══════════════════════════════════════════════════════════════════\n");
    printf("PHASE 1: Initialize with realistic prices\n");
    printf("═══════════════════════════════════════════════════════════════════\n");

    // Push initial prices using pre-resolved indices
    for (size_t sym_idx = 0; sym_idx < syms.size(); sym_idx++) {
        const auto& sym = syms[sym_idx];
        const auto& rp = resolved[sym_idx];

        // Parse symbol to get base/quote for price calculation
        size_t slash = sym.find('/');
        std::string base = sym.substr(0, slash);
        std::string quote = sym.substr(slash + 1);

        // Find base price
        double base_price = 1.0;
        for (int i = 0; i < n_ccy && i < N_BASE_PRICES; i++) {
            if (base == ccy_names[i]) {
                base_price = (i == 0) ? 1.0 : BASE_PRICES[i-1];
                break;
            }
        }

        // Convert to quote currency
        double quote_price = 1.0;
        if (quote == "BTC") quote_price = BASE_PRICES[0];
        else if (quote == "ETH") quote_price = BASE_PRICES[1];
        // USDT = 1.0

        double mid = base_price / quote_price;
        double spread = mid * spread_dist(rng);
        double bid = mid - spread / 2;
        double ask = mid + spread / 2;

        result_t init_results[64];
        size_t init_n = 0;
        runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0, bid, ask, ticks_now_cycles(), init_results, 64, &init_n);
    }

    // Let engine process initial data
    std::this_thread::sleep_for(std::chrono::milliseconds(200));

    // Drain initial results
    result_t results[1024];
    size_t n_results = 0;
    while (runtime_poll(ctx, results, 1024, &n_results) && n_results > 0) {
        // Drain
    }

    printf("Initial prices loaded. Warming up...\n");

    // Warmup using zero-string hot path
    std::uniform_int_distribution<int> pair_dist(0, n_pairs - 1);
    for (int i = 0; i < n_warmup; i++) {
        int idx = pair_dist(rng);
        const auto& sym = syms[idx];
        const auto& rp = resolved[idx];

        size_t slash = sym.find('/');
        std::string base = sym.substr(0, slash);
        double base_price = 1.0;
        for (int j = 0; j < n_ccy && j < N_BASE_PRICES; j++) {
            if (base == ccy_names[j]) {
                base_price = (j == 0) ? 1.0 : BASE_PRICES[j-1];
                break;
            }
        }

        double mid = base_price * (1.0 + noise_dist(rng));
        double spread = mid * spread_dist(rng);
        result_t warmup_results[64];
        size_t warmup_n = 0;
        runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0, mid - spread/2, mid + spread/2, ticks_now_cycles(), warmup_results, 64, &warmup_n);
    }

    printf("Warmup complete.\n\n");

    // ═══════════════════════════════════════════════════════════════════
    // BENCHMARK 1: Single-tick latency (affected-routes path)
    // ═══════════════════════════════════════════════════════════════════
    printf("═══════════════════════════════════════════════════════════════════\n");
    printf("BENCHMARK 1: Single-tick latency SYNC (%d iterations)\n", n_iters);
    printf("═══════════════════════════════════════════════════════════════════\n");

    LatencyStats tick_latency;
    uint64_t total_arb_found = 0;

    for (int i = 0; i < n_iters; i++) {
        int idx = pair_dist(rng);
        const auto& sym = syms[idx];
        const auto& rp = resolved[idx];

        // Get realistic price
        size_t slash = sym.find('/');
        std::string base = sym.substr(0, slash);
        double base_price = 1.0;
        for (int j = 0; j < n_ccy && j < N_BASE_PRICES; j++) {
            if (base == ccy_names[j]) {
                base_price = (j == 0) ? 1.0 : BASE_PRICES[j-1];
                break;
            }
        }

        double mid = base_price * (1.0 + noise_dist(rng));
        double spread = mid * spread_dist(rng);

        result_t sync_results[64];
        size_t n = 0;
        auto t0 = Clock::now();
        runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0, mid - spread/2, mid + spread/2, ticks_now_cycles(), sync_results, 64, &n);
        auto t1 = Clock::now();

        total_arb_found += n;
        double us = std::chrono::duration<double, std::micro>(t1 - t0).count();
        tick_latency.add(us);
    }

    tick_latency.compute();
    print_stats("Tick-to-result latency", tick_latency);
    printf("  Arbitrage opportunities found: %llu (%.2f%%)\n",
           (unsigned long long)total_arb_found,
           100.0 * total_arb_found / n_iters);

    // ═══════════════════════════════════════════════════════════════════
    // BENCHMARK 2: Burst traffic (multiple ticks rapid-fire)
    // ═══════════════════════════════════════════════════════════════════
    printf("\n═══════════════════════════════════════════════════════════════════\n");
    printf("BENCHMARK 2: Burst traffic SYNC (10 ticks per burst, 5000 bursts)\n");
    printf("═══════════════════════════════════════════════════════════════════\n");

    LatencyStats burst_latency;
    int n_bursts = 5000;
    int burst_size = 10;
    total_arb_found = 0;

    for (int b = 0; b < n_bursts; b++) {
        auto t0 = Clock::now();
        size_t burst_arb = 0;

        // Send burst of ticks using SYNC hot path
        for (int i = 0; i < burst_size; i++) {
            int idx = pair_dist(rng);
            const auto& sym = syms[idx];
            const auto& rp = resolved[idx];

            size_t slash = sym.find('/');
            std::string base = sym.substr(0, slash);
            double base_price = 1.0;
            for (int j = 0; j < n_ccy && j < N_BASE_PRICES; j++) {
                if (base == ccy_names[j]) {
                    base_price = (j == 0) ? 1.0 : BASE_PRICES[j-1];
                    break;
                }
            }

            double mid = base_price * (1.0 + noise_dist(rng));
            double spread = mid * spread_dist(rng);
            result_t burst_results[64];
            size_t n = 0;
            runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0, mid - spread/2, mid + spread/2, ticks_now_cycles(), burst_results, 64, &n);
            burst_arb += n;
        }

        auto t1 = Clock::now();

        total_arb_found += burst_arb;
        double us = std::chrono::duration<double, std::micro>(t1 - t0).count();
        burst_latency.add(us);
    }

    burst_latency.compute();
    print_stats("Burst processing time", burst_latency);
    printf("  Total ticks: %d\n", n_bursts * burst_size);
    printf("  Throughput: %.0f ticks/sec\n",
           (n_bursts * burst_size) / (burst_latency.mean() * n_bursts / 1e6));

    // ═══════════════════════════════════════════════════════════════════
    // BENCHMARK 3: Sustained throughput (no sleep)
    // ═══════════════════════════════════════════════════════════════════
    printf("\n═══════════════════════════════════════════════════════════════════\n");
    printf("BENCHMARK 3: Maximum sustained throughput SYNC\n");
    printf("═══════════════════════════════════════════════════════════════════\n");

    int sustain_iters = 100000;
    total_arb_found = 0;

    auto t0 = Clock::now();

    for (int i = 0; i < sustain_iters; i++) {
        int idx = pair_dist(rng);
        const auto& sym = syms[idx];
        const auto& rp = resolved[idx];

        size_t slash = sym.find('/');
        std::string base = sym.substr(0, slash);
        double base_price = 1.0;
        for (int j = 0; j < n_ccy && j < N_BASE_PRICES; j++) {
            if (base == ccy_names[j]) {
                base_price = (j == 0) ? 1.0 : BASE_PRICES[j-1];
                break;
            }
        }

        double mid = base_price * (1.0 + noise_dist(rng));
        double spread = mid * spread_dist(rng);
        result_t sustain_results[64];
        size_t n = 0;
        runtime_push_tick_sync_by_indices(ctx, rp.i0, rp.j0, 0, mid - spread/2, mid + spread/2, ticks_now_cycles(), sustain_results, 64, &n);
        total_arb_found += n;
    }

    auto t1 = Clock::now();
    double elapsed_ms = std::chrono::duration<double, std::milli>(t1 - t0).count();

    printf("  %d ticks in %.2f ms\n", sustain_iters, elapsed_ms);
    printf("  Throughput: %.0f ticks/sec (%.2f μs/tick)\n",
           sustain_iters * 1000.0 / elapsed_ms,
           elapsed_ms * 1000.0 / sustain_iters);
    printf("  Arbitrage found: %llu\n", (unsigned long long)total_arb_found);

    // ═══════════════════════════════════════════════════════════════════
    // BENCHMARK 4: Full matrix update (push_full path)
    // ═══════════════════════════════════════════════════════════════════
    printf("\n═══════════════════════════════════════════════════════════════════\n");
    printf("BENCHMARK 4: Full matrix update (push_full)\n");
    printf("═══════════════════════════════════════════════════════════════════\n");

    // Allocate matrices
    double* BID = new double[n_ccy * n_ccy]();
    double* ASK = new double[n_ccy * n_ccy]();

    LatencyStats full_latency;
    int full_iters = 500;
    total_arb_found = 0;

    for (int iter = 0; iter < full_iters; iter++) {
        // Fill with realistic rates
        for (int i = 0; i < n_ccy; i++) {
            for (int j = 0; j < n_ccy; j++) {
                if (i == j) {
                    BID[i * n_ccy + j] = 0;
                    ASK[i * n_ccy + j] = 0;
                    continue;
                }

                double pi = (i == 0) ? 1.0 : (i < N_BASE_PRICES ? BASE_PRICES[i-1] : 1.0);
                double pj = (j == 0) ? 1.0 : (j < N_BASE_PRICES ? BASE_PRICES[j-1] : 1.0);
                double mid = pi / pj * (1.0 + noise_dist(rng));
                double spread = mid * spread_dist(rng);

                BID[i * n_ccy + j] = mid - spread / 2;
                ASK[i * n_ccy + j] = mid + spread / 2;
            }
        }

        auto t0_f = Clock::now();
        runtime_push_full(ctx, BID, ASK, ticks_now_cycles());
        std::this_thread::sleep_for(std::chrono::microseconds(50));

        size_t n = 0;
        runtime_poll(ctx, results, 1024, &n);
        auto t1_f = Clock::now();

        total_arb_found += n;
        full_latency.add(std::chrono::duration<double, std::micro>(t1_f - t0_f).count());
    }

    full_latency.compute();
    print_stats("Full matrix update latency", full_latency);
    printf("  Cells per update: %d\n", n_ccy * n_ccy);
    printf("  Throughput: %.0f cells/sec\n",
           (n_ccy * n_ccy) * 1e6 / full_latency.mean());

    // ═══════════════════════════════════════════════════════════════════
    // Summary
    // ═══════════════════════════════════════════════════════════════════
    printf("\n╔══════════════════════════════════════════════════════════════════╗\n");
    printf("║                         SUMMARY                                  ║\n");
    printf("╠══════════════════════════════════════════════════════════════════╣\n");
    printf("║  Single tick p50:     %6.2f μs                                  ║\n", tick_latency.p50());
    printf("║  Single tick p99:     %6.2f μs                                  ║\n", tick_latency.p99());
    printf("║  Burst (10 ticks):    %6.2f μs                                  ║\n", burst_latency.p50());
    printf("║  Sustained:           %6.0f ticks/sec                           ║\n", sustain_iters * 1000.0 / elapsed_ms);
    printf("║  Full matrix p50:     %6.2f μs                                  ║\n", full_latency.p50());
    printf("╚══════════════════════════════════════════════════════════════════╝\n");

    // Cleanup
    runtime_stop(ctx);
    runtime_destroy(ctx);

    for (int i = 0; i < n_ccy; i++) delete[] ccys[i];
    delete[] BID;
    delete[] ASK;

    return 0;
}
