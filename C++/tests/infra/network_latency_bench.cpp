/**
 * Network Latency Benchmark
 *
 * Tests HTTP latency to exchange APIs before/after optimizations.
 * Run this BEFORE and AFTER OS sysctl changes to measure improvement.
 *
 * Build: cmake --build build --target network_latency_bench
 * Run:   ./build/network_latency_bench
 */

#include <stdio.h>
#include <chrono>
#include <vector>
#include <algorithm>
#include <numeric>
#include "../adapters/common/http/http_client.h"
#include "../infra/http_pool.h"

using Clock = std::chrono::high_resolution_clock;

struct Stats {
    std::vector<double> samples_ms;

    void add(double ms) { samples_ms.push_back(ms); }

    double min() const {
        if (samples_ms.empty()) return 0;
        return *std::min_element(samples_ms.begin(), samples_ms.end());
    }

    double max() const {
        if (samples_ms.empty()) return 0;
        return *std::max_element(samples_ms.begin(), samples_ms.end());
    }

    double mean() const {
        if (samples_ms.empty()) return 0;
        return std::accumulate(samples_ms.begin(), samples_ms.end(), 0.0) / samples_ms.size();
    }

    double percentile(double p) const {
        if (samples_ms.empty()) return 0;
        auto sorted = samples_ms;
        std::sort(sorted.begin(), sorted.end());
        size_t idx = (size_t)(sorted.size() * p);
        if (idx >= sorted.size()) idx = sorted.size() - 1;
        return sorted[idx];
    }

    double stdev() const {
        if (samples_ms.size() < 2) return 0;
        double m = mean();
        double sum = 0;
        for (double v : samples_ms) sum += (v - m) * (v - m);
        return std::sqrt(sum / (samples_ms.size() - 1));
    }
};

// Test raw HTTP client (no pooling)
Stats bench_http_raw(const char* url, int n_requests) {
    Stats stats;
    HttpResponse resp;
    HttpOptions opt;
    opt.connect_timeout_ms = 5000;
    opt.request_timeout_ms = 10000;

    // Warmup
    for (int i = 0; i < 3; i++) {
        http_get(url, {}, resp, opt);
    }

    for (int i = 0; i < n_requests; i++) {
        auto t0 = Clock::now();
        int rc = http_get(url, {}, resp, opt);
        auto t1 = Clock::now();

        if (rc == 0) {
            double ms = std::chrono::duration<double, std::milli>(t1 - t0).count();
            stats.add(ms);
        }
    }
    return stats;
}

// Test pooled HTTP client
Stats bench_http_pool(HttpPool& pool, const char* url, int n_requests) {
    Stats stats;
    HttpResponse resp;

    // Warmup (pool already warmed)
    for (int i = 0; i < 3; i++) {
        pool.get(url, {}, resp);
    }

    for (int i = 0; i < n_requests; i++) {
        auto t0 = Clock::now();
        int rc = pool.get(url, {}, resp);
        auto t1 = Clock::now();

        if (rc == 0) {
            double ms = std::chrono::duration<double, std::milli>(t1 - t0).count();
            stats.add(ms);
        }
    }
    return stats;
}

void print_stats(const char* label, const Stats& s) {
    printf("%-20s  min=%6.2f  mean=%6.2f  p50=%6.2f  p95=%6.2f  p99=%6.2f  max=%6.2f  stdev=%5.2f ms\n",
           label, s.min(), s.mean(), s.percentile(0.5), s.percentile(0.95),
           s.percentile(0.99), s.max(), s.stdev());
}

struct VenueInfo {
    const char* name;
    const char* base_url;
    const char* time_endpoint;
};

int main() {
    printf("=== Network Latency Benchmark (All Venues) ===\n");
    printf("Testing TCP_NODELAY, HTTP/2, DNS cache, connection pooling\n\n");

    const int N_REQUESTS = 30;  // Fewer per venue since we have more

    // All venues with public time/ping endpoints
    VenueInfo venues[] = {
        {"Binance",  "https://api.binance.com",      "https://api.binance.com/api/v3/time"},
        {"Kraken",   "https://api.kraken.com",       "https://api.kraken.com/0/public/Time"},
        {"Coinbase", "https://api.coinbase.com",     "https://api.coinbase.com/v2/time"},
        {"OKX",      "https://www.okx.com",          "https://www.okx.com/api/v5/public/time"},
        {"Bybit",    "https://api.bybit.com",        "https://api.bybit.com/v5/market/time"},
        {"KuCoin",   "https://api.kucoin.com",       "https://api.kucoin.com/api/v1/timestamp"},
        {"Gate.io",  "https://api.gateio.ws",        "https://api.gateio.ws/api/v4/spot/time"},
    };
    const int N_VENUES = sizeof(venues) / sizeof(venues[0]);

    printf("Running %d requests per venue (%d venues)...\n\n", N_REQUESTS, N_VENUES);

    // === Setup pool ===
    HttpPool pool;
    for (int i = 0; i < N_VENUES; i++) {
        pool.add_host(venues[i].base_url, 2);
    }
    printf("Warming up connections...\n");
    int warmed = pool.warmup();
    printf("Warmed %d connections\n\n", warmed);

    // === Benchmark each venue ===
    printf("╔═══════════════╤═══════════╤═══════════╤═══════════╤═══════════╤═══════════╗\n");
    printf("║ Venue         │ Raw Mean  │ Pool Mean │ Pool p50  │ Pool p95  │ Improve   ║\n");
    printf("╠═══════════════╪═══════════╪═══════════╪═══════════╪═══════════╪═══════════╣\n");

    for (int i = 0; i < N_VENUES; i++) {
        auto raw = bench_http_raw(venues[i].time_endpoint, N_REQUESTS);
        auto pooled = bench_http_pool(pool, venues[i].time_endpoint, N_REQUESTS);

        double improvement = (1.0 - pooled.mean() / raw.mean()) * 100;

        printf("║ %-13s │ %7.1f ms│ %7.1f ms│ %7.1f ms│ %7.1f ms│ %5.1f%%    ║\n",
               venues[i].name,
               raw.mean(),
               pooled.mean(),
               pooled.percentile(0.5),
               pooled.percentile(0.95),
               improvement);
    }

    printf("╚═══════════════╧═══════════╧═══════════╧═══════════╧═══════════╧═══════════╝\n");

    printf("\n");
    printf("Lower p50 = better for trading. p95 shows worst-case latency.\n");

    return 0;
}