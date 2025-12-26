// adapter_benchmark.cpp - Compare original vs fast Binance adapter
#include <stdio.h>
#include <chrono>
#include <thread>
#include <atomic>
#include <vector>
#include <algorithm>

#include "binance_adapter.h"
#include "venue/venue_stream.h"

using Clock = std::chrono::high_resolution_clock;

std::atomic<uint64_t> g_msg_count{0};
std::vector<int64_t> g_latencies;
std::mutex g_lat_mtx;

void on_quote(const venue_quote_t* quote, void* user) {
    auto now = Clock::now();
    g_msg_count.fetch_add(1, std::memory_order_relaxed);

    // Measure just callback overhead
    auto callback_start = Clock::now();
    volatile double bid = quote->bid;
    volatile double ask = quote->ask;
    (void)bid; (void)ask;
    auto callback_end = Clock::now();

    int64_t lat = std::chrono::duration_cast<std::chrono::nanoseconds>(
        callback_end - callback_start).count();

    {
        std::lock_guard<std::mutex> lock(g_lat_mtx);
        if (g_latencies.size() < 10000) {
            g_latencies.push_back(lat);
        }
    }
}

int main() {
    printf("=== Binance Adapter Benchmark ===\n\n");

    venue_config_t cfg{};
    cfg.venue_id = 1;
    cfg.ws_url = "wss://stream.binance.com:9443";
    cfg.ws_ping_interval_sec = 30;

    venue_stream_t* stream = binance_stream_create(&cfg);
    if (!stream) {
        printf("Failed to create stream\n");
        return 1;
    }

    stream->attach_on_quote(stream, on_quote, nullptr);
    stream->attach_on_error(stream, [](int vid, const char* err, void*) {
        fprintf(stderr, "[Venue %d] Error: %s\n", vid, err);
    }, nullptr);

    const char* symbols[] = {"BTC/USDT", "ETH/USDT", "XRP/USDT"};
    int channels = CHANNEL_QUOTES;

    if (stream->preload_metadata(stream, symbols, 3) != PRELOAD_OK) {
        printf("Preload failed\n");
        stream->destroy(stream);
        return 1;
    }

    printf("Connecting to Binance...\n");
    auto start_time = Clock::now();

    if (stream->connect(stream, symbols, 3, channels) != 0) {
        printf("Failed to connect\n");
        stream->destroy(stream);
        return 1;
    }

    // Give it time to connect
    std::this_thread::sleep_for(std::chrono::seconds(1));

    printf("Collecting data for 10 seconds...\n");
    std::this_thread::sleep_for(std::chrono::seconds(10));

    stream->disconnect(stream);

    auto end_time = Clock::now();
    double elapsed_sec = std::chrono::duration<double>(end_time - start_time).count();

    // Results
    printf("\n=== Results ===\n");
    printf("Duration: %.2f seconds\n", elapsed_sec);
    printf("Messages received: %llu\n", (unsigned long long)g_msg_count.load());
    printf("Messages/sec: %.1f\n", g_msg_count.load() / elapsed_sec);

    if (!g_latencies.empty()) {
        std::sort(g_latencies.begin(), g_latencies.end());

        auto percentile = [&](double p) -> double {
            size_t idx = (size_t)(g_latencies.size() * p);
            if (idx >= g_latencies.size()) idx = g_latencies.size() - 1;
            return g_latencies[idx] / 1000.0;  // ns to μs
        };

        printf("\nCallback latency (μs):\n");
        printf("  p50=%.2f  p95=%.2f  p99=%.2f  p999=%.2f\n",
               percentile(0.5), percentile(0.95),
               percentile(0.99), percentile(0.999));
        printf("  min=%.2f  max=%.2f\n",
               g_latencies.front() / 1000.0, g_latencies.back() / 1000.0);
    }

    stream->destroy(stream);

    printf("\n=== Done ===\n");
    return 0;
}
