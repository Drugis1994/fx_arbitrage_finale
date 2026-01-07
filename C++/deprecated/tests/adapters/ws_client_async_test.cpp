// ws_client_async_test.cpp - Test async WebSocket client performance
#include <stdio.h>
#include <chrono>
#include <thread>
#include <atomic>
#include <vector>
#include <algorithm>
#include <memory>
#include "../adapters/common/Websocket/ws_client_async.h"

using Clock = std::chrono::high_resolution_clock;

int main(int argc, char* argv[]) {
    printf("=== Async WebSocket Client Test ===\n\n");

    // Use Binance's public ticker for BTC/USDT
    std::string url = "wss://stream.binance.com:9443/ws/btcusdt@bookTicker";

    std::atomic<uint64_t> msg_count{0};
    std::vector<int64_t> latencies;
    latencies.reserve(10000);
    std::mutex lat_mtx;

    boost::asio::io_context ioc;

    auto client = std::make_shared<WsClientAsync>(ioc, url,
        [&](std::string_view msg) {
            // Zero-copy callback - msg is a view into internal buffer
            msg_count.fetch_add(1, std::memory_order_relaxed);

            // Measure callback latency
            auto callback_start = Clock::now();

            // Simulate minimal processing
            volatile size_t len = msg.size();
            (void)len;

            auto callback_end = Clock::now();
            int64_t lat = std::chrono::duration_cast<std::chrono::nanoseconds>(
                callback_end - callback_start).count();

            {
                std::lock_guard<std::mutex> lock(lat_mtx);
                if (latencies.size() < 10000) {
                    latencies.push_back(lat);
                }
            }
        },
        [](std::string_view err) {
            fprintf(stderr, "WS Error: %.*s\n", (int)err.size(), err.data());
        }
    );

    client->set_ping_interval(30);
    client->set_max_retries(3);

    auto start_time = Clock::now();

    // Start async client
    client->start();

    // Run io_context in background thread
    std::thread io_thread([&ioc]() {
        ioc.run();
    });

    // Collect data for 10 seconds
    printf("Collecting data for 10 seconds...\n");
    std::this_thread::sleep_for(std::chrono::seconds(10));

    client->stop();
    ioc.stop();
    io_thread.join();

    auto end_time = Clock::now();
    double elapsed_sec = std::chrono::duration<double>(end_time - start_time).count();

    // Analyze results
    printf("\n=== Results (Async) ===\n");
    printf("Duration: %.2f seconds\n", elapsed_sec);
    printf("Messages received: %llu\n", (unsigned long long)msg_count.load());
    printf("Messages/sec: %.1f\n", msg_count.load() / elapsed_sec);

    if (!latencies.empty()) {
        std::sort(latencies.begin(), latencies.end());

        auto percentile = [&](double p) -> double {
            size_t idx = (size_t)(latencies.size() * p);
            if (idx >= latencies.size()) idx = latencies.size() - 1;
            return latencies[idx] / 1000.0;  // ns to μs
        };

        printf("\nCallback latency (μs):\n");
        printf("  p50=%.2f  p95=%.2f  p99=%.2f  p999=%.2f\n",
               percentile(0.5), percentile(0.95),
               percentile(0.99), percentile(0.999));
        printf("  min=%.2f  max=%.2f\n",
               latencies.front() / 1000.0, latencies.back() / 1000.0);
    }

    printf("\nPong RTT: %llu ms\n", (unsigned long long)client->last_pong_rtt_ms());

    printf("\n=== Done (Async) ===\n");
    return 0;
}
