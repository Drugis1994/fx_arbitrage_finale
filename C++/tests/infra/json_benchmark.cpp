// json_benchmark.cpp - Compare JSON parsing performance
#include <stdio.h>
#include <chrono>
#include <vector>
#include <algorithm>
#include <string>
#include <cstring>

// nlohmann (current)
#include <nlohmann/json.hpp>

// simdjson (optimized)
#include <simdjson.h>

// fast_float for price parsing
#include <fast_float/fast_float.h>

using Clock = std::chrono::high_resolution_clock;

// Realistic Binance bookTicker message
static const char* SAMPLE_MSG = R"({
    "e": "bookTicker",
    "u": 400900217,
    "s": "BTCUSDT",
    "b": "42150.12000000",
    "B": "1.50000000",
    "a": "42150.13000000",
    "A": "2.30000000"
})";

// Realistic depth update message
static const char* DEPTH_MSG = R"({
    "e": "depthUpdate",
    "E": 1234567890123,
    "s": "BTCUSDT",
    "U": 157,
    "u": 160,
    "b": [["42150.10", "1.5"], ["42150.00", "2.0"], ["42149.90", "3.0"]],
    "a": [["42150.20", "0.5"], ["42150.30", "1.0"], ["42150.40", "2.5"]]
})";

void benchmark_nlohmann(int iterations) {
    printf("\n--- nlohmann::json ---\n");

    std::vector<int64_t> times;
    times.reserve(iterations);

    volatile double bid = 0, ask = 0;

    for (int i = 0; i < iterations; i++) {
        auto t0 = Clock::now();

        auto j = nlohmann::json::parse(SAMPLE_MSG);
        bid = std::stod(j["b"].get<std::string>());
        ask = std::stod(j["a"].get<std::string>());

        auto t1 = Clock::now();
        times.push_back(std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count());
    }

    std::sort(times.begin(), times.end());
    auto percentile = [&](double p) {
        return times[(size_t)(times.size() * p)] / 1000.0;
    };

    printf("Iterations: %d\n", iterations);
    printf("Last bid=%.2f ask=%.2f\n", (double)bid, (double)ask);
    printf("Latency (μs): p50=%.2f p95=%.2f p99=%.2f\n",
           percentile(0.5), percentile(0.95), percentile(0.99));
}

void benchmark_simdjson(int iterations) {
    printf("\n--- simdjson ---\n");

    std::vector<int64_t> times;
    times.reserve(iterations);

    simdjson::ondemand::parser parser;
    simdjson::padded_string padded = simdjson::padded_string(std::string_view(SAMPLE_MSG));

    volatile double bid = 0, ask = 0;

    for (int i = 0; i < iterations; i++) {
        auto t0 = Clock::now();

        auto doc = parser.iterate(padded);
        std::string_view bid_sv = doc["b"].get_string().value();
        std::string_view ask_sv = doc["a"].get_string().value();

        // Use fast_float for parsing
        fast_float::from_chars(bid_sv.data(), bid_sv.data() + bid_sv.size(), bid);
        fast_float::from_chars(ask_sv.data(), ask_sv.data() + ask_sv.size(), ask);

        auto t1 = Clock::now();
        times.push_back(std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count());
    }

    std::sort(times.begin(), times.end());
    auto percentile = [&](double p) {
        return times[(size_t)(times.size() * p)] / 1000.0;
    };

    printf("Iterations: %d\n", iterations);
    printf("Last bid=%.2f ask=%.2f\n", (double)bid, (double)ask);
    printf("Latency (μs): p50=%.2f p95=%.2f p99=%.2f\n",
           percentile(0.5), percentile(0.95), percentile(0.99));
}

void benchmark_stod_vs_fastfloat(int iterations) {
    printf("\n--- stod vs fast_float ---\n");

    const char* price_str = "42150.12345678";
    size_t len = strlen(price_str);

    // stod
    {
        std::vector<int64_t> times;
        times.reserve(iterations);
        volatile double val = 0;

        for (int i = 0; i < iterations; i++) {
            auto t0 = Clock::now();
            val = std::stod(price_str);
            auto t1 = Clock::now();
            times.push_back(std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count());
        }

        std::sort(times.begin(), times.end());
        printf("stod: p50=%.0fns p99=%.0fns (val=%.2f)\n",
               times[times.size()/2] * 1.0,
               times[(size_t)(times.size() * 0.99)] * 1.0,
               (double)val);
    }

    // fast_float
    {
        std::vector<int64_t> times;
        times.reserve(iterations);
        volatile double val = 0;

        for (int i = 0; i < iterations; i++) {
            auto t0 = Clock::now();
            double v;
            fast_float::from_chars(price_str, price_str + len, v);
            val = v;
            auto t1 = Clock::now();
            times.push_back(std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count());
        }

        std::sort(times.begin(), times.end());
        printf("fast_float: p50=%.0fns p99=%.0fns (val=%.2f)\n",
               times[times.size()/2] * 1.0,
               times[(size_t)(times.size() * 0.99)] * 1.0,
               (double)val);
    }
}

void benchmark_depth_parsing(int iterations) {
    printf("\n--- Depth Message Parsing ---\n");

    // nlohmann
    {
        std::vector<int64_t> times;
        times.reserve(iterations);
        volatile double best_bid = 0;

        for (int i = 0; i < iterations; i++) {
            auto t0 = Clock::now();

            auto j = nlohmann::json::parse(DEPTH_MSG);
            auto& bids = j["b"];
            if (!bids.empty()) {
                best_bid = std::stod(bids[0][0].get<std::string>());
            }

            auto t1 = Clock::now();
            times.push_back(std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count());
        }

        std::sort(times.begin(), times.end());
        printf("nlohmann depth: p50=%.2fμs p99=%.2fμs (bid=%.2f)\n",
               times[times.size()/2] / 1000.0,
               times[(size_t)(times.size() * 0.99)] / 1000.0,
               (double)best_bid);
    }

    // simdjson
    {
        std::vector<int64_t> times;
        times.reserve(iterations);
        simdjson::ondemand::parser parser;
        simdjson::padded_string padded = simdjson::padded_string(std::string_view(DEPTH_MSG));
        volatile double best_bid = 0;

        for (int i = 0; i < iterations; i++) {
            auto t0 = Clock::now();

            auto doc = parser.iterate(padded);
            auto bids = doc["b"].get_array();
            for (auto bid : bids) {
                auto arr = bid.get_array();
                auto it = arr.begin();
                std::string_view price_sv = (*it).get_string().value();
                double v;
                fast_float::from_chars(price_sv.data(), price_sv.data() + price_sv.size(), v);
                best_bid = v;
                break;  // Just first bid
            }

            auto t1 = Clock::now();
            times.push_back(std::chrono::duration_cast<std::chrono::nanoseconds>(t1 - t0).count());
        }

        std::sort(times.begin(), times.end());
        printf("simdjson depth: p50=%.2fμs p99=%.2fμs (bid=%.2f)\n",
               times[times.size()/2] / 1000.0,
               times[(size_t)(times.size() * 0.99)] / 1000.0,
               (double)best_bid);
    }
}

int main() {
    printf("=== JSON Parsing Benchmark ===\n");

    const int ITERS = 100000;

    // Warmup
    for (int i = 0; i < 1000; i++) {
        auto j = nlohmann::json::parse(SAMPLE_MSG);
        (void)j;
    }

    benchmark_nlohmann(ITERS);
    benchmark_simdjson(ITERS);
    benchmark_stod_vs_fastfloat(ITERS);
    benchmark_depth_parsing(ITERS);

    printf("\n=== Done ===\n");
    return 0;
}
