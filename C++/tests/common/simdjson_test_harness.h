// simdjson_test_harness.h - Common infrastructure for simdjson validation tests
// Consolidates ~200 lines of boilerplate across 6 venue test files
#pragma once

#include <stdio.h>
#include <chrono>
#include <string>
#include <vector>
#include <cmath>
#include <functional>
#include <simdjson.h>
#include <nlohmann/json.hpp>
#include "parsing/fast_parser.h"
#include "test_framework.h"

namespace simdjson_harness {

using json = nlohmann::json;

// =============================================================================
// Thread-local Parser Access (avoids re-allocation on each parse)
// =============================================================================
inline simdjson::dom::parser& get_dom_parser() {
    thread_local simdjson::dom::parser parser;
    return parser;
}

inline simdjson::ondemand::parser& get_ondemand_parser() {
    thread_local simdjson::ondemand::parser parser;
    return parser;
}

// =============================================================================
// Common Comparison Utilities
// =============================================================================
inline bool approx_eq(double a, double b, double eps = 1e-9) {
    return std::abs(a - b) < eps;
}

inline bool compare_price_levels(
    const std::vector<std::pair<double, double>>& a,
    const std::vector<std::pair<double, double>>& b,
    double eps = 1e-9)
{
    if (a.size() != b.size()) return false;
    for (size_t i = 0; i < a.size(); ++i) {
        if (!approx_eq(a[i].first, b[i].first, eps) ||
            !approx_eq(a[i].second, b[i].second, eps)) {
            return false;
        }
    }
    return true;
}

// =============================================================================
// Benchmark Runner
// =============================================================================
struct BenchmarkResult {
    double nlohmann_ms;
    double simdjson_ms;
    double speedup;
    double nl_ns_per_op;
    double sj_ns_per_op;
};

template<typename ParseFunc>
double run_benchmark(ParseFunc&& func, const std::vector<std::string>& messages, int iterations) {
    auto start = std::chrono::steady_clock::now();
    for (int i = 0; i < iterations; i++) {
        func(messages[i % messages.size()]);
    }
    auto end = std::chrono::steady_clock::now();
    return std::chrono::duration<double, std::milli>(end - start).count();
}

template<typename NlohmannFunc, typename SimdjsonFunc>
BenchmarkResult benchmark_parsers(
    NlohmannFunc&& nl_func,
    SimdjsonFunc&& sj_func,
    const std::vector<std::string>& messages,
    int iterations = 100000)
{
    // Warmup
    for (int i = 0; i < iterations / 100; i++) {
        nl_func(messages[i % messages.size()]);
        sj_func(messages[i % messages.size()]);
    }

    double nl_ms = run_benchmark(std::forward<NlohmannFunc>(nl_func), messages, iterations);
    double sj_ms = run_benchmark(std::forward<SimdjsonFunc>(sj_func), messages, iterations);

    return {
        .nlohmann_ms = nl_ms,
        .simdjson_ms = sj_ms,
        .speedup = nl_ms / sj_ms,
        .nl_ns_per_op = nl_ms * 1e6 / iterations,
        .sj_ns_per_op = sj_ms * 1e6 / iterations
    };
}

// =============================================================================
// Test Output Formatting
// =============================================================================
inline void print_test_header(const char* venue_name) {
    printf("=== %s simdjson Parsing Test ===\n\n", venue_name);
}

inline void print_correctness_header() {
    printf("--- Test 1: Correctness ---\n");
}

inline void print_benchmark_header(int iterations = 100000) {
    printf("\n--- Test 2: Performance (%dK iterations) ---\n", iterations / 1000);
}

inline void print_benchmark_results(const BenchmarkResult& r) {
    printf("  nlohmann:  %.2f ms (%.1f ns/parse)\n", r.nlohmann_ms, r.nl_ns_per_op);
    printf("  simdjson:  %.2f ms (%.1f ns/parse)\n", r.simdjson_ms, r.sj_ns_per_op);
    printf("  Speedup:   %.1fx\n", r.speedup);
}

inline void print_summary(bool all_passed, double speedup) {
    printf("\n=== Summary ===\n");
    printf("Correctness: %s\n", all_passed ? "PASS" : "FAIL");
    printf("Performance: %.1fx faster with simdjson\n", speedup);
}

inline void print_message_result(size_t msg_num, const char* msg_type, bool passed) {
    printf("  Message %zu (%s): %s\n", msg_num, msg_type, passed ? "PASS" : "FAIL");
}

inline void print_message_result(size_t msg_num, const char* topic, bool snap,
                                  size_t bids, size_t asks, bool passed) {
    printf("  Message %zu: topic=%s snap=%d bids=%zu asks=%zu %s\n",
           msg_num, topic, snap, bids, asks, passed ? "PASS" : "FAIL");
}

// =============================================================================
// Full Test Runner Template
// =============================================================================
// Usage:
//   struct MyParser {
//       void parse_nlohmann(const std::string& msg, MyData& out);
//       void parse_simdjson(const std::string& msg, MyData& out);
//       bool compare(const MyData& nl, const MyData& sj);
//       const char* describe_message(size_t idx);
//   };
//
//   return simdjson_harness::run_test<MyData>("Venue", messages, MyParser{});

template<typename DataT, typename ParserT>
int run_test(
    const char* venue_name,
    const std::vector<std::string>& messages,
    ParserT parser,
    int benchmark_iterations = 100000)
{
    print_test_header(venue_name);

    // Correctness test
    print_correctness_header();
    bool all_passed = true;

    for (size_t i = 0; i < messages.size(); i++) {
        DataT nl_data{}, sj_data{};
        parser.parse_nlohmann(messages[i], nl_data);
        parser.parse_simdjson(messages[i], sj_data);

        bool match = parser.compare(nl_data, sj_data);
        print_message_result(i + 1, parser.describe_message(i), match);

        if (!match) {
            all_passed = false;
            parser.print_mismatch(nl_data, sj_data);
        }
    }

    // Benchmark
    print_benchmark_header(benchmark_iterations);

    auto result = benchmark_parsers(
        [&](const std::string& msg) {
            DataT data{};
            parser.parse_nlohmann(msg, data);
        },
        [&](const std::string& msg) {
            DataT data{};
            parser.parse_simdjson(msg, data);
        },
        messages,
        benchmark_iterations
    );

    print_benchmark_results(result);
    print_summary(all_passed, result.speedup);

    return all_passed ? 0 : 1;
}

} // namespace simdjson_harness
