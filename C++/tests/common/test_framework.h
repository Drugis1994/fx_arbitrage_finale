// test_framework.h - Common test utilities and output formatting
// Consolidates duplicated test macros across 6+ test files
#pragma once

#include <stdio.h>
#include <chrono>

// =============================================================================
// ANSI Color Codes
// =============================================================================
#define TEST_GREEN  "\033[0;32m"
#define TEST_RED    "\033[0;31m"
#define TEST_YELLOW "\033[0;33m"
#define TEST_CYAN   "\033[0;36m"
#define TEST_RESET  "\033[0m"

// Legacy aliases for backward compatibility
#define COLOR_GREEN  TEST_GREEN
#define COLOR_RED    TEST_RED
#define COLOR_YELLOW TEST_YELLOW
#define COLOR_CYAN   TEST_CYAN
#define COLOR_RESET  TEST_RESET

// =============================================================================
// Test Output Macros
// =============================================================================
#define TEST_PASS(name) printf(TEST_GREEN "✓ " TEST_RESET "%s\n", name)
#define TEST_FAIL(name) printf(TEST_RED "✗ " TEST_RESET "%s\n", name)
#define TEST_INFO(fmt, ...) printf(TEST_CYAN "  ℹ " TEST_RESET fmt "\n", ##__VA_ARGS__)
#define TEST_WARN(fmt, ...) printf(TEST_YELLOW "  ⚠ " TEST_RESET fmt "\n", ##__VA_ARGS__)

#define TEST_SECTION(name) \
    printf("\n" TEST_CYAN "━━━ " TEST_RESET "%s" TEST_CYAN " ━━━" TEST_RESET "\n", name)

#define TEST_HEADER(name) \
    printf("\n========================================\n"); \
    printf("  %s\n", name); \
    printf("========================================\n\n")

// =============================================================================
// Test Result Tracking
// =============================================================================
struct TestResults {
    int passed = 0;
    int failed = 0;

    void pass(const char* name) {
        TEST_PASS(name);
        passed++;
    }

    void fail(const char* name) {
        TEST_FAIL(name);
        failed++;
    }

    void check(bool condition, const char* name) {
        if (condition) pass(name);
        else fail(name);
    }

    int exit_code() const {
        return failed == 0 ? 0 : 1;
    }

    void summary() const {
        printf("\n");
        if (failed == 0) {
            printf(TEST_GREEN "All %d tests passed!" TEST_RESET "\n\n", passed);
        } else {
            printf(TEST_RED "%d/%d tests failed" TEST_RESET "\n\n", failed, passed + failed);
        }
    }
};

// =============================================================================
// Timing Utilities
// =============================================================================
class ScopedTimer {
public:
    explicit ScopedTimer(const char* name)
        : name_(name), start_(std::chrono::high_resolution_clock::now()) {}

    ~ScopedTimer() {
        auto end = std::chrono::high_resolution_clock::now();
        auto duration = std::chrono::duration<double, std::milli>(end - start_).count();
        TEST_INFO("%s: %.3f ms", name_, duration);
    }

private:
    const char* name_;
    std::chrono::high_resolution_clock::time_point start_;
};

// RDTSC for low-level timing (x86/x64)
inline uint64_t test_rdtsc() {
#if defined(__x86_64__) || defined(__i386__)
    unsigned int lo, hi;
    __asm__ __volatile__("rdtsc" : "=a"(lo), "=d"(hi));
    return ((uint64_t)hi << 32) | lo;
#else
    auto now = std::chrono::high_resolution_clock::now();
    return std::chrono::duration_cast<std::chrono::nanoseconds>(now.time_since_epoch()).count();
#endif
}

// =============================================================================
// Benchmark Helpers
// =============================================================================
template<typename Func>
double benchmark_ns(Func&& f, int iterations) {
    // Warmup
    for (int i = 0; i < iterations / 10; i++) {
        f();
    }

    auto start = std::chrono::high_resolution_clock::now();
    for (int i = 0; i < iterations; i++) {
        f();
    }
    auto end = std::chrono::high_resolution_clock::now();

    auto duration = std::chrono::duration<double, std::nano>(end - start).count();
    return duration / iterations;
}

template<typename Func>
void run_benchmark(const char* name, Func&& f, int iterations = 100000) {
    double ns_per_op = benchmark_ns(std::forward<Func>(f), iterations);
    TEST_INFO("%s: %.1f ns/op (%d iterations)", name, ns_per_op, iterations);
}
