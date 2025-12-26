#include "tsc_timer.h"
#include <stdio.h>
#include <unistd.h>
#include <thread>
#include <chrono>
#include <assert.h>

using namespace std::chrono_literals;

// ANSI color codes
#define GREEN "\033[0;32m"
#define RED "\033[0;31m"
#define CYAN "\033[0;36m"
#define RESET "\033[0m"

static void print_pass(const char *test) {
    printf(GREEN "✓ " RESET "%s\n", test);
}

static void print_fail(const char *test) {
    printf(RED "✗ " RESET "%s\n", test);
}

static void print_info(const char *msg) {
    printf(CYAN "  ℹ " RESET "%s\n", msg);
}

// Test 1: Initialization
static bool test_initialization() {
    int result = tsc_init();
    if (result != 0) {
        print_fail("TSC initialization");
        return false;
    }

    if (!tsc_available()) {
        print_fail("TSC availability check");
        return false;
    }

    uint64_t freq = tsc_frequency_hz();
    if (freq == 0) {
        print_fail("TSC frequency calibration");
        return false;
    }

    char buf[256];
    snprintf(buf, sizeof(buf), "Frequency: %.2f GHz", freq / 1e9);
    print_info(buf);

    print_pass("TSC initialization");
    return true;
}

// Test 2: Monotonicity
static bool test_monotonicity() {
    uint64_t prev = tsc_now();

    for (int i = 0; i < 1000; i++) {
        uint64_t curr = tsc_now();
        if (curr < prev) {
            print_fail("TSC monotonicity (went backwards!)");
            return false;
        }
        prev = curr;
    }

    print_pass("TSC monotonicity");
    return true;
}

// Test 3: Conversion accuracy
static bool test_conversion() {
    uint64_t cycles = ns_to_tsc(1000000);  // 1ms
    uint64_t ns = tsc_to_ns(cycles);

    // Allow 1% error
    int64_t error = (int64_t)ns - 1000000;
    double error_pct = (double)error / 1000000.0 * 100.0;

    char buf[256];
    snprintf(buf, sizeof(buf), "1ms → %llu cycles → %llu ns (%.2f%% error)",
             cycles, ns, error_pct);
    print_info(buf);

    if (error_pct > 1.0 || error_pct < -1.0) {
        print_fail("Conversion accuracy (>1% error)");
        return false;
    }

    print_pass("Conversion accuracy");
    return true;
}

// Test 4: Sleep timing accuracy
static bool test_sleep_timing() {
    const uint64_t sleep_ns = 10000000;  // 10ms

    uint64_t start = tsc_now();
    std::this_thread::sleep_for(10ms);
    uint64_t end = tsc_now();

    uint64_t measured_ns = tsc_to_ns(end - start);
    int64_t error_ns = (int64_t)measured_ns - (int64_t)sleep_ns;
    double error_pct = (double)error_ns / (double)sleep_ns * 100.0;

    char buf[256];
    snprintf(buf, sizeof(buf), "10ms sleep measured as %llu ns (%.2f%% error)",
             measured_ns, error_pct);
    print_info(buf);

    // Allow 30% error (sleep is not precise, especially on macOS)
    // Kernel scheduler can overshoot significantly
    if (error_pct > 30.0 || error_pct < -30.0) {
        print_fail("Sleep timing accuracy (>30% error)");
        return false;
    }

    print_pass("Sleep timing accuracy");
    return true;
}

// Test 5: Overhead measurement
static bool test_overhead() {
    uint64_t overhead = tsc_overhead_cycles();
    uint64_t overhead_ns = tsc_to_ns(overhead);

    char buf[256];
    snprintf(buf, sizeof(buf), "tsc_now() overhead: %llu cycles (~%llu ns)",
             overhead, overhead_ns);
    print_info(buf);

    // Overhead should be < 100ns (very conservative)
    if (overhead_ns > 100) {
        print_fail("TSC overhead too high (>100ns)");
        return false;
    }

    print_pass("TSC overhead measurement");
    return true;
}

// Test 6: Performance benchmark
static bool test_performance() {
    const int iterations = 10000000;  // 10M

    uint64_t start = tsc_now();
    for (int i = 0; i < iterations; i++) {
        __asm__ __volatile__ ("" ::: "memory");
        (void)tsc_now();
    }
    uint64_t end = tsc_now();

    uint64_t total_cycles = end - start;
    uint64_t total_ns = tsc_to_ns(total_cycles);
    double ns_per_call = (double)total_ns / (double)iterations;
    double cycles_per_call = (double)total_cycles / (double)iterations;

    char buf[256];
    snprintf(buf, sizeof(buf), "%d calls in %llu ns (%.2f ns/call, %.1f cycles/call)",
             iterations, total_ns, ns_per_call, cycles_per_call);
    print_info(buf);

    // Should be < 15ns per call (target: 5-10ns)
    if (ns_per_call > 15.0) {
        snprintf(buf, sizeof(buf), "Performance: %.2f ns/call (target <15ns)", ns_per_call);
        print_info(buf);
        print_fail("TSC performance benchmark");
        return false;
    }

    if (ns_per_call < 15.0) {
        snprintf(buf, sizeof(buf), "Performance: EXCELLENT (%.2f ns < 15ns target)", ns_per_call);
        print_info(buf);
    }

    print_pass("TSC performance benchmark");
    return true;
}

// Test 7: Busy-wait precision
static bool test_busy_wait() {
    const uint64_t wait_ns = 1000;  // 1μs
    uint64_t wait_cycles = ns_to_tsc(wait_ns);

    uint64_t start = tsc_now();
    uint64_t end_target = start + wait_cycles;

    while (tsc_now() < end_target) {
        __asm__ __volatile__ ("" ::: "memory");
    }

    uint64_t end = tsc_now();
    uint64_t actual_ns = tsc_to_ns(end - start);
    int64_t error_ns = (int64_t)actual_ns - (int64_t)wait_ns;

    char buf[256];
    snprintf(buf, sizeof(buf), "1μs busy-wait: %llu ns (error: %lld ns)",
             actual_ns, error_ns);
    print_info(buf);

    // Allow 100ns error for 1μs wait
    if (error_ns > 100 || error_ns < -100) {
        print_fail("Busy-wait precision");
        return false;
    }

    print_pass("Busy-wait precision");
    return true;
}

int main() {
    printf("========================================\n");
    printf("  TSC Timer Unit Tests\n");
    printf("========================================\n\n");

    bool all_pass = true;

    all_pass &= test_initialization();
    all_pass &= test_monotonicity();
    all_pass &= test_conversion();
    all_pass &= test_sleep_timing();
    all_pass &= test_overhead();
    all_pass &= test_performance();
    all_pass &= test_busy_wait();

    printf("\n");
    if (all_pass) {
        printf(GREEN "All tests passed!\n" RESET);
        return 0;
    } else {
        printf(RED "Some tests failed!\n" RESET);
        return 1;
    }
}
