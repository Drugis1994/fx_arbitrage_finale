// =============================================================================
// FAST MATH VALIDATION TEST
// Tests simd_isfinite_4x for correct NaN/Inf detection across all platforms
// =============================================================================

#include <cstdio>
#include <cmath>
#include <cfloat>
#include "../core/fast_math.h"

// Test case structure
struct TestCase {
    double vals[4];
    int expected_mask;  // 1 = finite, 0 = inf/nan
    const char* description;
};

int main() {
    printf("=== Fast Math Validation Test ===\n\n");

    // Define test cases
    TestCase tests[] = {
        // Basic cases
        {{1.0, 2.0, 3.0, 4.0}, 0b1111, "All finite positive"},
        {{-1.0, -2.0, -3.0, -4.0}, 0b1111, "All finite negative"},
        {{0.0, -0.0, 1e-308, 1e308}, 0b1111, "Zero and extreme finite"},
        {{DBL_MIN, DBL_MAX, -DBL_MIN, -DBL_MAX}, 0b1111, "DBL_MIN/MAX boundaries"},

        // NaN cases
        {{NAN, 1.0, 2.0, 3.0}, 0b1110, "NaN in slot 0"},
        {{1.0, NAN, 2.0, 3.0}, 0b1101, "NaN in slot 1"},
        {{1.0, 2.0, NAN, 3.0}, 0b1011, "NaN in slot 2"},
        {{1.0, 2.0, 3.0, NAN}, 0b0111, "NaN in slot 3"},
        {{NAN, NAN, NAN, NAN}, 0b0000, "All NaN"},

        // Inf cases (CRITICAL - this is what the bug was about)
        {{INFINITY, 1.0, 2.0, 3.0}, 0b1110, "+Inf in slot 0"},
        {{1.0, INFINITY, 2.0, 3.0}, 0b1101, "+Inf in slot 1"},
        {{1.0, 2.0, INFINITY, 3.0}, 0b1011, "+Inf in slot 2"},
        {{1.0, 2.0, 3.0, INFINITY}, 0b0111, "+Inf in slot 3"},
        {{-INFINITY, 1.0, 2.0, 3.0}, 0b1110, "-Inf in slot 0"},
        {{1.0, -INFINITY, 2.0, 3.0}, 0b1101, "-Inf in slot 1"},
        {{INFINITY, INFINITY, INFINITY, INFINITY}, 0b0000, "All +Inf"},
        {{-INFINITY, -INFINITY, -INFINITY, -INFINITY}, 0b0000, "All -Inf"},

        // Mixed cases
        {{1.0, INFINITY, -INFINITY, NAN}, 0b0001, "Only slot 0 finite"},
        {{NAN, INFINITY, -INFINITY, 1.0}, 0b1000, "Only slot 3 finite"},
        {{INFINITY, NAN, 1.0, -INFINITY}, 0b0100, "Only slot 2 finite"},
        {{NAN, 1.0, INFINITY, NAN}, 0b0010, "Only slot 1 finite"},

        // Edge cases that might trip up naive implementations
        {{1.0/0.0, 1.0, 2.0, 3.0}, 0b1110, "Division by zero (Inf)"},
        {{0.0/0.0, 1.0, 2.0, 3.0}, 0b1110, "0/0 (NaN)"},
        {{-1.0/0.0, 1.0, 2.0, 3.0}, 0b1110, "-1/0 (-Inf)"},
    };

    int n_tests = sizeof(tests) / sizeof(tests[0]);
    int passed = 0;
    int failed = 0;

    for (int i = 0; i < n_tests; i++) {
        int actual_mask = simd_isfinite_4x(tests[i].vals);

        if (actual_mask == tests[i].expected_mask) {
            passed++;
            printf("PASS: %s\n", tests[i].description);
        } else {
            failed++;
            printf("FAIL: %s\n", tests[i].description);
            printf("  Input: [%.6g, %.6g, %.6g, %.6g]\n",
                   tests[i].vals[0], tests[i].vals[1],
                   tests[i].vals[2], tests[i].vals[3]);
            printf("  Expected mask: 0b%d%d%d%d (%d)\n",
                   (tests[i].expected_mask >> 3) & 1,
                   (tests[i].expected_mask >> 2) & 1,
                   (tests[i].expected_mask >> 1) & 1,
                   tests[i].expected_mask & 1,
                   tests[i].expected_mask);
            printf("  Actual mask:   0b%d%d%d%d (%d)\n",
                   (actual_mask >> 3) & 1,
                   (actual_mask >> 2) & 1,
                   (actual_mask >> 1) & 1,
                   actual_mask & 1,
                   actual_mask);
        }
    }

    printf("\n=== Results ===\n");
    printf("Passed: %d/%d (%.1f%%)\n", passed, n_tests, 100.0 * passed / n_tests);
    printf("Failed: %d\n", failed);

    // Platform info
    printf("\n=== Platform Info ===\n");
#if defined(__aarch64__) || defined(__ARM_NEON)
    printf("Architecture: ARM64 (NEON)\n");
#elif defined(__x86_64__) || defined(_M_X64)
    printf("Architecture: x86-64 (AVX2)\n");
#else
    printf("Architecture: Scalar fallback\n");
#endif

    if (failed == 0) {
        printf("\nsimd_isfinite_4x correctly rejects all NaN and Inf values.\n");
        return 0;
    } else {
        printf("\nERROR: simd_isfinite_4x has incorrect behavior!\n");
        return 1;
    }
}
