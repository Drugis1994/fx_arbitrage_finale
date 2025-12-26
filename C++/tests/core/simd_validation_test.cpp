#include <stdio.h>
#include <math.h>
#include <vector>
#include <random>
#include <cmath>
#include <cfloat>
#include "engine/simd_engine.h"

// Default fee multiplier for 3-leg triangle: (1 - 10bps)^3
static constexpr double FEE_MULT_3LEG = 0.997002999;

// =============================================================================
// Test helper: Direct isfinite mask test (deterministic, no RNG dependency)
// This allows testing the validation logic without relying on simd_tri_simulate_4x
// to produce specific Inf/NaN values.
// =============================================================================
#if defined(__x86_64__) || defined(_M_X64)
#include <immintrin.h>

// Standalone isfinite mask for 4 doubles - same logic as in simd_engine.h AVX2 path
static inline int test_isfinite_mask_4x(const double* vals) {
    __m256d v = _mm256_loadu_pd(vals);
    __m256i exp_mask = _mm256_set1_epi64x(0x7FF0000000000000LL);
    __m256i v_bits = _mm256_castpd_si256(v);
    __m256i v_exp = _mm256_and_si256(v_bits, exp_mask);
    __m256i is_bad = _mm256_cmpeq_epi64(v_exp, exp_mask);
    int bad_mask = _mm256_movemask_pd(_mm256_castsi256_pd(is_bad));
    return (~bad_mask) & 0xF;
}

#elif defined(__aarch64__) || defined(__ARM_NEON)
#include <arm_neon.h>

static inline int test_isfinite_mask_4x(const double* vals) {
    uint64x2_t exp_mask = vdupq_n_u64(0x7FF0000000000000ULL);
    uint64x2_t v0 = vreinterpretq_u64_f64(vld1q_f64(&vals[0]));
    uint64x2_t v1 = vreinterpretq_u64_f64(vld1q_f64(&vals[2]));
    uint64x2_t exp0 = vandq_u64(v0, exp_mask);
    uint64x2_t exp1 = vandq_u64(v1, exp_mask);
    uint64x2_t bad0 = vceqq_u64(exp0, exp_mask);
    uint64x2_t bad1 = vceqq_u64(exp1, exp_mask);
    int mask = 0;
    if (!vgetq_lane_u64(bad0, 0)) mask |= 1;
    if (!vgetq_lane_u64(bad0, 1)) mask |= 2;
    if (!vgetq_lane_u64(bad1, 0)) mask |= 4;
    if (!vgetq_lane_u64(bad1, 1)) mask |= 8;
    return mask;
}

#else

static inline int test_isfinite_mask_4x(const double* vals) {
    int mask = 0;
    for (int i = 0; i < 4; ++i) {
        if (std::isfinite(vals[i])) mask |= (1 << i);
    }
    return mask;
}

#endif

// =============================================================================
// TEST 1: Deterministic isfinite mask validation
// Tests the mask logic directly with known values: {finite, +Inf, -Inf, NaN}
// Expected: mask = 0b0001 (only index 0 is valid)
// =============================================================================
static bool test_isfinite_deterministic() {
    printf("=== Test 1: Deterministic isfinite mask ===\n");
    bool all_pass = true;

    // Test case 1: {finite, +Inf, -Inf, NaN} -> expect mask 0b0001
    {
        alignas(32) double vals[4] = {1.0, INFINITY, -INFINITY, NAN};
        int mask = test_isfinite_mask_4x(vals);
        bool pass = (mask == 0b0001);
        printf("  {1.0, +Inf, -Inf, NaN}: mask=%d (expect 1) %s\n", mask, pass ? "PASS" : "FAIL");
        all_pass &= pass;
    }

    // Test case 2: All finite -> expect mask 0b1111
    {
        alignas(32) double vals[4] = {1.0, 2.0, 3.0, 4.0};
        int mask = test_isfinite_mask_4x(vals);
        bool pass = (mask == 0b1111);
        printf("  {1.0, 2.0, 3.0, 4.0}: mask=%d (expect 15) %s\n", mask, pass ? "PASS" : "FAIL");
        all_pass &= pass;
    }

    // Test case 3: All Inf -> expect mask 0b0000
    {
        alignas(32) double vals[4] = {INFINITY, -INFINITY, INFINITY, -INFINITY};
        int mask = test_isfinite_mask_4x(vals);
        bool pass = (mask == 0b0000);
        printf("  {+Inf, -Inf, +Inf, -Inf}: mask=%d (expect 0) %s\n", mask, pass ? "PASS" : "FAIL");
        all_pass &= pass;
    }

    // Test case 4: All NaN -> expect mask 0b0000
    {
        alignas(32) double vals[4] = {NAN, NAN, NAN, NAN};
        int mask = test_isfinite_mask_4x(vals);
        bool pass = (mask == 0b0000);
        printf("  {NaN, NaN, NaN, NaN}: mask=%d (expect 0) %s\n", mask, pass ? "PASS" : "FAIL");
        all_pass &= pass;
    }

    // Test case 5: Mixed - Inf at index 1 only -> expect mask 0b1101
    {
        alignas(32) double vals[4] = {1.0, INFINITY, 3.0, 4.0};
        int mask = test_isfinite_mask_4x(vals);
        bool pass = (mask == 0b1101);
        printf("  {1.0, +Inf, 3.0, 4.0}: mask=%d (expect 13) %s\n", mask, pass ? "PASS" : "FAIL");
        all_pass &= pass;
    }

    // Test case 6: Extreme finite values (near overflow boundary)
    {
        alignas(32) double vals[4] = {DBL_MAX, -DBL_MAX, DBL_MIN, -DBL_MIN};
        int mask = test_isfinite_mask_4x(vals);
        bool pass = (mask == 0b1111);
        printf("  {DBL_MAX, -DBL_MAX, DBL_MIN, -DBL_MIN}: mask=%d (expect 15) %s\n", mask, pass ? "PASS" : "FAIL");
        all_pass &= pass;
    }

    printf("  Result: %s\n\n", all_pass ? "ALL PASS" : "SOME FAILED");
    return all_pass;
}

// =============================================================================
// TEST 2: Integration test - simd_tri_simulate_4x with overflow producing Inf
// Verifies that the actual SIMD function rejects Inf results
// =============================================================================
static bool test_simd_overflow_integration() {
    printf("=== Test 2: SIMD overflow integration ===\n");
    bool all_pass = true;

    // Test case 1: Overflow via large price values
    // start_qty * p1 * p2 * p3 should overflow to Inf
    {
        alignas(32) double p1[4] = {1e154, 1.0, 1.0, 1.0};
        alignas(32) double p2[4] = {1e154, 1.0, 1.0, 1.0};
        alignas(32) double p3[4] = {1e154, 1.0, 1.0, 1.0};
        alignas(32) double fees[4] = {1.0, 1.0, 1.0, 1.0};
        alignas(32) double fin[4], edge[4], pnl[4];

        double start_qty = 1e10;
        double start_qty_recip = 1.0 / start_qty;

        int mask = simd_tri_simulate_4x(start_qty, start_qty_recip, fees, p1, p2, p3, fin, edge, pnl);

        // Index 0: 1e10 * 1e154 * 1e154 * 1e154 = 1e472 >> DBL_MAX, so Inf
        // Index 1,2,3: 1e10 * 1 * 1 * 1 = 1e10, finite
        bool idx0_is_inf = !std::isfinite(fin[0]);
        bool idx123_finite = std::isfinite(fin[1]) && std::isfinite(fin[2]) && std::isfinite(fin[3]);

        bool pass = idx0_is_inf && idx123_finite && ((mask & 0b0001) == 0) && ((mask & 0b1110) == 0b1110);
        printf("  Overflow at idx 0: fin[0]=%g (Inf=%s), mask=%d %s\n",
               fin[0], idx0_is_inf ? "yes" : "no", mask, pass ? "PASS" : "FAIL");
        all_pass &= pass;
    }

    // Test case 2: All routes overflow
    {
        alignas(32) double p1[4] = {1e154, 1e154, 1e154, 1e154};
        alignas(32) double p2[4] = {1e154, 1e154, 1e154, 1e154};
        alignas(32) double p3[4] = {1e154, 1e154, 1e154, 1e154};
        alignas(32) double fees[4] = {1.0, 1.0, 1.0, 1.0};
        alignas(32) double fin[4], edge[4], pnl[4];

        double start_qty = 1e10;
        double start_qty_recip = 1.0 / start_qty;

        int mask = simd_tri_simulate_4x(start_qty, start_qty_recip, fees, p1, p2, p3, fin, edge, pnl);

        bool pass = (mask == 0);
        printf("  All overflow: mask=%d (expect 0) %s\n", mask, pass ? "PASS" : "FAIL");
        all_pass &= pass;
    }

    // Test case 3: Normal values - should all be valid
    {
        alignas(32) double p1[4] = {1.001, 1.002, 1.003, 1.004};
        alignas(32) double p2[4] = {0.999, 0.998, 0.997, 0.996};
        alignas(32) double p3[4] = {1.000, 1.001, 1.002, 1.003};
        alignas(32) double fees[4] = {FEE_MULT_3LEG, FEE_MULT_3LEG, FEE_MULT_3LEG, FEE_MULT_3LEG};
        alignas(32) double fin[4], edge[4], pnl[4];

        double start_qty = 1000.0;
        double start_qty_recip = 1.0 / start_qty;

        int mask = simd_tri_simulate_4x(start_qty, start_qty_recip, fees, p1, p2, p3, fin, edge, pnl);

        bool pass = (mask == 0b1111);
        printf("  Normal values: mask=%d (expect 15) %s\n", mask, pass ? "PASS" : "FAIL");
        all_pass &= pass;
    }

    printf("  Result: %s\n\n", all_pass ? "ALL PASS" : "SOME FAILED");
    return all_pass;
}

// Test that SIMD and scalar produce identical results
int main() {
    printf("=== SIMD Validation Test Suite ===\n\n");

    int total_failures = 0;

    // Run deterministic isfinite tests
    if (!test_isfinite_deterministic()) {
        total_failures++;
    }

    // Run overflow integration tests
    if (!test_simd_overflow_integration()) {
        total_failures++;
    }

    printf("=== SIMD vs Scalar Validation Test ===\n\n");

    std::mt19937 rng(12345);
    std::uniform_real_distribution<double> rate_dist(0.95, 1.05);

    const int N_TESTS = 10000;
    int passed = 0;
    int failed = 0;
    double max_error = 0.0;

    for (int t = 0; t < N_TESTS; t++) {
        double start_qty = 1000.0;

        // Generate 4 random routes (ask prices for leg1, leg2; bid price for leg3)
        double ask1[4], ask2[4], bid3[4];
        double recip1[4], recip2[4];  // SIMD expects reciprocals for leg1/leg2
        for (int i = 0; i < 4; i++) {
            ask1[i] = rate_dist(rng);
            ask2[i] = rate_dist(rng);
            bid3[i] = rate_dist(rng);
            recip1[i] = 1.0 / ask1[i];  // Precompute reciprocal for SIMD
            recip2[i] = 1.0 / ask2[i];  // Precompute reciprocal for SIMD
        }

        // SIMD results - expects RECIPROCALS for leg1 and leg2
        alignas(32) double simd_fin[4], simd_edge[4], simd_pnl[4];
        alignas(32) double fees[4] = {FEE_MULT_3LEG, FEE_MULT_3LEG, FEE_MULT_3LEG, FEE_MULT_3LEG};
        double start_qty_recip = 1.0 / start_qty;
        int simd_valid = simd_tri_simulate_4x(start_qty, start_qty_recip, fees, recip1, recip2, bid3, simd_fin, simd_edge, simd_pnl);

        // Scalar results - using correct tri-arb formula with fees:
        // qty_mid = start / leg1_ask
        // qty_end = qty_mid / leg2_ask
        // final = qty_end * leg3_bid * fees[i]
        double scalar_fin[4], scalar_edge[4], scalar_pnl[4];
        int scalar_valid = 0;
        for (int i = 0; i < 4; i++) {
            double qty_mid = start_qty / ask1[i];
            double qty_end = qty_mid / ask2[i];
            double fin_gross = qty_end * bid3[i];
            double fin = fin_gross * fees[i];  // Apply per-lane fees
            scalar_fin[i] = fin;
            scalar_edge[i] = (fin / start_qty) - 1.0;
            scalar_pnl[i] = fin - start_qty;
            if (isfinite(fin)) scalar_valid |= (1 << i);
        }

        // Compare
        bool test_pass = true;
        for (int i = 0; i < 4; i++) {
            double err_fin = fabs(simd_fin[i] - scalar_fin[i]);
            double err_edge = fabs(simd_edge[i] - scalar_edge[i]);
            double err_pnl = fabs(simd_pnl[i] - scalar_pnl[i]);

            // Allow small floating point tolerance
            if (err_fin > 1e-10 || err_edge > 1e-14 || err_pnl > 1e-10) {
                test_pass = false;
                if (err_fin > max_error) max_error = err_fin;
                if (failed < 5) {
                    printf("FAIL test %d route %d:\n", t, i);
                    printf("  ask1=%.10f ask2=%.10f bid3=%.10f\n", ask1[i], ask2[i], bid3[i]);
                    printf("  SIMD: fin=%.10f edge=%.10e pnl=%.10f\n", simd_fin[i], simd_edge[i], simd_pnl[i]);
                    printf("  Scalar: fin=%.10f edge=%.10e pnl=%.10f\n", scalar_fin[i], scalar_edge[i], scalar_pnl[i]);
                    printf("  Errors: fin=%.2e edge=%.2e pnl=%.2e\n", err_fin, err_edge, err_pnl);
                }
            }
        }

        if ((simd_valid & 0xF) != (scalar_valid & 0xF)) {
            test_pass = false;
            if (failed < 5) {
                printf("FAIL test %d: validity mismatch SIMD=%x Scalar=%x\n", t, simd_valid, scalar_valid);
            }
        }

        if (test_pass) passed++;
        else failed++;
    }

    printf("\n=== Results ===\n");
    printf("Passed: %d/%d (%.2f%%)\n", passed, N_TESTS, 100.0 * passed / N_TESTS);
    printf("Failed: %d\n", failed);
    printf("Max error: %.2e\n", max_error);

    if (failed > 0) {
        total_failures++;
    }

    printf("\n=== Final Summary ===\n");
    if (total_failures == 0 && failed == 0) {
        printf("ALL TESTS PASSED\n");
        printf("  - Deterministic isfinite: PASS\n");
        printf("  - Overflow integration: PASS\n");
        printf("  - SIMD vs Scalar (%d tests): PASS\n", N_TESTS);
        return 0;
    } else {
        printf("SOME TESTS FAILED (total_failures=%d, scalar_mismatches=%d)\n", total_failures, failed);
        return 1;
    }
}
