#pragma once

#if defined(__aarch64__) || defined(__ARM_NEON)
    #include <arm_neon.h>
    #define SIMD_AVAILABLE 1
#elif defined(__x86_64__) || defined(_M_X64)
    #include <immintrin.h>
    #define SIMD_AVAILABLE 1
#else
    #define SIMD_AVAILABLE 0
#endif

#include <stdint.h>
#include <cmath>
#include "core/config/params.h"

#ifdef __cplusplus
extern "C" {
#endif

#if SIMD_AVAILABLE && (defined(__aarch64__) || defined(__ARM_NEON))

// ARM NEON SIMD-optimized triangle simulation
// Processes 4 triangles using 2x NEON operations (2 doubles per vector)
//
// MATH OPTIMIZATION (saves 1 multiply + 1 store per pair):
//   Old: fin = start * p1 * p2 * p3 * fee; pnl = fin - start; edge = pnl / start
//   New: product = p1 * p2 * p3 * fee; edge = product - 1; pnl = start * edge
//   Since edge = (fin/start) - 1 = (start*product/start) - 1 = product - 1
//
// fees: per-lane fee multipliers (pre-computed: fee1*fee2*fee3 for each triangle)
[[gnu::always_inline, gnu::hot]]
static inline int simd_tri_simulate_4x(
    double start_qty,
    const double *fees,     // per-lane fee multipliers [4]
    const double *prices1,  // leg1 conversion rates [4]
    const double *prices2,  // leg2 conversion rates [4]
    const double *prices3,  // leg3 conversion rates [4]
    double *out_edge,
    double *out_pnl)
{
    float64x2_t v_start = vdupq_n_f64(start_qty);
    float64x2_t v_one = vdupq_n_f64(1.0);

    // Process first 2 triangles
    float64x2_t v_fee_0 = vld1q_f64(&fees[0]);
    float64x2_t v_p1_0 = vld1q_f64(&prices1[0]);
    float64x2_t v_p2_0 = vld1q_f64(&prices2[0]);
    float64x2_t v_p3_0 = vld1q_f64(&prices3[0]);

    // product = p1 * p2 * p3 * fee (3 multiplies instead of 4)
    float64x2_t v_prod_01_0 = vmulq_f64(v_p1_0, v_p2_0);
    float64x2_t v_prod_012_0 = vmulq_f64(v_prod_01_0, v_p3_0);
    float64x2_t v_product_0 = vmulq_f64(v_prod_012_0, v_fee_0);

    // edge = product - 1.0
    float64x2_t v_edge_0 = vsubq_f64(v_product_0, v_one);
    // FMA optimization: pnl = start * (product - 1) = start*product - start
    // vfmaq_f64(a, b, c) = a + b*c, so: -start + start*product = start*(product-1)
    float64x2_t v_pnl_0 = vfmaq_f64(vnegq_f64(v_start), v_start, v_product_0);

    vst1q_f64(&out_edge[0], v_edge_0);
    vst1q_f64(&out_pnl[0], v_pnl_0);

    // Process second 2 triangles
    float64x2_t v_fee_1 = vld1q_f64(&fees[2]);
    float64x2_t v_p1_1 = vld1q_f64(&prices1[2]);
    float64x2_t v_p2_1 = vld1q_f64(&prices2[2]);
    float64x2_t v_p3_1 = vld1q_f64(&prices3[2]);

    float64x2_t v_prod_01_1 = vmulq_f64(v_p1_1, v_p2_1);
    float64x2_t v_prod_012_1 = vmulq_f64(v_prod_01_1, v_p3_1);
    float64x2_t v_product_1 = vmulq_f64(v_prod_012_1, v_fee_1);

    float64x2_t v_edge_1 = vsubq_f64(v_product_1, v_one);
    // FMA optimization: pnl = start*product - start
    float64x2_t v_pnl_1 = vfmaq_f64(vnegq_f64(v_start), v_start, v_product_1);

    vst1q_f64(&out_edge[2], v_edge_1);
    vst1q_f64(&out_pnl[2], v_pnl_1);

    // With -ffast-math/-ffinite-math-only, NaN/Inf are assumed not to exist.
    // Input prices are already validated at adapter level.
    // Edge threshold check in route_valid() gates profitability.
    return params::tuning::SIMD_4X_ALL_VALID;  // All 4 lanes valid
}

// Dual-batch variant for ARM NEON: processes 8 triangles as 2x4x sequential
// OPTIMIZED: Eliminates register spilling (38 regs -> 20 regs) by processing in batches
// Trade-off: ~2-3 cycle function call overhead is negligible vs 30+ cycle SIMD operation
// Benefit: Better cache locality, no stack spills, same throughput
[[gnu::always_inline, gnu::hot]]
static inline int simd_tri_simulate_8x(
    double start_qty,
    const double *fees,     // [8]
    const double *prices1,  // [8]
    const double *prices2,  // [8]
    const double *prices3,  // [8]
    double *out_edge,       // [8]
    double *out_pnl)        // [8]
{
    // Process first batch of 4 triangles (lanes 0-3)
    int valid_lo = simd_tri_simulate_4x(
        start_qty,
        fees, prices1, prices2, prices3,
        out_edge, out_pnl
    );

    // Process second batch of 4 triangles (lanes 4-7)
    int valid_hi = simd_tri_simulate_4x(
        start_qty,
        fees + 4, prices1 + 4, prices2 + 4, prices3 + 4,
        out_edge + 4, out_pnl + 4
    );

    // Combine validity bitmasks: [hi:4-7][lo:0-3]
    return (valid_hi << 4) | valid_lo;
}

#elif SIMD_AVAILABLE && (defined(__x86_64__) || defined(_M_X64))

// x86 AVX2 SIMD-optimized triangle simulation
// Processes 4 triangles using AVX2 (4 doubles per vector)
//
// MATH OPTIMIZATION: product = p1*p2*p3*fee; edge = product - 1; pnl = start * edge
// fees: per-lane fee multipliers (pre-computed: fee1*fee2*fee3 for each triangle)
[[gnu::always_inline, gnu::hot]]
static inline int simd_tri_simulate_4x(
    double start_qty,
    const double *__restrict fees,     // per-lane fee multipliers [4]
    const double *__restrict prices1,
    const double *__restrict prices2,
    const double *__restrict prices3,
    double *__restrict out_edge,
    double *__restrict out_pnl)
{
    // Broadcast scalars
    __m256d v_start = _mm256_set1_pd(start_qty);
    __m256d v_one = _mm256_set1_pd(1.0);

    // Use aligned loads - caller arrays have alignas(32)
    __m256d v_fee = _mm256_load_pd(fees);
    __m256d v_p1 = _mm256_load_pd(prices1);
    __m256d v_p2 = _mm256_load_pd(prices2);
    __m256d v_p3 = _mm256_load_pd(prices3);

    // product = p1 * p2 * p3 * fee
    __m256d v_prod_01 = _mm256_mul_pd(v_p1, v_p2);
    __m256d v_prod_012 = _mm256_mul_pd(v_prod_01, v_p3);
    __m256d v_product = _mm256_mul_pd(v_prod_012, v_fee);

    // edge = product - 1
    __m256d v_edge = _mm256_sub_pd(v_product, v_one);
    // FMA optimization: pnl = start * (product - 1) = start*product - start
    // _mm256_fmsub_pd(a, b, c) = a*b - c, so: start*product - start
    __m256d v_pnl = _mm256_fmsub_pd(v_start, v_product, v_start);

    // Aligned stores
    _mm256_store_pd(out_edge, v_edge);
    _mm256_store_pd(out_pnl, v_pnl);

    // With -ffast-math, skip isfinite check - all lanes assumed valid
    return params::tuning::SIMD_4X_ALL_VALID;  // All 4 lanes valid
}

// Dual-vector variant for ILP: processes 8 triangles with 2 independent pipelines
[[gnu::always_inline, gnu::hot]]
static inline int simd_tri_simulate_8x(
    double start_qty,
    const double *__restrict fees,     // [8]
    const double *__restrict prices1,  // [8]
    const double *__restrict prices2,  // [8]
    const double *__restrict prices3,  // [8]
    double *__restrict out_edge,       // [8]
    double *__restrict out_pnl)        // [8]
{
    __m256d v_start = _mm256_set1_pd(start_qty);
    __m256d v_one = _mm256_set1_pd(1.0);

    // Load all 8 lanes as 2 vectors (ILP: independent pipelines)
    __m256d v_fee_a = _mm256_load_pd(fees);
    __m256d v_fee_b = _mm256_load_pd(fees + 4);
    __m256d v_p1_a = _mm256_load_pd(prices1);
    __m256d v_p1_b = _mm256_load_pd(prices1 + 4);
    __m256d v_p2_a = _mm256_load_pd(prices2);
    __m256d v_p2_b = _mm256_load_pd(prices2 + 4);
    __m256d v_p3_a = _mm256_load_pd(prices3);
    __m256d v_p3_b = _mm256_load_pd(prices3 + 4);

    // Interleave A and B for ILP - product = p1 * p2 * p3 * fee
    __m256d v_prod_01_a = _mm256_mul_pd(v_p1_a, v_p2_a);
    __m256d v_prod_01_b = _mm256_mul_pd(v_p1_b, v_p2_b);
    __m256d v_prod_012_a = _mm256_mul_pd(v_prod_01_a, v_p3_a);
    __m256d v_prod_012_b = _mm256_mul_pd(v_prod_01_b, v_p3_b);
    __m256d v_product_a = _mm256_mul_pd(v_prod_012_a, v_fee_a);
    __m256d v_product_b = _mm256_mul_pd(v_prod_012_b, v_fee_b);

    // edge = product - 1
    __m256d v_edge_a = _mm256_sub_pd(v_product_a, v_one);
    __m256d v_edge_b = _mm256_sub_pd(v_product_b, v_one);
    // FMA optimization: pnl = start*product - start
    __m256d v_pnl_a = _mm256_fmsub_pd(v_start, v_product_a, v_start);
    __m256d v_pnl_b = _mm256_fmsub_pd(v_start, v_product_b, v_start);

    // Store results
    _mm256_store_pd(out_edge, v_edge_a);
    _mm256_store_pd(out_edge + 4, v_edge_b);
    _mm256_store_pd(out_pnl, v_pnl_a);
    _mm256_store_pd(out_pnl + 4, v_pnl_b);

    // With -ffast-math, skip isfinite check - all lanes assumed valid
    return params::tuning::SIMD_8X_ALL_VALID;  // All 8 lanes valid
}

#else

// Scalar fallback for platforms without SIMD
// MATH: product = p1*p2*p3*fee; edge = product - 1; pnl = start * edge
[[gnu::always_inline]]
static inline int simd_tri_simulate_4x(
    double start_qty,
    const double *fees,     // per-lane fee multipliers [4]
    const double *prices1,
    const double *prices2,
    const double *prices3,
    double *out_edge,
    double *out_pnl)
{
    for (int i = 0; i < 4; ++i) {
        double product = prices1[i] * prices2[i] * prices3[i] * fees[i];
        double edge = product - 1.0;
        double pnl = start_qty * edge;

        out_edge[i] = edge;
        out_pnl[i] = pnl;
    }
    return params::tuning::SIMD_4X_ALL_VALID;  // All 4 lanes valid
}

// Scalar 8x variant
[[gnu::always_inline]]
static inline int simd_tri_simulate_8x(
    double start_qty,
    const double *fees,
    const double *prices1,
    const double *prices2,
    const double *prices3,
    double *out_edge,
    double *out_pnl)
{
    int valid_lo = simd_tri_simulate_4x(start_qty,
                                         fees, prices1, prices2, prices3,
                                         out_edge, out_pnl);
    int valid_hi = simd_tri_simulate_4x(start_qty,
                                         fees + 4, prices1 + 4, prices2 + 4, prices3 + 4,
                                         out_edge + 4, out_pnl + 4);
    return (valid_hi << 4) | valid_lo;
}

#endif

#ifdef __cplusplus
}
#endif