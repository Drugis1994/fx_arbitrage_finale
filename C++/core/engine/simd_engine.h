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

#ifdef __cplusplus
extern "C" {
#endif

#if SIMD_AVAILABLE && (defined(__aarch64__) || defined(__ARM_NEON))

// ARM NEON SIMD-optimized triangle simulation
// Processes 4 triangles using 2x NEON operations (2 doubles per vector)
// OPTIMIZATION: prices1 and prices2 are precomputed conversion rates, so we multiply
// instead of divide. This saves ~15-20 cycles per route.
// fees: per-lane fee multipliers (pre-computed: fee1*fee2*fee3 for each triangle)
[[gnu::always_inline, gnu::hot]]
static inline int simd_tri_simulate_4x(
    double start_qty,
    double start_qty_recip,
    const double *fees,     // per-lane fee multipliers [4]
    const double *prices1,  // leg1 conversion rates [4]
    const double *prices2,  // leg2 conversion rates [4]
    const double *prices3,  // leg3 conversion rates [4]
    double *out_fin,
    double *out_edge,
    double *out_pnl)
{
    float64x2_t v_start = vdupq_n_f64(start_qty);
    float64x2_t v_start_recip = vdupq_n_f64(start_qty_recip);

    // Process first 2 triangles
    float64x2_t v_fee_0 = vld1q_f64(&fees[0]);
    float64x2_t v_p1_0 = vld1q_f64(&prices1[0]);
    float64x2_t v_p2_0 = vld1q_f64(&prices2[0]);
    float64x2_t v_p3_0 = vld1q_f64(&prices3[0]);

    float64x2_t v_qty_mid_0 = vmulq_f64(v_start, v_p1_0);
    float64x2_t v_qty_end_0 = vmulq_f64(v_qty_mid_0, v_p2_0);
    float64x2_t v_final_gross_0 = vmulq_f64(v_qty_end_0, v_p3_0);
    float64x2_t v_final_0 = vmulq_f64(v_final_gross_0, v_fee_0);
    float64x2_t v_pnl_0 = vsubq_f64(v_final_0, v_start);
    float64x2_t v_edge_0 = vmulq_f64(v_pnl_0, v_start_recip);

    vst1q_f64(&out_fin[0], v_final_0);
    vst1q_f64(&out_edge[0], v_edge_0);
    vst1q_f64(&out_pnl[0], v_pnl_0);

    // Process second 2 triangles
    float64x2_t v_fee_1 = vld1q_f64(&fees[2]);
    float64x2_t v_p1_1 = vld1q_f64(&prices1[2]);
    float64x2_t v_p2_1 = vld1q_f64(&prices2[2]);
    float64x2_t v_p3_1 = vld1q_f64(&prices3[2]);

    float64x2_t v_qty_mid_1 = vmulq_f64(v_start, v_p1_1);
    float64x2_t v_qty_end_1 = vmulq_f64(v_qty_mid_1, v_p2_1);
    float64x2_t v_final_gross_1 = vmulq_f64(v_qty_end_1, v_p3_1);
    float64x2_t v_final_1 = vmulq_f64(v_final_gross_1, v_fee_1);
    float64x2_t v_pnl_1 = vsubq_f64(v_final_1, v_start);
    float64x2_t v_edge_1 = vmulq_f64(v_pnl_1, v_start_recip);

    vst1q_f64(&out_fin[2], v_final_1);
    vst1q_f64(&out_edge[2], v_edge_1);
    vst1q_f64(&out_pnl[2], v_pnl_1);

    // Branchless SIMD isfinite check - no loop, no branches
    // Check for NaN/Inf by testing if exponent == 0x7FF
    uint64x2_t exp_mask = vdupq_n_u64(0x7FF0000000000000ULL);

    uint64x2_t fin0_bits = vreinterpretq_u64_f64(v_final_0);
    uint64x2_t fin1_bits = vreinterpretq_u64_f64(v_final_1);
    uint64x2_t pnl0_bits = vreinterpretq_u64_f64(v_pnl_0);
    uint64x2_t pnl1_bits = vreinterpretq_u64_f64(v_pnl_1);

    // Extract and compare exponents
    uint64x2_t fin0_exp = vandq_u64(fin0_bits, exp_mask);
    uint64x2_t fin1_exp = vandq_u64(fin1_bits, exp_mask);
    uint64x2_t pnl0_exp = vandq_u64(pnl0_bits, exp_mask);
    uint64x2_t pnl1_exp = vandq_u64(pnl1_bits, exp_mask);

    // Finite if exponent != 0x7FF (all 1s)
    uint64x2_t fin0_ok = vceqq_u64(fin0_exp, exp_mask);
    uint64x2_t fin1_ok = vceqq_u64(fin1_exp, exp_mask);
    uint64x2_t pnl0_ok = vceqq_u64(pnl0_exp, exp_mask);
    uint64x2_t pnl1_ok = vceqq_u64(pnl1_exp, exp_mask);

    // Combine: valid = fin_ok AND pnl_ok (inverted, so use NOR)
    uint64x2_t bad0 = vorrq_u64(fin0_ok, pnl0_ok);
    uint64x2_t bad1 = vorrq_u64(fin1_ok, pnl1_ok);

    // Extract bitmask (true = valid)
    int valid_mask = 0;
    if (!vgetq_lane_u64(bad0, 0)) valid_mask |= 1;
    if (!vgetq_lane_u64(bad0, 1)) valid_mask |= 2;
    if (!vgetq_lane_u64(bad1, 0)) valid_mask |= 4;
    if (!vgetq_lane_u64(bad1, 1)) valid_mask |= 8;

    return valid_mask;
}

// Dual-batch variant for ARM NEON: processes 8 triangles with 4x float64x2_t
// Use when processing large batches for better throughput
[[gnu::always_inline, gnu::hot]]
static inline int simd_tri_simulate_8x(
    double start_qty,
    double start_qty_recip,
    const double *fees,     // [8]
    const double *prices1,  // [8]
    const double *prices2,  // [8]
    const double *prices3,  // [8]
    double *out_fin,        // [8]
    double *out_edge,       // [8]
    double *out_pnl)        // [8]
{
    // Process as 2 calls to 4x variant (NEON already has good ILP with 2 vectors)
    int valid_lo = simd_tri_simulate_4x(start_qty, start_qty_recip,
                                         fees, prices1, prices2, prices3,
                                         out_fin, out_edge, out_pnl);
    int valid_hi = simd_tri_simulate_4x(start_qty, start_qty_recip,
                                         fees + 4, prices1 + 4, prices2 + 4, prices3 + 4,
                                         out_fin + 4, out_edge + 4, out_pnl + 4);
    return (valid_hi << 4) | valid_lo;
}

#elif SIMD_AVAILABLE && (defined(__x86_64__) || defined(_M_X64))

// x86 AVX2 SIMD-optimized triangle simulation
// Processes 4 triangles using AVX2 (4 doubles per vector)
// fees: per-lane fee multipliers (pre-computed: fee1*fee2*fee3 for each triangle)
//
// Optimization notes:
// - Uses aligned loads when arrays are 32-byte aligned (caller uses alignas(32))
// - Pre-broadcast start_qty/recip to avoid repeated set1 in caller loops
// - Validation uses branchless bitmask extraction
[[gnu::always_inline, gnu::hot]]
static inline int simd_tri_simulate_4x(
    double start_qty,
    double start_qty_recip,
    const double *__restrict fees,     // per-lane fee multipliers [4]
    const double *__restrict prices1,
    const double *__restrict prices2,
    const double *__restrict prices3,
    double *__restrict out_fin,
    double *__restrict out_edge,
    double *__restrict out_pnl)
{
    // Broadcast scalars (hoisted by compiler when called in loop)
    __m256d v_start = _mm256_set1_pd(start_qty);
    __m256d v_start_recip = _mm256_set1_pd(start_qty_recip);

    // Use aligned loads - caller arrays have alignas(32)
    __m256d v_fee = _mm256_load_pd(fees);
    __m256d v_p1 = _mm256_load_pd(prices1);
    __m256d v_p2 = _mm256_load_pd(prices2);
    __m256d v_p3 = _mm256_load_pd(prices3);

    // Triangle simulation: start * p1 * p2 * p3 * fee
    __m256d v_qty_mid = _mm256_mul_pd(v_start, v_p1);
    __m256d v_qty_end = _mm256_mul_pd(v_qty_mid, v_p2);
    __m256d v_final_gross = _mm256_mul_pd(v_qty_end, v_p3);
    __m256d v_final = _mm256_mul_pd(v_final_gross, v_fee);
    __m256d v_pnl = _mm256_sub_pd(v_final, v_start);
    __m256d v_edge = _mm256_mul_pd(v_pnl, v_start_recip);

    // Aligned stores
    _mm256_store_pd(out_fin, v_final);
    _mm256_store_pd(out_edge, v_edge);
    _mm256_store_pd(out_pnl, v_pnl);

    // Branchless isfinite check: reject NaN and Infinity
    // Inf/NaN have all exponent bits set (0x7FF in bits 52-62)
    __m256i exp_mask = _mm256_set1_epi64x(0x7FF0000000000000LL);

    __m256i fin_bits = _mm256_castpd_si256(v_final);
    __m256i fin_exp = _mm256_and_si256(fin_bits, exp_mask);
    __m256i fin_bad = _mm256_cmpeq_epi64(fin_exp, exp_mask);

    __m256i pnl_bits = _mm256_castpd_si256(v_pnl);
    __m256i pnl_exp = _mm256_and_si256(pnl_bits, exp_mask);
    __m256i pnl_bad = _mm256_cmpeq_epi64(pnl_exp, exp_mask);

    __m256i any_bad = _mm256_or_si256(fin_bad, pnl_bad);
    int bad_mask = _mm256_movemask_pd(_mm256_castsi256_pd(any_bad));

    return (~bad_mask) & 0xF;
}

// Dual-vector variant for ILP: processes 8 triangles with 2 independent pipelines
// Use when processing large batches for better throughput (hides FP latency)
[[gnu::always_inline, gnu::hot]]
static inline int simd_tri_simulate_8x(
    double start_qty,
    double start_qty_recip,
    const double *__restrict fees,     // [8]
    const double *__restrict prices1,  // [8]
    const double *__restrict prices2,  // [8]
    const double *__restrict prices3,  // [8]
    double *__restrict out_fin,        // [8]
    double *__restrict out_edge,       // [8]
    double *__restrict out_pnl)        // [8]
{
    __m256d v_start = _mm256_set1_pd(start_qty);
    __m256d v_start_recip = _mm256_set1_pd(start_qty_recip);

    // Load all 8 lanes as 2 vectors (ILP: independent pipelines)
    __m256d v_fee_a = _mm256_load_pd(fees);
    __m256d v_fee_b = _mm256_load_pd(fees + 4);
    __m256d v_p1_a = _mm256_load_pd(prices1);
    __m256d v_p1_b = _mm256_load_pd(prices1 + 4);
    __m256d v_p2_a = _mm256_load_pd(prices2);
    __m256d v_p2_b = _mm256_load_pd(prices2 + 4);
    __m256d v_p3_a = _mm256_load_pd(prices3);
    __m256d v_p3_b = _mm256_load_pd(prices3 + 4);

    // Interleave A and B operations for ILP (hide multiply latency)
    __m256d v_qty_mid_a = _mm256_mul_pd(v_start, v_p1_a);
    __m256d v_qty_mid_b = _mm256_mul_pd(v_start, v_p1_b);
    __m256d v_qty_end_a = _mm256_mul_pd(v_qty_mid_a, v_p2_a);
    __m256d v_qty_end_b = _mm256_mul_pd(v_qty_mid_b, v_p2_b);
    __m256d v_final_gross_a = _mm256_mul_pd(v_qty_end_a, v_p3_a);
    __m256d v_final_gross_b = _mm256_mul_pd(v_qty_end_b, v_p3_b);
    __m256d v_final_a = _mm256_mul_pd(v_final_gross_a, v_fee_a);
    __m256d v_final_b = _mm256_mul_pd(v_final_gross_b, v_fee_b);
    __m256d v_pnl_a = _mm256_sub_pd(v_final_a, v_start);
    __m256d v_pnl_b = _mm256_sub_pd(v_final_b, v_start);
    __m256d v_edge_a = _mm256_mul_pd(v_pnl_a, v_start_recip);
    __m256d v_edge_b = _mm256_mul_pd(v_pnl_b, v_start_recip);

    // Store all results
    _mm256_store_pd(out_fin, v_final_a);
    _mm256_store_pd(out_fin + 4, v_final_b);
    _mm256_store_pd(out_edge, v_edge_a);
    _mm256_store_pd(out_edge + 4, v_edge_b);
    _mm256_store_pd(out_pnl, v_pnl_a);
    _mm256_store_pd(out_pnl + 4, v_pnl_b);

    // Validation for all 8 lanes
    __m256i exp_mask = _mm256_set1_epi64x(0x7FF0000000000000LL);

    __m256i fin_a_bits = _mm256_castpd_si256(v_final_a);
    __m256i fin_b_bits = _mm256_castpd_si256(v_final_b);
    __m256i pnl_a_bits = _mm256_castpd_si256(v_pnl_a);
    __m256i pnl_b_bits = _mm256_castpd_si256(v_pnl_b);

    __m256i fin_a_bad = _mm256_cmpeq_epi64(_mm256_and_si256(fin_a_bits, exp_mask), exp_mask);
    __m256i fin_b_bad = _mm256_cmpeq_epi64(_mm256_and_si256(fin_b_bits, exp_mask), exp_mask);
    __m256i pnl_a_bad = _mm256_cmpeq_epi64(_mm256_and_si256(pnl_a_bits, exp_mask), exp_mask);
    __m256i pnl_b_bad = _mm256_cmpeq_epi64(_mm256_and_si256(pnl_b_bits, exp_mask), exp_mask);

    __m256i any_bad_a = _mm256_or_si256(fin_a_bad, pnl_a_bad);
    __m256i any_bad_b = _mm256_or_si256(fin_b_bad, pnl_b_bad);

    int bad_mask_a = _mm256_movemask_pd(_mm256_castsi256_pd(any_bad_a));
    int bad_mask_b = _mm256_movemask_pd(_mm256_castsi256_pd(any_bad_b));

    return ((~bad_mask_b) << 4 | (~bad_mask_a)) & 0xFF;
}

#else

// Scalar fallback for platforms without SIMD
// fees: per-lane fee multipliers (pre-computed: fee1*fee2*fee3 for each triangle)
[[gnu::always_inline]]
static inline int simd_tri_simulate_4x(
    double start_qty,
    double start_qty_recip,
    const double *fees,     // per-lane fee multipliers [4]
    const double *prices1,
    const double *prices2,
    const double *prices3,
    double *out_fin,
    double *out_edge,
    double *out_pnl)
{
    int valid_mask = 0;
    for (int i = 0; i < 4; ++i) {
        double qty_mid = start_qty * prices1[i];
        double qty_end = qty_mid * prices2[i];
        double fin_gross = qty_end * prices3[i];
        double fin = fin_gross * fees[i];
        double pnl = fin - start_qty;
        double edge = pnl * start_qty_recip;

        out_fin[i] = fin;
        out_edge[i] = edge;
        out_pnl[i] = pnl;

        if (std::isfinite(pnl) && std::isfinite(fin))
            valid_mask |= (1 << i);
    }
    return valid_mask;
}

// Scalar 8x variant
[[gnu::always_inline]]
static inline int simd_tri_simulate_8x(
    double start_qty,
    double start_qty_recip,
    const double *fees,
    const double *prices1,
    const double *prices2,
    const double *prices3,
    double *out_fin,
    double *out_edge,
    double *out_pnl)
{
    int valid_lo = simd_tri_simulate_4x(start_qty, start_qty_recip,
                                         fees, prices1, prices2, prices3,
                                         out_fin, out_edge, out_pnl);
    int valid_hi = simd_tri_simulate_4x(start_qty, start_qty_recip,
                                         fees + 4, prices1 + 4, prices2 + 4, prices3 + 4,
                                         out_fin + 4, out_edge + 4, out_pnl + 4);
    return (valid_hi << 4) | valid_lo;
}

#endif

#ifdef __cplusplus
}
#endif
