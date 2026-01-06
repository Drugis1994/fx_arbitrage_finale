#pragma once

// Fast reciprocal functions for HFT - eliminates fdiv (15-20 cycles -> 6-8 cycles)
// Error: < 1 ULP (sufficient for price calculations)

#include <cstdint>
#include <cstring>
#include "config/params.h"

// =============================================================================
// FAST FINITE CHECKS - Work correctly even with -ffast-math!
// =============================================================================
// These use bit-level checks that bypass compiler's -ffinite-math-only assumption.
// std::isfinite/isnan are BROKEN with -ffast-math (always return true/false).
// Cost: ~2-3 cycles (same as working std::isfinite)

[[gnu::hot, gnu::always_inline, gnu::const]]
static inline bool fast_isfinite(double x) {
    uint64_t bits;
    std::memcpy(&bits, &x, sizeof(bits));  // Optimizes to single mov
    // Finite if exponent (bits 52-62) != 0x7FF (all ones)
    return ((bits >> 52) & 0x7FF) != 0x7FF;
}

[[gnu::hot, gnu::always_inline, gnu::const]]
static inline bool fast_isnan(double x) {
    uint64_t bits;
    std::memcpy(&bits, &x, sizeof(bits));
    // NaN if exponent == 0x7FF AND mantissa != 0
    uint64_t exp = (bits >> 52) & 0x7FF;
    uint64_t mantissa = bits & 0xFFFFFFFFFFFFFULL;
    return exp == 0x7FF && mantissa != 0;
}

[[gnu::hot, gnu::always_inline, gnu::const]]
static inline bool fast_isinf(double x) {
    uint64_t bits;
    std::memcpy(&bits, &x, sizeof(bits));
    // Inf if exponent == 0x7FF AND mantissa == 0
    uint64_t exp = (bits >> 52) & 0x7FF;
    uint64_t mantissa = bits & 0xFFFFFFFFFFFFFULL;
    return exp == 0x7FF && mantissa == 0;
}

// =============================================================================
// PLATFORM-SPECIFIC SIMD
// =============================================================================

#if defined(__aarch64__) || defined(__ARM_NEON)
#include <arm_neon.h>

// Fast reciprocal for single double - Newton-Raphson refinement
// Uses frecpe (estimate) + frecps (step) for ~1 ULP accuracy
// Latency: ~6-8 cycles vs 15-20 for fdiv
[[gnu::hot, gnu::always_inline]]
static inline double fast_recip(double x) {
    float64x1_t v = vdup_n_f64(x);
    float64x1_t est = vrecpe_f64(v);           // Initial estimate (~8-bit accuracy)
    est = vmul_f64(est, vrecps_f64(v, est));   // Newton-Raphson step 1 (~16-bit)
    est = vmul_f64(est, vrecps_f64(v, est));   // Newton-Raphson step 2 (~32-bit)
    est = vmul_f64(est, vrecps_f64(v, est));   // Newton-Raphson step 3 (~full double)
    return vget_lane_f64(est, 0);
}

// Batch reciprocal for 4 doubles (optimal for tick batching)
[[gnu::hot, gnu::always_inline]]
static inline void fast_recip_4x(const double *in, double *out) {
    float64x2_t v0 = vld1q_f64(&in[0]);
    float64x2_t v1 = vld1q_f64(&in[2]);

    float64x2_t est0 = vrecpeq_f64(v0);
    float64x2_t est1 = vrecpeq_f64(v1);

    est0 = vmulq_f64(est0, vrecpsq_f64(v0, est0));
    est1 = vmulq_f64(est1, vrecpsq_f64(v1, est1));

    est0 = vmulq_f64(est0, vrecpsq_f64(v0, est0));
    est1 = vmulq_f64(est1, vrecpsq_f64(v1, est1));

    est0 = vmulq_f64(est0, vrecpsq_f64(v0, est0));
    est1 = vmulq_f64(est1, vrecpsq_f64(v1, est1));

    vst1q_f64(&out[0], est0);
    vst1q_f64(&out[2], est1);
}

// SIMD isfinite check - returns bitmask of valid elements (no branches!)
[[gnu::hot, gnu::always_inline]]
static inline int simd_isfinite_4x(const double *vals) {
    // Check for NaN/Inf by comparing exponent bits
    // Inf/NaN have all exponent bits set (0x7FF)
    uint64x2_t v0 = vreinterpretq_u64_f64(vld1q_f64(&vals[0]));
    uint64x2_t v1 = vreinterpretq_u64_f64(vld1q_f64(&vals[2]));

    // Mask to extract exponent: 0x7FF0000000000000
    uint64x2_t exp_mask = vdupq_n_u64(0x7FF0000000000000ULL);

    // Extract exponents
    uint64x2_t exp0 = vandq_u64(v0, exp_mask);
    uint64x2_t exp1 = vandq_u64(v1, exp_mask);

    // Compare with infinity exponent (returns all 1s if INF/NAN = BAD)
    uint64x2_t is_bad0 = vceqq_u64(exp0, exp_mask);
    uint64x2_t is_bad1 = vceqq_u64(exp1, exp_mask);

    // Extract to bitmask - valid if NOT bad (invert logic in extraction)
    int mask = 0;
    if (!vgetq_lane_u64(is_bad0, 0)) mask |= 1;
    if (!vgetq_lane_u64(is_bad0, 1)) mask |= 2;
    if (!vgetq_lane_u64(is_bad1, 0)) mask |= 4;
    if (!vgetq_lane_u64(is_bad1, 1)) mask |= 8;

    return mask;
}

#elif defined(__x86_64__) || defined(_M_X64)
#include <immintrin.h>

// x86: Use hardware rcpsd + Newton-Raphson (or just fdiv since it's fast on modern Intel)
[[gnu::hot, gnu::always_inline]]
static inline double fast_recip(double x) {
    // On modern x86 (Skylake+), fdiv is actually quite fast (~4-6 cycles)
    // But we can use rcpss for float then extend
    return 1.0 / x;  // Let compiler optimize
}

[[gnu::hot, gnu::always_inline]]
static inline void fast_recip_4x(const double *in, double *out) {
    __m256d v = _mm256_loadu_pd(in);
    __m256d one = _mm256_set1_pd(1.0);
    __m256d result = _mm256_div_pd(one, v);
    _mm256_storeu_pd(out, result);
}

[[gnu::hot, gnu::always_inline]]
static inline int simd_isfinite_4x(const double *vals) {
    __m256d v = _mm256_loadu_pd(vals);
    // Check for NaN/Inf by comparing exponent bits (same approach as NEON)
    // Inf/NaN have all exponent bits set (0x7FF in bits 52-62)
    __m256i v_bits = _mm256_castpd_si256(v);
    __m256i exp_mask = _mm256_set1_epi64x(0x7FF0000000000000LL);
    __m256i exp_bits = _mm256_and_si256(v_bits, exp_mask);
    // Value is finite if exponent != 0x7FF (all 1s)
    __m256i is_inf_nan = _mm256_cmpeq_epi64(exp_bits, exp_mask);
    // Invert: we want 1 for finite, 0 for inf/nan
    // movemask returns 1 for lanes where comparison is true (inf/nan)
    int bad_mask = _mm256_movemask_pd(_mm256_castsi256_pd(is_inf_nan));
    return (~bad_mask) & 0xF;  // Invert and mask to 4 bits
}

#else

// Scalar fallback
[[gnu::hot, gnu::always_inline]]
static inline double fast_recip(double x) { return 1.0 / x; }

[[gnu::hot, gnu::always_inline]]
static inline void fast_recip_4x(const double *in, double *out) {
    for (int i = 0; i < 4; ++i) out[i] = 1.0 / in[i];
}

[[gnu::hot, gnu::always_inline]]
static inline int simd_isfinite_4x(const double *vals) {
    int mask = 0;
    for (int i = 0; i < 4; ++i) {
        if (fast_isfinite(vals[i])) mask |= (1 << i);
    }
    return mask;
}

#endif

// =============================================================================
// SAFE RECIPROCAL - Returns 0.0 for invalid inputs (prevents Inf/NaN propagation)
// Use this when input validity is uncertain (e.g., from external data)
// =============================================================================

// Safe reciprocal: returns 0.0 if x is 0, NaN, Inf, or negative
// Use in tick ingestion where external data may be invalid
[[gnu::hot, gnu::always_inline]]
static inline double safe_recip(double x) {
    // Fast path: valid positive number
    if (x > 0.0 && fast_isfinite(x)) [[likely]] {
        return fast_recip(x);
    }
    return 0.0;  // Invalid input -> 0.0 (will fail p > 0.0 checks downstream)
}

// Check if price is valid for trading (positive, finite, reasonable)
[[gnu::hot, gnu::always_inline]]
static inline bool is_valid_price(double p) {
    return p > 0.0 && fast_isfinite(p) && p < params::risk::MAX_VALID_PRICE;
}

// Check if all 4 prices are valid (used in SIMD path)
[[gnu::hot, gnu::always_inline]]
static inline bool all_prices_valid_4x(const double* p) {
    return simd_isfinite_4x(p) == 0xF &&  // All finite
           p[0] > 0.0 && p[1] > 0.0 && p[2] > 0.0 && p[3] > 0.0;
}

// =============================================================================
// BRANCH-FREE MIN/MAX AND SATURATED ARITHMETIC
// =============================================================================

// Branchless saturated subtraction: returns (a - b) if a >= b, else 0
// Avoids mispredicted branches in hot paths (timestamps always increase)
[[gnu::hot, gnu::always_inline]]
static inline uint64_t sat_sub_u64(uint64_t a, uint64_t b) {
    // If a >= b: mask = 0xFFFFFFFFFFFFFFFF, result = a - b
    // If a <  b: mask = 0, result = 0
    uint64_t diff = a - b;
    uint64_t mask = 0ULL - static_cast<uint64_t>(a >= b);  // all 1s if a >= b, else 0
    return diff & mask;
}

// Branchless min of 3 uint64_t values
[[gnu::hot, gnu::always_inline]]
static inline uint64_t min3_u64(uint64_t a, uint64_t b, uint64_t c) {
    uint64_t ab = (a < b) ? a : b;  // Compiler uses CSEL on ARM
    return (ab < c) ? ab : c;
}
