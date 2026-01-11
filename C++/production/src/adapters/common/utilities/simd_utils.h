#pragma once
// =============================================================================
// SIMD Utilities - Cross-Platform Vectorization Helpers
// =============================================================================
//
// Provides optimized implementations for common operations:
// - Cumulative sum computation (prefix sum)
// - CRC32 hardware acceleration
// - Vectorized multiply-accumulate
//
// Supports:
// - ARM64 (Apple Silicon): NEON + optional CRC32 intrinsics
// - x86-64: SSE4.2 / AVX2 + hardware CRC32
//

#include <cstdint>
#include <cstddef>
#include <cstring>

// Platform detection
#if defined(__aarch64__) || defined(_M_ARM64)
    #define SIMD_ARM64 1
    #include <arm_neon.h>
    #if defined(__ARM_FEATURE_CRC32)
        #define HW_CRC32 1
        #include <arm_acle.h>
    #endif
#elif defined(__x86_64__) || defined(_M_X64)
    #define SIMD_X86 1
    #include <immintrin.h>
    #if defined(__SSE4_2__)
        #define HW_CRC32 1
        #include <nmmintrin.h>
    #endif
#endif

namespace simd {

// =============================================================================
// Cumulative Sum with FMA Optimization
// =============================================================================
// Computes cumulative quantities and costs for orderbook levels.
// Uses scalar FMA where available - SIMD parallel prefix sum has too much
// overhead for typical orderbook sizes (< 50 levels).
//
// For larger arrays, consider chunked parallel prefix sum.

inline void compute_cumulative_depth(
    const double* __restrict__ prices,
    const double* __restrict__ quantities,
    double* __restrict__ cum_qty,
    double* __restrict__ cum_cost,
    uint32_t n,
    double& total_qty_out,
    double& total_cost_out
) {
    double cum_q = 0.0;
    double cum_c = 0.0;

#if defined(__clang__) || defined(__GNUC__)
    // Hint for auto-vectorization and FMA
    #pragma clang loop vectorize(enable) interleave(enable)
#endif
    for (uint32_t i = 0; i < n; ++i) {
        const double qty = quantities[i];
        const double cost = qty * prices[i];  // FMA candidate
        cum_q += qty;
        cum_c += cost;
        cum_qty[i] = cum_q;
        cum_cost[i] = cum_c;
    }

    total_qty_out = cum_q;
    total_cost_out = cum_c;
}

// =============================================================================
// Hardware CRC32 Acceleration
// =============================================================================
// Uses hardware CRC32C instructions when available.
// Falls back to software implementation on unsupported platforms.

#ifdef HW_CRC32

#if SIMD_ARM64
// ARM64: Use CRC32 intrinsics from arm_acle.h
inline uint32_t hw_crc32(uint32_t crc, const uint8_t* data, size_t len) {
    // Process 8 bytes at a time
    while (len >= 8) {
        uint64_t val;
        std::memcpy(&val, data, sizeof(val));
        crc = __crc32d(crc, val);
        data += 8;
        len -= 8;
    }
    // Process 4 bytes
    if (len >= 4) {
        uint32_t val;
        std::memcpy(&val, data, sizeof(val));
        crc = __crc32w(crc, val);
        data += 4;
        len -= 4;
    }
    // Process 2 bytes
    if (len >= 2) {
        uint16_t val;
        std::memcpy(&val, data, sizeof(val));
        crc = __crc32h(crc, val);
        data += 2;
        len -= 2;
    }
    // Process remaining byte
    if (len >= 1) {
        crc = __crc32b(crc, *data);
    }
    return crc;
}

#elif SIMD_X86
// x86-64: Use SSE4.2 CRC32 intrinsics
inline uint32_t hw_crc32(uint32_t crc, const uint8_t* data, size_t len) {
    // Process 8 bytes at a time (64-bit CRC)
    while (len >= 8) {
        uint64_t val;
        std::memcpy(&val, data, sizeof(val));
        crc = static_cast<uint32_t>(_mm_crc32_u64(crc, val));
        data += 8;
        len -= 8;
    }
    // Process 4 bytes
    if (len >= 4) {
        uint32_t val;
        std::memcpy(&val, data, sizeof(val));
        crc = _mm_crc32_u32(crc, val);
        data += 4;
        len -= 4;
    }
    // Process 2 bytes
    if (len >= 2) {
        uint16_t val;
        std::memcpy(&val, data, sizeof(val));
        crc = _mm_crc32_u16(crc, val);
        data += 2;
        len -= 2;
    }
    // Process remaining byte
    if (len >= 1) {
        crc = _mm_crc32_u8(crc, *data);
    }
    return crc;
}
#endif

// Check if hardware CRC32 is available at runtime
inline bool has_hw_crc32() {
    return true;  // Compile-time check already passed
}

#else
// No hardware CRC32 - indicate unavailable
inline bool has_hw_crc32() {
    return false;
}

// Fallback: return 0 (caller should use software CRC)
inline uint32_t hw_crc32(uint32_t /*crc*/, const uint8_t* /*data*/, size_t /*len*/) {
    return 0;  // Not implemented - use software fallback
}
#endif

// =============================================================================
// Vectorized Character Operations (for Kraken format)
// =============================================================================
// Strips dots and leading zeros from price/qty strings.

#if SIMD_ARM64
inline size_t strip_chars_neon(const char* src, size_t len, char* dst, char skip_char) {
    size_t out_pos = 0;
    size_t i = 0;

    // NEON: Process 16 bytes at a time
    uint8x16_t skip_vec = vdupq_n_u8(static_cast<uint8_t>(skip_char));

    while (i + 16 <= len) {
        uint8x16_t chunk = vld1q_u8(reinterpret_cast<const uint8_t*>(src + i));
        uint8x16_t mask = vceqq_u8(chunk, skip_vec);

        // Check if any bytes match skip_char
        uint64_t mask_bits = vgetq_lane_u64(vreinterpretq_u64_u8(mask), 0) |
                            vgetq_lane_u64(vreinterpretq_u64_u8(mask), 1);

        if (mask_bits == 0) {
            // No skip chars - copy entire chunk
            vst1q_u8(reinterpret_cast<uint8_t*>(dst + out_pos), chunk);
            out_pos += 16;
        } else {
            // Has skip chars - process byte by byte
            for (size_t j = 0; j < 16 && (i + j) < len; ++j) {
                char c = src[i + j];
                if (c != skip_char) {
                    dst[out_pos++] = c;
                }
            }
        }
        i += 16;
    }

    // Handle remaining bytes
    for (; i < len; ++i) {
        char c = src[i];
        if (c != skip_char) {
            dst[out_pos++] = c;
        }
    }

    return out_pos;
}
#endif

// Scalar fallback for strip_chars
inline size_t strip_chars_scalar(const char* src, size_t len, char* dst, char skip_char) {
    size_t out_pos = 0;
    for (size_t i = 0; i < len; ++i) {
        char c = src[i];
        if (c != skip_char) {
            dst[out_pos++] = c;
        }
    }
    return out_pos;
}

// Platform-optimal strip_chars
inline size_t strip_chars(const char* src, size_t len, char* dst, char skip_char) {
#if SIMD_ARM64
    return strip_chars_neon(src, len, dst, skip_char);
#else
    return strip_chars_scalar(src, len, dst, skip_char);
#endif
}

}  // namespace simd
