#pragma once
// ============================================================================
// Ultra-fast uint64_t and double-to-string conversion for HFT order building
// ============================================================================
// Performance: ~5-10ns vs ~50-80ns for snprintf
// Technique: Divide-and-conquer with 2-digit lookup table
//
// Usage:
//   char buf[20];
//   int len = fast_fmt::u64_to_str(1234567890, buf);  // len = 10
//   buf[len] = '\0';  // Optional null termination

#include <cstdint>
#include <cstring>
#include "core/config/params.h"

namespace fast_fmt {

namespace detail {

// Pre-computed 2-digit pairs: "00", "01", ..., "99"
// Cache-line aligned for optimal access on Apple Silicon (128-byte lines)
alignas(params::tuning::CACHE_LINE) inline constexpr char DIGIT_PAIRS[200] = {
    '0','0','0','1','0','2','0','3','0','4','0','5','0','6','0','7','0','8','0','9',
    '1','0','1','1','1','2','1','3','1','4','1','5','1','6','1','7','1','8','1','9',
    '2','0','2','1','2','2','2','3','2','4','2','5','2','6','2','7','2','8','2','9',
    '3','0','3','1','3','2','3','3','3','4','3','5','3','6','3','7','3','8','3','9',
    '4','0','4','1','4','2','4','3','4','4','4','5','4','6','4','7','4','8','4','9',
    '5','0','5','1','5','2','5','3','5','4','5','5','5','6','5','7','5','8','5','9',
    '6','0','6','1','6','2','6','3','6','4','6','5','6','6','6','7','6','8','6','9',
    '7','0','7','1','7','2','7','3','7','4','7','5','7','6','7','7','7','8','7','9',
    '8','0','8','1','8','2','8','3','8','4','8','5','8','6','8','7','8','8','8','9',
    '9','0','9','1','9','2','9','3','9','4','9','5','9','6','9','7','9','8','9','9'
};

// Multipliers for fixed-point quantity formatting
alignas(params::tuning::CACHE_LINE) inline constexpr uint64_t MULTIPLIERS[9] = {
    1ULL,           // precision 0
    10ULL,          // precision 1
    100ULL,         // precision 2
    1000ULL,        // precision 3
    10000ULL,       // precision 4
    100000ULL,      // precision 5
    1000000ULL,     // precision 6
    10000000ULL,    // precision 7
    100000000ULL    // precision 8
};

} // namespace detail

// =============================================================================
// Write uint64_t to buffer, return number of chars written
// Buffer must have at least 20 bytes capacity (max u64 = 20 digits)
// Does NOT null-terminate
// =============================================================================
[[gnu::always_inline, nodiscard]]
inline int u64_to_str(uint64_t value, char* buf) noexcept {
    // Handle 0 specially (common case for some fields)
    if (value == 0) [[unlikely]] {
        buf[0] = '0';
        return 1;
    }

    // Work backwards from a temporary buffer
    // This avoids computing the length first and allows efficient 2-digit output
    char temp[20];
    char* p = temp + 20;

    // Process 2 digits at a time for most of the number
    // This halves the number of divisions and provides better ILP
    while (value >= 100) {
        const uint64_t q = value / 100;
        const uint32_t r = static_cast<uint32_t>(value % 100);
        value = q;
        p -= 2;
        // Copy 2 bytes at once (usually optimized to single 16-bit load)
        std::memcpy(p, &detail::DIGIT_PAIRS[r * 2], 2);
    }

    // Handle last 1-2 digits
    if (value >= 10) {
        p -= 2;
        std::memcpy(p, &detail::DIGIT_PAIRS[value * 2], 2);
    } else {
        --p;
        *p = static_cast<char>('0' + value);
    }

    // Copy to output buffer
    const int len = static_cast<int>(temp + 20 - p);
    std::memcpy(buf, p, static_cast<size_t>(len));
    return len;
}

// =============================================================================
// Write double quantity with fixed precision
// Optimized for typical trading quantities (0.00000001 to 99999999.99999999)
// precision: decimal places (0-8, clamped)
// Buffer must have at least 32 bytes capacity
// Does NOT null-terminate
// =============================================================================
[[gnu::always_inline, nodiscard]]
inline int qty_to_str(double value, int precision, char* buf) noexcept {
    // Clamp precision to valid range
    if (precision < 0) precision = 0;
    if (precision > params::buffers::MAX_DECIMAL_PLACES) precision = params::buffers::MAX_DECIMAL_PLACES;

    // Handle negative (shouldn't happen for quantities, but be safe)
    char* p = buf;
    if (value < 0.0) [[unlikely]] {
        *p++ = '-';
        value = -value;
    }

    // Scale to integer representation
    // e.g., precision=8: 1.23456789 * 100000000 = 123456789
    const uint64_t mult = detail::MULTIPLIERS[precision];

    // Round to nearest (add 0.5 before truncation)
    const uint64_t scaled = static_cast<uint64_t>(value * static_cast<double>(mult) + 0.5);

    const uint64_t integer_part = scaled / mult;
    const uint64_t frac_part = scaled % mult;

    // Write integer part
    const int int_len = u64_to_str(integer_part, p);
    p += int_len;

    // If precision is 0 or no fractional part needed, we're done
    if (precision == 0) {
        return static_cast<int>(p - buf);
    }

    // Always write decimal point if precision > 0
    *p++ = '.';

    // We need to write 'precision' fractional digits
    // First, handle leading zeros in the fractional part
    // e.g., frac_part=123 with precision=8 should be ".00000123"

    // Count digits in frac_part
    uint64_t temp = frac_part;
    int frac_digits = 0;
    if (temp == 0) {
        frac_digits = 1;  // "0" is 1 digit
    } else {
        while (temp > 0) {
            temp /= 10;
            frac_digits++;
        }
    }

    // Write leading zeros
    const int leading_zeros = precision - frac_digits;
    for (int i = 0; i < leading_zeros; ++i) {
        *p++ = '0';
    }

    // Write fractional digits (without trailing zeros for compactness)
    if (frac_part > 0) {
        // Find the significant fractional value (strip trailing zeros)
        uint64_t sig_frac = frac_part;
        while (sig_frac > 0 && (sig_frac % 10) == 0) {
            sig_frac /= 10;
        }

        // Write the significant digits
        const int sig_len = u64_to_str(sig_frac, p);
        p += sig_len;
    }

    return static_cast<int>(p - buf);
}

// =============================================================================
// Write double quantity with fixed precision, keeping trailing zeros
// Use when exchange requires exact decimal format (e.g., "1.00000000")
// =============================================================================
[[gnu::always_inline, nodiscard]]
inline int qty_to_str_fixed(double value, int precision, char* buf) noexcept {
    // Clamp precision
    if (precision < 0) precision = 0;
    if (precision > params::buffers::MAX_DECIMAL_PLACES) precision = params::buffers::MAX_DECIMAL_PLACES;

    char* p = buf;
    if (value < 0.0) [[unlikely]] {
        *p++ = '-';
        value = -value;
    }

    const uint64_t mult = detail::MULTIPLIERS[precision];
    const uint64_t scaled = static_cast<uint64_t>(value * static_cast<double>(mult) + 0.5);

    const uint64_t integer_part = scaled / mult;
    uint64_t frac_part = scaled % mult;

    // Write integer part
    const int int_len = u64_to_str(integer_part, p);
    p += int_len;

    if (precision == 0) {
        return static_cast<int>(p - buf);
    }

    *p++ = '.';

    // Write all precision digits, including trailing zeros
    // Work backwards and fill
    char frac_buf[9];
    for (int i = precision - 1; i >= 0; --i) {
        frac_buf[i] = static_cast<char>('0' + (frac_part % 10));
        frac_part /= 10;
    }
    std::memcpy(p, frac_buf, static_cast<size_t>(precision));
    p += precision;

    return static_cast<int>(p - buf);
}

} // namespace fast_fmt
