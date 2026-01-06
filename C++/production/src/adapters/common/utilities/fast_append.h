#pragma once
// ============================================================================
// Fast String Append Utilities for HFT Order Building
// ============================================================================
// Replaces snprintf with direct memory operations for JSON/query string building.
// Performance: ~5ns per append vs ~50-100ns for snprintf
//
// Usage:
//   char buf[512];
//   char* p = buf;
//   p = fast_append::literal(p, R"({"symbol":")");
//   p = fast_append::str(p, symbol);
//   p = fast_append::literal(p, R"(","qty":")");
//   p = fast_append::qty(p, quantity, 8);
//   p = fast_append::literal(p, R"("})");
//   size_t len = p - buf;
//
// Created: 2024-12-31

#include <cstdint>
#include <cstddef>
#include <cstring>
#include <string_view>
#include "utilities/fast_u64.h"

namespace fast_append {

// =============================================================================
// Core Append Functions
// =============================================================================

// Append compile-time literal string
// Uses __builtin_strlen for compile-time length calculation
[[gnu::always_inline]]
inline char* literal(char* p, const char* lit) noexcept {
    const size_t len = __builtin_strlen(lit);
    __builtin_memcpy(p, lit, len);
    return p + len;
}

// Append string_view
[[gnu::always_inline]]
inline char* sv(char* p, std::string_view s) noexcept {
    __builtin_memcpy(p, s.data(), s.size());
    return p + s.size();
}

// Append C string (null-terminated)
[[gnu::always_inline]]
inline char* str(char* p, const char* s) noexcept {
    const size_t len = __builtin_strlen(s);
    __builtin_memcpy(p, s, len);
    return p + len;
}

// Append single character
[[gnu::always_inline]]
inline char* ch(char* p, char c) noexcept {
    *p = c;
    return p + 1;
}

// Append N characters of the same value
[[gnu::always_inline]]
inline char* chars(char* p, char c, size_t n) noexcept {
    __builtin_memset(p, c, n);
    return p + n;
}

// =============================================================================
// Number Append Functions (using fast_u64.h)
// =============================================================================

// Append uint64_t (no quotes)
[[gnu::always_inline]]
inline char* u64(char* p, uint64_t value) noexcept {
    return p + fast_fmt::u64_to_str(value, p);
}

// Append int64_t (no quotes)
[[gnu::always_inline]]
inline char* i64(char* p, int64_t value) noexcept {
    if (value < 0) {
        *p++ = '-';
        value = -value;
    }
    return p + fast_fmt::u64_to_str(static_cast<uint64_t>(value), p);
}

// Append quantity with precision (strips trailing zeros)
[[gnu::always_inline]]
inline char* qty(char* p, double value, int precision) noexcept {
    return p + fast_fmt::qty_to_str(value, precision, p);
}

// Append quantity with fixed precision (keeps trailing zeros)
[[gnu::always_inline]]
inline char* qty_fixed(char* p, double value, int precision) noexcept {
    return p + fast_fmt::qty_to_str_fixed(value, precision, p);
}

// =============================================================================
// JSON Value Append Functions
// =============================================================================

// Append JSON string value: "key":"value"
[[gnu::always_inline]]
inline char* json_str(char* p, const char* key, std::string_view value) noexcept {
    p = ch(p, '"');
    p = str(p, key);
    p = literal(p, "\":\"");
    p = sv(p, value);
    p = ch(p, '"');
    return p;
}

// Append JSON number value: "key":123
[[gnu::always_inline]]
inline char* json_u64(char* p, const char* key, uint64_t value) noexcept {
    p = ch(p, '"');
    p = str(p, key);
    p = literal(p, "\":");
    p = u64(p, value);
    return p;
}

// Append JSON quantity value: "key":"1.23456789"
[[gnu::always_inline]]
inline char* json_qty(char* p, const char* key, double value, int precision) noexcept {
    p = ch(p, '"');
    p = str(p, key);
    p = literal(p, "\":\"");
    p = qty(p, value, precision);
    p = ch(p, '"');
    return p;
}

// Append JSON comma separator
[[gnu::always_inline]]
inline char* json_comma(char* p) noexcept {
    *p = ',';
    return p + 1;
}

// =============================================================================
// URL Query String Append Functions
// =============================================================================

// Append URL param: key=value
[[gnu::always_inline]]
inline char* param_str(char* p, const char* key, std::string_view value) noexcept {
    p = str(p, key);
    p = ch(p, '=');
    p = sv(p, value);
    return p;
}

// Append URL param: key=123
[[gnu::always_inline]]
inline char* param_u64(char* p, const char* key, uint64_t value) noexcept {
    p = str(p, key);
    p = ch(p, '=');
    p = u64(p, value);
    return p;
}

// Append URL param: key=1.23456789
[[gnu::always_inline]]
inline char* param_qty(char* p, const char* key, double value, int precision) noexcept {
    p = str(p, key);
    p = ch(p, '=');
    p = qty(p, value, precision);
    return p;
}

// Append URL param separator
[[gnu::always_inline]]
inline char* param_sep(char* p) noexcept {
    *p = '&';
    return p + 1;
}

// =============================================================================
// Null Termination (call at end if needed)
// =============================================================================

[[gnu::always_inline]]
inline size_t terminate(char* start, char* end) noexcept {
    *end = '\0';
    return static_cast<size_t>(end - start);
}

} // namespace fast_append
