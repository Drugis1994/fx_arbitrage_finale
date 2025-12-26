#pragma once
// =============================================================================
// Fast JSON/Number Parsing for HFT Adapters (Optimized)
// =============================================================================
// Optimizations:
// 1. fast_float for number parsing (10x faster than stod)
// 2. simdjson ondemand for streaming JSON (zero-copy)
// 3. Branch hints for common paths
// 4. noexcept for optimizer hints
// 5. Pre-allocated thread-local parsers

#include <string>
#include <string_view>
#include <cstdint>
#include <cstring>
#include <charconv>
#include "utils/timer.h"

#if __has_include(<fast_float/fast_float.h>)
#include <fast_float/fast_float.h>
#define HAVE_FAST_FLOAT 1
#else
#define HAVE_FAST_FLOAT 0
#endif

#if __has_include(<simdjson.h>)
#include <simdjson.h>
#define HAVE_SIMDJSON 1
#else
#define HAVE_SIMDJSON 0
#endif

namespace fast_parse {

// =============================================================================
// Fast Number Parsing - Hot Path Optimized
// =============================================================================

/**
 * Parse double from string_view
 * Hot path: ~5ns with fast_float vs ~50ns with stod
 */
[[gnu::hot, gnu::always_inline]]
inline bool parse_double(std::string_view sv, double &out) noexcept {
    if (__builtin_expect(sv.empty(), 0)) return false;

#if HAVE_FAST_FLOAT
    auto result = fast_float::from_chars(sv.data(), sv.data() + sv.size(), out);
    return __builtin_expect(result.ec == std::errc{}, 1);
#else
    auto result = std::from_chars(sv.data(), sv.data() + sv.size(), out);
    return __builtin_expect(result.ec == std::errc{}, 1);
#endif
}

[[gnu::always_inline]]
inline bool parse_double(const char *str, double &out) noexcept {
    if (__builtin_expect(!str, 0)) return false;
    return parse_double(std::string_view(str), out);
}

[[gnu::always_inline]]
inline double parse_double_or(std::string_view sv, double default_val = 0.0) noexcept {
    double out;
    return parse_double(sv, out) ? out : default_val;
}

[[gnu::hot, gnu::always_inline]]
inline bool parse_int64(std::string_view sv, int64_t &out) noexcept {
    if (__builtin_expect(sv.empty(), 0)) return false;
    auto result = std::from_chars(sv.data(), sv.data() + sv.size(), out);
    return __builtin_expect(result.ec == std::errc{}, 1);
}

[[gnu::hot, gnu::always_inline]]
inline bool parse_uint64(std::string_view sv, uint64_t &out) noexcept {
    if (__builtin_expect(sv.empty(), 0)) return false;
    auto result = std::from_chars(sv.data(), sv.data() + sv.size(), out);
    return __builtin_expect(result.ec == std::errc{}, 1);
}

// =============================================================================
// Fast String Operations (avoid allocations)
// =============================================================================

/**
 * Copy string to fixed buffer with null termination
 * Returns number of chars copied (excluding null)
 */
inline size_t copy_to_buffer(std::string_view src, char *dst, size_t dst_size) {
    if (dst_size == 0) return 0;
    size_t copy_len = std::min(src.size(), dst_size - 1);
    std::memcpy(dst, src.data(), copy_len);
    dst[copy_len] = '\0';
    return copy_len;
}

/**
 * Compare string_view to C string (avoids std::string allocation)
 */
inline bool sv_equals(std::string_view sv, const char *str) {
    return sv == std::string_view(str);
}

// =============================================================================
// Timestamp Helpers (wrappers for unified timer API)
// =============================================================================

/** Get current monotonic time in nanoseconds (for ts_local) */
inline uint64_t now_ns() { return timer::mono_ns(); }

/** Get current wall clock time in milliseconds (for API timestamps) */
inline uint64_t now_ms() { return timer::wall_ms(); }

} // namespace fast_parse

// =============================================================================
// simdjson Wrapper (if available) - Optimized for HFT
// =============================================================================

#if HAVE_SIMDJSON

namespace fast_json {

using namespace simdjson;

// Default capacity for WebSocket messages (typical exchange message size)
inline constexpr size_t DEFAULT_CAPACITY = 64 * 1024;  // 64KB

/**
 * Thread-local ondemand parser for streaming JSON (zero-copy hot path)
 * Pre-allocated to avoid reallocation on hot path
 */
inline ondemand::parser& get_parser() {
    thread_local ondemand::parser parser(DEFAULT_CAPACITY);
    return parser;
}

/**
 * Thread-local DOM parser for REST responses
 * Pre-allocated for typical REST response sizes
 */
inline dom::parser& get_dom_parser() {
    thread_local dom::parser parser(DEFAULT_CAPACITY);
    return parser;
}

/**
 * Parse JSON with pre-allocated parser
 * Document is only valid until next parse call!
 */
[[gnu::hot]]
inline simdjson::simdjson_result<ondemand::document> parse(std::string &json) {
    return get_parser().iterate(json);
}

[[gnu::hot]]
inline simdjson::simdjson_result<ondemand::document> parse(const std::string &json) {
    return get_parser().iterate(json);
}

[[gnu::hot]]
inline simdjson::simdjson_result<ondemand::document> parse(std::string_view json, size_t allocated) {
    return get_parser().iterate(json, allocated);
}

/**
 * DOM parsing for REST responses (allows random access)
 */
[[gnu::hot]]
inline simdjson::simdjson_result<dom::element> parse_dom(const std::string &json) {
    return get_dom_parser().parse(json);
}

/**
 * Zero-copy string extraction
 */
template<typename T>
[[gnu::always_inline]]
inline std::string_view get_string_view(T &&elem) noexcept {
    return elem.get_string().value_unsafe();
}

/**
 * Get double - handles both numeric and string values
 * (Binance/OKX send numbers as strings)
 */
template<typename T>
[[gnu::hot, gnu::always_inline]]
inline double get_double(T &&elem) noexcept {
    // Fast path: raw double (most exchanges)
    auto d = elem.get_double();
    if (__builtin_expect(!d.error(), 1)) return d.value_unsafe();

    // Slow path: parse from string
    auto sv = elem.get_string();
    if (__builtin_expect(!sv.error(), 1)) {
        double out;
        if (fast_parse::parse_double(sv.value_unsafe(), out)) {
            return out;
        }
    }
    return 0.0;
}

/**
 * Get uint64 - handles both numeric and string values
 */
template<typename T>
[[gnu::hot, gnu::always_inline]]
inline uint64_t get_uint64(T &&elem) noexcept {
    auto u = elem.get_uint64();
    if (__builtin_expect(!u.error(), 1)) return u.value_unsafe();

    auto sv = elem.get_string();
    if (__builtin_expect(!sv.error(), 1)) {
        uint64_t out;
        if (fast_parse::parse_uint64(sv.value_unsafe(), out)) {
            return out;
        }
    }
    return 0;
}

/**
 * Get int64 - handles both numeric and string values
 */
template<typename T>
[[gnu::hot, gnu::always_inline]]
inline int64_t get_int64(T &&elem) noexcept {
    auto i = elem.get_int64();
    if (__builtin_expect(!i.error(), 1)) return i.value_unsafe();

    auto sv = elem.get_string();
    if (__builtin_expect(!sv.error(), 1)) {
        int64_t out;
        if (fast_parse::parse_int64(sv.value_unsafe(), out)) {
            return out;
        }
    }
    return 0;
}

/**
 * Get bool value
 */
template<typename T>
[[gnu::always_inline]]
inline bool get_bool(T &&elem, bool default_val = false) noexcept {
    auto b = elem.get_bool();
    return b.error() ? default_val : b.value_unsafe();
}

} // namespace fast_json

#endif // HAVE_SIMDJSON
