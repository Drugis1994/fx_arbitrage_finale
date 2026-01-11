#pragma once
// =============================================================================
// REST Trading Helpers for Exchange Adapters
// =============================================================================
// Common patterns for output struct initialization, error returns, and
// safe string copying.
//
// Zero runtime overhead - all functions are inline/templates.
// No behavior changes - same logic, just consolidated.

#include <cstring>
#include <cstddef>
#include <string>
#include <string_view>
#include <algorithm>

namespace adapter {
namespace rest_helpers {

// -----------------------------------------------------------------------------
// Output struct clearing
// -----------------------------------------------------------------------------

/**
 * Zero-initialize an output struct if not null.
 * Used for consistent error cleanup in trading functions.
 */
template<typename T>
inline void clear_output(T* out) noexcept {
    if (out) std::memset(out, 0, sizeof(*out));
}

/**
 * Clear output and return error code.
 * Combines the common "clear output + return -1" pattern.
 *
 * Usage:
 *   if (error_condition) return clear_and_fail(out);
 */
template<typename T>
[[nodiscard]] inline int clear_and_fail(T* out) noexcept {
    clear_output(out);
    return -1;
}

// -----------------------------------------------------------------------------
// Count output clearing (for list/array functions)
// -----------------------------------------------------------------------------

/**
 * Set count to zero if not null.
 */
inline void clear_count(size_t* n) noexcept {
    if (n) *n = 0;
}

/**
 * Clear count and return error code.
 */
[[nodiscard]] inline int clear_count_and_fail(size_t* n) noexcept {
    clear_count(n);
    return -1;
}

// -----------------------------------------------------------------------------
// RAII Guards for exception-safe output clearing
// -----------------------------------------------------------------------------

/**
 * RAII guard for output struct - clears on scope exit unless committed.
 *
 * Usage:
 *   int place_order_impl(..., venue_fill_t* out) {
 *       OutputGuard guard(out);
 *       // ... code that might throw or return early ...
 *       guard.commit();  // Success - don't clear
 *       return 0;
 *   }
 */
template<typename T>
class OutputGuard {
public:
    explicit OutputGuard(T* out) noexcept : out_(out), committed_(false) {}
    ~OutputGuard() { if (!committed_) clear_output(out_); }

    void commit() noexcept { committed_ = true; }

    OutputGuard(const OutputGuard&) = delete;
    OutputGuard& operator=(const OutputGuard&) = delete;

private:
    T* out_;
    bool committed_;
};

/**
 * RAII guard for count output - sets to 0 on scope exit unless committed.
 */
class CountGuard {
public:
    explicit CountGuard(size_t* n) noexcept : n_(n), committed_(false) {}
    ~CountGuard() { if (!committed_) clear_count(n_); }

    void commit() noexcept { committed_ = true; }

    CountGuard(const CountGuard&) = delete;
    CountGuard& operator=(const CountGuard&) = delete;

private:
    size_t* n_;
    bool committed_;
};

// -----------------------------------------------------------------------------
// Safe string copying to fixed-size char arrays
// -----------------------------------------------------------------------------

/**
 * Safe string copy with guaranteed null termination.
 * Safer than manual strncpy + null termination.
 *
 * Usage:
 *   safe_strcpy(out->symbol, j["symbol"].get<std::string>());
 */
template<size_t N>
inline void safe_strcpy(char (&dst)[N], const std::string& src) noexcept {
    size_t copy_len = std::min(src.size(), N - 1);
    std::memcpy(dst, src.data(), copy_len);
    dst[copy_len] = '\0';
}

template<size_t N>
inline void safe_strcpy(char (&dst)[N], const char* src) noexcept {
    if (src) {
        // memcpy + explicit null term is faster than strncpy
        size_t len = std::strlen(src);
        size_t copy_len = len < N - 1 ? len : N - 1;
        std::memcpy(dst, src, copy_len);
        dst[copy_len] = '\0';
    } else {
        dst[0] = '\0';
    }
}

template<size_t N>
inline void safe_strcpy(char (&dst)[N], std::string_view src) noexcept {
    size_t copy_len = std::min(src.size(), N - 1);
    std::memcpy(dst, src.data(), copy_len);
    dst[copy_len] = '\0';
}

// -----------------------------------------------------------------------------
// Numeric parsing helpers (common in order response handling)
// -----------------------------------------------------------------------------

/**
 * Parse double from JSON field, returning default on failure.
 * Handles both string and numeric JSON values.
 */
template<typename JsonType>
[[nodiscard]] inline double parse_double_or(
    const JsonType& j,
    const char* field,
    double default_val = 0.0) noexcept
{
    try {
        if (!j.contains(field)) return default_val;
        const auto& val = j[field];
        if (val.is_string()) {
            const auto& s = val.template get_ref<const std::string&>();
            return s.empty() ? default_val : std::stod(s);
        }
        if (val.is_number()) {
            return val.template get<double>();
        }
        return default_val;
    } catch (...) {
        return default_val;
    }
}

/**
 * Parse uint64 from JSON field, returning default on failure.
 */
template<typename JsonType>
[[nodiscard]] inline uint64_t parse_uint64_or(
    const JsonType& j,
    const char* field,
    uint64_t default_val = 0) noexcept
{
    try {
        if (!j.contains(field)) return default_val;
        const auto& val = j[field];
        if (val.is_string()) {
            const auto& s = val.template get_ref<const std::string&>();
            return s.empty() ? default_val : std::stoull(s);
        }
        if (val.is_number()) {
            return val.template get<uint64_t>();
        }
        return default_val;
    } catch (...) {
        return default_val;
    }
}

} // namespace rest_helpers
} // namespace adapter
