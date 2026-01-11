#pragma once
/**
 * fast_format.h - Zero-Allocation String Formatting for HFT
 *
 * Provides fast number-to-string conversion without heap allocation.
 * Uses thread-local buffers for temporary storage.
 *
 * Key optimizations:
 * - Thread-local char buffers (no allocation)
 * - Rotating buffer pool (safe for multiple calls in same expression)
 * - Specialized uint64/double formatters
 * - Inlined for zero call overhead
 */

#include <cstdint>
#include <cstdio>
#include <cstring>
#include <string_view>
#include "core/config/params.h"

namespace fast_fmt {

// Thread-local rotating buffer pool
// Supports up to 8 concurrent uses in same expression (e.g., header building)
constexpr size_t BUFFER_SIZE = params::buffers::FORMAT_BUFFER_SIZE;
constexpr size_t BUFFER_COUNT = params::buffers::FORMAT_BUFFER_COUNT;

struct BufferPool {
    char buffers[BUFFER_COUNT][BUFFER_SIZE];
    size_t index = 0;

    char* next() {
        char* buf = buffers[index];
        index = (index + 1) % BUFFER_COUNT;
        return buf;
    }
};

inline BufferPool& get_pool() {
    thread_local BufferPool pool;
    return pool;
}

// =============================================================================
// INTEGER FORMATTING
// =============================================================================

// Fast uint64_t to string (returns string_view into thread-local buffer)
[[nodiscard]] inline std::string_view u64(uint64_t value) {
    char* buf = get_pool().next();
    int len = snprintf(buf, BUFFER_SIZE, "%llu", (unsigned long long)value);
    return {buf, static_cast<size_t>(len)};
}

// Fast int64_t to string
[[nodiscard]] inline std::string_view i64(int64_t value) {
    char* buf = get_pool().next();
    int len = snprintf(buf, BUFFER_SIZE, "%lld", (long long)value);
    return {buf, static_cast<size_t>(len)};
}

// =============================================================================
// DOUBLE FORMATTING (Order Quantities and Prices)
// =============================================================================

// Fast double to string with automatic precision
// Uses %.g format (up to configured significant digits, no trailing zeros)
[[nodiscard]] inline std::string_view dbl(double value) {
    char* buf = get_pool().next();
    int len = snprintf(buf, BUFFER_SIZE, "%.*g", params::buffers::SIGNIFICANT_DIGITS, value);
    return {buf, static_cast<size_t>(len)};
}

// Double with fixed decimal places (for prices)
[[nodiscard]] inline std::string_view dbl_fixed(double value, int decimals) {
    char* buf = get_pool().next();
    int len = snprintf(buf, BUFFER_SIZE, "%.*f", decimals, value);
    return {buf, static_cast<size_t>(len)};
}

// Double for order quantities (fixed decimal places, trimmed)
[[nodiscard]] inline std::string_view qty(double value) {
    char* buf = get_pool().next();
    int len = snprintf(buf, BUFFER_SIZE, "%.*f", params::buffers::DEFAULT_QTY_PRECISION, value);
    // Trim trailing zeros
    while (len > 1 && buf[len - 1] == '0') len--;
    if (len > 0 && buf[len - 1] == '.') len--;
    buf[len] = '\0';
    return {buf, static_cast<size_t>(len)};
}

// Double for prices (up to configured decimal places, trimmed)
[[nodiscard]] inline std::string_view price(double value) {
    char* buf = get_pool().next();
    int len = snprintf(buf, BUFFER_SIZE, "%.*f", params::buffers::PRICE_MAX_DECIMALS, value);
    // Trim trailing zeros
    while (len > 1 && buf[len - 1] == '0') len--;
    if (len > 0 && buf[len - 1] == '.') len--;
    buf[len] = '\0';
    return {buf, static_cast<size_t>(len)};
}

// =============================================================================
// JSON BODY BUILDING (Zero-Allocation)
// =============================================================================

// Fast JSON body builder using a larger thread-local buffer
constexpr size_t JSON_BUFFER_SIZE = params::buffers::JSON_BUFFER_SIZE;

struct JsonBuilder {
    char buffer[JSON_BUFFER_SIZE];
    size_t pos = 0;

    void reset() { pos = 0; buffer[0] = '{'; pos = 1; }

    void add_string(const char* key, std::string_view value) {
        if (pos > 1) buffer[pos++] = ',';
        pos += snprintf(buffer + pos, JSON_BUFFER_SIZE - pos,
                        "\"%s\":\"%.*s\"", key, (int)value.size(), value.data());
    }

    void add_number(const char* key, std::string_view value) {
        if (pos > 1) buffer[pos++] = ',';
        // Numbers without quotes
        pos += snprintf(buffer + pos, JSON_BUFFER_SIZE - pos,
                        "\"%s\":%.*s", key, (int)value.size(), value.data());
    }

    void add_string_literal(const char* key, const char* value) {
        if (pos > 1) buffer[pos++] = ',';
        pos += snprintf(buffer + pos, JSON_BUFFER_SIZE - pos,
                        "\"%s\":\"%s\"", key, value);
    }

    std::string_view finish() {
        buffer[pos++] = '}';
        buffer[pos] = '\0';
        return {buffer, pos};
    }
};

inline JsonBuilder& get_json_builder() {
    thread_local JsonBuilder builder;
    return builder;
}

// =============================================================================
// HEADER BUILDING HELPERS
// =============================================================================

// Pre-allocated header buffer for auth headers
constexpr size_t HEADER_BUFFER_SIZE = params::buffers::HEADER_BUFFER_SIZE;
constexpr size_t MAX_HEADERS = params::buffers::MAX_HTTP_HEADERS;

struct HeaderBuilder {
    char buffers[MAX_HEADERS][HEADER_BUFFER_SIZE];
    size_t count = 0;

    void reset() { count = 0; }

    void add(const char* name, std::string_view value) {
        if (count >= MAX_HEADERS) return;
        snprintf(buffers[count], HEADER_BUFFER_SIZE,
                 "%s: %.*s", name, (int)value.size(), value.data());
        count++;
    }

    void add(const char* name, const char* value) {
        if (count >= MAX_HEADERS) return;
        snprintf(buffers[count], HEADER_BUFFER_SIZE, "%s: %s", name, value);
        count++;
    }

    void add_literal(const char* header_line) {
        if (count >= MAX_HEADERS) return;
        strncpy(buffers[count], header_line, HEADER_BUFFER_SIZE - 1);
        buffers[count][HEADER_BUFFER_SIZE - 1] = '\0';
        count++;
    }

    // Convert to vector<string> for compatibility with existing http_post
    std::vector<std::string> to_vector() const {
        std::vector<std::string> result;
        result.reserve(count);
        for (size_t i = 0; i < count; i++) {
            result.emplace_back(buffers[i]);
        }
        return result;
    }
};

inline HeaderBuilder& get_header_builder() {
    thread_local HeaderBuilder builder;
    return builder;
}

// =============================================================================
// PREHASH BUILDING (For HMAC Signing)
// =============================================================================

// Fast prehash string building without allocation
// Format: timestamp + api_key + recv_window + params
[[nodiscard]] inline std::string_view build_prehash(
    char* buffer, size_t buffer_size,
    uint64_t timestamp,
    std::string_view api_key,
    uint64_t recv_window,
    std::string_view params
) {
    int len = snprintf(buffer, buffer_size,
                       "%llu%.*s%llu%.*s",
                       (unsigned long long)timestamp,
                       (int)api_key.size(), api_key.data(),
                       (unsigned long long)recv_window,
                       (int)params.size(), params.data());
    return {buffer, static_cast<size_t>(len)};
}

// For OKX-style: timestamp + method + path + body
[[nodiscard]] inline std::string_view build_prehash_okx(
    char* buffer, size_t buffer_size,
    std::string_view timestamp,
    std::string_view method,
    std::string_view path,
    std::string_view body
) {
    int len = snprintf(buffer, buffer_size,
                       "%.*s%.*s%.*s%.*s",
                       (int)timestamp.size(), timestamp.data(),
                       (int)method.size(), method.data(),
                       (int)path.size(), path.data(),
                       (int)body.size(), body.data());
    return {buffer, static_cast<size_t>(len)};
}

// =============================================================================
// HEX ENCODING (For SHA256/SHA512 Digests)
// =============================================================================

// Static lookup table for hex encoding (faster than snprintf)
constexpr char HEX_CHARS[] = "0123456789abcdef";

// Encode bytes to hex string (in-place, buffer must be 2*len + 1)
inline void bytes_to_hex(const unsigned char* bytes, size_t len, char* out) {
    for (size_t i = 0; i < len; i++) {
        out[i * 2] = HEX_CHARS[bytes[i] >> 4];
        out[i * 2 + 1] = HEX_CHARS[bytes[i] & 0x0F];
    }
    out[len * 2] = '\0';
}

// Thread-local hex buffer for SHA256 (64 chars + null)
[[nodiscard]] inline std::string_view sha256_to_hex(const unsigned char* digest) {
    thread_local char hex_buf[65];
    bytes_to_hex(digest, 32, hex_buf);
    return {hex_buf, 64};
}

// Thread-local hex buffer for SHA512 (128 chars + null)
[[nodiscard]] inline std::string_view sha512_to_hex(const unsigned char* digest) {
    thread_local char hex_buf[129];
    bytes_to_hex(digest, 64, hex_buf);
    return {hex_buf, 128};
}

} // namespace fast_fmt
