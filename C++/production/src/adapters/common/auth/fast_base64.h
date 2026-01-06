#pragma once
/**
 * fast_base64.h - Zero-Allocation Base64 Encoding
 *
 * Lookup table based base64 encoder that avoids OpenSSL BIO overhead.
 * Performance: ~50ns vs ~10-20μs for BIO-based encoding
 *
 * Ed25519 signatures are always 64 bytes → 88 chars base64 (with padding)
 * We use a fixed 128-byte thread-local buffer for zero allocation.
 */

#include "core/config/params.h"
#include <cstdint>
#include <cstddef>
#include <string_view>

namespace auth {

// Base64 encoding table
constexpr char BASE64_TABLE[] =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

// Thread-local buffer for Ed25519 signatures (64 bytes → 88 base64 chars)
// Using 128 bytes for safety margin
struct Base64Buffer {
    char data[params::buffers::BASE64_BUFFER_SIZE];
    size_t len = 0;
};

inline Base64Buffer& get_base64_buffer() {
    thread_local Base64Buffer buf;
    return buf;
}

// Fast base64 encode - returns view into thread-local buffer
// For Ed25519: input is always 64 bytes, output is always 88 chars
[[gnu::always_inline, nodiscard]]
inline std::string_view base64_encode_fast(const unsigned char* input, size_t len) {
    auto& buf = get_base64_buffer();
    char* out = buf.data;
    size_t out_len = 0;

    // Process 3 bytes at a time → 4 base64 chars
    size_t i = 0;
    while (i + 3 <= len) {
        uint32_t n = (static_cast<uint32_t>(input[i]) << 16) |
                     (static_cast<uint32_t>(input[i + 1]) << 8) |
                     static_cast<uint32_t>(input[i + 2]);

        out[out_len++] = BASE64_TABLE[(n >> 18) & 0x3F];
        out[out_len++] = BASE64_TABLE[(n >> 12) & 0x3F];
        out[out_len++] = BASE64_TABLE[(n >> 6) & 0x3F];
        out[out_len++] = BASE64_TABLE[n & 0x3F];
        i += 3;
    }

    // Handle remaining bytes (0, 1, or 2)
    if (i < len) {
        uint32_t n = static_cast<uint32_t>(input[i]) << 16;
        if (i + 1 < len) {
            n |= static_cast<uint32_t>(input[i + 1]) << 8;
        }

        out[out_len++] = BASE64_TABLE[(n >> 18) & 0x3F];
        out[out_len++] = BASE64_TABLE[(n >> 12) & 0x3F];

        if (i + 1 < len) {
            out[out_len++] = BASE64_TABLE[(n >> 6) & 0x3F];
        } else {
            out[out_len++] = '=';
        }
        out[out_len++] = '=';
    }

    out[out_len] = '\0';
    buf.len = out_len;
    return {buf.data, out_len};
}

// Note: For std::string base64_encode(), use hmac_sha512.h or hmac_sha256.h
// This file provides base64_encode_fast() for zero-allocation hot paths.

} // namespace auth
