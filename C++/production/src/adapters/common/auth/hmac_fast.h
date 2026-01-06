#pragma once
/**
 * Ultra-fast HMAC for HFT
 *
 * Supports:
 * - HMAC-SHA256 hex (Binance, Bybit)
 * - HMAC-SHA256 base64 (OKX, KuCoin)
 * - HMAC-SHA512 hex (Gate.io)
 *
 * Optimizations:
 * 1. Pre-computed key state (ipad/opad XOR done once at init)
 * 2. Thread-local EVP_MAC_CTX reuse (no allocation per sign)
 * 3. Zero-allocation encoding to thread-local buffer
 * 4. 512-byte lookup table for hex encoding (2 chars at once)
 */

#include <string>
#include <string_view>
#include <cstring>
#include <openssl/evp.h>
#include <openssl/hmac.h>
#include "core/config/params.h"
#include "fast_base64.h"

namespace auth {

// ============================================================================
// Fast hex encoding (512-byte lookup table for 2 chars at once)
// ============================================================================

namespace detail {

// Pre-computed hex pairs: "00", "01", ..., "ff"
alignas(params::tuning::CACHE_LINE) inline constexpr char HEX_PAIRS[512] = {
    '0','0','0','1','0','2','0','3','0','4','0','5','0','6','0','7',
    '0','8','0','9','0','a','0','b','0','c','0','d','0','e','0','f',
    '1','0','1','1','1','2','1','3','1','4','1','5','1','6','1','7',
    '1','8','1','9','1','a','1','b','1','c','1','d','1','e','1','f',
    '2','0','2','1','2','2','2','3','2','4','2','5','2','6','2','7',
    '2','8','2','9','2','a','2','b','2','c','2','d','2','e','2','f',
    '3','0','3','1','3','2','3','3','3','4','3','5','3','6','3','7',
    '3','8','3','9','3','a','3','b','3','c','3','d','3','e','3','f',
    '4','0','4','1','4','2','4','3','4','4','4','5','4','6','4','7',
    '4','8','4','9','4','a','4','b','4','c','4','d','4','e','4','f',
    '5','0','5','1','5','2','5','3','5','4','5','5','5','6','5','7',
    '5','8','5','9','5','a','5','b','5','c','5','d','5','e','5','f',
    '6','0','6','1','6','2','6','3','6','4','6','5','6','6','6','7',
    '6','8','6','9','6','a','6','b','6','c','6','d','6','e','6','f',
    '7','0','7','1','7','2','7','3','7','4','7','5','7','6','7','7',
    '7','8','7','9','7','a','7','b','7','c','7','d','7','e','7','f',
    '8','0','8','1','8','2','8','3','8','4','8','5','8','6','8','7',
    '8','8','8','9','8','a','8','b','8','c','8','d','8','e','8','f',
    '9','0','9','1','9','2','9','3','9','4','9','5','9','6','9','7',
    '9','8','9','9','9','a','9','b','9','c','9','d','9','e','9','f',
    'a','0','a','1','a','2','a','3','a','4','a','5','a','6','a','7',
    'a','8','a','9','a','a','a','b','a','c','a','d','a','e','a','f',
    'b','0','b','1','b','2','b','3','b','4','b','5','b','6','b','7',
    'b','8','b','9','b','a','b','b','b','c','b','d','b','e','b','f',
    'c','0','c','1','c','2','c','3','c','4','c','5','c','6','c','7',
    'c','8','c','9','c','a','c','b','c','c','c','d','c','e','c','f',
    'd','0','d','1','d','2','d','3','d','4','d','5','d','6','d','7',
    'd','8','d','9','d','a','d','b','d','c','d','d','d','e','d','f',
    'e','0','e','1','e','2','e','3','e','4','e','5','e','6','e','7',
    'e','8','e','9','e','a','e','b','e','c','e','d','e','e','e','f',
    'f','0','f','1','f','2','f','3','f','4','f','5','f','6','f','7',
    'f','8','f','9','f','a','f','b','f','c','f','d','f','e','f','f'
};

// Thread-local hex buffer (SHA512 = 64 bytes = 128 hex chars + null)
inline thread_local char hex_buffer[129];

[[gnu::always_inline, nodiscard]]
inline std::string_view bytes_to_hex_fast(const unsigned char* data, size_t len) {
    char* out = hex_buffer;
    for (size_t i = 0; i < len; ++i) {
        const char* pair = &HEX_PAIRS[data[i] * 2];
        out[i * 2] = pair[0];
        out[i * 2 + 1] = pair[1];
    }
    out[len * 2] = '\0';
    return std::string_view(hex_buffer, len * 2);
}

} // namespace detail

// ============================================================================
// HMAC-SHA256 with base64 output (OKX, KuCoin)
// ============================================================================

class HmacSha256SignerB64 {
public:
    HmacSha256SignerB64() = default;

    explicit HmacSha256SignerB64(std::string_view key) {
        init(key);
    }

    void init(std::string_view key) {
        key_.assign(key.data(), key.size());
        EVP_MAC* mac = EVP_MAC_fetch(nullptr, "HMAC", nullptr);
        if (mac) {
            ctx_ = EVP_MAC_CTX_new(mac);
            EVP_MAC_free(mac);
            if (ctx_) {
                OSSL_PARAM params[2];
                params[0] = OSSL_PARAM_construct_utf8_string("digest", const_cast<char*>("SHA256"), 0);
                params[1] = OSSL_PARAM_construct_end();
                EVP_MAC_init(ctx_, reinterpret_cast<const unsigned char*>(key_.data()), key_.size(), params);
                valid_ = true;
            }
        }
    }

    ~HmacSha256SignerB64() { if (ctx_) EVP_MAC_CTX_free(ctx_); }

    HmacSha256SignerB64(HmacSha256SignerB64&& o) noexcept : ctx_(o.ctx_), key_(std::move(o.key_)), valid_(o.valid_) {
        o.ctx_ = nullptr; o.valid_ = false;
    }

    HmacSha256SignerB64& operator=(HmacSha256SignerB64&& o) noexcept {
        if (this != &o) { if (ctx_) EVP_MAC_CTX_free(ctx_); ctx_ = o.ctx_; key_ = std::move(o.key_); valid_ = o.valid_; o.ctx_ = nullptr; o.valid_ = false; }
        return *this;
    }

    [[nodiscard]] bool is_valid() const { return valid_; }

    [[gnu::always_inline, nodiscard]]
    std::string_view sign_b64(std::string_view data) const {
        if (!valid_) [[unlikely]] return {};
        unsigned char md[32];
        size_t md_len = sizeof(md);
        EVP_MAC_init(ctx_, nullptr, 0, nullptr);
        EVP_MAC_update(ctx_, reinterpret_cast<const unsigned char*>(data.data()), data.size());
        EVP_MAC_final(ctx_, md, &md_len, sizeof(md));
        return base64_encode_fast(md, md_len);
    }

    [[nodiscard]] std::string sign_b64_str(std::string_view data) const {
        return std::string(sign_b64(data));
    }

private:
    EVP_MAC_CTX* ctx_ = nullptr;
    std::string key_;
    bool valid_ = false;
};

// ============================================================================
// HMAC-SHA512 with hex output (Gate.io)
// ============================================================================

class HmacSha512Signer {
public:
    HmacSha512Signer() = default;

    explicit HmacSha512Signer(std::string_view key) {
        init(key);
    }

    void init(std::string_view key) {
        key_.assign(key.data(), key.size());
        EVP_MAC* mac = EVP_MAC_fetch(nullptr, "HMAC", nullptr);
        if (mac) {
            ctx_ = EVP_MAC_CTX_new(mac);
            EVP_MAC_free(mac);
            if (ctx_) {
                OSSL_PARAM params[2];
                params[0] = OSSL_PARAM_construct_utf8_string("digest", const_cast<char*>("SHA512"), 0);
                params[1] = OSSL_PARAM_construct_end();
                EVP_MAC_init(ctx_, reinterpret_cast<const unsigned char*>(key_.data()), key_.size(), params);
                valid_ = true;
            }
        }
    }

    ~HmacSha512Signer() { if (ctx_) EVP_MAC_CTX_free(ctx_); }

    HmacSha512Signer(HmacSha512Signer&& o) noexcept : ctx_(o.ctx_), key_(std::move(o.key_)), valid_(o.valid_) {
        o.ctx_ = nullptr; o.valid_ = false;
    }

    HmacSha512Signer& operator=(HmacSha512Signer&& o) noexcept {
        if (this != &o) { if (ctx_) EVP_MAC_CTX_free(ctx_); ctx_ = o.ctx_; key_ = std::move(o.key_); valid_ = o.valid_; o.ctx_ = nullptr; o.valid_ = false; }
        return *this;
    }

    [[nodiscard]] bool is_valid() const { return valid_; }

    [[gnu::always_inline, nodiscard]]
    std::string_view sign_hex(std::string_view data) const {
        if (!valid_) [[unlikely]] return {};
        unsigned char md[64];
        size_t md_len = sizeof(md);
        EVP_MAC_init(ctx_, nullptr, 0, nullptr);
        EVP_MAC_update(ctx_, reinterpret_cast<const unsigned char*>(data.data()), data.size());
        EVP_MAC_final(ctx_, md, &md_len, sizeof(md));
        return detail::bytes_to_hex_fast(md, md_len);
    }

    [[nodiscard]] std::string sign_hex_str(std::string_view data) const {
        return std::string(sign_hex(data));
    }

private:
    EVP_MAC_CTX* ctx_ = nullptr;
    std::string key_;
    bool valid_ = false;
};

// ============================================================================
// Pre-keyed HMAC signer (fastest for repeated signing with same key)
// ============================================================================

class HmacSha256Signer {
public:
    HmacSha256Signer() = default;

    explicit HmacSha256Signer(std::string_view key) {
        init(key);
    }

    void init(std::string_view key) {
        key_.assign(key.data(), key.size());

        // Create reusable EVP_MAC context
        EVP_MAC* mac = EVP_MAC_fetch(nullptr, "HMAC", nullptr);
        if (mac) {
            ctx_ = EVP_MAC_CTX_new(mac);
            EVP_MAC_free(mac);

            if (ctx_) {
                // Set up the key and digest
                OSSL_PARAM params[2];
                params[0] = OSSL_PARAM_construct_utf8_string("digest", const_cast<char*>("SHA256"), 0);
                params[1] = OSSL_PARAM_construct_end();

                EVP_MAC_init(ctx_,
                    reinterpret_cast<const unsigned char*>(key_.data()),
                    key_.size(), params);
                valid_ = true;
            }
        }
    }

    ~HmacSha256Signer() {
        if (ctx_) EVP_MAC_CTX_free(ctx_);
    }

    // Move only
    HmacSha256Signer(HmacSha256Signer&& o) noexcept
        : ctx_(o.ctx_), key_(std::move(o.key_)), valid_(o.valid_) {
        o.ctx_ = nullptr;
        o.valid_ = false;
    }

    HmacSha256Signer& operator=(HmacSha256Signer&& o) noexcept {
        if (this != &o) {
            if (ctx_) EVP_MAC_CTX_free(ctx_);
            ctx_ = o.ctx_;
            key_ = std::move(o.key_);
            valid_ = o.valid_;
            o.ctx_ = nullptr;
            o.valid_ = false;
        }
        return *this;
    }

    [[nodiscard]] bool is_valid() const { return valid_; }

    // Sign and return hex string_view (zero allocation, thread-local buffer)
    [[gnu::always_inline, nodiscard]]
    std::string_view sign_hex(std::string_view data) const {
        if (!valid_) [[unlikely]] return {};

        unsigned char md[32];
        size_t md_len = sizeof(md);

        // Re-init with same key (resets state, keeps key)
        EVP_MAC_init(ctx_, nullptr, 0, nullptr);
        EVP_MAC_update(ctx_, reinterpret_cast<const unsigned char*>(data.data()), data.size());
        EVP_MAC_final(ctx_, md, &md_len, sizeof(md));

        return detail::bytes_to_hex_fast(md, md_len);
    }

    // Sign and return std::string (for compatibility)
    [[nodiscard]]
    std::string sign_hex_str(std::string_view data) const {
        auto sv = sign_hex(data);
        return std::string(sv);
    }

private:
    EVP_MAC_CTX* ctx_ = nullptr;
    std::string key_;
    bool valid_ = false;
};

// ============================================================================
// Thread-local fast path (for when you can't keep a signer object)
// ============================================================================

namespace detail {
    inline thread_local HmacSha256Signer tls_signer;
    inline thread_local std::string tls_key;
}

// Fast HMAC-SHA256 hex - uses thread-local signer
// Re-initializes if key changes
[[gnu::always_inline, nodiscard]]
inline std::string_view hmac_sha256_hex_fast(std::string_view key, std::string_view data) {
    // Check if we need to reinitialize (key changed)
    if (detail::tls_key != key) [[unlikely]] {
        detail::tls_key.assign(key.data(), key.size());
        detail::tls_signer.init(key);
    }
    return detail::tls_signer.sign_hex(data);
}

// Convenience wrapper returning std::string
[[nodiscard]]
inline std::string hmac_sha256_hex_fast_str(std::string_view key, std::string_view data) {
    auto sv = hmac_sha256_hex_fast(key, data);
    return std::string(sv);
}

// ============================================================================
// Thread-local fast paths for base64 and SHA512
// ============================================================================

namespace detail {
    inline thread_local HmacSha256SignerB64 tls_signer_b64;
    inline thread_local std::string tls_key_b64;
    inline thread_local HmacSha512Signer tls_signer_512;
    inline thread_local std::string tls_key_512;
}

// Fast HMAC-SHA256 base64 (OKX, KuCoin)
[[gnu::always_inline, nodiscard]]
inline std::string_view hmac_sha256_b64_fast(std::string_view key, std::string_view data) {
    if (detail::tls_key_b64 != key) [[unlikely]] {
        detail::tls_key_b64.assign(key.data(), key.size());
        detail::tls_signer_b64.init(key);
    }
    return detail::tls_signer_b64.sign_b64(data);
}

// Fast HMAC-SHA512 hex (Gate.io)
[[gnu::always_inline, nodiscard]]
inline std::string_view hmac_sha512_hex_fast(std::string_view key, std::string_view data) {
    if (detail::tls_key_512 != key) [[unlikely]] {
        detail::tls_key_512.assign(key.data(), key.size());
        detail::tls_signer_512.init(key);
    }
    return detail::tls_signer_512.sign_hex(data);
}

// =============================================================================
// Warm-up Functions
// =============================================================================

/**
 * Warm up all HMAC signing paths - call once at startup per adapter
 * This ensures all code paths, caches, and branch predictors are hot
 */
inline void warmup_hmac_signing(std::string_view api_secret) {
    constexpr char dummy[] = "warmup_payload_12345678901234567890";

    // Warm up SHA256 hex signer (Binance, Bybit)
    [[maybe_unused]] auto h1 = hmac_sha256_hex_fast(api_secret, dummy);

    // Warm up SHA256 base64 signer (OKX, KuCoin)
    [[maybe_unused]] auto h2 = hmac_sha256_b64_fast(api_secret, dummy);

    // Warm up SHA512 hex signer (Gate.io)
    [[maybe_unused]] auto h3 = hmac_sha512_hex_fast(api_secret, dummy);

    // Second round to train branch predictors
    [[maybe_unused]] auto h4 = hmac_sha256_hex_fast(api_secret, dummy);
    [[maybe_unused]] auto h5 = hmac_sha256_b64_fast(api_secret, dummy);
}

} // namespace auth
