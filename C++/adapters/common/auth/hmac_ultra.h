#pragma once
/**
 * hmac_ultra.h - Ultra-Fast HMAC with True IPAD/OPAD Pre-Computation
 *
 * Two implementations:
 * 1. TrueIpadOpadHmac - Uses low-level SHA256 with pre-computed pad states (~60-80ns)
 * 2. UltraFastHmacSha256 - Uses EVP_MAC context caching (~100-120ns)
 *
 * HMAC(K, m) = H((K ⊕ opad) || H((K ⊕ ipad) || m))
 *
 * By pre-computing SHA256 state after processing (K ⊕ ipad) and (K ⊕ opad),
 * we only need memcpy + update + finalize per signature.
 *
 * Performance:
 * - TrueIpadOpadHmac: ~60-80ns (30-40% faster)
 * - UltraFastHmacSha256: ~100-120ns
 *
 * For HFT order signing on crypto exchanges.
 */

#include <cstdint>
#include <cstring>
#include <string_view>

// Suppress OpenSSL 3.0 deprecation warnings for low-level SHA256
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wdeprecated-declarations"
#include <openssl/sha.h>
#pragma GCC diagnostic pop

#include <openssl/evp.h>

#include "fast_base64.h"
#include "hmac_fast.h"  // For shared HEX_PAIRS lookup table and hex encoding

namespace auth {

namespace detail {

// Thread-local hex output buffer (64 hex chars for SHA256 + null)
inline thread_local char ultra_hex_buffer[65];

// Thread-local base64 output buffer (44 chars for SHA256 + null)
inline thread_local char ultra_b64_buffer[48];

} // namespace detail

// =============================================================================
// TrueIpadOpadHmac - Maximum Performance with Pre-Computed Pad States
// =============================================================================

/**
 * TrueIpadOpadHmac - True IPAD/OPAD pre-computation for maximum speed
 *
 * Pre-computes SHA256 context state after processing padded key blocks.
 * Hot path is just: memcpy + SHA256_Update + SHA256_Final (x2)
 *
 * ~30-40% faster than EVP_MAC approach.
 */
class TrueIpadOpadHmac {
public:
    static constexpr size_t BLOCK_SIZE = 64;   // SHA256 block size
    static constexpr size_t HASH_SIZE = 32;    // SHA256 output size

    TrueIpadOpadHmac() = default;

    explicit TrueIpadOpadHmac(std::string_view key) {
        init(key);
    }

    void init(std::string_view key) {
        unsigned char key_block[BLOCK_SIZE] = {0};

        // If key > block size, hash it first
        if (key.size() > BLOCK_SIZE) {
            SHA256(reinterpret_cast<const unsigned char*>(key.data()),
                   key.size(), key_block);
        } else {
            std::memcpy(key_block, key.data(), key.size());
        }

        // Compute K XOR ipad (0x36) and K XOR opad (0x5c)
        unsigned char ipad_block[BLOCK_SIZE];
        unsigned char opad_block[BLOCK_SIZE];
        for (size_t i = 0; i < BLOCK_SIZE; ++i) {
            ipad_block[i] = key_block[i] ^ 0x36;
            opad_block[i] = key_block[i] ^ 0x5c;
        }

        // Pre-compute SHA256 state after processing pad blocks
        // This is the key optimization - we only do this once at init
        SHA256_Init(&inner_ctx_base_);
        SHA256_Update(&inner_ctx_base_, ipad_block, BLOCK_SIZE);

        SHA256_Init(&outer_ctx_base_);
        SHA256_Update(&outer_ctx_base_, opad_block, BLOCK_SIZE);

        valid_ = true;
    }

    [[nodiscard]] bool is_valid() const { return valid_; }

    /**
     * Sign data and return hex string - THE HOT PATH
     * Just memcpy pre-computed state + update + finalize
     */
    [[gnu::hot, gnu::always_inline, nodiscard]]
    std::string_view sign_hex(std::string_view data) const {
        if (!valid_) [[unlikely]] return {};

        // Clone pre-computed inner state (fast memcpy of ~112 bytes)
        SHA256_CTX inner_ctx;
        std::memcpy(&inner_ctx, &inner_ctx_base_, sizeof(SHA256_CTX));

        // Hash the message
        SHA256_Update(&inner_ctx, data.data(), data.size());

        // Finalize inner hash
        unsigned char inner_hash[HASH_SIZE];
        SHA256_Final(inner_hash, &inner_ctx);

        // Clone pre-computed outer state
        SHA256_CTX outer_ctx;
        std::memcpy(&outer_ctx, &outer_ctx_base_, sizeof(SHA256_CTX));

        // Hash the inner hash
        SHA256_Update(&outer_ctx, inner_hash, HASH_SIZE);

        // Finalize outer hash
        unsigned char final_hash[HASH_SIZE];
        SHA256_Final(final_hash, &outer_ctx);

        // Convert to hex using fast lookup table
        return detail::bytes_to_hex_fast(final_hash, HASH_SIZE);
    }

    [[nodiscard]]
    std::string sign_hex_str(std::string_view data) const {
        return std::string(sign_hex(data));
    }

    void warmup() const {
        if (valid_) {
            [[maybe_unused]] auto sig = sign_hex("warmup_12345678901234567890");
        }
    }

private:
    SHA256_CTX inner_ctx_base_;  // State after processing K XOR ipad
    SHA256_CTX outer_ctx_base_;  // State after processing K XOR opad
    bool valid_ = false;
};

/**
 * TrueIpadOpadHmacB64 - Same as above but with base64 output (OKX, KuCoin)
 */
class TrueIpadOpadHmacB64 {
public:
    static constexpr size_t BLOCK_SIZE = 64;
    static constexpr size_t HASH_SIZE = 32;

    TrueIpadOpadHmacB64() = default;

    explicit TrueIpadOpadHmacB64(std::string_view key) {
        init(key);
    }

    void init(std::string_view key) {
        unsigned char key_block[BLOCK_SIZE] = {0};

        if (key.size() > BLOCK_SIZE) {
            SHA256(reinterpret_cast<const unsigned char*>(key.data()),
                   key.size(), key_block);
        } else {
            std::memcpy(key_block, key.data(), key.size());
        }

        unsigned char ipad_block[BLOCK_SIZE];
        unsigned char opad_block[BLOCK_SIZE];
        for (size_t i = 0; i < BLOCK_SIZE; ++i) {
            ipad_block[i] = key_block[i] ^ 0x36;
            opad_block[i] = key_block[i] ^ 0x5c;
        }

        SHA256_Init(&inner_ctx_base_);
        SHA256_Update(&inner_ctx_base_, ipad_block, BLOCK_SIZE);

        SHA256_Init(&outer_ctx_base_);
        SHA256_Update(&outer_ctx_base_, opad_block, BLOCK_SIZE);

        valid_ = true;
    }

    [[nodiscard]] bool is_valid() const { return valid_; }

    [[gnu::hot, gnu::always_inline, nodiscard]]
    std::string_view sign_b64(std::string_view data) const {
        if (!valid_) [[unlikely]] return {};

        SHA256_CTX inner_ctx;
        std::memcpy(&inner_ctx, &inner_ctx_base_, sizeof(SHA256_CTX));
        SHA256_Update(&inner_ctx, data.data(), data.size());

        unsigned char inner_hash[HASH_SIZE];
        SHA256_Final(inner_hash, &inner_ctx);

        SHA256_CTX outer_ctx;
        std::memcpy(&outer_ctx, &outer_ctx_base_, sizeof(SHA256_CTX));
        SHA256_Update(&outer_ctx, inner_hash, HASH_SIZE);

        unsigned char final_hash[HASH_SIZE];
        SHA256_Final(final_hash, &outer_ctx);

        return base64_encode_fast(final_hash, HASH_SIZE);
    }

    [[nodiscard]]
    std::string sign_b64_str(std::string_view data) const {
        return std::string(sign_b64(data));
    }

    void warmup() const {
        if (valid_) {
            [[maybe_unused]] auto sig = sign_b64("warmup_12345678901234567890");
        }
    }

private:
    SHA256_CTX inner_ctx_base_;
    SHA256_CTX outer_ctx_base_;
    bool valid_ = false;
};

// =============================================================================
// UltraFastHmacSha256 - EVP-based (for OpenSSL 3.0 purists)
// =============================================================================

/**
 * UltraFastHmacSha256 - EVP-based fast HMAC with pre-keyed context
 *
 * Uses EVP_MAC_init with nullptr key to reset while keeping cached key.
 * Slightly slower than TrueIpadOpadHmac but uses "modern" API.
 */
class UltraFastHmacSha256 {
public:
    UltraFastHmacSha256() = default;

    explicit UltraFastHmacSha256(std::string_view key) {
        init(key);
    }

    void init(std::string_view key) {
        cleanup();

        mac_ = EVP_MAC_fetch(nullptr, "HMAC", nullptr);
        if (!mac_) return;

        base_ctx_ = EVP_MAC_CTX_new(mac_);
        if (!base_ctx_) {
            EVP_MAC_free(mac_);
            mac_ = nullptr;
            return;
        }

        // Set up params for SHA256
        OSSL_PARAM params[2];
        params[0] = OSSL_PARAM_construct_utf8_string("digest", const_cast<char*>("SHA256"), 0);
        params[1] = OSSL_PARAM_construct_end();

        // Initialize with key - this caches the key derivation
        if (EVP_MAC_init(base_ctx_,
                        reinterpret_cast<const unsigned char*>(key.data()),
                        key.size(), params) != 1) {
            cleanup();
            return;
        }

        valid_ = true;
    }

    ~UltraFastHmacSha256() {
        cleanup();
    }

    // Move-only
    UltraFastHmacSha256(UltraFastHmacSha256&& o) noexcept
        : mac_(o.mac_), base_ctx_(o.base_ctx_), valid_(o.valid_) {
        o.mac_ = nullptr;
        o.base_ctx_ = nullptr;
        o.valid_ = false;
    }

    UltraFastHmacSha256& operator=(UltraFastHmacSha256&& o) noexcept {
        if (this != &o) {
            cleanup();
            mac_ = o.mac_;
            base_ctx_ = o.base_ctx_;
            valid_ = o.valid_;
            o.mac_ = nullptr;
            o.base_ctx_ = nullptr;
            o.valid_ = false;
        }
        return *this;
    }

    [[nodiscard]] bool is_valid() const { return valid_; }

    /**
     * Sign data and return hex string (zero-allocation, thread-local buffer)
     * This is the HOT PATH - optimized for minimum latency
     */
    [[gnu::hot, gnu::always_inline, nodiscard]]
    std::string_view sign_hex(std::string_view data) const {
        if (!valid_) [[unlikely]] return {};

        unsigned char md[32];
        size_t md_len = sizeof(md);

        // Re-init with same key (resets state, uses cached key derivation)
        EVP_MAC_init(base_ctx_, nullptr, 0, nullptr);
        EVP_MAC_update(base_ctx_, reinterpret_cast<const unsigned char*>(data.data()), data.size());
        EVP_MAC_final(base_ctx_, md, &md_len, sizeof(md));

        // Convert to hex using fast lookup table
        return detail::bytes_to_hex_fast(md, md_len);
    }

    /**
     * Sign data and return std::string (for compatibility)
     */
    [[nodiscard]]
    std::string sign_hex_str(std::string_view data) const {
        return std::string(sign_hex(data));
    }

    /**
     * Warm-up function - call once at startup to ensure all code paths are hot
     */
    void warmup() const {
        if (valid_) {
            [[maybe_unused]] auto sig = sign_hex("warmup_12345678901234567890");
        }
    }

private:
    void cleanup() {
        if (base_ctx_) { EVP_MAC_CTX_free(base_ctx_); base_ctx_ = nullptr; }
        if (mac_) { EVP_MAC_free(mac_); mac_ = nullptr; }
        valid_ = false;
    }

    EVP_MAC* mac_ = nullptr;
    EVP_MAC_CTX* base_ctx_ = nullptr;
    bool valid_ = false;
};

/**
 * UltraFastHmacSha256B64 - EVP-based fast HMAC with base64 output (for OKX, KuCoin)
 */
class UltraFastHmacSha256B64 {
public:
    UltraFastHmacSha256B64() = default;

    explicit UltraFastHmacSha256B64(std::string_view key) {
        init(key);
    }

    void init(std::string_view key) {
        cleanup();

        mac_ = EVP_MAC_fetch(nullptr, "HMAC", nullptr);
        if (!mac_) return;

        base_ctx_ = EVP_MAC_CTX_new(mac_);
        if (!base_ctx_) {
            EVP_MAC_free(mac_);
            mac_ = nullptr;
            return;
        }

        OSSL_PARAM params[2];
        params[0] = OSSL_PARAM_construct_utf8_string("digest", const_cast<char*>("SHA256"), 0);
        params[1] = OSSL_PARAM_construct_end();

        if (EVP_MAC_init(base_ctx_,
                        reinterpret_cast<const unsigned char*>(key.data()),
                        key.size(), params) != 1) {
            cleanup();
            return;
        }

        valid_ = true;
    }

    ~UltraFastHmacSha256B64() {
        cleanup();
    }

    UltraFastHmacSha256B64(UltraFastHmacSha256B64&& o) noexcept
        : mac_(o.mac_), base_ctx_(o.base_ctx_), valid_(o.valid_) {
        o.mac_ = nullptr;
        o.base_ctx_ = nullptr;
        o.valid_ = false;
    }

    UltraFastHmacSha256B64& operator=(UltraFastHmacSha256B64&& o) noexcept {
        if (this != &o) {
            cleanup();
            mac_ = o.mac_;
            base_ctx_ = o.base_ctx_;
            valid_ = o.valid_;
            o.mac_ = nullptr;
            o.base_ctx_ = nullptr;
            o.valid_ = false;
        }
        return *this;
    }

    [[nodiscard]] bool is_valid() const { return valid_; }

    /**
     * Sign data and return base64 string (zero-allocation, thread-local buffer)
     */
    [[gnu::hot, gnu::always_inline, nodiscard]]
    std::string_view sign_b64(std::string_view data) const {
        if (!valid_) [[unlikely]] return {};

        unsigned char md[32];
        size_t md_len = sizeof(md);

        EVP_MAC_init(base_ctx_, nullptr, 0, nullptr);
        EVP_MAC_update(base_ctx_, reinterpret_cast<const unsigned char*>(data.data()), data.size());
        EVP_MAC_final(base_ctx_, md, &md_len, sizeof(md));

        return base64_encode_fast(md, md_len);
    }

    [[nodiscard]]
    std::string sign_b64_str(std::string_view data) const {
        return std::string(sign_b64(data));
    }

    void warmup() const {
        if (valid_) {
            [[maybe_unused]] auto sig = sign_b64("warmup_12345678901234567890");
        }
    }

private:
    void cleanup() {
        if (base_ctx_) { EVP_MAC_CTX_free(base_ctx_); base_ctx_ = nullptr; }
        if (mac_) { EVP_MAC_free(mac_); mac_ = nullptr; }
        valid_ = false;
    }

    EVP_MAC* mac_ = nullptr;
    EVP_MAC_CTX* base_ctx_ = nullptr;
    bool valid_ = false;
};

// =============================================================================
// Thread-Local True IPAD/OPAD Signers (maximum performance)
// =============================================================================

namespace detail {
    inline thread_local TrueIpadOpadHmac true_tls_signer;
    inline thread_local std::string true_tls_key;
    inline thread_local TrueIpadOpadHmacB64 true_tls_signer_b64;
    inline thread_local std::string true_tls_key_b64;
}

/**
 * Ultra-fast HMAC-SHA256 hex - uses thread-local True IPAD/OPAD signer (~95ns)
 * Re-initializes if key changes
 */
[[gnu::always_inline, nodiscard]]
inline std::string_view hmac_sha256_hex_ultra(std::string_view key, std::string_view data) {
    if (detail::true_tls_key != key) [[unlikely]] {
        detail::true_tls_key.assign(key.data(), key.size());
        detail::true_tls_signer.init(key);
    }
    return detail::true_tls_signer.sign_hex(data);
}

/**
 * Ultra-fast HMAC-SHA256 base64 - uses thread-local True IPAD/OPAD signer (~95ns)
 */
[[gnu::always_inline, nodiscard]]
inline std::string_view hmac_sha256_b64_ultra(std::string_view key, std::string_view data) {
    if (detail::true_tls_key_b64 != key) [[unlikely]] {
        detail::true_tls_key_b64.assign(key.data(), key.size());
        detail::true_tls_signer_b64.init(key);
    }
    return detail::true_tls_signer_b64.sign_b64(data);
}

// =============================================================================
// Warm-up Functions
// =============================================================================

/**
 * Warm up all HMAC signing paths - call once at startup per thread
 * This ensures all code paths and caches are hot for first real order
 */
inline void warmup_hmac_ultra(std::string_view api_secret) {
    constexpr char dummy[] = "warmup_payload_12345678901234567890123456789012345678901234567890";

    // Warm up ultra-fast hex signer
    [[maybe_unused]] auto h1 = hmac_sha256_hex_ultra(api_secret, dummy);

    // Warm up ultra-fast base64 signer
    [[maybe_unused]] auto h2 = hmac_sha256_b64_ultra(api_secret, dummy);

    // Do a second round to ensure branch predictors are trained
    [[maybe_unused]] auto h3 = hmac_sha256_hex_ultra(api_secret, dummy);
    [[maybe_unused]] auto h4 = hmac_sha256_b64_ultra(api_secret, dummy);
}

} // namespace auth
