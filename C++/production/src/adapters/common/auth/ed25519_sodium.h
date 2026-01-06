#pragma once
/**
 * Ed25519 signing using libsodium (faster than OpenSSL on most platforms)
 *
 * libsodium's Ed25519 implementation is highly optimized with:
 * - Constant-time operations (security)
 * - SIMD optimizations (ARM NEON, x86 AVX2)
 * - ~30-40% faster than OpenSSL on Apple Silicon
 *
 * Usage:
 *   auth::Ed25519SodiumSigner signer(pem_key);
 *   std::string_view sig = signer.sign_sv(payload);
 *
 * Note: Requires libsodium to be linked (-lsodium)
 */

#include <string>
#include <string_view>
#include <cstring>
#include <sodium.h>
#include <openssl/evp.h>
#include <openssl/pem.h>
#include <openssl/bio.h>
#include "fast_base64.h"

namespace auth {

class Ed25519SodiumSigner {
public:
    explicit Ed25519SodiumSigner(const std::string& private_key_pem) {
        // Initialize libsodium (safe to call multiple times)
        if (sodium_init() < 0) {
            return;  // libsodium init failed
        }

        // Parse PEM to extract the raw 32-byte Ed25519 seed using OpenSSL
        if (!extract_seed_from_pem(private_key_pem)) {
            return;
        }

        // Generate libsodium keypair from seed
        // This creates the 64-byte secret key (seed || public_key)
        if (crypto_sign_seed_keypair(public_key_, secret_key_, seed_) != 0) {
            return;
        }

        valid_ = true;
    }

    ~Ed25519SodiumSigner() {
        // Securely wipe keys from memory
        sodium_memzero(seed_, sizeof(seed_));
        sodium_memzero(secret_key_, sizeof(secret_key_));
        sodium_memzero(public_key_, sizeof(public_key_));
    }

    // Non-copyable
    Ed25519SodiumSigner(const Ed25519SodiumSigner&) = delete;
    Ed25519SodiumSigner& operator=(const Ed25519SodiumSigner&) = delete;

    // Move-able
    Ed25519SodiumSigner(Ed25519SodiumSigner&& other) noexcept : valid_(other.valid_) {
        std::memcpy(seed_, other.seed_, sizeof(seed_));
        std::memcpy(secret_key_, other.secret_key_, sizeof(secret_key_));
        std::memcpy(public_key_, other.public_key_, sizeof(public_key_));
        other.valid_ = false;
        sodium_memzero(other.seed_, sizeof(other.seed_));
        sodium_memzero(other.secret_key_, sizeof(other.secret_key_));
        sodium_memzero(other.public_key_, sizeof(other.public_key_));
    }

    Ed25519SodiumSigner& operator=(Ed25519SodiumSigner&& other) noexcept {
        if (this != &other) {
            valid_ = other.valid_;
            std::memcpy(seed_, other.seed_, sizeof(seed_));
            std::memcpy(secret_key_, other.secret_key_, sizeof(secret_key_));
            std::memcpy(public_key_, other.public_key_, sizeof(public_key_));
            other.valid_ = false;
            sodium_memzero(other.seed_, sizeof(other.seed_));
            sodium_memzero(other.secret_key_, sizeof(other.secret_key_));
            sodium_memzero(other.public_key_, sizeof(other.public_key_));
        }
        return *this;
    }

    [[nodiscard]] bool is_valid() const { return valid_; }

    // FAST PATH: Sign and return string_view to thread-local buffer (zero-allocation)
    [[gnu::always_inline, nodiscard]]
    std::string_view sign_sv(std::string_view data) const {
        if (!valid_) [[unlikely]] return {};

        unsigned char sig[crypto_sign_BYTES];  // 64 bytes

        // libsodium's detached signature (no message prepended)
        if (crypto_sign_detached(sig, nullptr,
                                 reinterpret_cast<const unsigned char*>(data.data()),
                                 data.size(),
                                 secret_key_) != 0) [[unlikely]] {
            return {};
        }

        // Fast base64 encode
        return base64_encode_fast(sig, crypto_sign_BYTES);
    }

    // Convenience overload
    [[gnu::always_inline, nodiscard]]
    std::string_view sign_sv(const std::string& data) const {
        return sign_sv(std::string_view(data));
    }

    // Allocating version
    [[nodiscard]] std::string sign(const std::string& data) const {
        auto sv = sign_sv(data);
        return std::string(sv);
    }

    [[nodiscard]] std::string sign(std::string_view data) const {
        auto sv = sign_sv(data);
        return std::string(sv);
    }

private:
    bool extract_seed_from_pem(const std::string& pem) {
        // Use OpenSSL to parse the PEM and extract the raw key bytes
        BIO* bio = BIO_new_mem_buf(pem.data(), static_cast<int>(pem.size()));
        if (!bio) return false;

        EVP_PKEY* pkey = PEM_read_bio_PrivateKey(bio, nullptr, nullptr, nullptr);
        BIO_free(bio);

        if (!pkey) return false;

        // Verify it's Ed25519
        if (EVP_PKEY_id(pkey) != EVP_PKEY_ED25519) {
            EVP_PKEY_free(pkey);
            return false;
        }

        // Extract the raw private key (32-byte seed)
        size_t key_len = crypto_sign_SEEDBYTES;
        if (EVP_PKEY_get_raw_private_key(pkey, seed_, &key_len) != 1 ||
            key_len != crypto_sign_SEEDBYTES) {
            EVP_PKEY_free(pkey);
            return false;
        }

        EVP_PKEY_free(pkey);
        return true;
    }

    unsigned char seed_[crypto_sign_SEEDBYTES] = {0};           // 32 bytes
    unsigned char secret_key_[crypto_sign_SECRETKEYBYTES] = {0}; // 64 bytes (seed + pk)
    unsigned char public_key_[crypto_sign_PUBLICKEYBYTES] = {0}; // 32 bytes
    bool valid_ = false;
};

} // namespace auth
