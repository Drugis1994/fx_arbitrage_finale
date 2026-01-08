#pragma once
// EVP-based SHA256/SHA512 digest helpers (avoid deprecated low-level SHA* APIs)

#include <cstddef>
#include <cstring>
#include <string_view>
#include <openssl/evp.h>

namespace auth {

constexpr size_t SHA256_BYTES = 32;
constexpr size_t SHA512_BYTES = 64;

inline EVP_MD_CTX* sha256_ctx() {
    thread_local EVP_MD_CTX* ctx = EVP_MD_CTX_new();
    return ctx;
}

inline EVP_MD_CTX* sha512_ctx() {
    thread_local EVP_MD_CTX* ctx = EVP_MD_CTX_new();
    return ctx;
}

[[nodiscard]] inline bool digest_sha256(std::string_view data,
                                        unsigned char out[SHA256_BYTES]) {
    EVP_MD_CTX* ctx = sha256_ctx();
    if (!ctx) {
        std::memset(out, 0, SHA256_BYTES);
        return false;
    }

    unsigned int len = 0;
    if (EVP_DigestInit_ex(ctx, EVP_sha256(), nullptr) != 1 ||
        EVP_DigestUpdate(ctx, data.data(), data.size()) != 1 ||
        EVP_DigestFinal_ex(ctx, out, &len) != 1) {
        std::memset(out, 0, SHA256_BYTES);
        return false;
    }

    return len == SHA256_BYTES;
}

[[nodiscard]] inline bool digest_sha256_concat(std::string_view a,
                                               std::string_view b,
                                               unsigned char out[SHA256_BYTES]) {
    EVP_MD_CTX* ctx = sha256_ctx();
    if (!ctx) {
        std::memset(out, 0, SHA256_BYTES);
        return false;
    }

    unsigned int len = 0;
    if (EVP_DigestInit_ex(ctx, EVP_sha256(), nullptr) != 1) {
        std::memset(out, 0, SHA256_BYTES);
        return false;
    }
    if (!a.empty() && EVP_DigestUpdate(ctx, a.data(), a.size()) != 1) {
        std::memset(out, 0, SHA256_BYTES);
        return false;
    }
    if (!b.empty() && EVP_DigestUpdate(ctx, b.data(), b.size()) != 1) {
        std::memset(out, 0, SHA256_BYTES);
        return false;
    }
    if (EVP_DigestFinal_ex(ctx, out, &len) != 1) {
        std::memset(out, 0, SHA256_BYTES);
        return false;
    }

    return len == SHA256_BYTES;
}

[[nodiscard]] inline bool digest_sha512(std::string_view data,
                                        unsigned char out[SHA512_BYTES]) {
    EVP_MD_CTX* ctx = sha512_ctx();
    if (!ctx) {
        std::memset(out, 0, SHA512_BYTES);
        return false;
    }

    unsigned int len = 0;
    if (EVP_DigestInit_ex(ctx, EVP_sha512(), nullptr) != 1 ||
        EVP_DigestUpdate(ctx, data.data(), data.size()) != 1 ||
        EVP_DigestFinal_ex(ctx, out, &len) != 1) {
        std::memset(out, 0, SHA512_BYTES);
        return false;
    }

    return len == SHA512_BYTES;
}

} // namespace auth
