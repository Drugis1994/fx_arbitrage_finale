#pragma once
// HMAC-SHA512 authentication utilities
// Used by: Gate.io, Kraken

#include <string>
#include <vector>
#include <openssl/hmac.h>
#include <openssl/evp.h>
#include <openssl/bio.h>
#include <openssl/buffer.h>
#include "digest_utils.h"
#include "fast_base64.h"

namespace auth {

// Base64 encode raw bytes
inline std::string base64_encode(const unsigned char *data, size_t len) {
    BIO *bio = BIO_new(BIO_s_mem());
    BIO *b64 = BIO_new(BIO_f_base64());
    BIO_set_flags(b64, BIO_FLAGS_BASE64_NO_NL);
    bio = BIO_push(b64, bio);
    BIO_write(bio, data, static_cast<int>(len));
    BIO_flush(bio);
    BUF_MEM *bptr;
    BIO_get_mem_ptr(bio, &bptr);
    std::string result(bptr->data, bptr->length);
    BIO_free_all(bio);
    return result;
}

// Base64 decode to bytes
inline std::vector<unsigned char> base64_decode(const std::string &encoded) {
    BIO *bio = BIO_new_mem_buf(encoded.data(), static_cast<int>(encoded.size()));
    BIO *b64 = BIO_new(BIO_f_base64());
    BIO_set_flags(b64, BIO_FLAGS_BASE64_NO_NL);
    bio = BIO_push(b64, bio);

    std::vector<unsigned char> result(encoded.size());
    int len = BIO_read(bio, result.data(), static_cast<int>(result.size()));
    BIO_free_all(bio);

    if (len <= 0) return {};
    result.resize(static_cast<size_t>(len));
    return result;
}

// HMAC-SHA512 with hex output (lowercase)
// Used by: Gate.io
inline std::string hmac_sha512_hex(const std::string &key, const std::string &data) {
    unsigned char md[EVP_MAX_MD_SIZE];
    unsigned int md_len = 0;
    HMAC(EVP_sha512(), key.data(), static_cast<int>(key.size()),
         reinterpret_cast<const unsigned char *>(data.data()), data.size(), md, &md_len);

    static const char *hex = "0123456789abcdef";
    std::string out;
    out.resize(md_len * 2);
    for (unsigned int i = 0; i < md_len; ++i) {
        out[2 * i] = hex[(md[i] >> 4) & 0xF];
        out[2 * i + 1] = hex[md[i] & 0xF];
    }
    return out;
}

// HMAC-SHA512 with hex output (thread-local, zero allocation)
[[gnu::always_inline, nodiscard]]
inline std::string_view hmac_sha512_hex_ultra(std::string_view key, std::string_view data) {
    unsigned char md[EVP_MAX_MD_SIZE];
    unsigned int md_len = 0;
    HMAC(EVP_sha512(), key.data(), static_cast<int>(key.size()),
         reinterpret_cast<const unsigned char *>(data.data()), data.size(), md, &md_len);

    static const char *hex = "0123456789abcdef";
    thread_local char out[129];
    for (unsigned int i = 0; i < md_len; ++i) {
        out[2 * i] = hex[(md[i] >> 4) & 0xF];
        out[2 * i + 1] = hex[md[i] & 0xF];
    }
    out[md_len * 2] = '\0';
    return {out, static_cast<size_t>(md_len) * 2};
}

// HMAC-SHA512 with base64 output
inline std::string hmac_sha512_base64(const std::string &key, const std::string &data) {
    unsigned char md[EVP_MAX_MD_SIZE];
    unsigned int md_len = 0;
    HMAC(EVP_sha512(), key.data(), static_cast<int>(key.size()),
         reinterpret_cast<const unsigned char *>(data.data()), data.size(), md, &md_len);
    return base64_encode(md, md_len);
}

// HMAC-SHA512 with base64 output (thread-local, zero allocation)
[[gnu::always_inline, nodiscard]]
inline std::string_view hmac_sha512_b64_ultra(std::string_view key, std::string_view data) {
    unsigned char md[EVP_MAX_MD_SIZE];
    unsigned int md_len = 0;
    HMAC(EVP_sha512(), key.data(), static_cast<int>(key.size()),
         reinterpret_cast<const unsigned char *>(data.data()), data.size(), md, &md_len);
    return base64_encode_fast(md, md_len);
}

// HMAC-SHA512 with raw bytes key (for base64-decoded secrets)
inline std::string hmac_sha512_base64(const std::vector<unsigned char> &key,
                                       const std::vector<unsigned char> &data) {
    unsigned char md[EVP_MAX_MD_SIZE];
    unsigned int md_len = 0;
    HMAC(EVP_sha512(), key.data(), static_cast<int>(key.size()),
         data.data(), data.size(), md, &md_len);
    return base64_encode(md, md_len);
}

// SHA256 hash (used by Kraken signature)
inline void sha256_hash(std::string_view data, unsigned char out[SHA256_BYTES]) {
    (void)digest_sha256(data, out);
}

// Kraken signature: HMAC-SHA512(base64_decode(secret), uri + SHA256(nonce + postdata))
// Returns base64 encoded signature
inline std::string kraken_sign(const std::string &secret_b64, const std::string &uri,
                               const std::string &nonce, const std::string &postdata) {
    // Decode base64 secret
    auto secret = base64_decode(secret_b64);
    if (secret.empty()) return "";

    // SHA256(nonce + postdata)
    unsigned char sha256_result[SHA256_BYTES];
    if (!digest_sha256_concat(nonce, postdata, sha256_result)) {
        return "";
    }

    // Build HMAC message: uri + sha256_hash
    std::vector<unsigned char> hmac_msg;
    hmac_msg.reserve(uri.size() + SHA256_BYTES);
    hmac_msg.insert(hmac_msg.end(), uri.begin(), uri.end());
    hmac_msg.insert(hmac_msg.end(), sha256_result, sha256_result + SHA256_BYTES);

    // HMAC-SHA512
    unsigned char hmac_result[EVP_MAX_MD_SIZE];
    unsigned int hmac_len = 0;
    HMAC(EVP_sha512(), secret.data(), static_cast<int>(secret.size()),
         hmac_msg.data(), hmac_msg.size(), hmac_result, &hmac_len);

    return base64_encode(hmac_result, hmac_len);
}

} // namespace auth
