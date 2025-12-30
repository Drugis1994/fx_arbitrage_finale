#pragma once
// HMAC-SHA256 authentication utilities
// Used by: Binance, Bybit, OKX

#include <string>
#include <openssl/hmac.h>
#include <openssl/evp.h>
#include <openssl/bio.h>
#include <openssl/buffer.h>

namespace auth {

// HMAC-SHA256 with hex output (lowercase)
// Used by: Binance, Bybit
inline std::string hmac_sha256_hex(const std::string &key, const std::string &data) {
    unsigned char md[EVP_MAX_MD_SIZE];
    unsigned int md_len = 0;
    HMAC(EVP_sha256(), key.data(), static_cast<int>(key.size()),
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

// HMAC-SHA256 with base64 output
// Used by: OKX
inline std::string hmac_sha256_base64(const std::string &key, const std::string &data) {
    unsigned char md[EVP_MAX_MD_SIZE];
    unsigned int md_len = 0;
    HMAC(EVP_sha256(), key.data(), static_cast<int>(key.size()),
         reinterpret_cast<const unsigned char *>(data.data()), data.size(), md, &md_len);

    // Base64 encode
    BIO *bio = BIO_new(BIO_s_mem());
    BIO *b64 = BIO_new(BIO_f_base64());
    BIO_set_flags(b64, BIO_FLAGS_BASE64_NO_NL);
    bio = BIO_push(b64, bio);
    BIO_write(bio, md, static_cast<int>(md_len));
    BIO_flush(bio);

    BUF_MEM *bptr;
    BIO_get_mem_ptr(bio, &bptr);
    std::string result(bptr->data, bptr->length);
    BIO_free_all(bio);
    return result;
}

// Alias for shorter name
inline std::string hmac_sha256_b64(const std::string &key, const std::string &data) {
    return hmac_sha256_base64(key, data);
}

} // namespace auth
