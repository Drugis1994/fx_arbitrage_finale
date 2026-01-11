#pragma once
// Ed25519 signing for Binance SBE
// See: https://developers.binance.com/docs/binance-spot-api-docs/web-socket-api/authentication
//
// Usage:
//   std::string private_key_pem = "-----BEGIN PRIVATE KEY-----\n...";
//   auth::Ed25519Signer signer(private_key_pem);
//   std::string signature = signer.sign(payload);

#include <string>
#include <memory>
#include <cstring>
#include <openssl/evp.h>
#include <openssl/pem.h>
#include <openssl/bio.h>
#include "core/config/params.h"

namespace auth {

class Ed25519Signer {
public:
    explicit Ed25519Signer(const std::string& private_key_pem) {
        // Load private key from PEM
        BIO* bio = BIO_new_mem_buf(private_key_pem.data(), static_cast<int>(private_key_pem.size()));
        if (!bio) return;

        EVP_PKEY* pkey = PEM_read_bio_PrivateKey(bio, nullptr, nullptr, nullptr);
        BIO_free(bio);

        if (!pkey) return;

        // Verify it's Ed25519
        if (EVP_PKEY_id(pkey) != EVP_PKEY_ED25519) {
            EVP_PKEY_free(pkey);
            return;
        }

        pkey_ = pkey;
    }

    ~Ed25519Signer() {
        if (pkey_) {
            EVP_PKEY_free(pkey_);
        }
    }

    // Non-copyable
    Ed25519Signer(const Ed25519Signer&) = delete;
    Ed25519Signer& operator=(const Ed25519Signer&) = delete;

    // Move-able
    Ed25519Signer(Ed25519Signer&& other) noexcept : pkey_(other.pkey_) {
        other.pkey_ = nullptr;
    }

    Ed25519Signer& operator=(Ed25519Signer&& other) noexcept {
        if (this != &other) {
            if (pkey_) EVP_PKEY_free(pkey_);
            pkey_ = other.pkey_;
            other.pkey_ = nullptr;
        }
        return *this;
    }

    [[nodiscard]] bool is_valid() const { return pkey_ != nullptr; }

    // Sign data and return base64-encoded signature
    [[nodiscard]] std::string sign(const std::string& data) const {
        if (!pkey_) return "";

        EVP_MD_CTX* ctx = EVP_MD_CTX_new();
        if (!ctx) return "";

        unsigned char sig[params::buffers::ED25519_SIGNATURE_SIZE];  // Ed25519 signature is always 64 bytes
        size_t sig_len = sizeof(sig);

        bool ok = EVP_DigestSignInit(ctx, nullptr, nullptr, nullptr, pkey_) == 1 &&
                  EVP_DigestSign(ctx, sig, &sig_len,
                                reinterpret_cast<const unsigned char*>(data.data()),
                                data.size()) == 1;

        EVP_MD_CTX_free(ctx);

        if (!ok || sig_len != params::buffers::ED25519_SIGNATURE_SIZE) return "";

        // Base64 encode
        return base64_encode(sig, sig_len);
    }

private:
    EVP_PKEY* pkey_ = nullptr;

    static std::string base64_encode(const unsigned char* data, size_t len) {
        BIO* bio = BIO_new(BIO_s_mem());
        BIO* b64 = BIO_new(BIO_f_base64());
        BIO_set_flags(b64, BIO_FLAGS_BASE64_NO_NL);
        bio = BIO_push(b64, bio);
        BIO_write(bio, data, static_cast<int>(len));
        BIO_flush(bio);

        BUF_MEM* bptr;
        BIO_get_mem_ptr(bio, &bptr);
        std::string result(bptr->data, bptr->length);
        BIO_free_all(bio);
        return result;
    }
};

} // namespace auth
