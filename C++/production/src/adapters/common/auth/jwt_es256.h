#pragma once
// JWT ES256 authentication utilities
// Used by: Coinbase CDP

#include "core/config/params.h"
#include <string>
#include <vector>
#include <random>
#include <chrono>
#include <cstring>
#include <string_view>
#include <openssl/evp.h>
#include <openssl/pem.h>
#include <openssl/bio.h>
#include <openssl/ecdsa.h>
#include <openssl/err.h>

namespace auth {

// Base64url encode (no padding, url-safe characters)
inline std::string base64url_encode(const unsigned char *data, size_t len) {
    static const char table[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_";
    std::string result;
    result.reserve((len + 2) / 3 * 4);

    for (size_t i = 0; i < len; i += 3) {
        uint32_t n = static_cast<uint32_t>(data[i]) << 16;
        if (i + 1 < len) n |= static_cast<uint32_t>(data[i + 1]) << 8;
        if (i + 2 < len) n |= data[i + 2];

        result += table[(n >> 18) & 0x3F];
        result += table[(n >> 12) & 0x3F];
        if (i + 1 < len) result += table[(n >> 6) & 0x3F];
        if (i + 2 < len) result += table[n & 0x3F];
    }
    return result;
}

inline std::string base64url_encode(const std::string &s) {
    return base64url_encode(reinterpret_cast<const unsigned char *>(s.data()), s.size());
}

// Generate random hex nonce (UUID_HEX_LENGTH hex chars = 16 bytes)
inline std::string generate_nonce() {
    static constexpr char hex_chars[] = "0123456789abcdef";
    std::random_device rd;
    std::mt19937 gen(rd());
    constexpr size_t kHexCharsLen = sizeof(hex_chars) - 1;
    std::uniform_int_distribution<size_t> dis(0, kHexCharsLen - 1);

    constexpr size_t kNonceLen = params::buffers::UUID_HEX_LENGTH;
    char buf[params::buffers::UUID_BUFFER_SIZE];
    for (size_t i = 0; i < kNonceLen; ++i) {
        buf[i] = hex_chars[dis(gen)];
    }
    buf[kNonceLen] = '\0';
    return std::string(buf, kNonceLen);
}

inline void append_json_escaped(std::string &out, std::string_view value) {
    for (char c : value) {
        if (c == '"' || c == '\\') {
            out.push_back('\\');
        }
        out.push_back(c);
    }
}

inline void append_json_string_field(std::string &out, const char *key, std::string_view value, bool &first) {
    if (!first) out.push_back(',');
    first = false;
    out.push_back('"');
    out.append(key);
    out.append("\":\"");
    append_json_escaped(out, value);
    out.push_back('"');
}

inline void append_json_uint_field(std::string &out, const char *key, uint64_t value, bool &first) {
    if (!first) out.push_back(',');
    first = false;
    out.push_back('"');
    out.append(key);
    out.append("\":");
    out.append(std::to_string(value));
}

// Current time in seconds since epoch
inline uint64_t now_sec() {
    return static_cast<uint64_t>(
        std::chrono::duration_cast<std::chrono::seconds>(
            std::chrono::system_clock::now().time_since_epoch()
        ).count()
    );
}

// Parse PEM EC private key - handles both raw and escaped newlines
inline EVP_PKEY *parse_ec_private_key(const std::string &pem_str) {
    if (pem_str.empty()) {
        fprintf(stderr, "JWT: EC key is empty\n");
        return nullptr;
    }

    // Handle escaped newlines (\n as literal characters)
    std::string pem = pem_str;
    size_t pos = 0;
    while ((pos = pem.find("\\n", pos)) != std::string::npos) {
        pem.replace(pos, 2, "\n");
        pos += 1;
    }

    // Check for PEM headers
    bool has_ec_header = (pem.find("-----BEGIN EC PRIVATE KEY-----") != std::string::npos);
    bool has_pkcs8_header = (pem.find("-----BEGIN PRIVATE KEY-----") != std::string::npos);
    if (!has_ec_header && !has_pkcs8_header) {
        fprintf(stderr, "JWT: EC key missing PEM headers (expected BEGIN EC PRIVATE KEY or BEGIN PRIVATE KEY)\n");
        fprintf(stderr, "JWT: Key starts with: %.40s%s\n",
                pem.c_str(), pem.length() > 40 ? "..." : "");
        return nullptr;
    }

    BIO *bio = BIO_new_mem_buf(pem.data(), static_cast<int>(pem.size()));
    if (!bio) {
        fprintf(stderr, "JWT: Failed to create BIO\n");
        return nullptr;
    }

    EVP_PKEY *key = PEM_read_bio_PrivateKey(bio, nullptr, nullptr, nullptr);
    BIO_free(bio);

    if (!key) {
        unsigned long err = ERR_get_error();
        char err_buf[params::buffers::ERROR_BUFFER_SIZE];
        ERR_error_string_n(err, err_buf, sizeof(err_buf));
        fprintf(stderr, "JWT: Failed to parse EC key: %s\n", err_buf);
        fprintf(stderr, "JWT: Key length=%zu, has_ec=%d, has_pkcs8=%d\n",
                pem.length(), has_ec_header, has_pkcs8_header);
    }

    return key;
}

// Create JWT for Coinbase CDP authentication
// Returns empty string on failure
inline std::string create_cdp_jwt(EVP_PKEY *ec_key, const std::string &api_key,
                                   const std::string &rest_host,
                                   const std::string &method = "",
                                   const std::string &path = "") {
    if (!ec_key) return "";

    uint64_t now = now_sec();
    std::string nonce = generate_nonce();

    // JWT Header
    std::string header_json;
    header_json.reserve(128 + api_key.size() + nonce.size());
    bool first = true;
    header_json.push_back('{');
    append_json_string_field(header_json, "alg", "ES256", first);
    append_json_string_field(header_json, "typ", "JWT", first);
    append_json_string_field(header_json, "kid", api_key, first);
    append_json_string_field(header_json, "nonce", nonce, first);
    header_json.push_back('}');

    // JWT Payload
    std::string payload_json;
    payload_json.reserve(160 + api_key.size());
    first = true;
    payload_json.push_back('{');
    append_json_string_field(payload_json, "iss", "cdp", first);
    append_json_string_field(payload_json, "sub", api_key, first);
    append_json_uint_field(payload_json, "nbf", now, first);
    append_json_uint_field(payload_json, "exp", now + params::venues::coinbase::JWT_EXPIRY_SEC, first);

    // URI claim for REST requests
    // Format: "METHOD host/path" (no https:// prefix)
    if (!method.empty() && !path.empty()) {
        std::string host = rest_host;
        // Strip https:// or http:// prefix if present
        if (host.rfind("https://", 0) == 0) {
            host = host.substr(8);
        } else if (host.rfind("http://", 0) == 0) {
            host = host.substr(7);
        }
        append_json_string_field(payload_json, "uri", method + " " + host + path, first);
    }
    payload_json.push_back('}');

    // Encode header and payload
    std::string header_b64 = base64url_encode(header_json);
    std::string payload_b64 = base64url_encode(payload_json);
    std::string signing_input = header_b64 + "." + payload_b64;

    // Sign with ES256
    EVP_MD_CTX *md_ctx = EVP_MD_CTX_new();
    if (!md_ctx) return "";

    std::string jwt;

    if (EVP_DigestSignInit(md_ctx, nullptr, EVP_sha256(), nullptr, ec_key) != 1) {
        EVP_MD_CTX_free(md_ctx);
        return "";
    }

    if (EVP_DigestSignUpdate(md_ctx, signing_input.data(), signing_input.size()) != 1) {
        EVP_MD_CTX_free(md_ctx);
        return "";
    }

    size_t sig_len = 0;
    if (EVP_DigestSignFinal(md_ctx, nullptr, &sig_len) != 1) {
        EVP_MD_CTX_free(md_ctx);
        return "";
    }

    std::vector<unsigned char> der_sig(sig_len);
    if (EVP_DigestSignFinal(md_ctx, der_sig.data(), &sig_len) != 1) {
        EVP_MD_CTX_free(md_ctx);
        return "";
    }
    der_sig.resize(sig_len);
    EVP_MD_CTX_free(md_ctx);

    // Convert DER signature to raw R||S format (64 bytes for P-256)
    // DER format: 0x30 len 0x02 r_len r... 0x02 s_len s...
    const unsigned char *p = der_sig.data();
    ECDSA_SIG *ecdsa_sig = d2i_ECDSA_SIG(nullptr, &p, static_cast<long>(der_sig.size()));
    if (!ecdsa_sig) return "";

    const BIGNUM *r = nullptr, *s_bn = nullptr;
    ECDSA_SIG_get0(ecdsa_sig, &r, &s_bn);

    unsigned char raw_sig[64];
    std::memset(raw_sig, 0, 64);
    BN_bn2binpad(r, raw_sig, 32);
    BN_bn2binpad(s_bn, raw_sig + 32, 32);
    ECDSA_SIG_free(ecdsa_sig);

    std::string sig_b64 = base64url_encode(raw_sig, 64);
    jwt = signing_input + "." + sig_b64;

    return jwt;
}

// RAII wrapper for EVP_PKEY
class ECKey {
public:
    ECKey() : key_(nullptr) {}
    explicit ECKey(const std::string &pem) : key_(parse_ec_private_key(pem)) {}
    ~ECKey() { if (key_) EVP_PKEY_free(key_); }

    // Move only
    ECKey(ECKey &&other) noexcept : key_(other.key_) { other.key_ = nullptr; }
    ECKey &operator=(ECKey &&other) noexcept {
        if (this != &other) {
            if (key_) EVP_PKEY_free(key_);
            key_ = other.key_;
            other.key_ = nullptr;
        }
        return *this;
    }

    // No copy
    ECKey(const ECKey &) = delete;
    ECKey &operator=(const ECKey &) = delete;

    EVP_PKEY *get() const { return key_; }
    explicit operator bool() const { return key_ != nullptr; }

private:
    EVP_PKEY *key_;
};

} // namespace auth
