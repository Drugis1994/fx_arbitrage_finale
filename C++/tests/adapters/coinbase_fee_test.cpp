// Test Coinbase fee endpoint (CDP only)
// Usage: ./coinbase_fee_test

#include <iostream>
#include <string>
#include <vector>
#include <cstdlib>
#include <cstring>
#include <chrono>
#include <random>
#include <sstream>
#include <iomanip>
#include <openssl/evp.h>
#include <openssl/bio.h>
#include <openssl/ec.h>
#include <openssl/pem.h>
#include <openssl/err.h>
#include "../adapters/common/http/http_client.h"
#include "config/config.h"

static uint64_t now_sec() {
    return (uint64_t)std::chrono::duration_cast<std::chrono::seconds>(
        std::chrono::system_clock::now().time_since_epoch()).count();
}

// === CDP JWT Auth ===
static std::string base64url_encode(const unsigned char *data, size_t len) {
    static const char table[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_";
    std::string result;
    result.reserve((len + 2) / 3 * 4);
    for (size_t i = 0; i < len; i += 3) {
        uint32_t n = ((uint32_t)data[i]) << 16;
        if (i + 1 < len) n |= ((uint32_t)data[i + 1]) << 8;
        if (i + 2 < len) n |= data[i + 2];
        result += table[(n >> 18) & 0x3F];
        result += table[(n >> 12) & 0x3F];
        if (i + 1 < len) result += table[(n >> 6) & 0x3F];
        if (i + 2 < len) result += table[n & 0x3F];
    }
    return result;
}

static std::string base64url_encode(const std::string &s) {
    return base64url_encode((const unsigned char *)s.data(), s.size());
}

static std::string generate_nonce() {
    std::random_device rd;
    std::mt19937 gen(rd());
    std::uniform_int_distribution<> dis(0, 15);
    std::stringstream ss;
    for (int i = 0; i < 32; ++i) ss << std::hex << dis(gen);
    return ss.str();
}

static EVP_PKEY *parse_ec_key(const std::string &pem_str) {
    std::string pem = pem_str;
    size_t pos = 0;
    while ((pos = pem.find("\\n", pos)) != std::string::npos) {
        pem.replace(pos, 2, "\n");
        pos += 1;
    }
    BIO *bio = BIO_new_mem_buf(pem.data(), (int)pem.size());
    if (!bio) return nullptr;
    EVP_PKEY *key = PEM_read_bio_PrivateKey(bio, nullptr, nullptr, nullptr);
    BIO_free(bio);
    return key;
}

static std::string create_jwt(const std::string &api_key, EVP_PKEY *ec_key,
                              const std::string &method, const std::string &host,
                              const std::string &path) {
    if (!ec_key) return "";

    uint64_t now = now_sec();
    std::string nonce = generate_nonce();

    // Header
    std::string header = R"({"alg":"ES256","typ":"JWT","kid":")" + api_key + R"(","nonce":")" + nonce + R"("})";

    // Payload
    std::string uri = method + " " + host + path;
    std::string payload = R"({"iss":"cdp","sub":")" + api_key +
                          R"(","nbf":)" + std::to_string(now) +
                          R"(,"exp":)" + std::to_string(now + 120) +
                          R"(,"uri":")" + uri + R"("})";

    std::string header_b64 = base64url_encode(header);
    std::string payload_b64 = base64url_encode(payload);
    std::string signing_input = header_b64 + "." + payload_b64;

    // Sign with ES256
    EVP_MD_CTX *md_ctx = EVP_MD_CTX_new();
    if (!md_ctx) return "";

    if (EVP_DigestSignInit(md_ctx, nullptr, EVP_sha256(), nullptr, ec_key) != 1) {
        EVP_MD_CTX_free(md_ctx);
        return "";
    }
    if (EVP_DigestSignUpdate(md_ctx, signing_input.data(), signing_input.size()) != 1) {
        EVP_MD_CTX_free(md_ctx);
        return "";
    }

    size_t sig_len = 0;
    EVP_DigestSignFinal(md_ctx, nullptr, &sig_len);
    std::vector<unsigned char> der_sig(sig_len);
    EVP_DigestSignFinal(md_ctx, der_sig.data(), &sig_len);
    der_sig.resize(sig_len);
    EVP_MD_CTX_free(md_ctx);

    // Convert DER to raw R||S
    const unsigned char *p = der_sig.data();
    ECDSA_SIG *ecdsa_sig = d2i_ECDSA_SIG(nullptr, &p, (long)der_sig.size());
    if (!ecdsa_sig) return "";

    const BIGNUM *r = nullptr, *s_bn = nullptr;
    ECDSA_SIG_get0(ecdsa_sig, &r, &s_bn);
    unsigned char raw_sig[64];
    memset(raw_sig, 0, 64);
    BN_bn2binpad(r, raw_sig, 32);
    BN_bn2binpad(s_bn, raw_sig + 32, 32);
    ECDSA_SIG_free(ecdsa_sig);

    return signing_input + "." + base64url_encode(raw_sig, 64);
}

int main() {
    load_dotenv_env();

    std::cout << "=== Coinbase Fee Test ===\n\n";

    const char *api_key = std::getenv("COINBASE_API_KEY");
    const char *api_secret = std::getenv("COINBASE_API_SECRET");
    const char *rest_url = std::getenv("COINBASE_REST_URL");

    if (!api_key || !api_secret) {
        std::cerr << "Missing COINBASE_API_KEY or COINBASE_API_SECRET\n";
        return 1;
    }

    bool is_cdp = std::string(api_key).find("organizations/") == 0;
    if (!is_cdp) {
        std::cerr << "COINBASE_API_KEY must be a CDP key (organizations/...) for this test\n";
        return 1;
    }
    std::cout << "Mode: CDP (Advanced Trade)\n";
    std::cout << "API Key: " << std::string(api_key).substr(0, 30) << "...\n";

    std::string base_url = rest_url ? rest_url : "https://api.coinbase.com";
    std::cout << "REST URL: " << base_url << "\n\n";

    HttpResponse resp;
    int rc = -1;

    EVP_PKEY *ec_key = parse_ec_key(api_secret);
    if (!ec_key) {
        std::cerr << "Failed to parse EC private key\n";
        unsigned long err = ERR_get_error();
        char buf[256];
        ERR_error_string_n(err, buf, sizeof(buf));
        std::cerr << "OpenSSL error: " << buf << "\n";
        return 1;
    }
    std::cout << "EC key parsed successfully\n";

    std::string path = "/api/v3/brokerage/transaction_summary";
    std::string host = base_url;
    if (host.find("https://") == 0) host = host.substr(8);
    size_t slash = host.find('/');
    if (slash != std::string::npos) host = host.substr(0, slash);

    std::string jwt = create_jwt(api_key, ec_key, "GET", host, path);
    if (jwt.empty()) {
        std::cerr << "Failed to create JWT\n";
        EVP_PKEY_free(ec_key);
        return 1;
    }
    std::cout << "JWT created: " << jwt.substr(0, 50) << "...\n\n";

    std::string url = base_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    std::cout << "Calling: " << url << "\n\n";
    rc = http_get(url.c_str(), headers, resp);
    EVP_PKEY_free(ec_key);

    std::cout << "HTTP Status: " << resp.status << "\n";
    std::cout << "Response:\n" << resp.body << "\n\n";

    if (rc != 0 || resp.status != 200) {
        std::cerr << "Request failed!\n";
        return 1;
    }

    // Parse and display fees
    std::cout << "=== Parsed Fees ===\n";

    auto extract_rate = [&](const std::string &key) -> double {
        size_t pos = resp.body.find("\"" + key + "\"");
        if (pos == std::string::npos) return -1;
        size_t colon = resp.body.find(":", pos);
        size_t start = resp.body.find("\"", colon) + 1;
        size_t end = resp.body.find("\"", start);
        if (end == std::string::npos) return -1;
        return std::stod(resp.body.substr(start, end - start));
    };

    double taker = extract_rate("taker_fee_rate");
    double maker = extract_rate("maker_fee_rate");

    if (taker >= 0) std::cout << "Taker fee: " << taker << " (" << (taker * 10000) << " bps)\n";
    if (maker >= 0) std::cout << "Maker fee: " << maker << " (" << (maker * 10000) << " bps)\n";

    std::cout << "\nTest complete!\n";
    return 0;
}
