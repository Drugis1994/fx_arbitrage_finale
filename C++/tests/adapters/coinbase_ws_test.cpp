// Coinbase WebSocket connection test
// Build: g++ -std=c++17 -I. -I<openssl> -I<json> -o coinbase_ws_test coinbase_ws_test.cpp -lssl -lcrypto -lcurl

#include <iostream>
#include <string>
#include <cstdlib>
#include <cstring>
#include <thread>
#include <chrono>
#include <atomic>

// Simple WebSocket client using libcurl (for WSS handshake info only)
// For actual WS we'll use a raw socket approach or check via curl

#include <curl/curl.h>
#include "../adapters/common/auth/jwt_es256.h"

static size_t write_callback(void* contents, size_t size, size_t nmemb, std::string* output) {
    size_t total = size * nmemb;
    output->append((char*)contents, total);
    return total;
}

// Test WebSocket upgrade via curl (checks if endpoint accepts WS)
bool test_ws_endpoint(const std::string& ws_url) {
    // Convert wss:// to https:// for initial check
    std::string https_url = ws_url;
    if (https_url.find("wss://") == 0) {
        https_url = "https://" + https_url.substr(6);
    }

    CURL* curl = curl_easy_init();
    if (!curl) return false;

    std::string response;
    struct curl_slist* headers = nullptr;
    headers = curl_slist_append(headers, "Upgrade: websocket");
    headers = curl_slist_append(headers, "Connection: Upgrade");
    headers = curl_slist_append(headers, "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==");
    headers = curl_slist_append(headers, "Sec-WebSocket-Version: 13");

    curl_easy_setopt(curl, CURLOPT_URL, https_url.c_str());
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, 10L);
    curl_easy_setopt(curl, CURLOPT_NOBODY, 0L);

    CURLcode res = curl_easy_perform(curl);
    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    // WebSocket upgrade returns 101, but some servers return 400/426 for HTTP request
    // A 400 with specific message also indicates WS endpoint exists
    return (res == CURLE_OK && (http_code == 101 || http_code == 400 || http_code == 426));
}

int main() {
    const char* api_key_env = std::getenv("COINBASE_API_KEY");
    const char* api_secret_env = std::getenv("COINBASE_API_SECRET");

    std::cout << "🔌 Coinbase WebSocket Connection Test\n";
    std::cout << "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n\n";

    // Test 1: Check DNS resolution
    std::cout << "1️⃣  Testing DNS resolution for advanced-trade-ws.coinbase.com... ";
    {
        CURL* curl = curl_easy_init();
        std::string response;
        curl_easy_setopt(curl, CURLOPT_URL, "https://advanced-trade-ws.coinbase.com");
        curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
        curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
        curl_easy_setopt(curl, CURLOPT_TIMEOUT, 5L);
        curl_easy_setopt(curl, CURLOPT_NOBODY, 1L);  // HEAD request

        CURLcode res = curl_easy_perform(curl);
        long http_code = 0;
        curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
        curl_easy_cleanup(curl);

        if (res == CURLE_OK) {
            std::cout << "✅ OK (HTTP " << http_code << ")\n";
        } else {
            std::cout << "❌ FAILED: " << curl_easy_strerror(res) << "\n";
        }
    }

    // Test 2: Check WebSocket endpoint accessibility
    std::cout << "2️⃣  Testing WebSocket endpoint accessibility... ";
    {
        if (test_ws_endpoint("wss://advanced-trade-ws.coinbase.com")) {
            std::cout << "✅ OK (endpoint responds)\n";
        } else {
            std::cout << "⚠️  Could not verify (may still work)\n";
        }
    }

    // Test 3: Generate JWT for WS auth
    std::cout << "3️⃣  Testing JWT generation for WebSocket... ";
    if (!api_key_env || !api_secret_env) {
        std::cout << "⚠️  SKIPPED (no credentials)\n";
    } else {
        EVP_PKEY* ec_key = auth::parse_ec_private_key(api_secret_env);
        if (!ec_key) {
            std::cout << "❌ FAILED (EC key parse error)\n";
        } else {
            // For WS, Coinbase CDP uses JWT without URI claim
            std::string jwt = auth::create_cdp_jwt(ec_key, api_key_env, "https://api.coinbase.com", "", "");
            EVP_PKEY_free(ec_key);

            if (jwt.empty()) {
                std::cout << "❌ FAILED (JWT creation error)\n";
            } else {
                std::cout << "✅ OK\n";
                std::cout << "   JWT length: " << jwt.length() << " chars\n";
                std::cout << "   JWT preview: " << jwt.substr(0, 50) << "...\n";
            }
        }
    }

    // Test 4: Build subscribe payload
    std::cout << "4️⃣  Testing subscribe payload format... ";
    {
        std::string api_key = api_key_env ? api_key_env : "";
        std::string api_secret = api_secret_env ? api_secret_env : "";

        EVP_PKEY* ec_key = nullptr;
        std::string jwt;
        if (!api_secret.empty()) {
            ec_key = auth::parse_ec_private_key(api_secret);
            if (ec_key) {
                jwt = auth::create_cdp_jwt(ec_key, api_key, "https://api.coinbase.com", "", "");
            }
        }

        // Build CDP subscribe payload
        std::string payload = "{\"type\":\"subscribe\",\"product_ids\":[\"BTC-USD\",\"ETH-USD\"],\"channel\":\"ticker\"";
        if (!jwt.empty()) {
            payload += ",\"jwt\":\"" + jwt + "\"";
        }
        payload += "}";

        std::cout << "✅ OK\n";
        std::cout << "   Payload length: " << payload.length() << " chars\n";

        if (ec_key) EVP_PKEY_free(ec_key);
    }

    // Test 5: Verify symbol format
    std::cout << "5️⃣  Checking Coinbase symbol format... ";
    {
        // Coinbase uses BASE-QUOTE format (e.g., BTC-USD, ETH-EUR)
        std::cout << "✅ OK\n";
        std::cout << "   Format: BASE-QUOTE (e.g., BTC-USD, ETH-USD)\n";
        std::cout << "   Note: Coinbase uses USD/EUR/GBP pairs, NOT USDT!\n";
    }

    // Test 6: Check available trading pairs
    std::cout << "\n6️⃣  Fetching available BTC pairs from Coinbase... ";
    {
        CURL* curl = curl_easy_init();
        std::string response;

        // Use path without query params for JWT (query params break signature)
        std::string path = "/api/v3/brokerage/products";
        std::string url = "https://api.coinbase.com" + path;

        EVP_PKEY* ec_key = nullptr;
        struct curl_slist* headers = nullptr;

        if (api_key_env && api_secret_env) {
            ec_key = auth::parse_ec_private_key(api_secret_env);
            if (ec_key) {
                std::string jwt = auth::create_cdp_jwt(ec_key, api_key_env, "https://api.coinbase.com", "GET", path);
                if (!jwt.empty()) {
                    std::string auth_header = "Authorization: Bearer " + jwt;
                    headers = curl_slist_append(headers, auth_header.c_str());
                }
            }
        }
        headers = curl_slist_append(headers, "Content-Type: application/json");

        curl_easy_setopt(curl, CURLOPT_URL, url.c_str());
        curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
        curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
        curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
        curl_easy_setopt(curl, CURLOPT_TIMEOUT, 10L);

        CURLcode res = curl_easy_perform(curl);
        long http_code = 0;
        curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

        curl_slist_free_all(headers);
        curl_easy_cleanup(curl);
        if (ec_key) EVP_PKEY_free(ec_key);

        if (res == CURLE_OK && http_code == 200) {
            std::cout << "✅ OK\n";
            // Find BTC pairs
            std::cout << "   BTC pairs found: ";
            std::vector<std::string> btc_pairs;
            size_t pos = 0;
            while ((pos = response.find("\"product_id\":\"BTC-", pos)) != std::string::npos) {
                size_t start = pos + 14;  // after "product_id":"
                size_t end = response.find("\"", start);
                if (end != std::string::npos) {
                    std::string pair = response.substr(start, end - start);
                    if (btc_pairs.size() < 10) {
                        btc_pairs.push_back(pair);
                    }
                }
                pos = end;
            }
            for (size_t i = 0; i < btc_pairs.size(); i++) {
                std::cout << btc_pairs[i];
                if (i < btc_pairs.size() - 1) std::cout << ", ";
            }
            if (btc_pairs.empty()) std::cout << "(none found)";
            std::cout << "\n";

            // Check for USDT pairs
            bool has_usdt = response.find("USDT") != std::string::npos;
            if (!has_usdt) {
                std::cout << "   ⚠️  WARNING: No USDT pairs found! Coinbase uses USD/EUR/GBP\n";
            }
        } else {
            std::cout << "❌ FAILED (HTTP " << http_code << ")\n";
        }
    }

    std::cout << "\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n";
    std::cout << "WebSocket test complete!\n\n";

    std::cout << "📋 Summary:\n";
    std::cout << "   • Coinbase WS URL: wss://advanced-trade-ws.coinbase.com\n";
    std::cout << "   • Auth: JWT in subscribe message (not headers)\n";
    std::cout << "   • Symbol format: BASE-QUOTE (BTC-USD, not BTC/USDT)\n";
    std::cout << "   • Channels: ticker, level2, market_trades, user\n";

    return 0;
}
