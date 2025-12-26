// Quick Coinbase CDP authentication test
// Build: g++ -std=c++17 -I.. -o coinbase_auth_test coinbase_auth_test.cpp -lssl -lcrypto -lcurl

#include <iostream>
#include <string>
#include <cstdlib>
#include <curl/curl.h>
#include "../adapters/common/auth/jwt_es256.h"

static size_t write_callback(void* contents, size_t size, size_t nmemb, std::string* output) {
    size_t total = size * nmemb;
    output->append((char*)contents, total);
    return total;
}

int main() {
    // Get credentials from environment
    const char* api_key_env = std::getenv("COINBASE_API_KEY");
    const char* api_secret_env = std::getenv("COINBASE_API_SECRET");

    if (!api_key_env || !api_secret_env) {
        std::cerr << "❌ Missing COINBASE_API_KEY or COINBASE_API_SECRET\n";
        std::cerr << "   Run: source .env && ./coinbase_auth_test\n";
        return 1;
    }

    std::string api_key = api_key_env;
    std::string api_secret = api_secret_env;

    std::cout << "🔐 Coinbase CDP Authentication Test\n";
    std::cout << "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n";
    std::cout << "API Key: " << api_key.substr(0, 50) << "...\n";

    // Check if CDP mode (key starts with organizations/)
    if (api_key.find("organizations/") != 0) {
        std::cerr << "❌ This test only supports CDP mode\n";
        return 1;
    }
    std::cout << "Mode: CDP (Advanced Trade)\n\n";

    // Parse EC key
    std::cout << "1️⃣  Parsing EC private key... ";
    EVP_PKEY* ec_key = auth::parse_ec_private_key(api_secret);
    if (!ec_key) {
        std::cout << "❌ FAILED\n";
        std::cerr << "   Could not parse EC private key from COINBASE_API_SECRET\n";
        return 1;
    }
    std::cout << "✅ OK\n";

    // Test 1: Public endpoint (no auth needed)
    std::cout << "\n2️⃣  Testing public endpoint (GET /api/v3/brokerage/time)... ";
    {
        CURL* curl = curl_easy_init();
        std::string response;

        curl_easy_setopt(curl, CURLOPT_URL, "https://api.coinbase.com/api/v3/brokerage/time");
        curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
        curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

        CURLcode res = curl_easy_perform(curl);
        long http_code = 0;
        curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
        curl_easy_cleanup(curl);

        if (res == CURLE_OK && http_code == 200) {
            std::cout << "✅ OK (HTTP " << http_code << ")\n";
            std::cout << "   Response: " << response.substr(0, 100) << "\n";
        } else {
            std::cout << "❌ FAILED (HTTP " << http_code << ")\n";
            std::cout << "   Response: " << response.substr(0, 200) << "\n";
        }
    }

    // Test 2: Authenticated endpoint - Products
    std::cout << "\n3️⃣  Testing authenticated endpoint (GET /api/v3/brokerage/products)... ";
    {
        std::string path = "/api/v3/brokerage/products";
        std::string jwt = auth::create_cdp_jwt(ec_key, api_key, "https://api.coinbase.com", "GET", path);

        if (jwt.empty()) {
            std::cout << "❌ JWT creation failed\n";
        } else {
            CURL* curl = curl_easy_init();
            std::string response;

            std::string url = "https://api.coinbase.com" + path;
            std::string auth_header = "Authorization: Bearer " + jwt;

            struct curl_slist* headers = nullptr;
            headers = curl_slist_append(headers, auth_header.c_str());
            headers = curl_slist_append(headers, "Content-Type: application/json");

            curl_easy_setopt(curl, CURLOPT_URL, url.c_str());
            curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
            curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
            curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

            CURLcode res = curl_easy_perform(curl);
            long http_code = 0;
            curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
            curl_easy_cleanup(curl);
            curl_slist_free_all(headers);

            if (res == CURLE_OK && http_code == 200) {
                std::cout << "✅ OK (HTTP " << http_code << ")\n";
                // Count products
                size_t count = 0;
                size_t pos = 0;
                while ((pos = response.find("\"product_id\"", pos)) != std::string::npos) {
                    count++;
                    pos++;
                }
                std::cout << "   Found ~" << count << " products\n";
            } else {
                std::cout << "❌ FAILED (HTTP " << http_code << ")\n";
                std::cout << "   Response: " << response.substr(0, 300) << "\n";
            }
        }
    }

    // Test 3: Authenticated endpoint - Accounts (requires trading permissions)
    std::cout << "\n4️⃣  Testing accounts endpoint (GET /api/v3/brokerage/accounts)... ";
    {
        std::string path = "/api/v3/brokerage/accounts";
        std::string jwt = auth::create_cdp_jwt(ec_key, api_key, "https://api.coinbase.com", "GET", path);

        if (jwt.empty()) {
            std::cout << "❌ JWT creation failed\n";
        } else {
            CURL* curl = curl_easy_init();
            std::string response;

            std::string url = "https://api.coinbase.com" + path;
            std::string auth_header = "Authorization: Bearer " + jwt;

            struct curl_slist* headers = nullptr;
            headers = curl_slist_append(headers, auth_header.c_str());
            headers = curl_slist_append(headers, "Content-Type: application/json");

            curl_easy_setopt(curl, CURLOPT_URL, url.c_str());
            curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
            curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
            curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

            CURLcode res = curl_easy_perform(curl);
            long http_code = 0;
            curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
            curl_easy_cleanup(curl);
            curl_slist_free_all(headers);

            if (res == CURLE_OK && http_code == 200) {
                std::cout << "✅ OK (HTTP " << http_code << ")\n";
                std::cout << "   Response: " << response.substr(0, 200) << "...\n";
            } else {
                std::cout << "❌ FAILED (HTTP " << http_code << ")\n";
                std::cout << "   Response: " << response << "\n";
            }
        }
    }

    // Test 4: Transaction summary (fees)
    std::cout << "\n5️⃣  Testing fees endpoint (GET /api/v3/brokerage/transaction_summary)... ";
    {
        std::string path = "/api/v3/brokerage/transaction_summary";
        std::string jwt = auth::create_cdp_jwt(ec_key, api_key, "https://api.coinbase.com", "GET", path);

        if (jwt.empty()) {
            std::cout << "❌ JWT creation failed\n";
        } else {
            CURL* curl = curl_easy_init();
            std::string response;

            std::string url = "https://api.coinbase.com" + path;
            std::string auth_header = "Authorization: Bearer " + jwt;

            struct curl_slist* headers = nullptr;
            headers = curl_slist_append(headers, auth_header.c_str());
            headers = curl_slist_append(headers, "Content-Type: application/json");

            curl_easy_setopt(curl, CURLOPT_URL, url.c_str());
            curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
            curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
            curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

            CURLcode res = curl_easy_perform(curl);
            long http_code = 0;
            curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);
            curl_easy_cleanup(curl);
            curl_slist_free_all(headers);

            if (res == CURLE_OK && http_code == 200) {
                std::cout << "✅ OK (HTTP " << http_code << ")\n";
                std::cout << "   Response: " << response.substr(0, 300) << "...\n";
            } else {
                std::cout << "❌ FAILED (HTTP " << http_code << ")\n";
                std::cout << "   Response: " << response << "\n";
            }
        }
    }

    EVP_PKEY_free(ec_key);

    std::cout << "\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n";
    std::cout << "Test complete!\n";

    return 0;
}
