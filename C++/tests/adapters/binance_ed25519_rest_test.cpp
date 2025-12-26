// Quick test to verify Ed25519 key works with Binance REST API
// Compile: c++ -std=c++23 -O2 -I. -I/opt/homebrew/include -L/opt/homebrew/lib -o binance_ed25519_rest_test binance_ed25519_rest_test.cpp -lssl -lcrypto -lcurl
// Run: source ../.env && ./binance_ed25519_rest_test

#include <iostream>
#include <string>
#include <cstdlib>
#include <chrono>
#include <sstream>
#include <iomanip>
#include <curl/curl.h>
#include "../adapters/common/auth/ed25519_sign.h"

static size_t write_callback(void* contents, size_t size, size_t nmemb, std::string* userp) {
    userp->append(static_cast<char*>(contents), size * nmemb);
    return size * nmemb;
}

int main() {
    const char* api_key = std::getenv("BINANCE_API_KEY");
    const char* ed25519_key = std::getenv("BINANCE_ED25519_PRIVATE_KEY");

    if (!api_key || !ed25519_key) {
        std::cerr << "Missing env vars. Run: source .env && ./binance_ed25519_rest_test\n";
        return 1;
    }

    std::cout << "=== Binance Ed25519 REST API Test ===\n\n";
    std::cout << "API Key: " << std::string(api_key).substr(0, 10) << "...\n";

    // Load Ed25519 key
    auth::Ed25519Signer signer(ed25519_key);
    if (!signer.is_valid()) {
        std::cerr << "Failed to load Ed25519 key!\n";
        return 1;
    }
    std::cout << "Ed25519 signer OK\n\n";

    // Get timestamp
    auto now = std::chrono::system_clock::now();
    auto ts = std::chrono::duration_cast<std::chrono::milliseconds>(now.time_since_epoch()).count();

    // Build query string
    std::string query = "timestamp=" + std::to_string(ts);

    // Sign with Ed25519
    std::string signature = signer.sign(query);
    std::cout << "Query: " << query << "\n";
    std::cout << "Signature: " << signature.substr(0, 30) << "...\n\n";

    // Build URL
    std::string url = "https://api.binance.com/api/v3/account?" + query + "&signature=" + signature;

    // Make request
    CURL* curl = curl_easy_init();
    if (!curl) {
        std::cerr << "CURL init failed\n";
        return 1;
    }

    std::string response;
    struct curl_slist* headers = nullptr;
    headers = curl_slist_append(headers, ("X-MBX-APIKEY: " + std::string(api_key)).c_str());

    curl_easy_setopt(curl, CURLOPT_URL, url.c_str());
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);

    std::cout << "Calling GET /api/v3/account...\n";
    CURLcode res = curl_easy_perform(curl);

    long http_code = 0;
    curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &http_code);

    curl_slist_free_all(headers);
    curl_easy_cleanup(curl);

    std::cout << "HTTP Status: " << http_code << "\n";
    if (http_code == 200) {
        std::cout << "SUCCESS! Ed25519 key works!\n";
        // Print first 200 chars of response
        std::cout << "Response (first 200 chars): " << response.substr(0, 200) << "...\n";
    } else {
        std::cout << "FAILED! Response:\n" << response << "\n";
    }

    return http_code == 200 ? 0 : 1;
}
