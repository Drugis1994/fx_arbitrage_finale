#include "coinbase_constants.h"
#include "coinbase_http_utils.h"
#include "auth/jwt_es256.h"
#include "config/config.h"
#include "http/us_http_client.h"
#include "utils/logger.h"

#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <map>
#include <string>
#include <thread>
#include <vector>

namespace {

struct Endpoint {
    const char* name;
    const char* method;
    const char* path;
};

struct Stats {
    uint64_t ok{0};
    uint64_t fail{0};
    std::map<long, uint64_t> status_counts;
};

std::string body_preview(const std::string& body, size_t max_len) {
    std::string out;
    out.reserve(std::min(body.size(), max_len));
    for (char c : body) {
        if (out.size() >= max_len) break;
        if (c == '\n' || c == '\r' || c == '\t') {
            out.push_back(' ');
        } else if (static_cast<unsigned char>(c) >= 32 || c == ' ') {
            out.push_back(c);
        }
    }
    return out;
}

bool call_endpoint(const Endpoint& ep,
                   const std::string& rest_url,
                   const std::string& api_key,
                   EVP_PKEY* ec_key,
                   Stats& stats) {
    std::string jwt = auth::create_cdp_jwt(ec_key, api_key, rest_url, ep.method, ep.path);
    if (jwt.empty()) {
        fprintf(stderr, "smoke: %s jwt_failed\n", ep.name);
        stats.fail++;
        return false;
    }

    std::string url = rest_url + ep.path;
    const auto& headers = adapter::coinbase::auth_headers(jwt);

    HttpResponse resp;
    int ret = us_http_get(url.c_str(), headers, resp, adapter::coinbase::http_opts());
    stats.status_counts[resp.status]++;
    if (ret == 0 && resp.status == params::http::STATUS_OK) {
        stats.ok++;
        return true;
    }

    stats.fail++;
    std::string preview = body_preview(resp.body, params::buffers::HTTP_BODY_PREVIEW_CHARS);
    fprintf(stderr, "smoke: %s fail ret=%d status=%ld body=%s\n",
            ep.name, ret, resp.status, preview.c_str());
    return false;
}

} // namespace

int main() {
    load_dotenv_env();

    const char* api_key = std::getenv("COINBASE_API_KEY");
    const char* api_secret = std::getenv("COINBASE_API_SECRET");
    if (!api_key || !*api_key || !api_secret || !*api_secret) {
        fprintf(stderr, "smoke: missing COINBASE_API_KEY or COINBASE_API_SECRET\n");
        return 1;
    }

    const char* rest_env = std::getenv("COINBASE_REST_URL");
    std::string rest_url = rest_env && *rest_env ? rest_env : adapter::coinbase::kRestBaseUrl;

    EVP_PKEY* ec_key = auth::parse_ec_private_key(api_secret);
    if (!ec_key) {
        fprintf(stderr, "smoke: EC key parse failed\n");
        return 1;
    }

    std::vector<Endpoint> endpoints = {
        {"time", "GET", adapter::coinbase::kPathTime},
        {"accounts", "GET", adapter::coinbase::kPathAccounts},
        {"orders", "GET", adapter::coinbase::kPathOrdersHistoricalBatch},
        {"transaction_summary", "GET", adapter::coinbase::kPathTransactionSummary},
    };

    std::vector<Stats> stats(endpoints.size());
    auto start = std::chrono::steady_clock::now();
    auto end = start + std::chrono::seconds(60);
    size_t idx = 0;
    while (std::chrono::steady_clock::now() < end) {
        const size_t ep_idx = idx % endpoints.size();
        call_endpoint(endpoints[ep_idx], rest_url, api_key, ec_key, stats[ep_idx]);
        idx++;
        std::this_thread::sleep_for(std::chrono::milliseconds(200));
    }

    fprintf(stderr, "\ncoinbase_rest_smoke summary (60s):\n");
    for (size_t i = 0; i < endpoints.size(); ++i) {
        const auto& ep = endpoints[i];
        const auto& st = stats[i];
        fprintf(stderr, "  %s: ok=%llu fail=%llu\n",
                ep.name,
                static_cast<unsigned long long>(st.ok),
                static_cast<unsigned long long>(st.fail));
        if (!st.status_counts.empty()) {
            fprintf(stderr, "    statuses:");
            for (const auto& [code, count] : st.status_counts) {
                fprintf(stderr, " %ld=%llu", code,
                        static_cast<unsigned long long>(count));
            }
            fprintf(stderr, "\n");
        }
    }

    EVP_PKEY_free(ec_key);
    return 0;
}
