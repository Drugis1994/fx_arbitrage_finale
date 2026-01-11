#pragma once
#include <string>
#include <vector>
#include "core/config/params.h"

struct HttpResponse
{
    long status = 0;
    std::string body;
};

struct HttpOptions
{
    long connect_timeout_ms = params::network::HTTP_CONNECT_TIMEOUT_MS;  // Fail fast on cold connection
    long request_timeout_ms = params::network::HTTP_REQUEST_TIMEOUT_MS;  // Exchange should respond in <1s
    bool verify_tls = true;
    bool verbose = false;
    bool force_http11 = false;        // Force HTTP/1.1 (for Coinbase CDP compatibility)
};

// HFT-optimized options for order execution (use with warmed connection)
inline HttpOptions hft_order_options() {
    return HttpOptions{
        .connect_timeout_ms = params::network::HFT_CONNECT_TIMEOUT_MS,  // Cached connection should be instant
        .request_timeout_ms = params::network::HFT_REQUEST_TIMEOUT_MS,  // Order should ack in <500ms
        .verify_tls = true,
        .verbose = false
    };
}

// Simple blocking HTTP helpers using libcurl.
// Returns 0 on success (HTTP status stored in resp.status), nonzero on curl error.
int http_get(const std::string &url, const std::vector<std::string> &headers, HttpResponse &resp, const HttpOptions &opt = {});
int http_post(const std::string &url, const std::vector<std::string> &headers, const std::string &payload, HttpResponse &resp, const HttpOptions &opt = {});
int http_put(const std::string &url, const std::vector<std::string> &headers, const std::string &payload, HttpResponse &resp, const HttpOptions &opt = {});
int http_delete(const std::string &url, const std::vector<std::string> &headers, HttpResponse &resp, const HttpOptions &opt = {});

// Warm TCP+TLS connection to an endpoint (call on startup for each venue's REST API)
// This establishes the connection so the first real order doesn't pay TLS handshake cost (~100-200ms)
inline void http_warm_connection(const std::string &base_url) {
    HttpResponse resp;
    // Most exchanges have a /time or /ping endpoint
    std::vector<std::string> endpoints = {"/api/v3/time", "/api/v5/public/time", "/v5/market/time", "/time"};
    for (const auto& ep : endpoints) {
        if (http_get(base_url + ep, {}, resp) == 0 && resp.status == params::http::STATUS_OK) {
            return;  // Connection warmed successfully
        }
    }
    // Fallback: just GET the base URL to establish connection
    http_get(base_url, {}, resp);
}
