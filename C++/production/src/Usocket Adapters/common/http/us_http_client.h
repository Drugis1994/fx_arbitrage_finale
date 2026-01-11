#pragma once

#include "adapters/common/http/http_client.h"

// Blocking HTTP helpers using µSockets (TLS + HTTP/1.1).
// Returns 0 on success (HTTP status stored in resp.status), nonzero on error.
int us_http_get(const std::string &url, const std::vector<std::string> &headers, HttpResponse &resp,
                const HttpOptions &opt = {});
int us_http_post(const std::string &url, const std::vector<std::string> &headers, const std::string &payload,
                 HttpResponse &resp, const HttpOptions &opt = {});
int us_http_put(const std::string &url, const std::vector<std::string> &headers, const std::string &payload,
                HttpResponse &resp, const HttpOptions &opt = {});
int us_http_delete(const std::string &url, const std::vector<std::string> &headers, HttpResponse &resp,
                   const HttpOptions &opt = {});

inline void us_http_warm_connection(const std::string &base_url) {
    HttpResponse resp;
    std::vector<std::string> endpoints = {"/api/v3/time", "/api/v5/public/time", "/v5/market/time", "/time"};
    for (const auto& ep : endpoints) {
        if (us_http_get(base_url + ep, {}, resp) == 0 && resp.status == params::http::STATUS_OK) {
            return;
        }
    }
    us_http_get(base_url, {}, resp);
}
