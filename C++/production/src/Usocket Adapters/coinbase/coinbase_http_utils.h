#pragma once

#include "http/us_http_client.h"
#include "core/config/params.h"
#include <string>
#include <vector>

namespace adapter {
namespace coinbase {

inline const std::vector<std::string>& auth_headers(const std::string& jwt) {
    thread_local std::vector<std::string> headers;
    if (headers.size() < 2) {
        headers.resize(2);
    }
    headers[0].assign("Authorization: Bearer ");
    headers[0].append(jwt);
    headers[1].assign("Content-Type: application/json");
    return headers;
}

inline const HttpOptions& http_opts() {
    static const HttpOptions opts = {
        .connect_timeout_ms = params::venues::coinbase::CONNECT_TIMEOUT_MS,
        .request_timeout_ms = params::venues::coinbase::REQUEST_TIMEOUT_MS,
        .verify_tls = true,
        .verbose = false,
        // Coinbase Advanced Trade docs do not mention HTTP/2; force HTTP/1.1 to avoid
        // observed ALPN/HTTP2 negotiation failures with api.coinbase.com (verified 2025-01).
        .force_http11 = true
    };
    return opts;
}

} // namespace coinbase
} // namespace adapter
