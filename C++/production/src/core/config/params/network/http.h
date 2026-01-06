#pragma once

#include <cstddef>

namespace params {

// =============================================================================
// NETWORK - HTTP
// =============================================================================

namespace network {
    // Connection timeouts
    constexpr int    HTTP_CONNECT_TIMEOUT_MS = 2000;    // Fail fast on cold connection
    constexpr int    HTTP_REQUEST_TIMEOUT_MS = 5000;
    constexpr int    HFT_CONNECT_TIMEOUT_MS  = 1000;    // Cached connection
    constexpr int    HFT_REQUEST_TIMEOUT_MS  = 3000;

    // HTTP connection pool (pre-warmed connections)
    constexpr int    HTTP_POOL_CONNECT_MS    = 5000;    // Pool warmup connect timeout
    constexpr int    HTTP_POOL_REQUEST_MS    = 10000;   // Pool request timeout
    constexpr int    HTTP_POOL_CONNECTIONS   = 2;       // Connections per host

    // TCP keepalive settings
    constexpr int    TCP_KEEPIDLE_SEC        = 30;      // Idle time before first probe
    constexpr int    TCP_KEEPINTVL_SEC       = 15;      // Interval between probes
    constexpr int    DNS_CACHE_TIMEOUT_SEC   = 300;     // DNS cache duration (5 min)

    // Exchange-specific timeouts (fra API docs)
    constexpr int    COINBASE_CONNECT_MS     = 5000;    // LEGACY / UNUSED
    constexpr int    COINBASE_REQUEST_MS     = 10000;   // LEGACY / UNUSED

    // HTTP connection pool
    constexpr int    MAX_HANDLES_PER_HOST    = 16;      // Max curl handles per host
    constexpr size_t HOST_CACHE_SIZE         = 16;      // Lock-free host cache size
}

// =============================================================================
// HTTP - HTTP status codes and response handling
// =============================================================================

namespace http {
    // Standard HTTP status codes
    constexpr long STATUS_OK                  = 200;     // Success
    constexpr long STATUS_CREATED             = 201;     // Resource created
    constexpr long STATUS_NO_CONTENT          = 204;     // No content; LEGACY / UNUSED
    constexpr long STATUS_BAD_REQUEST         = 400;     // Bad request; LEGACY / UNUSED
    constexpr long STATUS_METHOD_NOT_ALLOWED  = 405;     // Method not allowed
    constexpr long STATUS_UNAUTHORIZED        = 401;     // Authentication required
    constexpr long STATUS_FORBIDDEN           = 403;     // Access denied
    constexpr long STATUS_NOT_FOUND           = 404;     // Resource not found
    constexpr long STATUS_RATE_LIMIT          = 429;     // Too Many Requests
    constexpr long STATUS_INTERNAL_ERROR      = 500;     // Server error
    constexpr long STATUS_BAD_GATEWAY         = 502;     // Bad gateway; LEGACY / UNUSED
    constexpr long STATUS_SERVICE_UNAVAILABLE = 503;     // Service unavailable
}

} // namespace params
