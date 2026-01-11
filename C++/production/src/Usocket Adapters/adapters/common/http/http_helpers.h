#pragma once
// =============================================================================
// HTTP Response Checking Helpers for Exchange Adapters
// =============================================================================
// Consolidates common HTTP status checking, 429 backoff, and logging patterns.
//
// Zero runtime overhead - all functions are inline/templates.
// No behavior changes - same logic, just consolidated.

#include "http/http_client.h"
#include "utils/logger.h"
#include "core/config/params.h"
#include <utility>

namespace adapter {
namespace http_helpers {

// -----------------------------------------------------------------------------
// check_status - Basic status checking with optional 429 backoff
// -----------------------------------------------------------------------------

/**
 * Check HTTP response status with 429 backoff callback.
 *
 * Usage:
 *   if (!check_status(resp, 200, [this]{ backoff_on_429(); })) {
 *       log_error("binance", "failed", "status=%ld", resp.status);
 *       return -1;
 *   }
 */
template<typename BackoffFn>
[[nodiscard]] inline bool check_status(
    const HttpResponse& resp,
    long expected_status,
    BackoffFn&& backoff_fn) noexcept
{
    if (resp.status == expected_status) {
        return true;
    }
    if (resp.status == params::http::STATUS_RATE_LIMIT) {
        backoff_fn();
    }
    return false;
}

/**
 * Check HTTP response status (no backoff).
 */
[[nodiscard]] inline bool check_status(
    const HttpResponse& resp,
    long expected_status = params::http::STATUS_OK) noexcept
{
    return resp.status == expected_status;
}

// -----------------------------------------------------------------------------
// check_http_result - Combined curl return + status check
// -----------------------------------------------------------------------------

/**
 * Check both curl return code and HTTP status.
 *
 * Usage:
 *   int ret = http_get(url, headers, resp);
 *   if (!check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
 *       return;
 *   }
 */
template<typename BackoffFn>
[[nodiscard]] inline bool check_http_result(
    int curl_ret,
    const HttpResponse& resp,
    long expected_status,
    BackoffFn&& backoff_fn) noexcept
{
    if (curl_ret != 0) {
        return false;
    }
    return check_status(resp, expected_status, std::forward<BackoffFn>(backoff_fn));
}

/**
 * Check HTTP result without backoff.
 */
[[nodiscard]] inline bool check_http_result(
    int curl_ret,
    const HttpResponse& resp,
    long expected_status = params::http::STATUS_OK) noexcept
{
    return curl_ret == 0 && resp.status == expected_status;
}

// -----------------------------------------------------------------------------
// check_http_logged - Full check with logging
// -----------------------------------------------------------------------------

/**
 * Check HTTP response with logging on failure.
 * Combines: curl check + status check + 429 backoff + error logging.
 *
 * Usage:
 *   int ret = http_get(url, headers, resp);
 *   if (!check_http_logged(ret, resp, 200,
 *                          [this]{ backoff_on_429(); },
 *                          "binance", "exchangeInfo")) {
 *       return;
 *   }
 */
template<typename BackoffFn>
[[nodiscard]] inline bool check_http_logged(
    int curl_ret,
    const HttpResponse& resp,
    long expected_status,
    BackoffFn&& backoff_fn,
    const char* venue,
    const char* operation) noexcept
{
    if (check_http_result(curl_ret, resp, expected_status,
                          std::forward<BackoffFn>(backoff_fn))) {
        return true;
    }

    if (curl_ret != 0) {
        log_error(venue, (std::string(operation) + "_curl_failed").c_str(),
                  "curl_ret=%d", curl_ret);
    } else {
        log_error(venue, (std::string(operation) + "_failed").c_str(),
                  "status=%ld", resp.status);
    }
    return false;
}

/**
 * Check HTTP response with logging (no backoff).
 */
[[nodiscard]] inline bool check_http_logged(
    int curl_ret,
    const HttpResponse& resp,
    long expected_status,
    const char* venue,
    const char* operation) noexcept
{
    if (check_http_result(curl_ret, resp, expected_status)) {
        return true;
    }

    if (curl_ret != 0) {
        log_error(venue, (std::string(operation) + "_curl_failed").c_str(),
                  "curl_ret=%d", curl_ret);
    } else {
        log_error(venue, (std::string(operation) + "_failed").c_str(),
                  "status=%ld", resp.status);
    }
    return false;
}

} // namespace http_helpers
} // namespace adapter
