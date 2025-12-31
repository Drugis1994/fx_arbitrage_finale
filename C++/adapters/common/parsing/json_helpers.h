#pragma once
// =============================================================================
// Safe JSON Parsing Helpers for Exchange Adapters
// =============================================================================
// Wraps nlohmann::json::parse with exception handling.
// Returns std::optional<json> for safe value-or-nothing semantics.
//
// Zero runtime overhead - all functions are inline.
// No behavior changes - same logic, just consolidated.

#include <nlohmann/json.hpp>
#include <optional>
#include <string>
#include "utils/logger.h"

namespace adapter {
namespace json_helpers {

using json = nlohmann::json;

// -----------------------------------------------------------------------------
// ParseResult - structured result with optional error message
// -----------------------------------------------------------------------------

struct ParseResult {
    std::optional<json> value;
    std::string error;

    explicit operator bool() const noexcept { return value.has_value(); }
    json& operator*() { return *value; }
    const json& operator*() const { return *value; }
    json* operator->() { return &*value; }
    const json* operator->() const { return &*value; }
};

// -----------------------------------------------------------------------------
// try_parse - Core parsing function, returns ParseResult
// -----------------------------------------------------------------------------

/**
 * Try to parse JSON, returning optional result.
 * No exceptions escape - all caught and converted to empty optional.
 *
 * Usage:
 *   auto result = try_parse(resp.body);
 *   if (!result) { log_error(..., result.error.c_str()); return; }
 *   auto& j = *result;
 */
[[nodiscard]] inline ParseResult try_parse(const std::string& body) noexcept {
    try {
        return {json::parse(body), {}};
    } catch (const json::parse_error& e) {
        return {std::nullopt, e.what()};
    } catch (const std::exception& e) {
        return {std::nullopt, e.what()};
    } catch (...) {
        return {std::nullopt, "unknown parse error"};
    }
}

// -----------------------------------------------------------------------------
// try_parse_logged - Parse with automatic error logging
// -----------------------------------------------------------------------------

/**
 * Try to parse JSON with logging on failure.
 * Convenience for common pattern: parse + log error + return nullopt.
 *
 * Usage:
 *   auto j = try_parse_logged(resp.body, "binance", "exchangeInfo");
 *   if (!j) return;
 *   // use *j or j->
 */
[[nodiscard]] inline std::optional<json> try_parse_logged(
    const std::string& body,
    const char* venue,
    const char* operation) noexcept
{
    auto result = try_parse(body);
    if (!result) {
        log_error(venue, (std::string(operation) + "_parse_error").c_str(),
                  "%s", result.error.c_str());
    }
    return std::move(result.value);
}

// -----------------------------------------------------------------------------
// parse_or_empty - Fire-and-forget parsing (returns empty object on failure)
// -----------------------------------------------------------------------------

/**
 * Parse JSON or return empty object.
 * Useful when you want to silently ignore parse failures.
 */
[[nodiscard]] inline json parse_or_empty(const std::string& body) noexcept {
    auto result = try_parse(body);
    return result ? std::move(*result) : json{};
}

} // namespace json_helpers
} // namespace adapter
