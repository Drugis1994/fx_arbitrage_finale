#pragma once
/**
 * parsing_utils.h - Common Parsing Utilities for All Adapters
 *
 * Consolidates duplicate code across venue adapters:
 * - Thread-local simdjson parsers (hot path parsing)
 * - Number formatting utilities
 * - Common type aliases
 *
 * All functions are inline/thread_local for zero overhead.
 */

#include <simdjson.h>
#include <nlohmann/json.hpp>
#include <cmath>
#include <string_view>
#include "core/config/params.h"

namespace adapter {

// =============================================================================
// Common Type Aliases
// =============================================================================

using json = nlohmann::json;
using namespace simdjson;

// =============================================================================
// Thread-Local simdjson Parsers
// =============================================================================

/**
 * Get thread-local simdjson ondemand parser for hot path parsing.
 * Use this for performance-critical WebSocket message parsing.
 *
 * Example:
 *   auto& parser = adapter::get_ondemand_parser();
 *   padded_string padded(msg.data(), msg.size());
 *   ondemand::document doc;
 *   if (parser.iterate(padded).get(doc) == SUCCESS) { ... }
 */
[[nodiscard]] inline ondemand::parser& get_ondemand_parser() {
    thread_local ondemand::parser parser;
    return parser;
}

/**
 * Get thread-local simdjson DOM parser for non-hot-path parsing.
 * DOM parser is easier to use but slightly slower than ondemand.
 *
 * Example:
 *   auto& parser = adapter::get_dom_parser();
 *   dom::element doc = parser.parse(json_str);
 */
[[nodiscard]] inline dom::parser& get_dom_parser() {
    thread_local dom::parser parser;
    return parser;
}

// =============================================================================
// Quantity/Price Decimal Utilities
// =============================================================================

/**
 * Count the number of decimal places in a step size.
 * Used for formatting quantities and prices to exchange requirements.
 *
 * Example:
 *   count_decimals(0.001)   -> 3
 *   count_decimals(0.00001) -> 5
 *   count_decimals(1.0)     -> 0
 */
[[nodiscard]] inline int count_decimals(double step) {
    if (step <= 0.0 || step >= 1.0) return 0;
    int decimals = 0;
    while (step < 1.0 && decimals < params::buffers::MAX_DECIMAL_ITERATIONS) {
        step *= 10.0;
        decimals++;
    }
    return decimals;
}

/**
 * Round a quantity to the nearest step size.
 *
 * Example:
 *   round_to_step(0.12345, 0.001) -> 0.123
 */
[[nodiscard]] inline double round_to_step(double value, double step) {
    if (step <= 0.0) return value;
    return std::round(value / step) * step;
}

/**
 * Floor a quantity to the nearest step size (always round down).
 *
 * Example:
 *   floor_to_step(0.12345, 0.001) -> 0.123
 */
[[nodiscard]] inline double floor_to_step(double value, double step) {
    if (step <= 0.0) return value;
    return std::floor(value / step) * step;
}

// =============================================================================
// String Parsing Helpers
// =============================================================================

/**
 * Parse a double from simdjson element that may be string or number.
 * Many exchanges return numbers as strings in JSON.
 */
[[nodiscard]] inline bool parse_double(simdjson::ondemand::value val, double& out) {
    // Try as double first
    double d;
    if (val.get_double().get(d) == simdjson::SUCCESS) {
        out = d;
        return true;
    }
    // Try as string
    std::string_view sv;
    if (val.get_string().get(sv) == simdjson::SUCCESS) {
        char* end;
        out = std::strtod(sv.data(), &end);
        return end != sv.data();
    }
    return false;
}

/**
 * Parse a uint64 from simdjson element that may be string or number.
 */
[[nodiscard]] inline bool parse_u64(simdjson::ondemand::value val, uint64_t& out) {
    if (val.get_uint64().get(out) == simdjson::SUCCESS) {
        return true;
    }
    std::string_view sv;
    if (val.get_string().get(sv) == simdjson::SUCCESS) {
        char* end;
        out = std::strtoull(sv.data(), &end, 10);
        return end != sv.data();
    }
    return false;
}

} // namespace adapter
