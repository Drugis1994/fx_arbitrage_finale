#pragma once
// =============================================================================
// Orderbook Parsing Utilities
// =============================================================================
// Consolidates common numeric parsing patterns used across all WebSocket handlers.
// Handles both simdjson DOM and OnDemand APIs.
//
// Zero runtime overhead - all functions are inline.

#include "parsing/fast_parser.h"
#include <simdjson.h>
#include <cstdint>
#include <string_view>

namespace adapter {
namespace ob_parse {

// -----------------------------------------------------------------------------
// DOM API parsers (for okx, kucoin, gateio, kraken, coinbase)
// -----------------------------------------------------------------------------

/**
 * Parse uint64 from DOM element (tries numeric first, then string).
 * Used for: sequenceStart, sequenceEnd, seqId, update_id, etc.
 */
[[nodiscard]] inline bool parse_u64(simdjson::dom::element elem, uint64_t* out) noexcept {
    if (!out) return false;
    uint64_t v = 0;
    if (!elem.get_uint64().get(v)) {
        *out = v;
        return true;
    }
    std::string_view sv;
    if (!elem.get_string().get(sv) && fast_parse::parse_uint64(sv, v)) {
        *out = v;
        return true;
    }
    return false;
}

/**
 * Parse int64 from DOM element (tries numeric first, then string).
 * Used for: prevSeqId (can be -1 for initial snapshot).
 */
[[nodiscard]] inline bool parse_i64(simdjson::dom::element elem, int64_t* out) noexcept {
    if (!out) return false;
    int64_t v = 0;
    if (!elem.get_int64().get(v)) {
        *out = v;
        return true;
    }
    std::string_view sv;
    if (!elem.get_string().get(sv) && fast_parse::parse_int64(sv, v)) {
        *out = v;
        return true;
    }
    return false;
}

/**
 * Parse double from DOM element (tries string first for precision).
 */
[[nodiscard]] inline bool parse_double(simdjson::dom::element elem, double* out) noexcept {
    if (!out) return false;
    std::string_view sv;
    if (!elem.get_string().get(sv)) {
        return fast_parse::parse_double(sv, *out);
    }
    double v = 0;
    if (!elem.get_double().get(v)) {
        *out = v;
        return true;
    }
    return false;
}

// -----------------------------------------------------------------------------
// OnDemand API parsers (for bybit)
// -----------------------------------------------------------------------------

/**
 * Parse uint64 from OnDemand value (tries numeric first, then string).
 */
[[nodiscard]] inline bool parse_u64_od(simdjson::ondemand::value v, uint64_t* out) noexcept {
    if (!out) return false;
    auto num_result = v.get_uint64();
    if (!num_result.error()) {
        *out = num_result.value_unsafe();
        return true;
    }
    auto str_result = v.get_string();
    if (!str_result.error()) {
        uint64_t parsed = 0;
        if (fast_parse::parse_uint64(str_result.value_unsafe(), parsed)) {
            *out = parsed;
            return true;
        }
    }
    return false;
}

/**
 * Parse int64 from OnDemand value.
 */
[[nodiscard]] inline bool parse_i64_od(simdjson::ondemand::value v, int64_t* out) noexcept {
    if (!out) return false;
    auto num_result = v.get_int64();
    if (!num_result.error()) {
        *out = num_result.value_unsafe();
        return true;
    }
    auto str_result = v.get_string();
    if (!str_result.error()) {
        int64_t parsed = 0;
        if (fast_parse::parse_int64(str_result.value_unsafe(), parsed)) {
            *out = parsed;
            return true;
        }
    }
    return false;
}

// -----------------------------------------------------------------------------
// Level parsing helpers [price, qty]
// -----------------------------------------------------------------------------

/**
 * Parse price/qty from DOM array element at index.
 * Usage: parse_level_price(level_arr, 0, &px);
 *        parse_level_qty(level_arr, 1, &qty);
 */
[[nodiscard]] inline bool parse_level_at(simdjson::dom::array arr, size_t idx, double* out) noexcept {
    if (!out) return false;
    size_t i = 0;
    for (auto elem : arr) {
        if (i == idx) {
            return parse_double(elem, out);
        }
        ++i;
    }
    return false;
}

/**
 * Parse [price, qty] level from DOM array.
 * Returns true if both values parsed successfully.
 */
[[nodiscard]] inline bool parse_level(simdjson::dom::array arr, double* px, double* qty) noexcept {
    size_t i = 0;
    bool have_px = false, have_qty = false;
    for (auto elem : arr) {
        if (i == 0) have_px = parse_double(elem, px);
        else if (i == 1) have_qty = parse_double(elem, qty);
        else break;
        ++i;
    }
    return have_px && have_qty;
}

} // namespace ob_parse
} // namespace adapter
