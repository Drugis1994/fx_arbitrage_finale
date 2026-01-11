#pragma once
// =============================================================================
// SimdJSON Helpers - Common JSON parsing utilities
// =============================================================================
//
// DRY CONSOLIDATION: Replaces ~120 lines of duplicated JSON parsing lambdas.
//
// Provides type-safe extraction of values from simdjson documents.
// Handles both DOM and On-Demand APIs consistently.
//
// Usage:
//   #include "parsing/simdjson_helpers.h"
//
//   // DOM API
//   double price = sj::get_double(element, "price");
//   int64_t qty = sj::get_int64(element, "qty");
//   std::string_view sym = sj::get_string(element, "symbol");
//
//   // On-Demand API
//   double px = sj::od_get_double(value);
//

#include "parsing/fast_parser.h"
#include <simdjson.h>
#include <string_view>
#include <cstdint>

namespace adapter {
namespace sj {

// =============================================================================
// DOM API Helpers
// =============================================================================

// Get double from element (handles both number and string formats)
[[gnu::always_inline]]
inline double get_double(simdjson::dom::element& e, const char* key) {
    auto field = e[key];
    if (field.error()) return 0.0;

    // Try direct double first
    double val = 0.0;
    if (!field.get_double().get(val)) {
        return val;
    }

    // Fallback: string -> double (many exchanges send numbers as strings)
    std::string_view sv;
    if (!field.get_string().get(sv)) {
        fast_parse::parse_double(sv, val);
    }
    return val;
}

// Get double from element (direct element, no key lookup)
[[gnu::always_inline]]
inline double get_double(simdjson::dom::element& e) {
    double val = 0.0;
    if (!e.get_double().get(val)) {
        return val;
    }
    std::string_view sv;
    if (!e.get_string().get(sv)) {
        fast_parse::parse_double(sv, val);
    }
    return val;
}

// Get int64 from element (handles both number and string formats)
[[gnu::always_inline]]
inline int64_t get_int64(simdjson::dom::element& e, const char* key) {
    auto field = e[key];
    if (field.error()) return 0;

    int64_t val = 0;
    if (!field.get_int64().get(val)) {
        return val;
    }

    std::string_view sv;
    if (!field.get_string().get(sv)) {
        fast_parse::parse_int64(sv, val);
    }
    return val;
}

// Get uint64 from element
[[gnu::always_inline]]
inline uint64_t get_uint64(simdjson::dom::element& e, const char* key) {
    auto field = e[key];
    if (field.error()) return 0;

    uint64_t val = 0;
    if (!field.get_uint64().get(val)) {
        return val;
    }

    std::string_view sv;
    if (!field.get_string().get(sv)) {
        fast_parse::parse_uint64(sv, val);
    }
    return val;
}

// Get string_view from element (returns empty on error)
[[gnu::always_inline]]
inline std::string_view get_string(simdjson::dom::element& e, const char* key) {
    std::string_view sv;
    auto field = e[key];
    if (!field.error()) {
        (void)field.get_string().get(sv);
    }
    return sv;
}

// Get bool from element
[[gnu::always_inline]]
inline bool get_bool(simdjson::dom::element& e, const char* key, bool default_val = false) {
    auto field = e[key];
    if (field.error()) return default_val;

    bool val = default_val;
    if (!field.get_bool().get(val)) {
        return val;
    }

    // Some APIs send "true"/"false" as strings
    std::string_view sv;
    if (!field.get_string().get(sv)) {
        return sv == "true" || sv == "1";
    }
    return default_val;
}

// =============================================================================
// On-Demand API Helpers
// =============================================================================

// Get double from on-demand value (handles both number and string)
[[gnu::always_inline]]
inline double od_get_double(simdjson::ondemand::value& v) {
    double val = 0.0;
    auto d = v.get_double();
    if (!d.error()) {
        return d.value_unsafe();
    }
    auto s = v.get_string();
    if (!s.error()) {
        fast_parse::parse_double(s.value_unsafe(), val);
    }
    return val;
}

// Get double from on-demand value (rvalue)
[[gnu::always_inline]]
inline double od_get_double(simdjson::ondemand::value&& v) {
    double val = 0.0;
    auto d = v.get_double();
    if (!d.error()) {
        return d.value_unsafe();
    }
    auto s = v.get_string();
    if (!s.error()) {
        fast_parse::parse_double(s.value_unsafe(), val);
    }
    return val;
}

// Get uint64 from on-demand value
[[gnu::always_inline]]
inline uint64_t od_get_uint64(simdjson::ondemand::value& v) {
    uint64_t val = 0;
    auto u = v.get_uint64();
    if (!u.error()) {
        return u.value_unsafe();
    }
    auto s = v.get_string();
    if (!s.error()) {
        fast_parse::parse_uint64(s.value_unsafe(), val);
    }
    return val;
}

// Get int64 from on-demand value
[[gnu::always_inline]]
inline int64_t od_get_int64(simdjson::ondemand::value& v) {
    int64_t val = 0;
    auto i = v.get_int64();
    if (!i.error()) {
        return i.value_unsafe();
    }
    auto s = v.get_string();
    if (!s.error()) {
        fast_parse::parse_int64(s.value_unsafe(), val);
    }
    return val;
}

// Get string from on-demand value
[[gnu::always_inline]]
inline std::string_view od_get_string(simdjson::ondemand::value& v) {
    auto s = v.get_string();
    if (!s.error()) {
        return s.value_unsafe();
    }
    return {};
}

// Get string from on-demand value (rvalue)
[[gnu::always_inline]]
inline std::string_view od_get_string(simdjson::ondemand::value&& v) {
    auto s = v.get_string();
    if (!s.error()) {
        return s.value_unsafe();
    }
    return {};
}

// Get string from on-demand result
[[gnu::always_inline]]
inline std::string_view od_get_string(simdjson::simdjson_result<simdjson::ondemand::value> v) {
    if (v.error()) {
        return {};
    }
    auto val = v.value_unsafe();
    auto s = val.get_string();
    if (!s.error()) {
        return s.value_unsafe();
    }
    return {};
}

// =============================================================================
// Array Level Parsing Helpers
// =============================================================================
// Many exchanges send orderbook levels as [price, qty, ...] arrays

// Parse [price, qty] from DOM array element
[[gnu::always_inline]]
inline std::pair<double, double> parse_level_dom(simdjson::dom::element& lvl) {
    double px = 0.0, qty = 0.0;
    if (!lvl.is_array()) return {px, qty};

    auto arr = lvl.get_array().value();
    auto it = arr.begin();
    if (it != arr.end()) {
        simdjson::dom::element e = *it;
        px = get_double(e);
        ++it;
        if (it != arr.end()) {
            simdjson::dom::element e2 = *it;
            qty = get_double(e2);
        }
    }
    return {px, qty};
}

// Parse [price, qty] from on-demand array
// Note: Consumes the array, can only be called once per array
template<typename ArrayType>
[[gnu::always_inline]]
inline std::pair<double, double> parse_level_od(ArrayType&& arr) {
    double px = 0.0, qty = 0.0;
    auto it = arr.begin();
    if (it != arr.end()) {
        auto px_result = (*it).get_string();
        if (!px_result.error()) {
            fast_parse::parse_double(px_result.value_unsafe(), px);
        }
        ++it;
        if (it != arr.end()) {
            auto qty_result = (*it).get_string();
            if (!qty_result.error()) {
                fast_parse::parse_double(qty_result.value_unsafe(), qty);
            }
        }
    }
    return {px, qty};
}

// =============================================================================
// Response Validation Helpers
// =============================================================================

// Check if response has success code (varies by exchange)
// Binance: no code field on success, or code=0
// OKX: code="0"
// Bybit: retCode=0
// Kraken: error=[]
[[gnu::always_inline]]
inline bool is_success_binance(simdjson::dom::element& doc) {
    // Binance doesn't include "code" on success, or code=0
    auto code = doc["code"];
    if (code.error()) return true;  // No code field = success

    int64_t c = 0;
    if (!code.get_int64().get(c)) {
        return c == 0;
    }
    return true;  // Assume success if can't parse code
}

[[gnu::always_inline]]
inline bool is_success_okx(simdjson::dom::element& doc) {
    std::string_view code = get_string(doc, "code");
    return code == "0";
}

[[gnu::always_inline]]
inline bool is_success_bybit(simdjson::dom::element& doc) {
    int64_t code = get_int64(doc, "retCode");
    return code == 0;
}

[[gnu::always_inline]]
inline bool is_success_kraken(simdjson::dom::element& doc) {
    auto err = doc["error"];
    if (err.error()) return true;

    simdjson::dom::array err_arr;
    if (!err.get_array().get(err_arr)) {
        return err_arr.size() == 0;
    }
    return true;
}

}  // namespace sj
}  // namespace adapter
