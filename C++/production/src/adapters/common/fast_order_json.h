#pragma once
/**
 * fast_order_json.h - Ultra-Fast JSON Order Building for HFT
 *
 * Eliminates snprintf overhead (~100-200ns) by using direct memory writes.
 *
 * Key optimizations:
 * 1. Pre-computed static parts stored as compile-time strings
 * 2. Fast integer formatting using lookup tables
 * 3. Fast double formatting with minimal precision
 * 4. Zero heap allocation (writes to caller-provided buffer)
 *
 * Typical savings: 100-200ns per order vs snprintf
 */

#include <cstdint>
#include <cstring>
#include <cstdio>
#include <string_view>
#include "core/config/params.h"
#include "adapters/kraken/kraken_constants.h"

namespace fast_json {

// =============================================================================
// Thread-local buffer for debug callbacks (avoids heap allocation)
// =============================================================================

// Get null-terminated c_str from string_view using thread-local buffer
// IMPORTANT: Return value only valid until next call on same thread!
[[gnu::always_inline]]
inline const char* sv_to_cstr(std::string_view sv) {
    thread_local char tl_buf[params::buffers::FAST_ORDER_JSON_BUFFER];
    size_t len = sv.size();
    if (len >= sizeof(tl_buf)) len = sizeof(tl_buf) - 1;
    std::memcpy(tl_buf, sv.data(), len);
    tl_buf[len] = '\0';
    return tl_buf;
}

// =============================================================================
// Fast Integer to String (no snprintf, ~5ns vs ~50ns)
// =============================================================================

// Digit pairs for fast conversion
inline constexpr char DIGIT_PAIRS[201] =
    "00010203040506070809"
    "10111213141516171819"
    "20212223242526272829"
    "30313233343536373839"
    "40414243444546474849"
    "50515253545556575859"
    "60616263646566676869"
    "70717273747576777879"
    "80818283848586878889"
    "90919293949596979899";

// Fast uint64 to string, returns length written
[[gnu::always_inline]]
inline int u64_to_str(char* buf, uint64_t val) {
    if (val == 0) {
        buf[0] = '0';
        buf[1] = '\0';
        return 1;
    }

    char tmp[24];
    char* p = tmp + sizeof(tmp);
    *--p = '\0';

    while (val >= 100) {
        int idx = (val % 100) * 2;
        val /= 100;
        *--p = DIGIT_PAIRS[idx + 1];
        *--p = DIGIT_PAIRS[idx];
    }

    if (val >= 10) {
        int idx = val * 2;
        *--p = DIGIT_PAIRS[idx + 1];
        *--p = DIGIT_PAIRS[idx];
    } else {
        *--p = '0' + val;
    }

    int len = (tmp + sizeof(tmp) - 1) - p;
    std::memcpy(buf, p, len + 1);
    return len;
}

// =============================================================================
// Fast Double to String (for qty/price, ~20ns vs ~100ns for snprintf)
// =============================================================================

// Fast double to string with fixed decimal places, trimming trailing zeros
// Returns length written (excluding null terminator)
[[gnu::always_inline]]
inline int dbl_to_str(char* buf, double val, int max_decimals = params::buffers::MAX_DECIMAL_PLACES) {
    if (max_decimals > params::buffers::MAX_DECIMAL_PLACES) {
        max_decimals = params::buffers::MAX_DECIMAL_PLACES;
    }
    // Handle negative
    char* p = buf;
    if (val < 0) {
        *p++ = '-';
        val = -val;
    }

    // Integer part
    uint64_t int_part = static_cast<uint64_t>(val);
    int int_len = u64_to_str(p, int_part);
    p += int_len;

    // Fractional part
    double frac = val - int_part;
    if (frac > 0.0 && max_decimals > 0) {
        *p++ = '.';

        // Multiply to get decimal digits
        uint64_t scale = 1;
        for (int i = 0; i < max_decimals; ++i) {
            scale *= 10;
        }
        uint64_t frac_int = static_cast<uint64_t>(frac * static_cast<double>(scale) + 0.5);  // Round

        // Write digits
        char frac_buf[params::buffers::MAX_DECIMAL_PLACES + 1];
        for (int i = max_decimals - 1; i >= 0; --i) {
            frac_buf[i] = '0' + (frac_int % 10);
            frac_int /= 10;
        }
        frac_buf[max_decimals] = '\0';

        // Trim trailing zeros
        int frac_len = max_decimals;
        while (frac_len > 1 && frac_buf[frac_len - 1] == '0') {
            frac_len--;
        }

        std::memcpy(p, frac_buf, frac_len);
        p += frac_len;
    }

    *p = '\0';
    return static_cast<int>(p - buf);
}

// =============================================================================
// Fast JSON String Append (no bounds checking for speed)
// =============================================================================

// Append literal string (compile-time known length)
template<size_t N>
[[gnu::always_inline]]
inline char* append_lit(char* p, const char (&s)[N]) {
    std::memcpy(p, s, N - 1);
    return p + (N - 1);
}

// Append string with known length
[[gnu::always_inline]]
inline char* append_str(char* p, const char* s, size_t len) {
    std::memcpy(p, s, len);
    return p + len;
}

// Append null-terminated string
[[gnu::always_inline]]
inline char* append_cstr(char* p, const char* s) {
    size_t len = std::strlen(s);
    std::memcpy(p, s, len);
    return p + len;
}

// Append uint64 as string
[[gnu::always_inline]]
inline char* append_u64(char* p, uint64_t val) {
    return p + u64_to_str(p, val);
}

// Append double as string
[[gnu::always_inline]]
inline char* append_dbl(char* p, double val, int decimals = params::buffers::MAX_DECIMAL_PLACES) {
    return p + dbl_to_str(p, val, decimals);
}

// =============================================================================
// Bybit Market Order JSON Builder
// =============================================================================
// Format: {"reqId":"<id>","header":{"X-BAPI-TIMESTAMP":"<ts>"},"op":"order.create",
//          "args":[{"category":"spot","symbol":"<sym>","side":"<side>",
//          "orderType":"Market","qty":"<qty>","orderLinkId":"<id>"}]}

[[gnu::hot]]
inline int build_bybit_market_order(char* buf, const char* req_id, uint64_t timestamp,
                                     const char* symbol, const char* side, double qty) {
    char* p = buf;

    // {"reqId":"
    p = append_lit(p, R"({"reqId":")");
    p = append_cstr(p, req_id);

    // ","header":{"X-BAPI-TIMESTAMP":"
    p = append_lit(p, R"(","header":{"X-BAPI-TIMESTAMP":")");
    p = append_u64(p, timestamp);

    // "},"op":"order.create","args":[{"category":"spot","symbol":"
    p = append_lit(p, R"("},"op":"order.create","args":[{"category":"spot","symbol":")");
    p = append_cstr(p, symbol);

    // ","side":"
    p = append_lit(p, R"(","side":")");
    p = append_cstr(p, side);

    // ","orderType":"Market","qty":"
    p = append_lit(p, R"(","orderType":"Market","qty":")");
    p = append_dbl(p, qty);

    // ","orderLinkId":"
    p = append_lit(p, R"(","orderLinkId":")");
    p = append_cstr(p, req_id);

    // "}]}
    p = append_lit(p, R"("}]})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// =============================================================================
// Bybit Limit Order JSON Builder
// =============================================================================

[[gnu::hot]]
inline int build_bybit_limit_order(char* buf, const char* req_id, uint64_t timestamp,
                                    const char* symbol, const char* side, double qty,
                                    double price, const char* tif) {
    char* p = buf;

    p = append_lit(p, R"({"reqId":")");
    p = append_cstr(p, req_id);
    p = append_lit(p, R"(","header":{"X-BAPI-TIMESTAMP":")");
    p = append_u64(p, timestamp);
    p = append_lit(p, R"("},"op":"order.create","args":[{"category":"spot","symbol":")");
    p = append_cstr(p, symbol);
    p = append_lit(p, R"(","side":")");
    p = append_cstr(p, side);
    p = append_lit(p, R"(","orderType":"Limit","qty":")");
    p = append_dbl(p, qty);
    p = append_lit(p, R"(","price":")");
    p = append_dbl(p, price);
    p = append_lit(p, R"(","timeInForce":")");
    p = append_cstr(p, tif);
    p = append_lit(p, R"(","orderLinkId":")");
    p = append_cstr(p, req_id);
    p = append_lit(p, R"("}]})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// =============================================================================
// OKX Market Order JSON Builder
// =============================================================================
// Format: {"id":"<id>","op":"order","expTime":"<ms>","args":[{...}]}
// expTime: Request effective deadline in Unix ms (TOP LEVEL per OKX docs)
// See: https://www.okx.com/docs-v5/en/#order-book-trading-trade-ws-place-order

[[gnu::hot]]
inline int build_okx_market_order(char* buf, const char* req_id,
                                   const char* symbol, const char* side, double qty,
                                   uint64_t exp_time_ms = 0) {
    char* p = buf;

    p = append_lit(p, R"({"id":")");
    p = append_cstr(p, req_id);
    p = append_lit(p, R"(","op":"order")");
    // expTime at TOP LEVEL (per OKX docs) - request expires if not processed by this time
    if (exp_time_ms > 0) {
        p = append_lit(p, R"(,"expTime":")");
        p = append_u64(p, exp_time_ms);
        p = append_lit(p, R"(")");
    }
    p = append_lit(p, R"(,"args":[{"instId":")");
    p = append_cstr(p, symbol);
    p = append_lit(p, R"(","tdMode":"cash","side":")");
    p = append_cstr(p, side);
    p = append_lit(p, R"(","ordType":"market","sz":")");
    p = append_dbl(p, qty);
    p = append_lit(p, R"(","clOrdId":")");
    p = append_cstr(p, req_id);
    p = append_lit(p, R"("}]})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// =============================================================================
// OKX Limit Order JSON Builder
// =============================================================================
// expTime: Request effective deadline in Unix ms (TOP LEVEL per OKX docs)

[[gnu::hot]]
inline int build_okx_limit_order(char* buf, const char* req_id,
                                  const char* symbol, const char* side, double qty,
                                  double price, const char* ord_type,
                                  uint64_t exp_time_ms = 0) {
    char* p = buf;

    p = append_lit(p, R"({"id":")");
    p = append_cstr(p, req_id);
    p = append_lit(p, R"(","op":"order")");
    // expTime at TOP LEVEL (per OKX docs) - request expires if not processed by this time
    if (exp_time_ms > 0) {
        p = append_lit(p, R"(,"expTime":")");
        p = append_u64(p, exp_time_ms);
        p = append_lit(p, R"(")");
    }
    p = append_lit(p, R"(,"args":[{"instId":")");
    p = append_cstr(p, symbol);
    p = append_lit(p, R"(","tdMode":"cash","side":")");
    p = append_cstr(p, side);
    p = append_lit(p, R"(","ordType":")");
    p = append_cstr(p, ord_type);
    p = append_lit(p, R"(","sz":")");
    p = append_dbl(p, qty);
    p = append_lit(p, R"(","px":")");
    p = append_dbl(p, price);
    p = append_lit(p, R"(","clOrdId":")");
    p = append_cstr(p, req_id);
    p = append_lit(p, R"("}]})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// =============================================================================
// Binance Market Order JSON Builder
// =============================================================================
// Format: {"id":"<id>","method":"order.place","params":{"symbol":"<sym>",
//          "side":"<side>","type":"MARKET","quantity":"<qty>",
//          "apiKey":"<key>","timestamp":<ts>,"signature":"<sig>"}}
//
// Note: Binance signature must be computed separately before calling this

[[gnu::hot]]
inline int build_binance_market_order(char* buf, const char* req_id,
                                       const char* symbol, const char* side,
                                       double qty, const char* api_key,
                                       uint64_t timestamp, const char* signature) {
    char* p = buf;

    p = append_lit(p, R"({"id":")");
    p = append_cstr(p, req_id);
    p = append_lit(p, R"(","method":"order.place","params":{"symbol":")");
    p = append_cstr(p, symbol);
    p = append_lit(p, R"(","side":")");
    p = append_cstr(p, side);
    p = append_lit(p, R"(","type":"MARKET","quantity":")");
    p = append_dbl(p, qty);
    p = append_lit(p, R"(","apiKey":")");
    p = append_cstr(p, api_key);
    p = append_lit(p, R"(","timestamp":)");
    p = append_u64(p, timestamp);
    p = append_lit(p, R"(,"signature":")");
    p = append_cstr(p, signature);
    p = append_lit(p, R"("}})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// Build the signature string for Binance (to be signed with HMAC/Ed25519)
// Format: apiKey=<key>&quantity=<qty>&side=<side>&symbol=<sym>&timestamp=<ts>&type=MARKET
[[gnu::hot]]
inline int build_binance_sign_string(char* buf, const char* api_key,
                                      const char* symbol, const char* side,
                                      double qty, uint64_t timestamp) {
    char* p = buf;

    p = append_lit(p, "apiKey=");
    p = append_cstr(p, api_key);
    p = append_lit(p, "&quantity=");
    p = append_dbl(p, qty);
    p = append_lit(p, "&side=");
    p = append_cstr(p, side);
    p = append_lit(p, "&symbol=");
    p = append_cstr(p, symbol);
    p = append_lit(p, "&timestamp=");
    p = append_u64(p, timestamp);
    p = append_lit(p, "&type=MARKET");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// =============================================================================
// Binance Limit Order JSON Builder
// =============================================================================

[[gnu::hot]]
inline int build_binance_limit_order(char* buf, const char* req_id,
                                      const char* symbol, const char* side,
                                      double qty, double price, const char* tif,
                                      const char* api_key, uint64_t timestamp,
                                      const char* signature) {
    char* p = buf;

    p = append_lit(p, R"({"id":")");
    p = append_cstr(p, req_id);
    p = append_lit(p, R"(","method":"order.place","params":{"symbol":")");
    p = append_cstr(p, symbol);
    p = append_lit(p, R"(","side":")");
    p = append_cstr(p, side);
    p = append_lit(p, R"(","type":"LIMIT","quantity":")");
    p = append_dbl(p, qty);
    p = append_lit(p, R"(","price":")");
    p = append_dbl(p, price);
    p = append_lit(p, R"(","timeInForce":")");
    p = append_cstr(p, tif);
    p = append_lit(p, R"(","apiKey":")");
    p = append_cstr(p, api_key);
    p = append_lit(p, R"(","timestamp":)");
    p = append_u64(p, timestamp);
    p = append_lit(p, R"(,"signature":")");
    p = append_cstr(p, signature);
    p = append_lit(p, R"("}})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// Build the signature string for Binance LIMIT order
[[gnu::hot]]
inline int build_binance_limit_sign_string(char* buf, const char* api_key,
                                            const char* symbol, const char* side,
                                            double qty, double price, const char* tif,
                                            uint64_t timestamp) {
    char* p = buf;

    p = append_lit(p, "apiKey=");
    p = append_cstr(p, api_key);
    p = append_lit(p, "&price=");
    p = append_dbl(p, price);
    p = append_lit(p, "&quantity=");
    p = append_dbl(p, qty);
    p = append_lit(p, "&side=");
    p = append_cstr(p, side);
    p = append_lit(p, "&symbol=");
    p = append_cstr(p, symbol);
    p = append_lit(p, "&timeInForce=");
    p = append_cstr(p, tif);
    p = append_lit(p, "&timestamp=");
    p = append_u64(p, timestamp);
    p = append_lit(p, "&type=LIMIT");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// =============================================================================
// Bybit Cancel Order JSON Builder
// =============================================================================

[[gnu::hot]]
inline int build_bybit_cancel_order(char* buf, const char* req_id, uint64_t timestamp,
                                     const char* symbol, const char* order_id) {
    char* p = buf;

    p = append_lit(p, R"({"reqId":")");
    p = append_cstr(p, req_id);
    p = append_lit(p, R"(","header":{"X-BAPI-TIMESTAMP":")");
    p = append_u64(p, timestamp);
    p = append_lit(p, R"("},"op":"order.cancel","args":[{"category":"spot","symbol":")");
    p = append_cstr(p, symbol);
    p = append_lit(p, R"(","orderId":")");
    p = append_cstr(p, order_id);
    p = append_lit(p, R"("}]})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// =============================================================================
// OKX Cancel Order JSON Builder
// =============================================================================

[[gnu::hot]]
inline int build_okx_cancel_order(char* buf, const char* req_id,
                                   const char* symbol, const char* order_id) {
    char* p = buf;

    p = append_lit(p, R"({"id":")");
    p = append_cstr(p, req_id);
    p = append_lit(p, R"(","op":"cancel-order","args":[{"instId":")");
    p = append_cstr(p, symbol);
    p = append_lit(p, R"(","ordId":")");
    p = append_cstr(p, order_id);
    p = append_lit(p, R"("}]})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// =============================================================================
// Coinbase Advanced Trade API JSON Builders (REST)
// =============================================================================
// Coinbase uses REST for orders with nested order_configuration
// Format: {"client_order_id":"<id>","product_id":"<sym>","side":"<side>",
//          "order_configuration":{<type-specific>}}
// Eliminates snprintf overhead (~100-200ns) by using direct memory writes

// Market IOC order
[[gnu::hot]]
inline int build_coinbase_market_ioc(char* buf, const char* client_order_id,
                                      const char* product_id, const char* side,
                                      double base_size) {
    char* p = buf;

    p = append_lit(p, R"({"client_order_id":")");
    p = append_cstr(p, client_order_id);
    p = append_lit(p, R"(","product_id":")");
    p = append_cstr(p, product_id);
    p = append_lit(p, R"(","side":")");
    p = append_cstr(p, side);
    p = append_lit(p, R"(","order_configuration":{"market_market_ioc":{"base_size":")");
    p = append_dbl(p, base_size);
    p = append_lit(p, R"("}}})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// Limit IOC order
[[gnu::hot]]
inline int build_coinbase_limit_ioc(char* buf, const char* client_order_id,
                                     const char* product_id, const char* side,
                                     double base_size, double limit_price) {
    char* p = buf;

    p = append_lit(p, R"({"client_order_id":")");
    p = append_cstr(p, client_order_id);
    p = append_lit(p, R"(","product_id":")");
    p = append_cstr(p, product_id);
    p = append_lit(p, R"(","side":")");
    p = append_cstr(p, side);
    p = append_lit(p, R"(","order_configuration":{"limit_limit_ioc":{"base_size":")");
    p = append_dbl(p, base_size);
    p = append_lit(p, R"(","limit_price":")");
    p = append_dbl(p, limit_price);
    p = append_lit(p, R"("}}})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// Limit GTC order (Good Till Cancelled)
[[gnu::hot]]
inline int build_coinbase_limit_gtc(char* buf, const char* client_order_id,
                                     const char* product_id, const char* side,
                                     double base_size, double limit_price,
                                     bool post_only = false) {
    char* p = buf;

    p = append_lit(p, R"({"client_order_id":")");
    p = append_cstr(p, client_order_id);
    p = append_lit(p, R"(","product_id":")");
    p = append_cstr(p, product_id);
    p = append_lit(p, R"(","side":")");
    p = append_cstr(p, side);
    p = append_lit(p, R"(","order_configuration":{"limit_limit_gtc":{"base_size":")");
    p = append_dbl(p, base_size);
    p = append_lit(p, R"(","limit_price":")");
    p = append_dbl(p, limit_price);
    p = append_lit(p, R"(","post_only":)");
    p = append_cstr(p, post_only ? "true" : "false");
    p = append_lit(p, R"(}}})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// Limit FOK order (Fill Or Kill)
[[gnu::hot]]
inline int build_coinbase_limit_fok(char* buf, const char* client_order_id,
                                     const char* product_id, const char* side,
                                     double base_size, double limit_price) {
    char* p = buf;

    p = append_lit(p, R"({"client_order_id":")");
    p = append_cstr(p, client_order_id);
    p = append_lit(p, R"(","product_id":")");
    p = append_cstr(p, product_id);
    p = append_lit(p, R"(","side":")");
    p = append_cstr(p, side);
    p = append_lit(p, R"(","order_configuration":{"limit_limit_fok":{"base_size":")");
    p = append_dbl(p, base_size);
    p = append_lit(p, R"(","limit_price":")");
    p = append_dbl(p, limit_price);
    p = append_lit(p, R"("}}})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// Cancel order
[[gnu::hot]]
inline int build_coinbase_cancel_order(char* buf, const char* order_id) {
    char* p = buf;

    p = append_lit(p, R"({"order_ids":[")");
    p = append_cstr(p, order_id);
    p = append_lit(p, R"("]})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

// =============================================================================
// Kraken WS v2 JSON Builders
// =============================================================================

// Format RFC3339 deadline timestamp: YYYY-MM-DDTHH:MM:SS.sssZ
// Takes wall clock milliseconds and adds offset_ms to get deadline time
[[gnu::always_inline]]
inline char* format_deadline_rfc3339(char* buf, uint64_t deadline_ms) {
    // Convert to seconds and remaining milliseconds
    uint64_t secs = deadline_ms / 1000;
    uint64_t ms = deadline_ms % 1000;

    // Calculate date/time components (using Unix epoch: 1970-01-01)
    // Days since epoch
    uint64_t days = secs / 86400;
    uint64_t time_of_day = secs % 86400;
    uint64_t hours = time_of_day / 3600;
    uint64_t minutes = (time_of_day % 3600) / 60;
    uint64_t seconds = time_of_day % 60;

    // Calculate year, month, day from days since epoch (Howard Hinnant's algorithm)
    int64_t z = static_cast<int64_t>(days) + 719468;
    int era = (z >= 0 ? static_cast<int>(z) : static_cast<int>(z - 146096)) / 146097;
    unsigned doe = static_cast<unsigned>(z - era * 146097);
    unsigned yoe = (doe - doe/1460 + doe/36524 - doe/146096) / 365;
    int y = static_cast<int>(yoe) + era * 400;
    unsigned doy = doe - (365*yoe + yoe/4 - yoe/100);
    unsigned mp = (5*doy + 2) / 153;
    unsigned d = doy - (153*mp + 2) / 5 + 1;
    unsigned m = mp + (mp < 10 ? 3 : -9);
    y += (m <= 2);

    // Format: YYYY-MM-DDTHH:MM:SS.sssZ
    char* p = buf;
    // Year
    *p++ = '0' + (y / 1000) % 10;
    *p++ = '0' + (y / 100) % 10;
    *p++ = '0' + (y / 10) % 10;
    *p++ = '0' + y % 10;
    *p++ = '-';
    // Month
    *p++ = '0' + m / 10;
    *p++ = '0' + m % 10;
    *p++ = '-';
    // Day
    *p++ = '0' + d / 10;
    *p++ = '0' + d % 10;
    *p++ = 'T';
    // Hours
    *p++ = '0' + hours / 10;
    *p++ = '0' + hours % 10;
    *p++ = ':';
    // Minutes
    *p++ = '0' + minutes / 10;
    *p++ = '0' + minutes % 10;
    *p++ = ':';
    // Seconds
    *p++ = '0' + seconds / 10;
    *p++ = '0' + seconds % 10;
    *p++ = '.';
    // Milliseconds
    *p++ = '0' + (ms / 100) % 10;
    *p++ = '0' + (ms / 10) % 10;
    *p++ = '0' + ms % 10;
    *p++ = 'Z';

    return p;
}

// Build Kraken IOC order with optional deadline parameter
// deadline_ms: 0 = no deadline (default), >0 = absolute wall clock time in ms
// From Kraken docs: deadline range is 500ms to 60s from current time
[[gnu::hot]]
inline int build_kraken_ioc_order(char* buf, uint64_t req_id,
                                  std::string_view symbol,
                                  std::string_view side,
                                  double qty,
                                  double price,
                                  std::string_view token,
                                  std::string_view client_order_id,
                                  uint64_t deadline_ms = 0) {
    char* p = buf;

    p = append_lit(p, R"({")");
    p = append_cstr(p, adapter::kraken::kJsonFieldMethod);
    p = append_lit(p, R"(":")");
    p = append_cstr(p, adapter::kraken::kWsMethodAddOrder);
    p = append_lit(p, R"(",")");
    p = append_cstr(p, adapter::kraken::kJsonFieldParams);
    p = append_lit(p, R"(":{"order_type":")");
    p = append_cstr(p, adapter::kraken::kOrderTypeLimit);
    p = append_lit(p, R"(","side":")");
    p = append_str(p, side.data(), side.size());
    p = append_lit(p, R"(","order_qty":)");
    p = append_dbl(p, qty);
    p = append_lit(p, R"(,")");
    p = append_cstr(p, adapter::kraken::kJsonFieldSymbol);
    p = append_lit(p, R"(":")");
    p = append_str(p, symbol.data(), symbol.size());
    p = append_lit(p, R"(,")");
    p = append_cstr(p, adapter::kraken::kJsonFieldToken);
    p = append_lit(p, R"(":")");
    p = append_str(p, token.data(), token.size());
    p = append_lit(p, R"(","limit_price":)");
    p = append_dbl(p, price);
    p = append_lit(p, R"(,"time_in_force":")");
    p = append_cstr(p, adapter::kraken::kTimeInForceIoc);
    p = append_lit(p, R"(")");
    if (!client_order_id.empty()) {
        p = append_lit(p, R"(,"cl_ord_id":")");
        p = append_str(p, client_order_id.data(), client_order_id.size());
        p = append_lit(p, R"(")");
    }
    // Add deadline if specified (protects against latency on time-sensitive orders)
    if (deadline_ms > 0) {
        p = append_lit(p, R"(,"deadline":")");
        p = format_deadline_rfc3339(p, deadline_ms);
        p = append_lit(p, R"(")");
    }
    p = append_lit(p, R"(},")");
    p = append_cstr(p, adapter::kraken::kJsonFieldReqId);
    p = append_lit(p, R"(":)");
    p = append_u64(p, req_id);
    p = append_lit(p, R"(})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

[[gnu::hot]]
inline int build_kraken_cancel_after(char* buf, uint64_t req_id,
                                     int timeout_sec,
                                     std::string_view token) {
    char* p = buf;

    p = append_lit(p, R"({")");
    p = append_cstr(p, adapter::kraken::kJsonFieldMethod);
    p = append_lit(p, R"(":")");
    p = append_cstr(p, adapter::kraken::kWsMethodCancelAllOrdersAfter);
    p = append_lit(p, R"(",")");
    p = append_cstr(p, adapter::kraken::kJsonFieldParams);
    p = append_lit(p, R"(":{"timeout":)");
    p = append_u64(p, static_cast<uint64_t>(timeout_sec));
    p = append_lit(p, R"(,")");
    p = append_cstr(p, adapter::kraken::kJsonFieldToken);
    p = append_lit(p, R"(":")");
    p = append_str(p, token.data(), token.size());
    p = append_lit(p, R"(},")");
    p = append_cstr(p, adapter::kraken::kJsonFieldReqId);
    p = append_lit(p, R"(":)");
    p = append_u64(p, req_id);
    p = append_lit(p, R"(})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

[[gnu::hot]]
inline int build_kraken_cancel_all(char* buf, uint64_t req_id,
                                   std::string_view token) {
    char* p = buf;

    p = append_lit(p, R"({")");
    p = append_cstr(p, adapter::kraken::kJsonFieldMethod);
    p = append_lit(p, R"(":")");
    p = append_cstr(p, adapter::kraken::kWsMethodCancelAll);
    p = append_lit(p, R"(",")");
    p = append_cstr(p, adapter::kraken::kJsonFieldParams);
    p = append_lit(p, "\":{\"");
    p = append_cstr(p, adapter::kraken::kJsonFieldToken);
    p = append_lit(p, "\":\"");
    p = append_str(p, token.data(), token.size());
    p = append_lit(p, "\"},\"");
    p = append_cstr(p, adapter::kraken::kJsonFieldReqId);
    p = append_lit(p, "\":");
    p = append_u64(p, req_id);
    p = append_lit(p, R"(})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

[[gnu::hot]]
inline int build_kraken_subscribe_executions(char* buf, uint64_t req_id,
                                             std::string_view token,
                                             bool snap_trades,
                                             bool snap_orders,
                                             bool order_status) {
    char* p = buf;

    p = append_lit(p, R"({")");
    p = append_cstr(p, adapter::kraken::kJsonFieldMethod);
    p = append_lit(p, R"(":")");
    p = append_cstr(p, adapter::kraken::kWsMethodSubscribe);
    p = append_lit(p, R"(",")");
    p = append_cstr(p, adapter::kraken::kJsonFieldParams);
    p = append_lit(p, R"(":{"channel":")");
    p = append_cstr(p, adapter::kraken::kWsChannelExecutions);
    p = append_lit(p, R"(",")");
    p = append_cstr(p, adapter::kraken::kJsonFieldToken);
    p = append_lit(p, R"(":")");
    p = append_str(p, token.data(), token.size());
    p = append_lit(p, R"(","snap_trades":)");
    p = append_cstr(p, snap_trades ? "true" : "false");
    p = append_lit(p, R"(,"snap_orders":)");
    p = append_cstr(p, snap_orders ? "true" : "false");
    p = append_lit(p, R"(,"order_status":)");
    p = append_cstr(p, order_status ? "true" : "false");
    p = append_lit(p, R"(},")");
    p = append_cstr(p, adapter::kraken::kJsonFieldReqId);
    p = append_lit(p, R"(":)");
    p = append_u64(p, req_id);
    p = append_lit(p, R"(})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

[[gnu::hot]]
inline int build_kraken_subscribe_balances(char* buf, uint64_t req_id,
                                           std::string_view token,
                                           bool snapshot) {
    char* p = buf;

    p = append_lit(p, R"({")");
    p = append_cstr(p, adapter::kraken::kJsonFieldMethod);
    p = append_lit(p, R"(":")");
    p = append_cstr(p, adapter::kraken::kWsMethodSubscribe);
    p = append_lit(p, R"(",")");
    p = append_cstr(p, adapter::kraken::kJsonFieldParams);
    p = append_lit(p, R"(":{"channel":")");
    p = append_cstr(p, adapter::kraken::kWsChannelBalances);
    p = append_lit(p, R"(",")");
    p = append_cstr(p, adapter::kraken::kJsonFieldToken);
    p = append_lit(p, R"(":")");
    p = append_str(p, token.data(), token.size());
    p = append_lit(p, R"(",")");
    p = append_cstr(p, adapter::kraken::kJsonFieldSnapshot);
    p = append_lit(p, R"(":)");
    p = append_cstr(p, snapshot ? "true" : "false");
    p = append_lit(p, R"(},")");
    p = append_cstr(p, adapter::kraken::kJsonFieldReqId);
    p = append_lit(p, R"(":)");
    p = append_u64(p, req_id);
    p = append_lit(p, R"(})");

    *p = '\0';
    return static_cast<int>(p - buf);
}

}  // namespace fast_json
