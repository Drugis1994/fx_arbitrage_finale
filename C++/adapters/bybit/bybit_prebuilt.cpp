// bybit_prebuilt.cpp - Bybit prebuilt order implementation
#include "bybit_prebuilt.h"
#include "utilities/fast_u64.h"
#include <cstdio>

namespace adapter {

void BybitPrebuiltOrder::init(const char* bb_symbol, const char* side_str,
                               int precision, double step, double min_not) {
    // Store metadata
    strncpy(symbol, bb_symbol, sizeof(symbol) - 1);
    symbol[sizeof(symbol) - 1] = '\0';
    strncpy(side, side_str, sizeof(side) - 1);
    side[sizeof(side) - 1] = '\0';
    qty_precision = precision;
    step_size = step;
    min_notional = min_not;

    // Bybit side format: "Buy" or "Sell"
    const char* bybit_side = (strcmp(side_str, "BUY") == 0 || strcmp(side_str, "Buy") == 0)
                             ? "Buy" : "Sell";

    // Build prefix: {"category":"spot","symbol":"X","side":"Y","orderType":"Market","qty":"
    prefix_len = snprintf(prefix, sizeof(prefix),
        "{\"category\":\"spot\",\"symbol\":\"%s\",\"side\":\"%s\","
        "\"orderType\":\"Market\",\"qty\":\"",
        bb_symbol, bybit_side);

    // Build suffix: ","timeInForce":"IOC"}
    suffix_len = snprintf(suffix, sizeof(suffix),
        "\",\"timeInForce\":\"IOC\"}");
}

int BybitPrebuiltOrder::assemble(double qty) {
    char* p = body_buf;

    // 1. Copy prefix
    memcpy(p, prefix, prefix_len);
    p += prefix_len;

    // 2. Write quantity using fast formatting
    p += fast_fmt::qty_to_str(qty, qty_precision, p);

    // 3. Copy suffix
    memcpy(p, suffix, suffix_len);
    p += suffix_len;

    *p = '\0';
    body_len = static_cast<int>(p - body_buf);
    return body_len;
}

} // namespace adapter
