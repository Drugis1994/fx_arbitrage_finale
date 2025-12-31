// okx_prebuilt.cpp - OKX prebuilt order implementation
#include "okx_prebuilt.h"
#include "utilities/fast_u64.h"
#include <cstdio>

namespace adapter {

void OkxPrebuiltOrder::init(const char* okx_symbol, const char* side_str,
                             int precision, double step, double min_not) {
    // Store metadata
    strncpy(symbol, okx_symbol, sizeof(symbol) - 1);
    symbol[sizeof(symbol) - 1] = '\0';
    strncpy(side, side_str, sizeof(side) - 1);
    side[sizeof(side) - 1] = '\0';
    qty_precision = precision;
    step_size = step;
    min_notional = min_not;

    // OKX side format: lowercase "buy" or "sell"
    const char* okx_side = (strcmp(side_str, "BUY") == 0 || strcmp(side_str, "buy") == 0)
                           ? "buy" : "sell";

    // Build prefix: {"instId":"X","tdMode":"cash","side":"Y","ordType":"market","sz":"
    prefix_len = snprintf(prefix, sizeof(prefix),
        "{\"instId\":\"%s\",\"tdMode\":\"cash\",\"side\":\"%s\","
        "\"ordType\":\"market\",\"sz\":\"",
        okx_symbol, okx_side);

    // Build suffix: "}
    suffix[0] = '"';
    suffix[1] = '}';
    suffix[2] = '\0';
    suffix_len = 2;
}

int OkxPrebuiltOrder::assemble(double qty) {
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
