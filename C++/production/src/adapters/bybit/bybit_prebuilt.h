#pragma once
// ============================================================================
// Bybit Prebuilt Order Templates for Ultra-Low Latency Order Submission
// ============================================================================
// Bybit uses JSON POST body with HMAC signing. This pre-builds the JSON
// template to eliminate snprintf overhead during order submission.
//
// Bybit body format:
//   {"category":"spot","symbol":"BTCUSDT","side":"Buy","orderType":"Market",
//    "qty":"0.001","timeInForce":"IOC"}
//
// Expected savings: ~200ns per order (JSON template pre-built)

#include "prebuilt_order_base.h"
#include "prebuilt_cache_base.h"
#include "core/config/params.h"
#include <cstdint>
#include <cstring>
#include <string_view>

namespace adapter {

// =============================================================================
// BybitPrebuiltOrder - JSON body template for market orders
// =============================================================================
struct alignas(params::tuning::CACHE_LINE) BybitPrebuiltOrder {
    // Pre-built JSON prefix: {"category":"spot","symbol":"BTCUSDT","side":"Buy","orderType":"Market","qty":"
    char prefix[params::buffers::BYBIT_PREFIX_SIZE];
    uint8_t prefix_len;

    // Pre-built JSON suffix: ","timeInForce":"IOC"}
    char suffix[params::buffers::BYBIT_SUFFIX_SIZE];
    uint8_t suffix_len;

    // Order metadata
    char symbol[params::buffers::VENUE_SYMBOL_BUFFER_SIZE];  // Venue symbol (e.g., "BTCUSDT")
    char side[params::buffers::VENUE_SIDE_BUFFER_SIZE];      // "Buy" or "Sell"
    int qty_precision;         // Decimal places for quantity
    double step_size;          // LOT_SIZE step for rounding
    double min_notional;       // Minimum notional

    // Assembly buffer (reused for each order)
    char body_buf[params::buffers::TEMP_FORMAT_BUFFER_LARGE];
    int body_len;

    // Initialize template
    void init(const char* bb_symbol, const char* side_str,
              int precision, double step, double min_not = 0.0);

    // Assemble JSON body with quantity
    // Returns: body length
    int assemble(double qty);

    // Get assembled body as string_view for signing
    std::string_view body_for_signing() const {
        return std::string_view(body_buf, body_len);
    }
};

// =============================================================================
// BybitPrebuiltCache - Symbol-indexed prebuilt orders (uses generic base)
// =============================================================================
using BybitPrebuiltCache = PrebuiltCacheBase<BybitPrebuiltOrder>;

} // namespace adapter
