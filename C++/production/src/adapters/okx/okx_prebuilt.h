#pragma once
// ============================================================================
// OKX Prebuilt Order Templates for Ultra-Low Latency Order Submission
// ============================================================================
// OKX uses JSON POST body with HMAC-SHA256-Base64 signing.
//
// OKX body format:
//   {"instId":"BTC-USDT","tdMode":"cash","side":"buy","ordType":"market","sz":"0.001"}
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
// OkxPrebuiltOrder - JSON body template for market orders
// =============================================================================
struct alignas(params::tuning::CACHE_LINE) OkxPrebuiltOrder {
    // Pre-built JSON prefix: {"instId":"BTC-USDT","tdMode":"cash","side":"buy","ordType":"market","sz":"
    char prefix[params::buffers::OKX_PREFIX_SIZE];
    uint8_t prefix_len;

    // Pre-built JSON suffix: "}
    char suffix[32];
    uint8_t suffix_len;

    // Order metadata
    char symbol[params::buffers::VENUE_SYMBOL_BUFFER_SIZE];  // Venue symbol (e.g., "BTC-USDT")
    char side[params::buffers::VENUE_SIDE_BUFFER_SIZE];      // "buy" or "sell"
    int qty_precision;         // Decimal places for quantity
    double step_size;          // LOT_SIZE step for rounding
    double min_notional;       // Minimum notional

    // Assembly buffer (reused for each order)
    char body_buf[params::buffers::OKX_BODY_BUFFER_SIZE];
    int body_len;

    // Initialize template
    void init(const char* okx_symbol, const char* side_str,
              int precision, double step, double min_not = 0.0);

    // Assemble JSON body with quantity and expTime (ms)
    // Returns: body length
    int assemble(double qty, uint64_t exp_time_ms);

    // Get assembled body as string_view for signing
    std::string_view body_for_signing() const {
        return std::string_view(body_buf, body_len);
    }
};

// =============================================================================
// OkxPrebuiltCache - Symbol-indexed prebuilt orders (uses generic base)
// =============================================================================
using OkxPrebuiltCache = PrebuiltCacheBase<OkxPrebuiltOrder>;

} // namespace adapter
