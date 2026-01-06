#pragma once
// ============================================================================
// Kraken Prebuilt Order Templates for Ultra-Low Latency Order Submission
// ============================================================================
// Kraken uses JSON body for WebSocket v2 orders. This pre-builds the JSON
// template to eliminate nlohmann/json overhead during order submission.
//
// Expected savings: ~200-300ns per order (JSON template pre-built)

#include "prebuilt_order_base.h"
#include "prebuilt_cache_base.h"
#include <cstdint>
#include <cstring>
#include <string_view>

namespace adapter {

// =============================================================================
// KrakenPrebuiltOrder - JSON body template for IOC/market orders
// =============================================================================
struct alignas(params::tuning::CACHE_LINE) KrakenPrebuiltOrder {
    // Pre-built JSON params prefix
    char params_prefix[params::buffers::TEMP_FORMAT_BUFFER_MEDIUM];
    uint8_t params_prefix_len;

    // Order metadata
    char symbol[params::buffers::VENUE_SYMBOL_BUFFER_SIZE];
    char side[params::buffers::VENUE_SIDE_BUFFER_SIZE];
    int qty_precision;
    int price_precision;
    double step_size;
    double min_notional;

    // Assembly buffer
    char body_buf[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    int body_len;

    void init(const char* kr_symbol, const char* side_str,
              int qty_prec, double step, double min_not = 0.0);

    int assemble(double qty, double price, const char* token, uint64_t req_id);

    std::string_view body() const {
        return std::string_view(body_buf, body_len);
    }
};

using KrakenPrebuiltCache = PrebuiltCacheBase<KrakenPrebuiltOrder>;

} // namespace adapter
