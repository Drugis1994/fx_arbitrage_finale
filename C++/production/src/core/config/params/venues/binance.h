#pragma once

#include <cstddef>
#include <cstdint>

namespace params {

// =============================================================================
// VENUES - Binance
// =============================================================================

namespace venues {
    // =========================================================================
    // Binance - https://binance-docs.github.io/apidocs/spot/en/
    // =========================================================================
    namespace binance {
        // Rate limiting
        constexpr int RATE_LIMIT             = 20;
        constexpr int RATE_BURST             = 40;
        constexpr int WS_RATE_PER_SEC        = 5;        // WS message rate limit
        constexpr int DEFAULT_VENUE_ID       = 1;        // Default venue id in adapters
        // API timing (fra docs: recvWindow max 60000, anbefalt 5000)
        constexpr int RECV_WINDOW_MS         = 5000;
        constexpr int STALE_TIMEOUT_MS       = 5000;
        // WebSocket (docs: ping every 3 min, connection drops after 24h)
        constexpr int WS_PING_SEC            = 20;       // Conservative
        constexpr int WS_KEEPALIVE_SEC       = 1500;     // 25 min user stream
        constexpr int WS_MAX_CONN_SEC        = 82800;    // 23h rotation; LEGACY / UNUSED
        constexpr int WS_API_MAX_RETRIES     = 0;        // 0 = infinite retries for WS API
        // Depth
        constexpr int DEPTH_LEVELS           = 20;       // 5, 10, 20
        constexpr int DEPTH_UPDATE_MS        = 100;      // WS depth stream update interval
        constexpr int WS_DEPTH_LEVELS        = 5;        // Reduced depth levels for HFT-friendly streams
        constexpr size_t DEPTH_SNAPSHOT_DEFAULT = 50;    // Default REST snapshot depth
        constexpr size_t DEPTH_SNAPSHOT_LIMITS[] = {5, 10, 20, 50, 100, 500, 1000, 5000};
        constexpr size_t DEPTH_SNAPSHOT_LIMIT_COUNT = 8;
        constexpr const char* DEPTH_STREAM_SUFFIX = "@depth20@100ms";
        // FIX Protocol
        constexpr int FIX_HEARTBEAT_SEC      = 30;       // FIX heartbeat interval
        // Fees (default VIP0 tier: 0.10% = 10 bps)
        constexpr int64_t DEFAULT_COMMISSION = 10;       // Commission value (divide by 100 for bps)
        // Timestamp: milliseconds since epoch
    }
}

} // namespace params
