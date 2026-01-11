#pragma once

namespace params {

// =============================================================================
// VENUES - OKX
// =============================================================================

namespace venues {
    // =========================================================================
    // OKX - https://www.okx.com/docs-v5/en/
    // =========================================================================
    namespace okx {
        // Rate limiting
        constexpr int RATE_LIMIT             = 10;
        constexpr int RATE_BURST             = 20;
        constexpr int WS_RATE_PER_SEC        = 20;       // WS message rate limit
        constexpr int DEFAULT_VENUE_ID       = 2;        // Default venue id in adapters
        // API timing (no recvWindow, uses timestamp validation ±30s)
        constexpr int STALE_TIMEOUT_MS       = 5000;
        constexpr int TIMESTAMP_TOLERANCE_SEC = 30;      // Server rejects if >30s drift; LEGACY / UNUSED
        // WebSocket (docs: ping every 30s max, connection drops after 24h)
        constexpr int WS_PING_SEC            = 25;       // Conservative before 30s timeout
        constexpr int WS_KEEPALIVE_SEC       = 25;
        constexpr int WS_API_MAX_RETRIES     = 0;        // 0 = infinite retries for WS API
        constexpr int APP_PONG_TIMEOUT_MS    = 25000;    // App-level pong timeout (<30s)
        // Depth
        constexpr int DEPTH_LEVELS           = 5;        // books5, books, books-l2-tbt
        constexpr int DEPTH_LEVELS_TBT_50    = 50;       // books50-l2-tbt threshold
        // Orders
        constexpr int ORDER_EXP_TIME_MS      = 1000;     // expTime = now + 1000ms (configurable)
        // Timestamp: ISO 8601 format (YYYY-MM-DDTHH:MM:SS.sssZ)
    }
}

} // namespace params
