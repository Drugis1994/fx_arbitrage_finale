#pragma once

namespace params {

// =============================================================================
// VENUES - Coinbase
// =============================================================================

namespace venues {
    // =========================================================================
    // Coinbase - https://docs.cdp.coinbase.com/advanced-trade/docs/
    // =========================================================================
    namespace coinbase {
        // Rate limiting
        constexpr int RATE_LIMIT             = 30;
        constexpr int RATE_BURST             = 50;
        constexpr int WS_RATE_PER_SEC        = 8;        // WS message rate limit
        // API timing
        constexpr int STALE_TIMEOUT_MS       = 5000;
        constexpr int CONNECT_TIMEOUT_MS     = 5000;
        constexpr int REQUEST_TIMEOUT_MS     = 10000;
        // JWT auth
        constexpr int JWT_EXPIRY_SEC         = 120;      // JWT token validity (seconds)
        // WebSocket
        constexpr int WS_PING_SEC            = 30;
        constexpr int WS_USER_REFRESH_SEC    = 110;      // JWT refresh before 2min expiry
        // Depth
        constexpr int DEPTH_LEVELS           = 10;
        // Timestamp: Unix seconds with decimal (1234567890.123)
    }
}

} // namespace params
