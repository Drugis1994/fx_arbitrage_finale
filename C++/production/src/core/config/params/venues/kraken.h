#pragma once

namespace params {

// =============================================================================
// VENUES - Kraken
// =============================================================================

namespace venues {
    // =========================================================================
    // Kraken - https://docs.kraken.com/api/
    // =========================================================================
    namespace kraken {
        // Rate limiting (svært konservativ pga. strenge limits)
        constexpr int RATE_LIMIT             = 1;
        constexpr int RATE_BURST             = 2;
        constexpr int WS_RATE_PER_SEC        = 10;       // WS message rate limit
        // REST polling throttles (Kraken limits are strict)
        constexpr int BALANCE_POLL_MIN_MS   = 5000;
        constexpr int OPEN_ORDERS_POLL_MIN_MS = 5000;
        // API timing
        constexpr int STALE_TIMEOUT_MS       = 5000;
        constexpr int TOKEN_EXPIRE_SEC       = 900;      // 15 min WS token
        constexpr int TOKEN_REFRESH_MIN      = 12;       // Refresh at 12 min (80% TTL, safer margin)
        constexpr int TOKEN_RETRY_SEC        = 60;       // Retry token fetch after failure
        constexpr int WS_RECONCILE_TIMEOUT_MS = 5000;    // WS snapshot wait (balances/orders)
        // WebSocket
        constexpr int WS_PING_SEC            = 30;
        constexpr int WS_API_MAX_RETRIES     = 0;        // 0 = infinite retries for WS API
        // Dead Man's Switch (safety feature: cancel orders on disconnect)
        constexpr int DEAD_MANS_SWITCH_SEC   = 60;       // Default 60s timeout
        constexpr int CANCEL_AFTER_REFRESH_DIVISOR = 2;  // Refresh at timeout/2
        constexpr int CANCEL_AFTER_REFRESH_MIN_SEC = 5;  // Minimum refresh interval
        // Depth thresholds (Kraken supports: 10, 25, 100, 500, 1000)
        constexpr int DEPTH_LEVELS           = 10;       // Default depth level
        constexpr int DEPTH_THRESHOLD_10     = 10;
        constexpr int DEPTH_THRESHOLD_25     = 25;
        constexpr int DEPTH_THRESHOLD_100    = 100;
        constexpr int DEPTH_THRESHOLD_500    = 500;
        constexpr int DEPTH_MAX              = 1000;
        // Metadata defaults
        constexpr int DEFAULT_PRICE_DECIMALS = 5;
        constexpr int DEFAULT_QTY_DECIMALS   = 8;
        // Prebuilt order defaults
        constexpr int PREBUILT_PRICE_PRECISION = 2;
        // Nonce: strictly increasing, typically ms*1000 for µs precision
    }
}

} // namespace params
