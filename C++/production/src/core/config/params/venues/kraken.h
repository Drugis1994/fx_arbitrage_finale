#pragma once

#include <cstddef>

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
        // API timing
        constexpr int STALE_TIMEOUT_MS       = 5000;
        constexpr int TOKEN_EXPIRE_SEC       = 900;      // 15 min WS token
        constexpr int TOKEN_REFRESH_MIN      = 14;       // Refresh at 14 min (1 min before expiry)
        constexpr int TOKEN_RETRY_SEC        = 60;       // Retry token fetch after failure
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
        constexpr size_t SUBSCRIBE_BATCH     = params::buffers::KRAKEN_BATCH_SIZE;
        constexpr size_t DEPTH_SUBSCRIBE_BATCH = 50;
        // Metadata defaults
        constexpr int DEFAULT_PRICE_DECIMALS = 5;
        constexpr int DEFAULT_QTY_DECIMALS   = 8;
        // Prebuilt order defaults
        constexpr int PREBUILT_PRICE_PRECISION = 2;
        // Nonce: strictly increasing, typically ms*1000 for µs precision
    }

    // =========================================================================
    // Kraken WS v2 book (public) - free/public tier assumptions
    // Docs: https://docs.kraken.com/api/docs/websocket-v2/order-book/
    // =========================================================================
    namespace kraken_ws_v2 {
        // 0 = unset (fill from docs before using in a shard manager).
        constexpr size_t WS_MAX_SUBS_PER_MSG = 0;
        constexpr int WS_SUB_RATE_PER_SEC   = 0;
        constexpr int WS_SUB_BURST          = 0;
    }
}

} // namespace params
