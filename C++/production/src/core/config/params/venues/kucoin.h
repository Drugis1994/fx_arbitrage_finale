#pragma once

namespace params {

// =============================================================================
// VENUES - KuCoin
// =============================================================================

namespace venues {
    // =========================================================================
    // KuCoin - https://docs.kucoin.com/
    // =========================================================================
    namespace kucoin {
        // Rate limiting
        constexpr int RATE_LIMIT             = 10;
        constexpr int RATE_BURST             = 20;
        constexpr int WS_RATE_PER_SEC        = 10;       // WS message rate limit
        // API timing
        constexpr int STALE_TIMEOUT_MS       = 5000;
        // WebSocket (ping interval fetched from /api/v1/bullet-public)
        constexpr int WS_PING_SEC            = 30;       // Fallback if API fails
        constexpr int PING_MARGIN_SEC        = 1;        // Safety margin before ping interval
        constexpr int PING_MIN_SEC           = 1;        // Minimum allowed ping interval
        // API response codes
        constexpr const char* SUCCESS_CODE   = "200000"; // KuCoin API success code
        // Depth
        constexpr int DEPTH_LEVELS           = 20;
        constexpr int DEPTH_LEVELS_REQUESTED = 50;       // WS depth request (level2Depth50)
        // Signature: HMAC-SHA256 Base64 of (timestamp + method + endpoint + body)
    }
}

} // namespace params
