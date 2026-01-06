#pragma once

namespace params {

// =============================================================================
// VENUES - Gate.io
// =============================================================================

namespace venues {
    // =========================================================================
    // Gate.io - https://www.gate.io/docs/developers/apiv4/en/
    // =========================================================================
    namespace gateio {
        // Rate limiting
        constexpr int RATE_LIMIT             = 10;
        constexpr int RATE_BURST             = 20;
        constexpr int WS_RATE_PER_SEC        = 10;       // WS message rate limit
        // API timing
        constexpr int STALE_TIMEOUT_MS       = 5000;
        // WebSocket (docs: MUST ping every 10s or disconnect)
        constexpr int WS_PING_SEC            = 10;       // Obligatorisk!
        // Depth
        constexpr int DEPTH_LEVELS           = 20;
        constexpr int DEPTH_UPDATE_MS        = 100;      // Depth update interval for ordered book snapshots
        // Metadata defaults
        constexpr int DEFAULT_QTY_DECIMALS   = 8;
        // Signature: HMAC-SHA512 of (method + path + query + hash(body) + timestamp)
    }
}

} // namespace params
