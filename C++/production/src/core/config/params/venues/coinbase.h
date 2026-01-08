#pragma once

#include <cstddef>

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
        constexpr size_t SUBSCRIBE_BATCH     = params::buffers::COINBASE_BATCH_SIZE;
        constexpr size_t DEPTH_SUBSCRIBE_BATCH = 50;
        // WS public sharding limits (free/public tier assumptions):
        // Docs:
        // - https://docs.cdp.coinbase.com/coinbase-app/advanced-trade-apis/websocket/websocket-rate-limits
        // - https://docs.cdp.coinbase.com/coinbase-app/advanced-trade-apis/guides/websocket
        // These constants guide per-connection shard sizing and subscribe pacing.
        // L2 sharding (public)
        constexpr size_t L2_MAX_PRODUCTS_PER_CONN = 20;  // Conservative default (10-25)
        constexpr size_t L2_RING_SIZE        = 8;        // Per-shard ingress slots
        constexpr size_t L2_SLOT_BYTES       = 1024 * 1024; // 1 MB per slot
        constexpr int L2_SUB_RATE_PER_SEC    = 4;        // Global per-IP subscribe pacing
        constexpr int L2_SUB_BURST           = 4;        // Token bucket burst
        constexpr int L2_SNAPSHOT_TIMEOUT_MS = 15000;    // Snapshot wait before TOB-only
        // Timestamp: Unix seconds with decimal (1234567890.123)
    }
}

} // namespace params
