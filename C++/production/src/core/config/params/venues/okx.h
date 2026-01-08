#pragma once

#include <cstddef>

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
        // Depth
        constexpr int DEPTH_LEVELS           = 5;        // books5, books, books-l2-tbt
        constexpr size_t SUBSCRIBE_BATCH     = params::buffers::OKX_BATCH_SIZE;
        constexpr size_t DEPTH_SUBSCRIBE_BATCH = 50;
        // Timestamp: ISO 8601 format (YYYY-MM-DDTHH:MM:SS.sssZ)
    }

    // =========================================================================
    // OKX v5 public WS - free/public tier assumptions
    // Docs:
    // - https://app.okx.com/docs-v5/en/ (WebSocket Connect section)
    // - https://www.okx.com/docs-v5/trick_en/ (orderbook channel tiering)
    // =========================================================================
    namespace okx_public {
        // 0 = unset (fill from docs before using in a shard manager).
        constexpr size_t WS_MAX_ARGS_PER_CONN = 0;
        constexpr size_t WS_MAX_SUBS_PER_MSG = 0;
        constexpr int WS_SUB_RATE_PER_SEC   = 0;
        constexpr int WS_SUB_BURST          = 0;
    }
}

} // namespace params
