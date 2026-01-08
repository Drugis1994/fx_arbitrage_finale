#pragma once

#include <cstddef>

namespace params {

// =============================================================================
// VENUES - Bybit
// =============================================================================

namespace venues {
    // =========================================================================
    // Bybit - https://bybit-exchange.github.io/docs/v5/intro
    // =========================================================================
    namespace bybit {
        // Rate limiting
        constexpr int RATE_LIMIT             = 10;
        constexpr int RATE_BURST             = 20;
        constexpr int WS_RATE_PER_SEC        = 20;       // WS message rate limit
        constexpr int DEFAULT_VENUE_ID       = 3;        // Default venue id in adapters
        // API timing (docs: recv_window max 5000)
        constexpr int RECV_WINDOW_MS         = 5000;
        constexpr int AUTH_RECV_WINDOW_MULTIPLIER = 2;   // Extended recv_window for auth
        constexpr int STALE_TIMEOUT_MS       = 5000;
        // WebSocket (docs: ping every 20s, connection drops after 24h)
        constexpr int WS_PING_SEC            = 20;
        constexpr int WS_KEEPALIVE_SEC       = 300;      // 5 min private channel
        constexpr int WS_API_MAX_RETRIES     = 0;        // 0 = infinite retries for WS API
        // Depth
        constexpr int DEPTH_LEVELS           = 1;        // 1, 50, 200 (TOB-only default)
        constexpr int DEPTH_LEVELS_REQUESTED = 1;        // WS depth request (orderbook.1)
        // Timestamp: milliseconds since epoch
    }

    // =========================================================================
    // Bybit v5 Spot (public WS) - free/public tier assumptions
    // Docs:
    // - https://bybit-exchange.github.io/docs/v5/ws/connect
    // - https://bybit-exchange.github.io/docs/v5/rate-limit
    // =========================================================================
    namespace bybit_spot {
        // 0 = unset (fill from docs before using in a shard manager).
        constexpr size_t WS_MAX_ARGS_PER_CONN = 0;
        constexpr size_t WS_MAX_SUBS_PER_MSG = 0;
        constexpr int WS_SUB_RATE_PER_SEC   = 0;
        constexpr int WS_SUB_BURST          = 0;
    }

    // =========================================================================
    // Bybit v5 Linear (public WS) - free/public tier assumptions
    // Docs:
    // - https://bybit-exchange.github.io/docs/v5/ws/connect
    // - https://bybit-exchange.github.io/docs/v5/rate-limit
    // =========================================================================
    namespace bybit_linear {
        // 0 = unset (fill from docs before using in a shard manager).
        constexpr size_t WS_MAX_ARGS_PER_CONN = 0;
        constexpr size_t WS_MAX_SUBS_PER_MSG = 0;
        constexpr int WS_SUB_RATE_PER_SEC   = 0;
        constexpr int WS_SUB_BURST          = 0;
    }
}

} // namespace params
