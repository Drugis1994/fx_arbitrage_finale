#pragma once

namespace params {

// =============================================================================
// NETWORK - WebSocket
// =============================================================================

namespace network {
    // Connection timeouts
    constexpr int    WS_CONNECT_TIMEOUT_SEC  = 30;

    // Ping/keepalive intervals (fra exchange API docs - ikke endre!)
    constexpr int    DEFAULT_PING_SEC        = 20;      // Binance, Bybit
    constexpr int    OKX_PING_SEC            = 25;      // OKX drops etter 30s
    constexpr int    GATEIO_PING_SEC         = 10;      // Gate.io krever 10s
    constexpr int    KRAKEN_TOKEN_EXPIRE_SEC = 900;     // 15 min token; LEGACY / UNUSED
    constexpr int    BINANCE_USER_WS_SEC     = 1500;    // 25 min keepalive; LEGACY / UNUSED

    // WebSocket retry limits
    constexpr int    WS_MAX_RECONNECT_ATTEMPTS = 10;     // Max reconnect attempts before pause

    // WebSocket read timeout
    constexpr int    WS_READ_TIMEOUT_SEC     = 5;       // Read timeout for WS messages
}

} // namespace params
