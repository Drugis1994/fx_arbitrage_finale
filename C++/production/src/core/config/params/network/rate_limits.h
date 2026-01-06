#pragma once

namespace params {

// =============================================================================
// NETWORK - Rate limits
// =============================================================================

namespace network {
    // Rate limiting defaults
    constexpr int    REST_RATE_PER_SEC       = 20;
    constexpr int    REST_BURST              = 40;
    constexpr int    RECV_WINDOW_MS          = 5000;    // Binance/Bybit recvWindow

    // Subscription delays (per-exchange rate limits)
    constexpr int    SUB_DELAY_MS            = 50;      // Default delay between SUBSCRIBE messages
    constexpr int    BINANCE_SUB_DELAY_MS    = 250;     // Binance: 5 msg/sec rate limit
    constexpr int    BYBIT_SUB_DELAY_MS      = 100;     // Bybit subscription delay; LEGACY / UNUSED
    constexpr int    OKX_SUB_DELAY_MS        = 400;     // OKX subscription delay
    constexpr int    COINBASE_SUB_DELAY_MS   = 150;     // Coinbase subscription delay
    constexpr int    KRAKEN_SUB_DELAY_MS     = 500;     // Kraken: conservative rate limit
    constexpr int    GATEIO_SUB_DELAY_MS     = 200;     // Gate.io subscription delay; LEGACY / UNUSED
    constexpr int    KUCOIN_SUB_DELAY_MS     = 200;     // KuCoin subscription delay; LEGACY / UNUSED
}

} // namespace params
