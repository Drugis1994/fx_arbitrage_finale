#pragma once

namespace params {

// =============================================================================
// NETWORK - Backoff and retry
// =============================================================================

namespace network {
    // Reconnection backoff
    constexpr int    BACKOFF_INITIAL_MS      = 500;     // LEGACY / UNUSED
    constexpr int    BACKOFF_MAX_MS          = 8000;    // LEGACY / UNUSED
    constexpr int    BACKOFF_MULTIPLIER      = 2;
    constexpr int    BACKOFF_EXPONENT_MAX    = 6;       // Max exponential shift in backoff
    constexpr double BACKOFF_JITTER_MIN      = 0.5;     // Backoff jitter min multiplier
    constexpr double BACKOFF_JITTER_MAX      = 1.0;     // Backoff jitter max multiplier
    constexpr int    WS_BACKOFF_INITIAL_MS   = 1000;    // ws_constants.h
    constexpr int    WS_BACKOFF_MAX_MS       = 60000;   // ws_constants.h

    // Adaptive delay (429 handling)
    constexpr int    ADAPTIVE_INITIAL_MS     = 50;
    constexpr int    ADAPTIVE_MIN_MS         = 20;
    constexpr int    ADAPTIVE_MAX_MS         = 2000;
    constexpr int    ADAPTIVE_MULTIPLIER     = 2;      // Adaptive delay growth factor
    constexpr int    ADAPTIVE_DECAY_STEP_MS  = 1;      // Decrease step on success
    constexpr int    RL_BACKOFF_INITIAL_MS   = 150;     // Initial 429 backoff
    constexpr int    RL_BACKOFF_MULTIPLIER   = 2;      // 429 backoff multiplier
    constexpr int    RL_BACKOFF_MAX_MS       = 5000;    // Max 429 backoff

    // OKX login retry parameters
    constexpr int    OKX_LOGIN_INITIAL_DELAY_MS = 2000; // Initial login delay
    constexpr int    OKX_LOGIN_RETRY_DELAY_MS   = 1000; // Login retry delay
    constexpr int    OKX_MAX_LOGIN_ATTEMPTS     = 10;   // Max login attempts
}

} // namespace params
