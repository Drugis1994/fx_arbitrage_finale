#pragma once
/**
 * WebSocket Constants
 *
 * Consolidated magic numbers for WebSocket configuration.
 * Venue-specific values are documented with their requirements.
 *
 * NOTE: Values are sourced from params.h for centralized configuration.
 */

#include <cstddef>
#include <cstdint>
#include "config/params.h"

namespace ws {

// ============================================================================
// PING/PONG INTERVALS (verified against official API docs 2025-12)
// ============================================================================

/// Binance: Server sends ping every 20s, pong must be sent within 60s
/// Kraken: Server sends heartbeat every 1s, timeout at 1 min without activity
constexpr int DEFAULT_PING_INTERVAL_SEC = params::network::DEFAULT_PING_SEC;

/// OKX: Connection dropped after 30s without activity, we ping at 25s
constexpr int OKX_KEEPALIVE_INTERVAL_SEC = params::network::OKX_PING_SEC;

/// Bybit: Recommended 20s ping interval, timeout after 10 min without activity
constexpr int BYBIT_KEEPALIVE_INTERVAL_SEC = params::network::DEFAULT_PING_SEC;

/// Gate.io: Requires spot.ping every 10s for app-level keepalive
constexpr int GATEIO_KEEPALIVE_INTERVAL_SEC = params::network::GATEIO_PING_SEC;

/// Disable automatic ping (for venues with manual keepalive)
constexpr int MANUAL_PING_INTERVAL = 0;

// ============================================================================
// MESSAGE SIZE LIMITS
// ============================================================================

/// Default max WebSocket message size (2 MB)
constexpr size_t DEFAULT_MAX_MESSAGE_BYTES = params::buffers::MAX_WS_MESSAGE;

/// Binance WS API uses smaller messages (512 KB)
constexpr size_t BINANCE_WS_API_MAX_MESSAGE_BYTES = params::buffers::BINANCE_MAX_WS_MESSAGE;

// ============================================================================
// RETRY CONFIGURATION
// ============================================================================

/// Infinite retries (reconnect forever)
constexpr int INFINITE_RETRIES = 0;

// ============================================================================
// BACKOFF CONFIGURATION
// ============================================================================

/// Initial backoff delay for reconnection (ms)
constexpr int INITIAL_BACKOFF_MS = params::network::WS_BACKOFF_INITIAL_MS;

/// Maximum backoff delay (ms)
constexpr int MAX_BACKOFF_MS = params::network::WS_BACKOFF_MAX_MS;

/// Backoff multiplier base
constexpr int BACKOFF_MULTIPLIER = params::network::BACKOFF_MULTIPLIER;

} // namespace ws
