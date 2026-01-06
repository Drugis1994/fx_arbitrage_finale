#pragma once

#include <cstddef>

#include "../core/buffers.h"

namespace params {

// =============================================================================
// HEALTH - Metrics and scoring
// =============================================================================

namespace health {
    constexpr int    DEFAULT_N_VENUES        = 7;       // Default number of exchanges
    constexpr int    MAX_VENUES              = 16;      // HEALTH_MAX_VENUES
    inline constexpr const char* DEFAULT_VENUE_NAMES[MAX_VENUES] = {
        "binance", "bybit", "okx", "coinbase", "gateio", "kraken", "kucoin",
        "venue7", "venue8", "venue9", "venue10", "venue11", "venue12",
        "venue13", "venue14", "venue15"
    };
    constexpr int    MIN_VENUES_CONNECTED    = 1;
    constexpr int    MAX_CIRCUIT_TRIPS       = 10;
    constexpr int    CB_WARN_DIVISOR         = 2;       // Degraded at >= max_trips / divisor
    constexpr int    INITIAL_HEALTH_SCORE    = 100;
    constexpr int    HEALTHY_THRESHOLD       = 50;
    constexpr int    DEGRADED_THRESHOLD      = 25;
    constexpr int    SCORE_SUCCESS_DELTA     = +1;
    constexpr int    SCORE_TIMEOUT_DELTA     = -10;
    constexpr int    SCORE_ERROR_DELTA       = -5;

    // Metrics buckets
    constexpr int    LATENCY_BUCKETS         = 8;  // LEGACY / UNUSED
    constexpr int    EDGE_BUCKETS            = 8;  // LEGACY / UNUSED
    constexpr int    QUOTE_AGE_BUCKETS       = 8;  // LEGACY / UNUSED
    constexpr int    SLIPPAGE_BUCKETS        = 8;  // LEGACY / UNUSED
    constexpr int    MAX_METRICS_VENUES      = 8;  // Note: different from METRICS_MAX_VENUES macro in metrics.h
    constexpr double PERCENT_SCALE           = 100.0;  // 100% scale
    constexpr double PNL_CENTS_SCALE         = 100.0;  // P&L * scale -> cents

    // Metrics exporter
    constexpr size_t MAX_HEALTH_CHECKS       = 16;
    constexpr size_t MAX_CUSTOM_GAUGES       = 32;
    constexpr size_t MAX_CUSTOM_COUNTERS     = 32;
    constexpr size_t HTTP_BUFFER_SIZE        = 8192;
    constexpr size_t RESPONSE_BUFFER_SIZE    = 65536;
    constexpr size_t HEALTH_REPORT_BUFFER_SIZE = 4096; // HealthChecker JSON report buffer
    constexpr size_t HEALTH_MESSAGE_SIZE     = 128;
    constexpr size_t HTTP_METHOD_MAX_LEN     = 10;
    constexpr size_t HTTP_PATH_MAX_LEN       = buffers::LOG_LINE_BUFFER_SIZE - 1;
    constexpr int    METRICS_LISTEN_BACKLOG  = 16;
    constexpr int    METRICS_READ_TIMEOUT_MS = 1000;   // HTTP read timeout
    constexpr int    METRICS_WRITE_TIMEOUT_MS= 1000;   // HTTP write timeout
    constexpr int    METRICS_POLL_INTERVAL_MS= 100;    // Server poll loop interval
    constexpr int    MAX_METRICS_CONNECTIONS = 8;      // Max concurrent metrics HTTP connections

    // Circuit breaker ring buffer
    constexpr size_t CB_RING_BUFFER_SIZE     = 64;      // Ring buffer for trip timestamps
}

} // namespace params
