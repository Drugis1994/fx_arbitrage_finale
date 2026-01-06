#pragma once

#include <cstdint>

namespace params {

// =============================================================================
// TIMING - Timeouts og intervaller
// =============================================================================

namespace timing {
    // Stale data thresholds
    constexpr uint64_t QUOTE_STALE_NS        = 5'000'000'000ULL;  // 5 sekunder
    constexpr uint64_t ORDER_TIMEOUT_NS      = 5'000'000'000ULL;  // 5 sekunder
    constexpr uint64_t BALANCE_STALE_NS      = 10'000'000'000ULL; // 10 sekunder; LEGACY / UNUSED
    constexpr uint64_t HEARTBEAT_STALE_NS    = 30'000'000'000ULL; // 30 sekunder
    constexpr uint64_t CONNECTION_MAX_AGE_NS = 82'800'000'000'000ULL; // 23 timer (rotation)

    // Order state management
    constexpr int64_t ORDER_STATE_TTL_NS     = 60'000'000'000LL;  // 60s TTL for order tracking
    constexpr int64_t ORDER_CLEANUP_INTERVAL_NS = 5'000'000'000LL; // Cleanup every 5s
    constexpr int64_t VENUE_PAUSE_AFTER_DISCONNECT_NS = 5'000'000'000LL; // Pause venue 5s after disconnect

    // Throttling
    constexpr uint64_t TRADE_THROTTLE_NS     = 1'000'000ULL;      // 1 ms mellom trades; LEGACY / UNUSED
    constexpr uint64_t DECISION_MIN_NS       = 1'000'000ULL;      // 1 ms min interval
    constexpr uint64_t MIN_INTERVAL_NS       = 1'000'000'000ULL;  // 1s min interval for certain ops; LEGACY / UNUSED
    constexpr uint64_t MD_RESYNC_THROTTLE_NS = 1'000'000'000ULL;  // 1s min between book resync requests
    constexpr uint64_t TSC_CALIBRATION_NS    = 100'000'000ULL;    // 100ms TSC frequency calibration

    // Quote freshness (milliseconds)
    constexpr double MAX_SNAP_AGE_MS         = 100.0;   // Max alder på snapshot
    constexpr double MAX_SNAP_AGE_DEFAULT_MS = 1000.0;  // Conservative default for risk controller
    constexpr double MAX_QUOTE_AGE_MS        = 100.0;   // Max alder på quote
    constexpr double MAX_SKEW_MS             = 200.0;   // Max klokke-skew mellom venues
    constexpr double MAX_DATA_GAP_MS         = 5000.0;  // Max gap i data
    constexpr double MAX_INGEST_TO_DECISION_MS_UNSET = 0.0; // 0 = disabled
    constexpr double MAX_ORDER_LATENCY_MS_UNSET      = 0.0; // 0 = disabled
    constexpr double MAX_DATA_GAP_MS_UNSET           = 0.0; // 0 = disabled
    constexpr long   STALE_TIMEOUT_MS        = 5000;    // Config default stale timeout

    // Time unit conversions
    constexpr uint64_t NS_PER_US             = 1'000ULL; // LEGACY / UNUSED
    constexpr uint64_t NS_PER_MS             = 1'000'000ULL;
    constexpr uint64_t NS_PER_SEC            = 1'000'000'000ULL;
    constexpr uint64_t US_PER_MS             = 1000ULL;
    constexpr uint64_t MS_PER_SEC            = 1000ULL;
    // Double divisors for floating point conversions (avoids literal 1000000.0)
    constexpr double   NS_TO_MS_DIVISOR      = 1000000.0;   // ns / NS_TO_MS_DIVISOR = ms
    constexpr double   NS_TO_SEC_DIVISOR     = 1000000000.0;// ns / NS_TO_SEC_DIVISOR = sec
    constexpr double   US_TO_MS_DIVISOR      = 1000.0;      // us / US_TO_MS_DIVISOR = ms; LEGACY / UNUSED
    constexpr double   NS_TO_US_DIVISOR      = 1000.0;      // ns / NS_TO_US_DIVISOR = us

    // Triangle/Burst Execution Timeouts
    constexpr uint64_t LEG_ORDER_TIMEOUT_NS      = 500'000'000ULL;     // 500ms per leg
    constexpr uint64_t BURST_TOTAL_TIMEOUT_NS    = 2'000'000'000ULL;   // 2s total burst timeout
    constexpr uint64_t UNWIND_URGENT_AFTER_NS    = 500'000'000ULL;     // 500ms → HIGH urgency; LEGACY / UNUSED (async/burst only)
    constexpr uint64_t UNWIND_CRITICAL_AFTER_NS  = 2'000'000'000ULL;   // 2s → CRITICAL urgency; LEGACY / UNUSED (async/burst only)
    constexpr uint64_t UNWIND_ORDER_TIMEOUT_NS   = 5'000'000'000ULL;   // 5s per unwind order; LEGACY / UNUSED (async/burst only)

    // Logging & Statistics Intervals
    constexpr uint64_t STATS_PRINT_INTERVAL_NS   = 5'000'000'000ULL;   // 5s stats printing
    constexpr uint64_t BALANCE_LOG_INTERVAL_NS   = 60'000'000'000ULL;  // 60s balance logging
    constexpr uint64_t PAIR_ARB_LOG_COOLDOWN_NS  = 1'000'000'000ULL;   // 1s pair arb log cooldown
    constexpr uint64_t TRI_ARB_LOG_COOLDOWN_NS   = 500'000'000ULL;     // 500ms triangle arb log cooldown

    // Balance Cache Intervals
    constexpr uint64_t BALANCE_MIN_FETCH_NS      = 1'000'000'000ULL;   // 1s min between fetches
    constexpr uint64_t BALANCE_RATE_LIMIT_NS     = 5'000'000'000ULL;   // 5s rate limit backoff
    constexpr uint64_t BALANCE_STALE_THRESHOLD_NS = 10'000'000'000ULL; // 10s stale threshold

    // Depth Staleness
    constexpr uint64_t DEPTH_MAX_AGE_NS          = 50'000'000ULL;      // 50ms depth staleness
    constexpr uint64_t DEPTH_STALE_WARN_NS       = 100'000'000ULL;     // 100ms warning threshold; LEGACY / UNUSED

    // Signal Staleness
    constexpr uint64_t SIGNAL_MAX_STALENESS_NS   = 50'000ULL;          // 50μs max signal staleness

    // Sync result age (drop stale results before execution)
    constexpr uint64_t RESULT_MAX_AGE_NS         = 1'000'000ULL;       // 1ms max age for sync results

    // Engine stats staleness
    constexpr uint64_t ENGINE_STALE_THRESHOLD_NS = 1'000'000ULL;       // Default: 1ms for stale tick stats

    // Pair Arb Timing
    constexpr uint64_t PAIR_MAX_EXPOSURE_NS      = 30'000'000'000ULL;  // 30s max exposure time

    // Order Execution
    constexpr double   MAX_ORDER_LATENCY_MS      = 100.0;              // Max acceptable order latency; LEGACY / UNUSED
    constexpr int      ORDER_FUTURE_WAIT_SEC     = 5;                  // Future wait timeout (all exchanges)
    constexpr int      BINANCE_ORDER_WAIT_SEC    = 5;                  // Future wait timeout (legacy alias); LEGACY / UNUSED

    // Async/Sleep Timing
    constexpr int      ASYNC_QUEUE_DRAIN_MS      = 1;                  // Async queue drain sleep; LEGACY / UNUSED
    constexpr int      WAL_FLUSH_IDLE_US         = 100;                // WAL flush thread idle sleep
    constexpr int      OKX_RETRY_DELAY_MS        = 50;                 // OKX order retry delay
    constexpr int      USER_STREAM_RECONNECT_SEC = 1;                  // User stream reconnection delay; LEGACY / UNUSED

    // Polling Intervals
    constexpr int      BALANCE_POLLER_INTERVAL_MS = 200;               // Balance poller timeout
    constexpr int      BALANCE_POLLER_FAST_MS     = 50;                // Fast balance poller timeout
    constexpr int      BALANCE_POLLER_FAST_COUNT  = 3;                 // Number of fast polls after fill
    constexpr int      TIME_SYNC_INTERVAL_MS      = 3000;              // Server time sync interval

    // WebSocket Keepalive
    constexpr int      WS_KEEPALIVE_SWEEPER_SEC  = 1;                  // Sweeper check interval
    constexpr int      WS_AUTH_DELAY_MS          = 500;                // Delay before sending auth after connect

    // Inventory Ledger
    constexpr double   LEDGER_PERSIST_SECS       = 5.0;                // Default persist interval

    // Thread sleep intervals (ring buffer drain loops)
    constexpr int      RING_DRAIN_SLEEP_MS       = 1;                  // Sleep between ring buffer drains; LEGACY / UNUSED
    constexpr int      ASYNC_LOGGER_SLEEP_MS     = 1;                  // Async logger thread sleep
    constexpr int      ORDER_JOURNAL_SLEEP_MS    = 1;                  // Order journal flush sleep
    constexpr int      TRADE_LOG_SLEEP_MS        = 1;                  // Trade log flush sleep

    // Staged run defaults
    constexpr int      DEFAULT_STAGED_RUN_STEP_SEC = 20;               // Default seconds per stage

    // Sentinel/max values for age reporting
    constexpr long     MAX_SENTINEL_AGE_MS       = 9999999;            // Max age sentinel value
}

} // namespace params
