#pragma once
// params.h - Alle justerbare systemparametere på ett sted
// Endre verdier her, rekompiler, ferdig.
//
// MERK: Noen verdier (ping intervals, recvWindow) er diktert av exchange API
// og bør ikke endres uten å sjekke exchange dokumentasjon.

#include <cstdint>
#include <cstddef>

namespace params {

// =============================================================================
// TIMING - Timeouts og intervaller
// =============================================================================

namespace timing {
    // Stale data thresholds
    constexpr uint64_t QUOTE_STALE_NS        = 5'000'000'000ULL;  // 5 sekunder
    constexpr uint64_t ORDER_TIMEOUT_NS      = 5'000'000'000ULL;  // 5 sekunder
    constexpr uint64_t BALANCE_STALE_NS      = 10'000'000'000ULL; // 10 sekunder
    constexpr uint64_t HEARTBEAT_STALE_NS    = 30'000'000'000ULL; // 30 sekunder
    constexpr uint64_t CONNECTION_MAX_AGE_NS = 82'800'000'000'000ULL; // 23 timer (rotation)

    // Order state management
    constexpr int64_t ORDER_STATE_TTL_NS     = 60'000'000'000LL;  // 60s TTL for order tracking
    constexpr int64_t ORDER_CLEANUP_INTERVAL_NS = 5'000'000'000LL; // Cleanup every 5s
    constexpr int64_t VENUE_PAUSE_AFTER_DISCONNECT_NS = 5'000'000'000LL; // Pause venue 5s after disconnect

    // Throttling
    constexpr uint64_t TRADE_THROTTLE_NS     = 1'000'000ULL;      // 1 ms mellom trades
    constexpr uint64_t DECISION_MIN_NS       = 1'000'000ULL;      // 1 ms min interval
    constexpr uint64_t MIN_INTERVAL_NS       = 1'000'000'000ULL;  // 1s min interval for certain ops

    // Quote freshness (milliseconds)
    constexpr double MAX_SNAP_AGE_MS         = 100.0;   // Max alder på snapshot
    constexpr double MAX_QUOTE_AGE_MS        = 100.0;   // Max alder på quote
    constexpr double MAX_SKEW_MS             = 200.0;   // Max klokke-skew mellom venues
    constexpr double MAX_DATA_GAP_MS         = 5000.0;  // Max gap i data
    constexpr long   STALE_TIMEOUT_MS        = 5000;    // Config default stale timeout

    // Time unit conversions
    constexpr uint64_t NS_PER_MS             = 1'000'000ULL;
    constexpr uint64_t NS_PER_SEC            = 1'000'000'000ULL;
    constexpr uint64_t MS_PER_SEC            = 1000ULL;

    // Triangle/Burst Execution Timeouts
    constexpr uint64_t LEG_ORDER_TIMEOUT_NS      = 500'000'000ULL;     // 500ms per leg
    constexpr uint64_t BURST_TOTAL_TIMEOUT_NS    = 2'000'000'000ULL;   // 2s total burst timeout
    constexpr uint64_t UNWIND_URGENT_AFTER_NS    = 500'000'000ULL;     // 500ms → HIGH urgency
    constexpr uint64_t UNWIND_CRITICAL_AFTER_NS  = 2'000'000'000ULL;   // 2s → CRITICAL urgency
    constexpr uint64_t UNWIND_ORDER_TIMEOUT_NS   = 5'000'000'000ULL;   // 5s per unwind order

    // Logging & Statistics Intervals
    constexpr uint64_t STATS_PRINT_INTERVAL_NS   = 5'000'000'000ULL;   // 5s stats printing
    constexpr uint64_t BALANCE_LOG_INTERVAL_NS   = 60'000'000'000ULL;  // 60s balance logging
    constexpr uint64_t PAIR_ARB_LOG_COOLDOWN_NS  = 1'000'000'000ULL;   // 1s pair arb log cooldown

    // Balance Cache Intervals
    constexpr uint64_t BALANCE_MIN_FETCH_NS      = 1'000'000'000ULL;   // 1s min between fetches
    constexpr uint64_t BALANCE_RATE_LIMIT_NS     = 5'000'000'000ULL;   // 5s rate limit backoff
    constexpr uint64_t BALANCE_STALE_THRESHOLD_NS = 10'000'000'000ULL; // 10s stale threshold

    // Depth Staleness
    constexpr uint64_t DEPTH_MAX_AGE_NS          = 50'000'000ULL;      // 50ms depth staleness
    constexpr uint64_t DEPTH_STALE_WARN_NS       = 100'000'000ULL;     // 100ms warning threshold
}

// =============================================================================
// RISK - Risikoparametere og limiter
// =============================================================================

namespace risk {
    // Edge thresholds (basis points)
    constexpr double MIN_EDGE_BPS            = 5.0;     // Minimum edge for trade
    constexpr double MAX_EDGE_BPS            = 500.0;   // Suspekt hvis høyere (production guard)
    constexpr double MIN_SPREAD_BPS          = 5.0;     // Minimum spread for pair arb

    // Slippage limits (basis points)
    constexpr double MAX_SLIP_BPS            = 50.0;    // Max slippage per trade
    constexpr double MAX_EXIT_SLIP_BPS       = 100.0;   // Max slippage på exit
    constexpr double MAX_EXIT_COST_BPS       = 50.0;    // Max exit kostnad

    // Position limits
    constexpr double MAX_NOTIONAL_USD        = 5000.0;  // Max posisjon per leg
    constexpr double MIN_ORDER_SIZE_USD      = 10.0;    // Minimum ordre størrelse
    constexpr double MIN_BALANCE_BUFFER      = 0.01;    // 1% reserve buffer
    constexpr double DEPTH_FACTOR            = 0.7;     // Depth simulering faktor
    constexpr double MIN_FILL_RATIO          = 0.95;    // 95% minimum fill
    constexpr double START_QTY_DEFAULT       = 5000.0;  // Default start quantity
    constexpr double MIN_VIABLE_SIZE         = 1e-8;    // Minimum viable order size

    // Circuit breaker
    constexpr int    MAX_CONCURRENT_ORDERS   = 5;
    constexpr int    MAX_CONSECUTIVE_FAILS   = 3;
    constexpr int    MAX_CONSECUTIVE_SLOW    = 3;
    constexpr double DAILY_LOSS_LIMIT_USD    = -500.0;
    constexpr int    CIRCUIT_FAIL_COUNT      = 5;       // Fails i 60s window
    constexpr uint64_t CIRCUIT_WINDOW_NS     = 60'000'000'000ULL; // 60 sekunder

    // Inventory validation
    constexpr double MAX_ABS_DIFF            = 1.0;     // Max absolute difference
    constexpr double MAX_REL_DIFF            = 0.01;    // Max relative difference 1%

    // Retry attempts
    constexpr int    MAX_RETRY_ATTEMPTS      = 3;       // Max attempts for retryable operations

    // Triangle Sequential Execution Defaults
    constexpr double TRI_MIN_EDGE_BPS            = 5.0;    // Minimum edge for triangle
    constexpr double TRI_TARGET_NOTIONAL_USD     = 1000.0; // Target triangle size
    constexpr double TRI_MIN_NOTIONAL_USD        = 10.0;   // Minimum viable triangle
    constexpr double TRI_MAX_EDGE_BPS            = 500.0;  // Sanity check threshold

    // Pair Arb Execution Defaults
    constexpr double PAIR_MIN_EDGE_BPS           = 3.0;    // Minimum edge for pair arb
    constexpr double PAIR_MAX_SLIP_BPS           = 50.0;   // Max slippage for pair arb
    constexpr double PAIR_MAX_NOTIONAL_USD       = 1000.0; // Max per-leg pair arb size
}

// =============================================================================
// NETWORK - WebSocket og HTTP
// =============================================================================

namespace network {
    // Connection timeouts
    constexpr int    WS_CONNECT_TIMEOUT_SEC  = 30;
    constexpr int    HTTP_CONNECT_TIMEOUT_MS = 2000;    // Fail fast on cold connection
    constexpr int    HTTP_REQUEST_TIMEOUT_MS = 5000;
    constexpr int    HFT_CONNECT_TIMEOUT_MS  = 1000;    // Cached connection
    constexpr int    HFT_REQUEST_TIMEOUT_MS  = 3000;

    // HTTP connection pool (pre-warmed connections)
    constexpr int    HTTP_POOL_CONNECT_MS    = 5000;    // Pool warmup connect timeout
    constexpr int    HTTP_POOL_REQUEST_MS    = 10000;   // Pool request timeout
    constexpr int    HTTP_POOL_CONNECTIONS   = 2;       // Connections per host

    // Exchange-specific timeouts (fra API docs)
    constexpr int    COINBASE_CONNECT_MS     = 5000;
    constexpr int    COINBASE_REQUEST_MS     = 10000;

    // Ping/keepalive intervals (fra exchange API docs - ikke endre!)
    constexpr int    DEFAULT_PING_SEC        = 20;      // Binance, Bybit
    constexpr int    OKX_PING_SEC            = 25;      // OKX drops etter 30s
    constexpr int    GATEIO_PING_SEC         = 10;      // Gate.io krever 10s
    constexpr int    KRAKEN_TOKEN_EXPIRE_SEC = 900;     // 15 min token
    constexpr int    BINANCE_USER_WS_SEC     = 1500;    // 25 min keepalive

    // Reconnection backoff
    constexpr int    BACKOFF_INITIAL_MS      = 500;
    constexpr int    BACKOFF_MAX_MS          = 8000;
    constexpr int    BACKOFF_MULTIPLIER      = 2;
    constexpr int    WS_BACKOFF_INITIAL_MS   = 1000;    // ws_constants.h
    constexpr int    WS_BACKOFF_MAX_MS       = 60000;   // ws_constants.h

    // Rate limiting defaults
    constexpr int    REST_RATE_PER_SEC       = 20;
    constexpr int    REST_BURST              = 40;
    constexpr int    RECV_WINDOW_MS          = 5000;    // Binance/Bybit recvWindow

    // Adaptive delay (429 handling)
    constexpr int    ADAPTIVE_INITIAL_MS     = 50;
    constexpr int    ADAPTIVE_MIN_MS         = 20;
    constexpr int    ADAPTIVE_MAX_MS         = 2000;
    constexpr int    RL_BACKOFF_INITIAL_MS   = 150;     // Initial 429 backoff
    constexpr int    RL_BACKOFF_MAX_MS       = 5000;    // Max 429 backoff

    // Subscription delays
    constexpr int    SUB_DELAY_MS            = 50;      // Delay between SUBSCRIBE messages
}

// =============================================================================
// BUFFERS - Kapasiteter og størrelser
// =============================================================================

namespace buffers {
    // Ring buffers (må være power of 2 for bitmask optimization)
    constexpr size_t TICK_RING_CAPACITY      = 8192;
    constexpr size_t RESULT_RING_CAPACITY    = 8192;
    constexpr size_t ORDER_EVENT_RING_SIZE   = 1024;
    constexpr size_t LOG_RING_CAPACITY       = 4096;    // Async logger
    constexpr size_t TRADE_LOG_RING_CAPACITY = 4096;    // Trade logging
    constexpr size_t ORDER_JOURNAL_RING_CAP  = 1024;    // Order journal per venue
    constexpr size_t STATE_STORE_RING_CAP    = 4096;    // State store

    // Engine limits
    constexpr int    MAX_ROUTES              = 4096;    // MAX_BITMAP_ROUTES
    constexpr int    MAX_VENUES              = 16;
    constexpr int    MAX_CURRENCIES          = 64;
    constexpr int    MAX_PAIRS               = 256;

    // Order tracking
    constexpr int    MAX_ORDERS_PER_VENUE    = 64;
    constexpr int    MAX_PENDING_ORDERS      = 64;
    constexpr int    MAX_SYMBOLS_PER_VENUE   = 64;
    constexpr int    MAX_RESYNC_ORDERS       = 256;
    constexpr size_t ORDER_HANDLE_POOL_SIZE  = 64;      // Lock-free order handle pool
    constexpr size_t ASYNC_CTX_POOL_SIZE     = 64;      // Async context pool
    constexpr size_t ORDER_STATE_POOL_SIZE   = 64;      // Order state tracking pool

    // Depth simulation
    constexpr int    DEPTH_LEVELS            = 5;       // Default depth levels
    constexpr int    DEPTH_LEVELS_EXTENDED   = 20;      // Extended depth for pair arb
    constexpr int    MAX_EXIT_HOPS           = 4;       // Maximum legs in exit path
    constexpr int    MAX_EXIT_PATHS          = 32;      // Maximum paths to evaluate
    constexpr int    BFS_QUEUE_SIZE          = 256;
    constexpr int    ORDERBOOK_CAPACITY      = 100;     // FlatOrderBook levels
    constexpr int    HFT_TOP_LEVELS          = 10;      // HFT orderbook seqlock levels

    // Socket buffers (HFT optimized)
    constexpr size_t SO_RCVBUF_SIZE          = 262144;  // 256 KB burst handling
    constexpr size_t SO_SNDBUF_SIZE          = 65536;   // 64 KB order batching
    constexpr size_t WS_READ_BUFFER          = 65536;   // 64 KB
    constexpr size_t MAX_WS_MESSAGE          = 2097152; // 2 MB default
    constexpr size_t BINANCE_MAX_WS_MESSAGE  = 524288;  // 512 KB Binance WS API

    // String/format buffers
    constexpr size_t PAIR_STR_SIZE           = 32;
    constexpr size_t CURRENCY_STR_SIZE       = 16;
    constexpr size_t SYMBOL_MAX_LENGTH       = 23;      // Max symbol length
    constexpr size_t ORDER_ID_MAX_LENGTH     = 64;      // Max order ID length
    constexpr size_t CLIENT_ID_MAX_LENGTH    = 40;      // Max client order ID length
    constexpr size_t FORMAT_BUFFER_SIZE      = 64;
    constexpr size_t FORMAT_BUFFER_COUNT     = 8;       // Rotating format buffers
    constexpr size_t JSON_BUFFER_SIZE        = 512;
    constexpr size_t PADDED_JSON_INITIAL     = 8192;
    constexpr size_t HEADER_BUFFER_SIZE      = 256;     // HTTP header buffer
    constexpr size_t MAX_HTTP_HEADERS        = 8;       // Max HTTP headers

    // Risk controller
    constexpr size_t SYMBOL_LIMITS_SLOTS     = 2048;    // Hash table slots
    constexpr size_t FAIL_HISTORY_SIZE       = 32;      // Sliding window

    // Subscription batching (per exchange)
    constexpr int    BINANCE_BATCH_SIZE      = 50;
    constexpr int    OKX_BATCH_SIZE          = 100;
    constexpr int    KRAKEN_BATCH_SIZE       = 100;
    constexpr int    BYBIT_BATCH_SIZE        = 50;
    constexpr int    COINBASE_BATCH_SIZE     = 100;

    // Message deduplication
    constexpr size_t DEDUP_CAPACITY          = 1024;

    // Pair arb cache
    constexpr int    PAIR_ARB_MAX_PAIRS      = 700;     // Supports large instrument sets
    constexpr int    PAIR_ARB_MAX_VENUES     = 16;
    constexpr int    PAIR_ARB_MAX_CCY        = 256;     // Maximum currency indices
    constexpr int    PAIR_ARB_SIGNAL_QUEUE   = 64;      // Signal queue size

    // Instrument registry
    constexpr int    INITIAL_HASH_CAPACITY   = 128;
    constexpr int    INITIAL_ID_CAPACITY     = 64;
    constexpr double MAX_LOAD_FACTOR         = 0.75;

    // Parser buffers
    constexpr size_t PARSER_DEFAULT_CAPACITY = 65536;   // 64KB
    constexpr size_t PARSER_INITIAL_SIZE     = 4096;
}

// =============================================================================
// HEALTH - Helsesjekk og metrics
// =============================================================================

namespace health {
    constexpr int    DEFAULT_N_VENUES        = 7;       // Default number of exchanges
    constexpr int    MAX_VENUES              = 16;      // HEALTH_MAX_VENUES
    constexpr int    MIN_VENUES_CONNECTED    = 1;
    constexpr int    MAX_CIRCUIT_TRIPS       = 10;
    constexpr int    INITIAL_HEALTH_SCORE    = 100;
    constexpr int    HEALTHY_THRESHOLD       = 50;
    constexpr int    DEGRADED_THRESHOLD      = 25;
    constexpr int    SCORE_SUCCESS_DELTA     = +1;
    constexpr int    SCORE_TIMEOUT_DELTA     = -10;
    constexpr int    SCORE_ERROR_DELTA       = -5;

    // Metrics buckets
    constexpr int    LATENCY_BUCKETS         = 8;
    constexpr int    EDGE_BUCKETS            = 8;
    constexpr int    QUOTE_AGE_BUCKETS       = 8;
    constexpr int    SLIPPAGE_BUCKETS        = 8;
    constexpr int    METRICS_MAX_VENUES      = 8;

    // Metrics exporter
    constexpr size_t MAX_HEALTH_CHECKS       = 16;
    constexpr size_t MAX_CUSTOM_GAUGES       = 32;
    constexpr size_t MAX_CUSTOM_COUNTERS     = 32;
    constexpr size_t HTTP_BUFFER_SIZE        = 8192;
    constexpr size_t RESPONSE_BUFFER_SIZE    = 65536;

    // State store
    constexpr uint32_t WAL_FILE_MAGIC        = 0x57414C31;  // "WAL1"
    constexpr uint32_t CHECKPOINT_MAGIC      = 0x43484B31;  // "CHK1"
    constexpr size_t WAL_HEADER_SIZE         = 64;

    // Recovery
    constexpr int    MAX_ORPHAN_ORDERS       = 256;
    constexpr int    RECOVERY_MAX_VENUES     = 16;
}

// =============================================================================
// TUNING - Performance tuning (avansert)
// =============================================================================

namespace tuning {
    // Spinlock/polling - reduced from 10000 to avoid CPU burn (2024-12-31)
    constexpr int    PRODUCER_SPIN_LIMIT     = 256;
    constexpr int    VERSION_SPIN_LIMIT      = 1000;    // Venue book consistency (was 10000)
    constexpr int    SEQLOCK_MAX_SPINS       = 1000;    // ~2µs at 2ns per pause (was 10000)
    constexpr int    ATOMIC_BACKOFF_SPINS    = 16;
    constexpr int    BALANCE_READ_SPINS      = 100;     // Max read spins for balance cache

    // Adaptive CPU Backoff (Main Event Loop)
    // Multi-tier backoff for CPU efficiency during idle periods
    constexpr uint32_t ADAPTIVE_BACKOFF_TIER1    = 64;     // 0-63: aggressive spin with pause
    constexpr uint32_t ADAPTIVE_BACKOFF_TIER2    = 256;    // 64-255: sched_yield()
    constexpr uint32_t ADAPTIVE_BACKOFF_MAX      = 1024;   // 256+: nanosleep (cap counter)

    // Batch processing
    constexpr int    POLL_CHUNK_SIZE         = 512;
    // SIMD batch size: 8 for AVX2/AVX-512/NEON (2024-12-31)
#if defined(__AVX512F__)
    constexpr int    SIMD_BATCH_SIZE         = 8;       // AVX-512: 8 doubles
#elif defined(__AVX2__) || defined(__ARM_NEON) || defined(__aarch64__)
    constexpr int    SIMD_BATCH_SIZE         = 8;       // AVX2/NEON: 4 doubles x 2 regs
#else
    constexpr int    SIMD_BATCH_SIZE         = 4;       // SSE: 2 doubles x 2 regs
#endif
    constexpr int    STATS_BATCH_SIZE        = 64;      // Stats update batch
    constexpr int    STATS_SAMPLE_RATE       = 64;      // Update detailed stats 1/N times

    // Highwater update frequency (bitmask, power of 2 - 1)
    constexpr int    HW_TICK_UPDATE_MASK     = 127;     // Every 128 ticks
    constexpr int    HW_RESULT_UPDATE_MASK   = 63;      // Every 64 results
    constexpr int    CONNECTION_CHECK_MASK   = 1023;    // Every ~1000 messages
    constexpr uint64_t STATS_SAMPLE_MASK     = 63;      // Update every 64 ticks

    // Prefetch thresholds
    constexpr int    PREFETCH_L1_THRESHOLD   = 50;      // n_ccy < 50
    constexpr int    PREFETCH_L2_THRESHOLD   = 100;     // n_ccy < 100
    constexpr int    PREFETCH_DEPTH_1        = 11;
    constexpr int    PREFETCH_DEPTH_2        = 15;
    constexpr int    PREFETCH_DEPTH_3        = 12;

    // Epsilon values
    constexpr double PRICE_CHANGE_EPSILON    = 1e-6;    // Skip eval if change < this
    constexpr double FLOAT_COMPARE_EPSILON   = 1e-12;   // Floating point comparison
    constexpr double ZERO_TOLERANCE          = 1e-9;    // Effectively zero
    constexpr double MIN_EDGE_THRESHOLD      = 1e-9;    // Minimum edge threshold
    constexpr double MIN_PRICE_THRESHOLD     = 1e-8;    // Minimum price threshold
    constexpr double TICK_EPSILON            = 0.5;     // Tick size epsilon
    constexpr double FP_EPSILON              = 1e-9;    // Floating point epsilon

    // Binary search (depth simulation)
    constexpr int    MAX_SEARCH_ITERATIONS   = 20;
    constexpr double SEARCH_TOLERANCE        = 0.01;    // 1% convergence

    // Cache line sizes
#if defined(__APPLE__) && defined(__aarch64__)
    constexpr size_t CACHE_LINE              = 128;     // Apple Silicon
#else
    constexpr size_t CACHE_LINE              = 64;      // x86_64 / ARM
#endif

    // Compression (WebSocket)
    constexpr int    ZLIB_LEVEL              = 1;       // Fastest
    constexpr int    ZLIB_MEM_LEVEL          = 4;       // Low memory

    // Memory allocation
    constexpr size_t HUGE_PAGE_SIZE          = 2 * 1024 * 1024;    // 2MB
    constexpr size_t HUGE_PAGE_THRESHOLD     = 2 * 1024 * 1024;    // Use huge pages for >= 2MB
    constexpr size_t THP_THRESHOLD           = 512 * 1024;         // Use THP advice for >= 512KB

    // Hash constants (FNV-1a)
    constexpr uint64_t FNV_OFFSET            = 14695981039346656037ULL;
    constexpr uint64_t FNV_PRIME             = 1099511628211ULL;

    // BPS scale
    constexpr double BPS_SCALE               = 10000.0;
}

// =============================================================================
// APPS - Applikasjonsspesifikke verdier
// =============================================================================

namespace apps {
    constexpr int    MAX_VENUE_STATS         = 16;
    constexpr size_t MAX_ROUTE_STATS         = 64;
    constexpr int    EDGE_BUCKETS            = 9;
    constexpr int    NUM_VENUE_SHARDS        = 16;
}

// =============================================================================
// VENUES - Per-venue default rate limits (kan overstyres i config)
// =============================================================================

namespace venues {
    // =========================================================================
    // Binance - https://binance-docs.github.io/apidocs/spot/en/
    // =========================================================================
    namespace binance {
        // Rate limiting
        constexpr int RATE_LIMIT             = 20;
        constexpr int RATE_BURST             = 40;
        // API timing (fra docs: recvWindow max 60000, anbefalt 5000)
        constexpr int RECV_WINDOW_MS         = 5000;
        constexpr int STALE_TIMEOUT_MS       = 5000;
        // WebSocket (docs: ping every 3 min, connection drops after 24h)
        constexpr int WS_PING_SEC            = 20;       // Conservative
        constexpr int WS_KEEPALIVE_SEC       = 1500;     // 25 min user stream
        constexpr int WS_MAX_CONN_SEC        = 82800;    // 23h rotation
        // Depth
        constexpr int DEPTH_LEVELS           = 20;       // 5, 10, 20
        // Timestamp: milliseconds since epoch
    }

    // =========================================================================
    // Bybit - https://bybit-exchange.github.io/docs/v5/intro
    // =========================================================================
    namespace bybit {
        // Rate limiting
        constexpr int RATE_LIMIT             = 10;
        constexpr int RATE_BURST             = 20;
        // API timing (docs: recv_window max 5000)
        constexpr int RECV_WINDOW_MS         = 5000;
        constexpr int STALE_TIMEOUT_MS       = 5000;
        // WebSocket (docs: ping every 20s, connection drops after 24h)
        constexpr int WS_PING_SEC            = 20;
        constexpr int WS_KEEPALIVE_SEC       = 300;      // 5 min private channel
        // Depth
        constexpr int DEPTH_LEVELS           = 25;       // 1, 25, 50, 200
        // Timestamp: milliseconds since epoch
    }

    // =========================================================================
    // OKX - https://www.okx.com/docs-v5/en/
    // =========================================================================
    namespace okx {
        // Rate limiting
        constexpr int RATE_LIMIT             = 10;
        constexpr int RATE_BURST             = 20;
        // API timing (no recvWindow, uses timestamp validation ±30s)
        constexpr int STALE_TIMEOUT_MS       = 5000;
        constexpr int TIMESTAMP_TOLERANCE_SEC = 30;      // Server rejects if >30s drift
        // WebSocket (docs: ping every 30s max, connection drops after 24h)
        constexpr int WS_PING_SEC            = 25;       // Conservative before 30s timeout
        constexpr int WS_KEEPALIVE_SEC       = 25;
        // Depth
        constexpr int DEPTH_LEVELS           = 5;        // books5, books, books-l2-tbt
        // Timestamp: ISO 8601 format (YYYY-MM-DDTHH:MM:SS.sssZ)
    }

    // =========================================================================
    // Coinbase - https://docs.cdp.coinbase.com/advanced-trade/docs/
    // =========================================================================
    namespace coinbase {
        // Rate limiting
        constexpr int RATE_LIMIT             = 30;
        constexpr int RATE_BURST             = 50;
        // API timing
        constexpr int STALE_TIMEOUT_MS       = 5000;
        constexpr int CONNECT_TIMEOUT_MS     = 5000;
        constexpr int REQUEST_TIMEOUT_MS     = 10000;
        // WebSocket
        constexpr int WS_PING_SEC            = 30;
        constexpr int WS_USER_REFRESH_SEC    = 110;      // JWT refresh before 2min expiry
        // Depth
        constexpr int DEPTH_LEVELS           = 10;
        // Timestamp: Unix seconds with decimal (1234567890.123)
    }

    // =========================================================================
    // Kraken - https://docs.kraken.com/api/
    // =========================================================================
    namespace kraken {
        // Rate limiting (svært konservativ pga. strenge limits)
        constexpr int RATE_LIMIT             = 1;
        constexpr int RATE_BURST             = 2;
        // API timing
        constexpr int STALE_TIMEOUT_MS       = 5000;
        constexpr int TOKEN_EXPIRE_SEC       = 900;      // 15 min WS token
        // WebSocket
        constexpr int WS_PING_SEC            = 30;
        // Depth
        constexpr int DEPTH_LEVELS           = 10;       // 10, 25, 100, 500, 1000
        // Nonce: strictly increasing, typically ms*1000 for µs precision
    }

    // =========================================================================
    // Gate.io - https://www.gate.io/docs/developers/apiv4/en/
    // =========================================================================
    namespace gateio {
        // Rate limiting
        constexpr int RATE_LIMIT             = 10;
        constexpr int RATE_BURST             = 20;
        // API timing
        constexpr int STALE_TIMEOUT_MS       = 5000;
        // WebSocket (docs: MUST ping every 10s or disconnect)
        constexpr int WS_PING_SEC            = 10;       // Obligatorisk!
        // Depth
        constexpr int DEPTH_LEVELS           = 20;
        // Signature: HMAC-SHA512 of (method + path + query + hash(body) + timestamp)
    }

    // =========================================================================
    // KuCoin - https://docs.kucoin.com/
    // =========================================================================
    namespace kucoin {
        // Rate limiting
        constexpr int RATE_LIMIT             = 10;
        constexpr int RATE_BURST             = 20;
        // API timing
        constexpr int STALE_TIMEOUT_MS       = 5000;
        // WebSocket (ping interval fetched from /api/v1/bullet-public)
        constexpr int WS_PING_SEC            = 30;       // Fallback if API fails
        // Depth
        constexpr int DEPTH_LEVELS           = 20;
        // Signature: HMAC-SHA256 Base64 of (timestamp + method + endpoint + body)
    }
}

} // namespace params
