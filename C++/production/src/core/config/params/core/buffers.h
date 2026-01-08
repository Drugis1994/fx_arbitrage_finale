#pragma once

#include <cstddef>
#include <cstdint>

namespace params {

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
    constexpr size_t ORDER_EVENT_DRAIN_BATCH = 1024;    // Max events per drain call
    constexpr size_t VENUE_EVENT_DRAIN_BATCH = 256;     // Max events per venue drain

    // Engine limits
    constexpr int    MAX_ROUTES              = 4096;    // MAX_BITMAP_ROUTES
    constexpr int    MAX_VENUES              = 16;
    constexpr int    MAX_CURRENCIES          = 64;
    constexpr int    MAX_PAIRS               = 256;     // LEGACY / UNUSED
    constexpr int    SIGNAL_BRIDGE_MAX_CCY   = 32;      // Triangle signal bridge cache dimension
    constexpr int    TRIANGLE_LEGS           = 3;       // Number of legs in triangle arbitrage
    constexpr int    PAIR_THRESHOLD_DIVISOR  = 2;       // Pair route optimization threshold

    // Order tracking
    constexpr int    MAX_ORDERS_PER_VENUE    = 64;
    constexpr int    MAX_PENDING_ORDERS      = 64;      // LEGACY / UNUSED
    constexpr int    MAX_SYMBOLS_PER_VENUE   = 64;
    constexpr int    MAX_RESYNC_ORDERS       = 256;
    constexpr size_t ORDER_HANDLE_POOL_SIZE  = 64;      // Lock-free order handle pool
    constexpr size_t ASYNC_CTX_POOL_SIZE     = 64;      // Async context pool
    constexpr size_t ASYNC_CTX_STORAGE_SIZE  = 256;     // AsyncExecContext storage bytes
    constexpr size_t ASYNC_CTX_POOL_BITMASK  = 32;      // Bitmask-limited pool (32-bit uint)
    constexpr size_t ORDER_STATE_POOL_SIZE   = 64;      // Order state tracking pool; LEGACY / UNUSED
    constexpr size_t FIXED_POOL_DEFAULT_SIZE = 4096;    // FixedPool default capacity

    // Depth simulation
    constexpr int    DEPTH_LEVELS            = 20;      // Default depth levels (HFT sizing)
    constexpr int    DEPTH_LEVELS_EXTENDED   = 20;      // Extended depth for pair arb
    constexpr int    MAX_EXIT_HOPS           = 4;       // Maximum legs in exit path
    constexpr int    MAX_EXIT_PATHS          = 32;      // Maximum paths to evaluate
    constexpr int    BFS_QUEUE_SIZE          = 256;     // LEGACY / UNUSED
    constexpr int    ORDERBOOK_CAPACITY      = 32;      // FullBook levels (align with FLAT_OB_MAX_LEVELS)
    constexpr int    SLOT_ORDERBOOK_LEVELS   = 50;      // SlotOrderBook max levels
    constexpr int    HFT_TOP_LEVELS          = 10;      // HFT orderbook seqlock levels
    constexpr size_t FLAT_OB_MAX_LEVELS      = 32;      // Flat orderbook SIMD levels (power of 2)
    constexpr size_t DEPTH_DELTA_RING_SIZE   = 64;      // Bounded delta buffer (power of 2)
    constexpr size_t DEPTH_DELTA_MAX_LEVELS  = static_cast<size_t>(ORDERBOOK_CAPACITY);
    constexpr int    DEPTH_CACHE_ARRAYS      = 3;       // Number of depth cache arrays per bot
    constexpr size_t TEMP_BALANCE_ARRAY_SIZE = 100;     // Temporary balance array for get_balance_impl()

    // Socket buffers (HFT optimized)
    constexpr size_t SO_RCVBUF_SIZE          = 524288;  // 512 KB burst handling
    constexpr size_t SO_SNDBUF_SIZE          = 131072;  // 128 KB order batching
    constexpr size_t WS_READ_BUFFER          = 262144;  // 256 KB
    constexpr size_t MAX_WS_MESSAGE          = 2097152; // 2 MB default
    constexpr size_t BINANCE_MAX_WS_MESSAGE  = 524288;  // 512 KB Binance WS API
    constexpr size_t WS_INGRESS_RING_SIZE    = 64;      // Per-venue ingress ring slots (power of 2)
    constexpr size_t WS_INGRESS_SLOT_BYTES   = MAX_WS_MESSAGE;  // Per-slot payload cap

    // String/format buffers
    constexpr size_t PAIR_STR_SIZE           = 32;
    constexpr size_t CURRENCY_STR_SIZE       = 16;
    constexpr size_t CURRENCY_MIN_LENGTH     = 2;       // Min currency length (e.g. "BT" not valid, "BTC" is)
    constexpr size_t CURRENCY_MAX_LENGTH     = 10;      // Max currency length (e.g. "SHIB1000")
    constexpr size_t SYMBOL_MAX_LENGTH       = 23;      // Max symbol length
    constexpr size_t ORDER_ID_MAX_LENGTH     = 64;      // Max order ID length
    constexpr size_t CLIENT_ID_MAX_LENGTH    = 40;      // Max client order ID length
    constexpr size_t CLIENT_ORDER_ID_LEN     = 24;      // Generated client order ID length
    // WebSocket order result buffers (ws_types.h)
    constexpr size_t WS_ORDER_ID_SIZE        = 64;
    constexpr size_t WS_CLIENT_ORDER_ID_SIZE = 64;
    constexpr size_t WS_SYMBOL_SIZE          = 32;
    constexpr size_t WS_SIDE_SIZE            = 8;
    constexpr size_t WS_STATUS_SIZE          = 24;
    constexpr size_t WS_COMMISSION_ASSET_SIZE = 16;
    constexpr size_t FORMAT_BUFFER_SIZE      = 64;

    // Exchange precision limits
    constexpr int    MAX_DECIMAL_PLACES      = 8;       // Max decimal precision for qty/price
    constexpr int    MAX_DECIMAL_ITERATIONS  = 10;      // Max iterations in decimal counting loops
    constexpr int    SYMBOL_META_DECIMAL_ITERATIONS = 15; // Symbol meta decimal detection loop cap
    constexpr int    DEFAULT_PRICE_PRECISION = 8;       // Default price decimal places
    constexpr int    DEFAULT_QTY_PRECISION   = 8;       // Default quantity decimal places
    constexpr int    SIGNIFICANT_DIGITS      = 8;       // fast_fmt::dbl significant digits
    constexpr int    PRICE_MAX_DECIMALS      = 10;      // fast_fmt::price max decimals
    constexpr size_t FORMAT_BUFFER_COUNT     = 8;       // Rotating format buffers
    constexpr size_t JSON_BUFFER_SIZE        = 512;
    constexpr size_t PADDED_JSON_INITIAL     = 8192;
    constexpr size_t HEADER_BUFFER_SIZE      = 256;     // HTTP header buffer
    constexpr size_t MAX_HTTP_HEADERS        = 8;       // Max HTTP headers
    constexpr size_t ORDER_BUFFER_SIZE       = 1024;    // Order message buffer (order_builder.h)

    // Query/request buffers
    constexpr size_t QUERY_BUFFER_SIZE       = 512;     // REST query string buffer
    constexpr size_t BODY_BUFFER_SIZE        = 512;     // HTTP body buffer; LEGACY / UNUSED
    constexpr size_t URL_BUFFER_SIZE         = 768;     // Full URL buffer
    constexpr size_t SIGN_BUFFER_SIZE        = 512;     // Signature pre-hash buffer
    constexpr size_t PATH_BUFFER_SIZE        = 256;     // File path buffer

    // Queue sizes
    constexpr size_t ASYNC_QUEUE_SIZE        = 32;      // Async order queue; LEGACY / UNUSED (async/burst only)
    constexpr size_t RESULT_QUEUE_SIZE       = 32;      // Result queue; LEGACY / UNUSED (async/burst only)
    constexpr size_t SYNC_RESULTS_MAX        = 64;      // Sync eval results buffer
    constexpr int    RTT_BUCKET_COUNT        = 9;       // Round-trip time histogram buckets

    // Risk controller
    constexpr size_t SYMBOL_LIMITS_SLOTS     = 2048;    // Hash table slots
    constexpr size_t FAIL_HISTORY_SIZE       = 32;      // Sliding window

    // Subscription batching (per exchange) - REST API batching
    constexpr int    BINANCE_BATCH_SIZE      = 50;
    constexpr int    OKX_BATCH_SIZE          = 100;
    constexpr int    KRAKEN_BATCH_SIZE       = 100;
    constexpr int    BYBIT_BATCH_SIZE        = 50;
    constexpr int    COINBASE_BATCH_SIZE     = 100;

    // WebSocket subscription batching (streams per SUBSCRIBE message)
    constexpr size_t BINANCE_WS_BATCH_SIZE   = 150;      // Binance allows 200+ per message
    constexpr size_t OKX_WS_BATCH_SIZE       = 100;      // OKX WS batch size; LEGACY / UNUSED
    constexpr size_t BYBIT_WS_BATCH_SIZE     = 50;       // Bybit WS batch size; LEGACY / UNUSED
    constexpr size_t KRAKEN_WS_BATCH_SIZE    = 100;      // Kraken WS batch size; LEGACY / UNUSED
    constexpr size_t COINBASE_WS_BATCH_SIZE  = 100;      // Coinbase WS batch size; LEGACY / UNUSED

    // Message deduplication
    constexpr size_t DEDUP_CAPACITY          = 1024;

    // Ingress rate limiting defaults
    constexpr int    INGRESS_RATE_DEFAULT    = 500;      // Default ingress rate per second
    constexpr int    INGRESS_BURST_DEFAULT   = 200;      // Default ingress burst size

    // Adapter caches
    constexpr size_t ADAPTER_SYMBOL_CACHE    = 1024;     // FastSymbolCache capacity per adapter
    constexpr size_t WS_INPUT_SYMBOL_CACHE   = 512;      // Generic WS input symbol cache
    constexpr size_t BINANCE_WS_SYMBOL_CACHE = 64;       // Binance WS input symbol cache

    // Pair arb cache
    constexpr int    PAIR_ARB_MAX_PAIRS      = 700;     // Supports large instrument sets
    constexpr int    PAIR_ARB_MAX_VENUES     = 16;
    constexpr int    PAIR_ARB_MAX_CCY        = 256;     // Maximum currency indices
    constexpr int    PAIR_ARB_SIGNAL_QUEUE   = 64;      // Signal queue size
    constexpr int    PAIR_ARB_MAX_CONCURRENT = 4;       // Max concurrent pair arb executions
    constexpr int    PAIR_HASH_SIZE          = 1024;    // Pair lookup hash table size (power of 2)

    // Instrument registry
    constexpr int    INITIAL_HASH_CAPACITY   = 128;
    constexpr int    INITIAL_ID_CAPACITY     = 64;
    constexpr double MAX_LOAD_FACTOR         = 0.75;

    // Parser buffers
    constexpr size_t PARSER_DEFAULT_CAPACITY = 524288;  // 512KB
    constexpr size_t PARSER_INITIAL_SIZE     = 4096;    // LEGACY / UNUSED

    // Temporary format buffers (used throughout adapters)
    constexpr size_t TEMP_FORMAT_BUFFER_SMALL  = 32;    // Nonces, small strings
    constexpr size_t TEMP_FORMAT_BUFFER        = 64;    // General formatting
    constexpr size_t TEMP_FORMAT_BUFFER_MEDIUM = 128;   // Queries, messages
    constexpr size_t TEMP_FORMAT_BUFFER_LARGE  = 256;   // Large messages
    constexpr size_t TEMP_FORMAT_BUFFER_XLARGE = 512;   // WS output, POST data
    constexpr size_t FAST_ORDER_JSON_BUFFER    = 512;   // Thread-local JSON buffer (fast_order_json.h)

    // Prebuilt order buffers
    constexpr size_t PREBUILT_PREFIX_SIZE      = 80;    // Binance prebuilt prefix
    constexpr size_t PREBUILT_SUFFIX_SIZE      = 32;    // Binance prebuilt suffix
    constexpr size_t BYBIT_PREFIX_SIZE         = 128;   // Bybit prebuilt prefix
    constexpr size_t BYBIT_SUFFIX_SIZE         = 32;    // Bybit prebuilt suffix
    constexpr size_t OKX_PREFIX_SIZE           = 128;   // OKX prebuilt prefix
    constexpr size_t OKX_BODY_BUFFER_SIZE      = 256;   // OKX body buffer

    // Authentication/signature buffers
    constexpr size_t NONCE_BUFFER_SIZE         = 32;    // Nonce generation; LEGACY / UNUSED
    constexpr size_t KRAKEN_NONCE_SIZE         = 24;    // Kraken nonce buffer
    constexpr size_t TIMESTAMP_BUFFER_SIZE     = 24;    // Timestamp formatting
    constexpr size_t SIGNATURE_BUFFER_SIZE     = 64;    // Signature output
    constexpr size_t BASE64_BUFFER_SIZE        = 128;   // Base64 encode/decode
    constexpr size_t JWT_TEMP_BUFFER_SIZE      = 33;    // JWT temporary buffer; LEGACY / UNUSED
    constexpr size_t UUID_BUFFER_SIZE          = 33;    // UUID string buffer
    constexpr size_t UUID_HEX_LENGTH           = UUID_BUFFER_SIZE - 1; // Hex chars (no null)
    constexpr size_t KUCOIN_NONCE_BUFFER_SIZE  = 48;    // KuCoin nonce buffer

    // FIX protocol buffers
    constexpr size_t FIX_MSG_TEMP_BUFFER       = 32;    // FIX temp buffer
    constexpr size_t FIX_HEADER_SIZE           = 256;   // FIX header; LEGACY / UNUSED
    constexpr size_t FIX_PREFIX_SIZE           = 64;    // FIX prefix
    constexpr size_t FIX_TRAILER_SIZE          = 16;    // FIX trailer
    constexpr size_t FIX_BODY_BUFFER_SIZE      = 4096;  // FIX body
    constexpr size_t FIX_LOGON_PAYLOAD_RESERVE = 128;   // FIX logon payload reserve
    constexpr size_t FIX_LOGON_BODY_RESERVE    = 512;   // FIX logon body reserve

    // Prebuilt order symbol/side buffers (per-exchange format)
    constexpr size_t VENUE_SYMBOL_BUFFER_SIZE  = 24;    // Exchange symbol (e.g., "BTCUSDT", "BTC-USDT")
    constexpr size_t VENUE_SYMBOL_MIN_LEN      = 16;    // Minimum buffer length for venue symbols
    constexpr size_t VENUE_SIDE_BUFFER_SIZE    = 8;     // Side string ("BUY", "SELL", "Buy", "Sell")
    constexpr size_t VENUE_QUOTE_SYMBOL_SIZE   = 28;    // venue_quote_t symbol/canonical size
    constexpr size_t VENUE_TRADE_ID_SIZE       = 20;    // venue_trade_t trade_id size
    constexpr size_t VENUE_ORDER_TYPE_SIZE     = 16;    // venue_order_t type size
    constexpr size_t VENUE_ORDER_STATUS_SIZE   = 16;    // venue_order_t status size

    // Order event compact buffers (for ring buffer events)
    constexpr size_t ORDER_EVENT_SYMBOL_SIZE   = 16;    // Compact symbol (BTC-USDT-SWAP = 13 + null)
    constexpr size_t VENUE_ORDER_ID_SIZE       = 32;    // Exchange-assigned order ID

    // Ed25519 signature buffer (always 64 bytes)
    constexpr size_t ED25519_SIGNATURE_SIZE    = 64;    // Ed25519 signatures are fixed 64 bytes

    // Currency/symbol buffers
    constexpr size_t CURRENCY_SYMBOL_SIZE      = 8;     // Currency code (e.g., "BTC")
    constexpr size_t CURRENCY_BUFFER_SIZE      = 16;    // Currency with padding
    constexpr size_t USD_TARGETS_MAX           = 32;    // Max USD stablecoin targets for conversion
    constexpr size_t VENUE_NAME_SIZE           = 16;    // Venue name (e.g., "binance", "kraken")
    constexpr size_t NOTE_BUFFER_SIZE          = 64;    // Note/reason strings
    constexpr size_t CANONICAL_BUFFER_SIZE     = 64;    // Canonical pair name

    // Order state tracking (compact storage)
    constexpr size_t PACKED_ORDER_ID_SIZE      = 24;    // 3x uint64_t packed key (24 bytes)
    constexpr size_t COMPACT_SYMBOL_SIZE       = 8;     // Compact symbol storage for hot paths
    // Async logger entry field sizes (async_logger.h)
    constexpr size_t LOG_LEVEL_SIZE            = 8;
    constexpr size_t LOG_VENUE_SIZE            = 16;
    constexpr size_t LOG_EVENT_SIZE            = 24;
    constexpr size_t LOG_MESSAGE_SIZE          = 192;
    constexpr size_t LOG_LINE_BUFFER_SIZE      = 256;   // Log line buffer
    constexpr size_t FILE_PATH_BUFFER_SIZE     = 512;   // File path buffer
    constexpr size_t ERROR_BUFFER_SIZE         = 256;   // Error message buffer
    constexpr size_t HTTP_BODY_BUFFER_SIZE     = 512;   // HTTP body buffer; LEGACY / UNUSED
    constexpr size_t HTTP_BODY_PREVIEW_CHARS   = 200;   // Logged response preview length

    // WebSocket buffers
    constexpr size_t WS_TEMP_BUFFER_SMALL      = 128;   // Small WS temp buffer
    constexpr size_t WS_INPUT_BUFFER_SIZE      = 256;   // WS input buffer; LEGACY / UNUSED
    constexpr size_t WS_OUTPUT_BUFFER_SIZE     = 512;   // WS output buffer
    constexpr size_t WS_OUTPUT_BUFFER_MEDIUM   = 256;   // Medium WS output
    constexpr size_t WS_OUTPUT_BUFFER_LARGE    = 384;   // Large WS output

    // Kill switch
    constexpr size_t KILL_SWITCH_REASON_SIZE   = 128;   // Kill switch reason string

    // Reserve hints for containers
    constexpr size_t RESERVE_AFFECTED_PAIRS    = 128;   // Engine affected pairs
    constexpr size_t RESERVE_PAIR_ROUTES       = 1024;  // Pair to routes mapping
    constexpr size_t RESERVE_SYMBOL_CACHE      = 512;   // Symbol cache entries
    constexpr size_t RESERVE_KEY_BUFFER        = 32;    // Prebuilt key buffer
    constexpr size_t RESERVE_ROUTE_IDS         = 1024;  // Triangle route IDs
    constexpr size_t RESERVE_PAIR_ROUTES_FLAT  = 4096;  // Flat pair routes
    constexpr size_t STREAMS_PER_SYMBOL_MAX    = 3;     // Max WS streams per symbol

    // Test/benchmark reserves
    constexpr size_t TEST_LATENCY_SAMPLE_SIZE  = 10000; // Latency sample count; LEGACY / UNUSED
    constexpr size_t JSON_BUFFER_SIZE_BASE     = 1024;  // JSON buffer base size; LEGACY / UNUSED
    // Debug/diagnostics
    constexpr int    BACKTRACE_FRAME_COUNT     = 64;    // Max backtrace frames

    // Symbol/instrument limits
    constexpr size_t MAX_SYMBOL_NAME_LENGTH    = 31;    // Max symbol name (with null)

    // Retry/iteration limits
    constexpr int    MAX_BURST_RETRY_ATTEMPTS  = 16;    // Triangle burst retry attempts; LEGACY / UNUSED (async/burst only)
    constexpr int    SIMULATION_MAX_ITERATIONS = 1000;  // Depth simulation max iterations; LEGACY / UNUSED
    constexpr int    DEPTH_SIM_BFS_QUEUE_SIZE  = 256;   // BFS queue for depth sim

    // Executor queue sizes (power of 2 for bitmask optimization)
    constexpr size_t BURST_REQUEST_QUEUE_SIZE   = 64;   // Triangle burst request queue
    constexpr size_t BURST_COMPLETED_QUEUE_SIZE = 256;  // Burst completed state queue; LEGACY / UNUSED (async/burst only)
    constexpr int    BURST_MAX_ACTIVE_LIMIT     = 8;    // Max concurrent burst executions
    constexpr int    PAIR_MAX_ACTIVE_LIMIT      = 16;   // Max concurrent pair arb executions
    constexpr size_t PAIR_ARB_COMPLETED_QUEUE_SIZE = PAIR_MAX_ACTIVE_LIMIT * 2; // Pair arb completed state queue

    // Unwind executor limits (prefixed to avoid C macro collision in executor headers)
    constexpr int    UNWIND_SLICE_LIMIT         = 8;    // Max order slices for large positions; LEGACY / UNUSED (async/burst only)
    constexpr int    UNWIND_PATH_LIMIT          = 4;    // Max exit paths to evaluate; LEGACY / UNUSED (async/burst only)
    constexpr int    UNWIND_RETRY_LIMIT         = 3;    // Max retry attempts per unwind; LEGACY / UNUSED (async/burst only)
}

} // namespace params
