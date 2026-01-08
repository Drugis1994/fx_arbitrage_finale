#pragma once
#include <stddef.h>
#include <stdint.h>
#include "config/params.h"

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// REST SAFETY CONTRACT
// =============================================================================
// All REST methods in venue adapters (fetch_balances, place_order, cancel_order,
// fetch_exchange_info, etc.) MUST acquire a mutex as the FIRST line of the
// method body. This prevents concurrent REST calls from corrupting shared state
// (e.g., HMAC signing buffers, response parsing buffers).
//
// Implementation: Each adapter declares a private std::mutex rest_mutex_ and
// locks it via std::lock_guard at method entry. The mutex lives in the derived
// adapter class, NOT in CommonState or base interfaces.
//
// Example:
//   int MyAdapter::fetch_balances(venue_balance_t* out, size_t max) {
//       std::lock_guard<std::mutex> lock(rest_mutex_);  // FIRST LINE
//       // ... rest of implementation
//   }
// =============================================================================

// =============================================================================
// Core Data Types for Event-Driven Streaming
// =============================================================================

typedef enum venue_quote_source_t {
    VENUE_QUOTE_SOURCE_UNKNOWN = 0,
    VENUE_QUOTE_SOURCE_WS = 1,
    VENUE_QUOTE_SOURCE_REST = 2,
    VENUE_QUOTE_SOURCE_FALLBACK = 3,
    VENUE_QUOTE_SOURCE_SYNTHETIC = 4
} venue_quote_source_t;

static inline const char *venue_quote_source_str(uint8_t source) {
    switch (source) {
        case VENUE_QUOTE_SOURCE_WS:
            return "WS";
        case VENUE_QUOTE_SOURCE_REST:
            return "REST";
        case VENUE_QUOTE_SOURCE_FALLBACK:
            return "FALLBACK";
        case VENUE_QUOTE_SOURCE_SYNTHETIC:
            return "SYNTHETIC";
        default:
            return "UNKNOWN";
    }
}

// Quote update (best bid/ask)
// HFT: Cache-line aligned (128 bytes = 2 cache lines on Apple Silicon)
// Prevents false sharing when processing quotes from multiple venues
typedef struct alignas(params::tuning::CACHE_LINE) venue_quote_t {
    // === Cache line 0 (64 bytes): Hot data for engine ===
    double bid;             // 8 bytes - most accessed field
    double ask;             // 8 bytes
    double bid_size;        // 8 bytes
    double ask_size;        // 8 bytes
    uint64_t ts_exchange_cycles;   // 8 bytes - exchange timestamp (cycles, normalized)
    uint64_t ts_local_cycles;      // 8 bytes - local receipt timestamp (cycles)
    int32_t instrument_id;  // 4 bytes - Fast integer ID for engine lookup (-1 = not set)
    int16_t i0;             // 2 bytes - Base currency index (0-based, row in matrix)
    int16_t j0;             // 2 bytes - Quote currency index (0-based, column in matrix)
    int8_t  indices_valid;  // 1 byte  - 1 if i0,j0 are valid for zero-string path
    int8_t  _pad0[3];       // 3 bytes - padding to 8-byte boundary

    // === Cache line 1 (64 bytes): Cold data for logging/debugging ===
    int venue_id;           // 4 bytes
    char symbol[params::buffers::VENUE_QUOTE_SYMBOL_SIZE];    // venue-native symbol
    char canonical[params::buffers::VENUE_QUOTE_SYMBOL_SIZE]; // canonical pair e.g. "BTC/USDT"
    uint8_t source;         // quote source (WS/REST/fallback/synthetic)
    char _pad1[3];          // padding to 64 bytes
} venue_quote_t;

// Static assertion to verify size
#ifdef __cplusplus
static_assert(sizeof(venue_quote_t) == 128, "venue_quote_t must be 128 bytes (2 cache lines)");
#endif

// Trade tick
// HFT: Cache-line aligned (128 bytes = 2 cache lines)
typedef struct alignas(params::tuning::CACHE_LINE) venue_trade_t {
    // === Cache line 0 (64 bytes): Hot data ===
    double price;           // 8 bytes - most accessed
    double size;            // 8 bytes
    uint64_t ts_exchange_ns;   // 8 bytes (ns)
    uint64_t ts_local_cycles;  // 8 bytes (cycles)
    int32_t instrument_id;  // 4 bytes - Fast integer ID for engine lookup (-1 = not set)
    int venue_id;           // 4 bytes
    int is_buy;             // 4 bytes - 1 = buyer aggressor, 0 = seller, -1 = unknown
    char trade_id[params::buffers::VENUE_TRADE_ID_SIZE]; // Trade ID (typically short)

    // === Cache line 1 (64 bytes): Cold data for logging ===
    char symbol[params::buffers::PAIR_STR_SIZE];    // venue-native symbol
    char canonical[params::buffers::PAIR_STR_SIZE]; // canonical pair e.g. "BTC/USDT"
} venue_trade_t;

#ifdef __cplusplus
static_assert(sizeof(venue_trade_t) == 128, "venue_trade_t must be 128 bytes (2 cache lines)");
#endif

// Order book depth level
typedef struct venue_depth_level_t {
    double price;
    double size;
} venue_depth_level_t;

// Depth update (incremental or snapshot)
typedef struct venue_depth_t {
    int venue_id;
    int32_t instrument_id;  // Fast integer ID for engine lookup (-1 = not set)
    char symbol[params::buffers::PAIR_STR_SIZE];
    char canonical[params::buffers::PAIR_STR_SIZE];
    int is_snapshot;        // 1 = full snapshot, 0 = incremental
    uint64_t update_id;     // sequence number for ordering
    uint64_t seq_start;     // optional range start (e.g. Binance U)
    uint64_t seq_end;       // optional range end (e.g. Binance u)
    venue_depth_level_t *bids;
    size_t n_bids;
    venue_depth_level_t *asks;
    size_t n_asks;
    uint64_t ts_exchange_ns;   // exchange timestamp (ns)
    uint64_t ts_local_cycles;  // local timestamp (cycles)
} venue_depth_t;

// Account balance
typedef struct venue_balance_t {
    int venue_id;
    char currency[params::buffers::CURRENCY_STR_SIZE]; // e.g. "BTC", "USDT"
    double free;            // available for trading
    double locked;          // in open orders
    double total;           // free + locked
    uint64_t ts_local_cycles;  // local timestamp (cycles)
} venue_balance_t;

// Order status
typedef struct venue_order_t {
    int venue_id;
    char order_id[params::buffers::ORDER_ID_MAX_LENGTH];
    char client_order_id[params::buffers::ORDER_ID_MAX_LENGTH];
    char symbol[params::buffers::PAIR_STR_SIZE];
    char side[params::buffers::VENUE_SIDE_BUFFER_SIZE];   // "buy" or "sell"
    char type[params::buffers::VENUE_ORDER_TYPE_SIZE];    // "market", "limit"
    char status[params::buffers::VENUE_ORDER_STATUS_SIZE];// "new", "filled", "partial", "canceled", "rejected"
    double price;
    double size;
    double filled;
    double avg_price;
    uint64_t ts_created_ns;    // exchange or venue timestamp (ns, if provided)
    uint64_t ts_updated_ns;    // exchange or venue timestamp (ns, if provided)
    uint64_t ts_local_cycles;  // local timestamp (cycles)
} venue_order_t;

// Fill/execution
typedef struct venue_fill_t {
    int venue_id;
    char order_id[params::buffers::ORDER_ID_MAX_LENGTH];
    char trade_id[params::buffers::ORDER_ID_MAX_LENGTH];
    char symbol[params::buffers::PAIR_STR_SIZE];
    char side[params::buffers::VENUE_SIDE_BUFFER_SIZE];
    double price;
    double size;
    double commission;
    char commission_asset[params::buffers::CURRENCY_STR_SIZE];
    uint64_t ts_exchange_ns;   // exchange timestamp (ns)
    uint64_t ts_local_cycles;  // local timestamp (cycles)
} venue_fill_t;

// Connection status
typedef enum venue_conn_status_t {
    VENUE_DISCONNECTED = 0,
    VENUE_CONNECTING = 1,
    VENUE_CONNECTED = 2,
    VENUE_RECONNECTING = 3,
    VENUE_ERROR = 4
} venue_conn_status_t;

// Channel types for subscription
typedef enum venue_channel_t {
    CHANNEL_QUOTES = 1,
    CHANNEL_TRADES = 2,
    CHANNEL_DEPTH = 4,
    CHANNEL_BALANCE = 8,
    CHANNEL_ORDERS = 16,
    CHANNEL_ALL = 31
} venue_channel_t;

// Time-in-Force for order execution
typedef enum venue_tif_t {
    TIF_GTC = 0,    // Good-Til-Canceled (default for limit orders)
    TIF_IOC = 1,    // Immediate-or-Cancel (fill what you can, cancel rest)
    TIF_FOK = 2,    // Fill-or-Kill (fill completely or reject entirely)
    TIF_GTX = 3     // Post-Only / Good-Til-Crossing (maker only, no taker)
} venue_tif_t;

#ifdef __cplusplus
}
#endif
