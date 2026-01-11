#pragma once
#include "venue/venue_types.h"
#ifdef __cplusplus
#include <atomic>
#include "config/params.h"
#endif

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// Event-Driven Venue Stream Interface
// =============================================================================
// Inspired by IExchangeStreamClient - clean, composable, extensible

// Preload metadata error codes
#define PRELOAD_OK              0
#define PRELOAD_ERR_TIME_SYNC  -1
#define PRELOAD_ERR_EXCHANGE   -2
#define PRELOAD_ERR_FEES       -3

// Forward declaration
typedef struct venue_stream_t venue_stream_t;

// -----------------------------------------------------------------------------
// Event Callbacks (attach before connect)
// -----------------------------------------------------------------------------
typedef void (*on_quote_cb)(const venue_quote_t *quote, void *user);
typedef void (*on_trade_cb)(const venue_trade_t *trade, void *user);
typedef void (*on_depth_cb)(const venue_depth_t *depth, void *user);
typedef void (*on_balance_cb)(const venue_balance_t *balance, void *user);
typedef void (*on_order_cb)(const venue_order_t *order, void *user);
typedef void (*on_fill_cb)(const venue_fill_t *fill, void *user);
typedef void (*on_error_cb)(int venue_id, const char *msg, void *user);
typedef void (*on_status_cb)(int venue_id, venue_conn_status_t status, void *user);
typedef void (*on_message_cb)(int venue_id, const char *raw_msg, void *user);

// -----------------------------------------------------------------------------
// Async Order Types
// -----------------------------------------------------------------------------

// Order status for async tracking
typedef enum async_order_status_t {
    ASYNC_ORDER_PENDING   = 0,   // Order sent, waiting for response
    ASYNC_ORDER_FILLED    = 1,   // Order filled successfully
    ASYNC_ORDER_PARTIAL   = 2,   // Partially filled (for IOC)
    ASYNC_ORDER_REJECTED  = -1,  // Venue rejected order
    ASYNC_ORDER_TIMEOUT   = -2,  // No response within timeout
    ASYNC_ORDER_ERROR     = -3   // Internal error
} async_order_status_t;

// Async order handle - tracks pending order state
// alignas(cache-line): Prevents false sharing when multiple threads poll status
typedef struct alignas(params::tuning::CACHE_LINE) async_order_t {
    // Hot fields (polled frequently) - kept in first cache line
    std::atomic<int> status;        // async_order_status_t (atomic for cross-thread visibility)
    uint64_t id;                    // Unique order ID for tracking
    int venue_id;                   // Which venue this order is on
    uint64_t submit_time_ns;        // When order was submitted (for RTT calc)
    uint64_t complete_time_ns;      // When response received
    const char* error_msg;          // Error message (static string, valid when status < 0)
    void* user_data;                // User-provided context
    // Cold field - fill data accessed only after completion
    venue_fill_t fill;              // Fill details (valid when status > 0)
} async_order_t;

#ifdef __cplusplus
static inline int async_order_status_priority(int status) {
    switch (status) {
        case ASYNC_ORDER_FILLED:   return 4;
        case ASYNC_ORDER_PARTIAL:  return 3;
        case ASYNC_ORDER_REJECTED: return 2;
        case ASYNC_ORDER_TIMEOUT:  return 1;
        case ASYNC_ORDER_ERROR:    return 1;
        case ASYNC_ORDER_PENDING:  return 0;
        default:                   return 0;
    }
}

static inline int async_order_status_load(const async_order_t* order) {
    return order ? order->status.load(std::memory_order_acquire) : ASYNC_ORDER_ERROR;
}

static inline void async_order_status_store(async_order_t* order, int status) {
    if (!order) return;
    order->status.store(status, std::memory_order_release);
}

// Monotonic status update: higher-priority terminal states override lower.
static inline int async_order_status_update(async_order_t* order, int new_status) {
    if (!order) return ASYNC_ORDER_ERROR;
    const int new_pri = async_order_status_priority(new_status);
    int cur = order->status.load(std::memory_order_acquire);
    while (new_pri > async_order_status_priority(cur)) {
        if (order->status.compare_exchange_weak(cur, new_status,
                                                std::memory_order_release,
                                                std::memory_order_acquire)) {
            return new_status;
        }
    }
    return cur;
}
#endif

// Callback when async order completes (called from IO thread)
typedef void (*on_async_order_cb)(async_order_t *order, void *user);

// -----------------------------------------------------------------------------
// Venue Stream Interface
// -----------------------------------------------------------------------------
struct venue_stream_t {
    const char *name;       // e.g. "binance", "kraken"
    int venue_id;

    // === Handler Attachment (call before connect) ===
    void (*attach_on_quote)(venue_stream_t *self, on_quote_cb cb, void *user);
    void (*attach_on_trade)(venue_stream_t *self, on_trade_cb cb, void *user);
    void (*attach_on_depth)(venue_stream_t *self, on_depth_cb cb, void *user);
    void (*attach_on_balance)(venue_stream_t *self, on_balance_cb cb, void *user);
    void (*attach_on_order)(venue_stream_t *self, on_order_cb cb, void *user);
    void (*attach_on_fill)(venue_stream_t *self, on_fill_cb cb, void *user);
    void (*attach_on_error)(venue_stream_t *self, on_error_cb cb, void *user);
    void (*attach_on_status)(venue_stream_t *self, on_status_cb cb, void *user);
    void (*attach_on_message)(venue_stream_t *self, on_message_cb cb, void *user);

    // === Runtime Context (for zero-string hot path) ===
    // Set runtime context for pre-resolving symbol indices during connect()
    // Must be called before connect() for indices to be populated
    void (*set_runtime_ctx)(venue_stream_t *self, void *runtime_ctx);

    // === Preload Metadata (MUST call BEFORE io_context starts) ===
    // Performs all blocking HTTP operations (time sync, exchange info, fees)
    // that would otherwise block the io_context during connect().
    // Call this from main thread before starting the IO thread.
    // Returns: PRELOAD_OK on success, or negative error code on failure
    int (*preload_metadata)(venue_stream_t *self, const char **symbols, size_t n_symbols);

    // === Connection Lifecycle ===
    // Connect and start streaming. Returns 0 on success.
    // symbols: array of canonical pairs e.g. ["BTC/USDT", "ETH/USDT"]
    // channels: bitmask of venue_channel_t
    int (*connect)(venue_stream_t *self, const char **symbols, size_t n_symbols, int channels);

    // Dynamic subscription (while connected)
    int (*subscribe)(venue_stream_t *self, const char **symbols, size_t n, int channels);
    int (*unsubscribe)(venue_stream_t *self, const char **symbols, size_t n, int channels);

    // Subscribe to ALL available instruments (fetches product list via REST, then subscribes)
    // filter: optional filter string (e.g. "USDT" to only get USDT pairs), NULL for all
    // Returns number of instruments subscribed, or -1 on error
    int (*subscribe_all)(venue_stream_t *self, const char *filter, int channels);

    // Disconnect gracefully
    void (*disconnect)(venue_stream_t *self);

    // === Status ===
    int (*is_connected)(venue_stream_t *self);
    venue_conn_status_t (*get_status)(venue_stream_t *self);
    uint64_t (*last_activity_ns)(venue_stream_t *self);
    double (*messages_per_sec)(venue_stream_t *self);

    // === Fee Info ===
    double (*get_taker_fee_bps)(venue_stream_t *self);
    double (*get_maker_fee_bps)(venue_stream_t *self);

    // === Time Synchronization (Problem #4) ===
    // Get server time in milliseconds since epoch
    // Returns 0 on error, server timestamp on success
    int64_t (*get_server_time_ms)(venue_stream_t *self);

    // Get calculated clock drift (server_time - local_time) in ms
    // Positive = server ahead of local, Negative = server behind local
    int64_t (*get_clock_drift_ms)(venue_stream_t *self);

    // Manually trigger drift recalculation (call periodically, e.g. every 60s)
    int (*sync_clock)(venue_stream_t *self);

    // === REST Operations (synchronous) ===
    // Get current balances (returns count, fills out array)
    int (*get_balances)(venue_stream_t *self, venue_balance_t *out, size_t max_out, size_t *n_out);

    // Get single balance
    int (*get_balance)(venue_stream_t *self, const char *currency, double *free, double *locked);

    // Place market order (blocking)
    int (*place_market)(venue_stream_t *self, const char *symbol, const char *side,
                        double size, venue_fill_t *out_fill);

    // Place limit order (blocking)
    int (*place_limit)(venue_stream_t *self, const char *symbol, const char *side,
                       double size, double price, venue_order_t *out_order);

    // Place IOC order (Immediate-or-Cancel) - fills immediately what it can, cancels rest
    // Returns 0 on success (partial or full fill), non-zero on failure
    // out_fill contains actual filled amount (may be less than requested)
    int (*place_ioc)(venue_stream_t *self, const char *symbol, const char *side,
                     double size, double price, venue_fill_t *out_fill);

    // Place FOK order (Fill-or-Kill) - fills completely or not at all
    // Returns 0 on full fill, non-zero if order rejected (insufficient liquidity)
    // out_fill contains the fill details on success
    int (*place_fok)(venue_stream_t *self, const char *symbol, const char *side,
                     double size, double price, venue_fill_t *out_fill);

    // === Async Order Operations (non-blocking) ===
    // These return immediately. Callback is invoked when order completes.
    // The async_order_t* remains valid until free_async_order() is called.

    // Place async market order
    // Returns: async_order_t* handle (caller must free with free_async_order)
    //          NULL if order could not be submitted
    async_order_t* (*place_market_async)(venue_stream_t *self, const char *symbol,
                                          const char *side, double size,
                                          on_async_order_cb cb, void *user);

    // Place async IOC order
    async_order_t* (*place_ioc_async)(venue_stream_t *self, const char *symbol,
                                       const char *side, double size, double price,
                                       on_async_order_cb cb, void *user);

    // Poll async order status (non-blocking)
    // Returns current status without blocking
    int (*poll_async_order)(venue_stream_t *self, async_order_t *order);

    // Free async order handle (call after order completes and data extracted)
    void (*free_async_order)(venue_stream_t *self, async_order_t *order);

    // Cancel order
    int (*cancel_order)(venue_stream_t *self, const char *order_id);

    // Get open orders
    int (*get_open_orders)(venue_stream_t *self, venue_order_t *out, size_t max_out, size_t *n_out);

    // === Depth Snapshot ===
    // Submit external depth image (for recovery)
    void (*submit_depth_image)(venue_stream_t *self, const char *symbol,
                               const venue_depth_level_t *bids, size_t n_bids,
                               const venue_depth_level_t *asks, size_t n_asks);

    // Get current depth snapshot
    int (*get_depth_snapshot)(venue_stream_t *self, const char *symbol,
                              venue_depth_level_t *bids, size_t *n_bids,
                              venue_depth_level_t *asks, size_t *n_asks,
                              size_t max_levels);

    // === T3 FAST PATH: Pre-computed Flat Orderbook Access ===
    // Returns adapter's CommonState for O(1) pre-computed FlatOrderbook access.
    // Cast to adapter::CommonState* in C++ to use get_flat_book_fast().
    // Returns NULL if not supported.
    void* (*get_adapter_state)(venue_stream_t *self);

    // === Cleanup ===
    void (*destroy)(venue_stream_t *self);

    // === Internal state (opaque) ===
    void *state;
};

// -----------------------------------------------------------------------------
// Factory Functions (implemented per venue)
// -----------------------------------------------------------------------------

// Configuration for venue creation
typedef struct venue_config_t {
    int venue_id;
    const char *rest_url;
    const char *ws_url;
    const char *api_key;
    const char *api_secret;
    const char *api_passphrase;    // Coinbase only
    const char *ed25519_private_key;  // Binance Ed25519 signing (faster than HMAC)
    int use_fix;                      // Use FIX API for order execution (Binance only)
    int single_ws;                   // Use a single WS connection for market+user (Coinbase)
    int ws_compression;              // permessage-deflate (0/1)
    int ws_ping_interval_sec;
    int reconnect_delay_ms;
    int max_reconnect_attempts;    // 0 = infinite
    int depth_levels;              // order book depth
    int order_expire_ms;           // request expiry time (ms) where supported
    int rate_limit_per_sec;
    int rate_limit_burst;

    // HFT: Shared io_context for single-threaded event loop
    // If non-NULL, venue uses this instead of creating its own
    // This ensures all callbacks serialize on one thread (no seqlock races)
    void *shared_ioc;              // boost::asio::io_context* (cast in C++)
} venue_config_t;

// Create venue streams (returns NULL on failure)
venue_stream_t *binance_stream_create(const venue_config_t *cfg);
venue_stream_t *binance_sbe_stream_create(const venue_config_t *cfg);
venue_stream_t *kraken_stream_create(const venue_config_t *cfg);
venue_stream_t *coinbase_stream_create(const venue_config_t *cfg);
venue_stream_t *bybit_stream_create(const venue_config_t *cfg);
venue_stream_t *okx_stream_create(const venue_config_t *cfg);
venue_stream_t *gateio_stream_create(const venue_config_t *cfg);
venue_stream_t *kucoin_stream_create(const venue_config_t *cfg);

#ifdef __cplusplus
}
#endif
