#pragma once
/**
 * Order Send Wrappers - Bridge between executors and venue adapters
 *
 * Provides the send_order functions required by:
 * - triangle_burst_executor (burst_send_order_fn, burst_send_exit_fn)
 * - pair_arb_executor (pair_arb_send_order_fn, pair_arb_send_exit_fn)
 *
 * These wrappers:
 * 1. Look up venue_stream_t by venue_id
 * 2. Generate unique client order IDs
 * 3. Call place_ioc() or place_market() on the venue
 * 4. Track order statistics
 */

#ifndef ORDER_SEND_WRAPPERS_H
#define ORDER_SEND_WRAPPERS_H

#include "core/venue/venue_stream.h"
#include <cstdint>

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// Venue Lookup Callback
// =============================================================================

/**
 * Callback to look up venue_stream_t by venue_id.
 * Registered during initialization.
 *
 * @param venue_id  Venue ID to look up
 * @param user      User context passed during registration
 * @return venue_stream_t* or NULL if not found
 */
typedef venue_stream_t* (*venue_lookup_fn)(int venue_id, void* user);

/**
 * Register the venue lookup function.
 * Must be called before using any send functions.
 *
 * @param lookup  Function to look up venues by ID
 * @param user    User context passed to lookup function
 */
void order_send_set_venue_lookup(venue_lookup_fn lookup, void* user);

// =============================================================================
// Order Send Functions (for executors)
// =============================================================================

/**
 * Send IOC order to venue.
 * Matches burst_send_order_fn and pair_arb_send_order_fn signatures.
 *
 * @param venue_id         Target venue
 * @param symbol           Venue-format symbol (e.g., "BTCUSDT")
 * @param side             1 = BUY, -1 = SELL
 * @param qty              Order quantity
 * @param price            Limit price
 * @param client_order_id  Output: generated order ID (24 bytes)
 * @return 1 on success, 0 on failure
 */
int order_send_ioc(
    int32_t venue_id,
    const char* symbol,
    int8_t side,
    double qty,
    double price,
    char* client_order_id
);

/**
 * Send market exit order (for unwinding).
 * Matches burst_send_exit_fn and pair_arb_send_exit_fn signatures.
 *
 * @param venue_id         Target venue
 * @param symbol           Venue-format symbol
 * @param side             1 = BUY, -1 = SELL
 * @param qty              Order quantity
 * @param client_order_id  Output: generated order ID (24 bytes)
 * @return 1 on success, 0 on failure
 */
int order_send_market_exit(
    int32_t venue_id,
    const char* symbol,
    int8_t side,
    double qty,
    char* client_order_id
);

// =============================================================================
// Statistics
// =============================================================================

typedef struct order_send_stats_t {
    uint64_t ioc_sent;
    uint64_t ioc_success;
    uint64_t ioc_failed;
    uint64_t market_sent;
    uint64_t market_success;
    uint64_t market_failed;
    uint64_t venue_lookup_failed;
} order_send_stats_t;

order_send_stats_t order_send_get_stats(void);
void order_send_reset_stats(void);

/**
 * Register a venue directly for O(1) lookup.
 * Alternative to using venue_lookup_fn callback.
 */
void order_send_register_venue(int venue_id, venue_stream_t* stream);

/**
 * Get execution latency statistics.
 */
void order_send_get_latency_stats(uint64_t* avg_ns, uint64_t* max_ns, uint64_t* count);

#ifdef __cplusplus
}
#endif

#endif  // ORDER_SEND_WRAPPERS_H
