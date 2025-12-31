#pragma once
/**
 * order_event_bus_binance.h - Binance order event publishing
 *
 * Binance executionReport WS fields:
 *   "n"  = commission amount (required)
 *   "N"  = commission asset (e.g., "BNB", "USDT")
 *
 * Uses DEFINE_ORDER_EVENT_PUBLISHER macro for standard functions.
 * Adds Binance-specific: publish_expired() with STP flag support.
 */

#include "../common/order_event_publisher.h"
#include "../common/venue_registry.h"

DEFINE_ORDER_EVENT_PUBLISHER(binance, VENUE_BINANCE)

namespace order_bus {
namespace binance {

// Binance-specific: expired with STP (Self-Trade Prevention) flag
inline bool publish_expired(const char* client_id, const char* venue_id,
                            const char* symbol, int8_t side,
                            double filled_qty, bool stp) {
    return generic::publish_expired_stp<VENUE_ID>(client_id, venue_id, symbol,
                                                   side, filled_qty, stp);
}

}  // namespace binance
}  // namespace order_bus
