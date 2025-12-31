#pragma once
/**
 * order_event_bus_bybit.h - Bybit order event publishing
 *
 * Bybit V5 order WS fields:
 *   "cumExecFee" = cumulative execution fee (required)
 *
 * Uses DEFINE_ORDER_EVENT_PUBLISHER macro for standard functions.
 * Adds Bybit-specific: publish_partial_canceled() for partial fills then canceled.
 */

#include "../common/order_event_publisher.h"
#include "../common/venue_registry.h"

DEFINE_ORDER_EVENT_PUBLISHER(bybit, VENUE_BYBIT)

namespace order_bus {
namespace bybit {

// Bybit-specific: partial fill that was then canceled
inline bool publish_partial_canceled(const char* client_id, const char* venue_id,
                                     const char* symbol, int8_t side,
                                     double filled_qty, double avg_price,
                                     double commission) {
    return generic::publish_partial_canceled<VENUE_ID>(client_id, venue_id, symbol,
                                                        side, filled_qty, avg_price,
                                                        commission);
}

}  // namespace bybit
}  // namespace order_bus
