#pragma once
/**
 * order_event_bus_gateio.h - GateIO order event publishing
 *
 * GateIO spot orders WS fields:
 *   "fee"          = trading fee (required)
 *   "fee_currency" = fee currency
 *
 * Uses DEFINE_ORDER_EVENT_PUBLISHER macro for standard functions.
 */

#include "../common/order_event_publisher.h"
#include "../common/venue_registry.h"

DEFINE_ORDER_EVENT_PUBLISHER(gateio, VENUE_GATEIO)
