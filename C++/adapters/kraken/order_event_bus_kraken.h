#pragma once
/**
 * order_event_bus_kraken.h - Kraken order event publishing
 *
 * Kraken WS2 execution reports fields:
 *   "fee"      = execution fee (required)
 *   "fee_ccy"  = fee currency
 *
 * Uses DEFINE_ORDER_EVENT_PUBLISHER macro for standard functions.
 */

#include "../common/order_event_publisher.h"
#include "../common/venue_registry.h"

DEFINE_ORDER_EVENT_PUBLISHER(kraken, VENUE_KRAKEN)
