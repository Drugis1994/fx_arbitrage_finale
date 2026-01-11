#pragma once
/**
 * order_event_bus_okx.h - OKX order event publishing
 *
 * OKX V5 orders WS fields:
 *   "fee"     = commission amount (required, negative for fees paid)
 *   "feeCcy"  = fee currency
 *
 * Uses DEFINE_ORDER_EVENT_PUBLISHER macro for standard functions.
 */

#include "adapters/common/order_event_publisher.h"
#include "adapters/common/venue_registry.h"

DEFINE_ORDER_EVENT_PUBLISHER(okx, VENUE_OKX)
