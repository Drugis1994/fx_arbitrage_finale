#pragma once
/**
 * order_event_bus_coinbase.h - Coinbase order event publishing
 *
 * Coinbase Advanced Trade WS fields:
 *   "total_fees" = total fees for the order (required)
 *
 * Uses DEFINE_ORDER_EVENT_PUBLISHER macro for standard functions.
 */

#include "../common/order_event_publisher.h"
#include "../common/venue_registry.h"

DEFINE_ORDER_EVENT_PUBLISHER(coinbase, VENUE_COINBASE)
