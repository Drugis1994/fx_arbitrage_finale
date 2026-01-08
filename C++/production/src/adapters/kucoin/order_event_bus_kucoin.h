#pragma once
/**
 * order_event_bus_kucoin.h - KuCoin order event publishing
 *
 * KuCoin private trade WS fields:
 *   "fee"         = trading fee (required)
 *   "feeCurrency" = fee currency
 *
 * Uses DEFINE_ORDER_EVENT_PUBLISHER macro for standard functions.
 */

#include "../common/order_event_publisher.h"
#include "../common/venue_registry.h"

DEFINE_ORDER_EVENT_PUBLISHER(kucoin, VENUE_KUCOIN)
