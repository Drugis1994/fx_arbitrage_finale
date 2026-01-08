// apps/events/order_handler.h - Order event processing
#pragma once

#include <string>
#include "adapters/common/base_adapter.h"
#include "adapters/order_event_bus/order_event_bus_core.h"
#include "venue_id_mapper.h"

namespace order_handler {

// =============================================================================
// Global State
// =============================================================================

// Map order_bus venue IDs (0..VENUE_COUNT-1) to configured venue IDs
extern int g_order_bus_to_cfg_id[order_bus::VENUE_COUNT];

// =============================================================================
// Functions
// =============================================================================

// Map order_bus EventType to adapter OrderEventType
adapter::OrderEventType map_order_bus_type(order_bus::EventType type);

// Get order_bus venue ID from venue name
int order_bus_id_from_name(std::string_view name) noexcept;

// Map order_bus venue ID to configured venue ID
int map_order_bus_venue_id(int venue_id) noexcept;

// Order event callback for order_bus (converts to adapter::OrderEvent)
void on_order_event_v2(const order_bus::OrderEvent& ev, void* user);

// Order event callback for adapter events
void on_order_event(const adapter::OrderEvent& ev, void* user);

}  // namespace order_handler
