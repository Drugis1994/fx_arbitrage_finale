#pragma once
/**
 * order_event_bus_core.h - Core order event bus implementation
 *
 * Provides global array of per-venue SPSC rings and drain functionality.
 * Venue-specific headers provide typed publish functions.
 */

#include "order_event_types.h"
#include <functional>

namespace order_bus {

// =============================================================================
// Global bus array (defined in order_event_bus_core.cpp)
// =============================================================================
extern VenueBus g_buses[VENUE_COUNT];
extern std::atomic<OrderEventCallback> g_callback;
extern std::atomic<void*> g_callback_user;

// Optional publish router (per-venue). If set, events are handed to the router
// instead of pushing directly to the ring.
using OrderEventPublishFn = void(*)(const OrderEvent& ev, void* user);

// =============================================================================
// Core API
// =============================================================================

/**
 * Register callback for event consumption (called during drain).
 */
void set_callback(OrderEventCallback cb, void* user);

/**
 * Install a per-venue publish router (e.g., post to a specific io_context).
 * Passing nullptr clears the router.
 */
void set_publish_router(int venue_id, OrderEventPublishFn fn, void* user);

/**
 * Publish an event using the router if present, otherwise publish directly.
 */
bool publish_routed(const OrderEvent& ev);

/**
 * Drain events from ALL venues (round-robin).
 * Returns total events drained.
 */
size_t drain_all(size_t max_per_venue = params::buffers::VENUE_EVENT_DRAIN_BATCH / 4);

/**
 * Drain events from a specific venue.
 */
size_t drain_venue(int venue_id, size_t max_events = params::buffers::VENUE_EVENT_DRAIN_BATCH);

/**
 * Set the publisher thread for a venue (call from IO thread during init).
 */
void set_publisher_thread(int venue_id, std::thread::id tid);

// =============================================================================
// Statistics
// =============================================================================
uint64_t published_count(int venue_id);
uint64_t dropped_count(int venue_id);
uint64_t total_dropped();

// =============================================================================
// Internal publish (used by venue-specific headers)
// =============================================================================
bool publish_unchecked(const OrderEvent& ev);
bool publish_checked(const OrderEvent& ev);

}  // namespace order_bus
