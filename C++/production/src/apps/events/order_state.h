// apps/events/order_state.h - Order state tracking
#pragma once

#include <atomic>
#include <unordered_map>
#include <memory>
#include <string>
#include <vector>
#include "../types.h"
#include "core/config/params.h"

namespace order_state {

// =============================================================================
// Constants (sourced from params.h)
// =============================================================================

// Order state TTL: 60 seconds (orders older than this are considered orphaned)
static constexpr int64_t ORDER_STATE_TTL_NS = params::timing::ORDER_STATE_TTL_NS;
static constexpr int64_t ORDER_CLEANUP_INTERVAL_NS = params::timing::ORDER_CLEANUP_INTERVAL_NS;
static constexpr int64_t VENUE_PAUSE_AFTER_DISCONNECT_NS = params::timing::VENUE_PAUSE_AFTER_DISCONNECT_NS;

// =============================================================================
// Global State (extern - defined in order_state.cpp)
// =============================================================================

extern std::atomic_flag g_orders_lock;
extern std::unordered_map<std::string, std::shared_ptr<OrderState>> g_orders_by_client;
extern std::unordered_map<std::string, std::shared_ptr<OrderState>> g_orders_by_venue;
extern std::unordered_map<int, OrderStreamState> g_order_stream_state;
extern std::atomic<uint64_t> g_order_events_seen;
extern std::atomic<uint64_t> g_order_events_terminal;
extern std::atomic<uint64_t> g_order_events_expired;
extern std::atomic<int64_t> g_last_order_cleanup_cycles;

// =============================================================================
// RAII Spinlock Guard
// =============================================================================

class OrdersLockGuard {
public:
    OrdersLockGuard() { while (g_orders_lock.test_and_set(std::memory_order_acquire)) { /* spin */ } }
    ~OrdersLockGuard() { g_orders_lock.clear(std::memory_order_release); }
    OrdersLockGuard(const OrdersLockGuard&) = delete;
    OrdersLockGuard& operator=(const OrdersLockGuard&) = delete;
};

// =============================================================================
// Functions
// =============================================================================

// Create order key from venue_id and order_id
std::string make_order_key(int venue_id, const std::string& id);

// Cleanup expired order states (prevents unbounded map growth on network partition)
// now_cycles is local monotonic cycles; returns number of orders cleaned up
size_t cleanup_expired_orders(int64_t now_cycles);

// Collect active order IDs for a venue
void collect_active_order_ids(int venue_id, std::vector<std::string>& out);

}  // namespace order_state

// C API for venue health check (used by trading_bot)
extern "C" bool venue_is_healthy(int venue_id);
