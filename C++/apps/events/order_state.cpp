// apps/events/order_state.cpp - Order state tracking implementation
#include "order_state.h"
#include "balance_cache.h"
#include "utils/ticks.h"

namespace order_state {

// =============================================================================
// Global State Definitions
// =============================================================================

std::atomic_flag g_orders_lock = ATOMIC_FLAG_INIT;
std::unordered_map<std::string, std::shared_ptr<OrderState>> g_orders_by_client;
std::unordered_map<std::string, std::shared_ptr<OrderState>> g_orders_by_venue;
std::unordered_map<int, OrderStreamState> g_order_stream_state;
std::atomic<uint64_t> g_order_events_seen{0};
std::atomic<uint64_t> g_order_events_terminal{0};
std::atomic<uint64_t> g_order_events_expired{0};
std::atomic<int64_t> g_last_order_cleanup_ns{0};

// =============================================================================
// Function Implementations
// =============================================================================

std::string make_order_key(int venue_id, const std::string& id) {
    std::string key;
    key.reserve(id.size() + 16);
    key.append(std::to_string(venue_id));
    key.push_back(':');
    key.append(id);
    return key;
}

size_t cleanup_expired_orders(int64_t now_ns) {
    // Rate limit cleanup checks
    int64_t last = g_last_order_cleanup_ns.load(std::memory_order_relaxed);
    if (now_ns - last < ORDER_CLEANUP_INTERVAL_NS) return 0;
    g_last_order_cleanup_ns.store(now_ns, std::memory_order_relaxed);

    OrdersLockGuard lock;
    size_t cleaned = 0;
    std::vector<std::string> expired_keys;

    // Find expired orders
    for (const auto& [key, state] : g_orders_by_client) {
        if (state && state->ts_ns_local > 0 &&
            (now_ns - state->ts_ns_local) > ORDER_STATE_TTL_NS) {
            expired_keys.push_back(key);
        }
    }

    // Remove expired orders and refetch balances
    for (const auto& key : expired_keys) {
        auto it = g_orders_by_client.find(key);
        if (it != g_orders_by_client.end()) {
            auto state = it->second;
            // Force balance refetch for orphaned orders (might have reserved balance)
            balance_cache_force_refetch(state->venue_id);
            g_orders_by_client.erase(it);
            cleaned++;
        }
    }

    // Also clean venue map (may have different keys for same orders)
    expired_keys.clear();
    for (const auto& [key, state] : g_orders_by_venue) {
        if (state && state->ts_ns_local > 0 &&
            (now_ns - state->ts_ns_local) > ORDER_STATE_TTL_NS) {
            expired_keys.push_back(key);
        }
    }
    for (const auto& key : expired_keys) {
        g_orders_by_venue.erase(key);
    }

    if (cleaned > 0) {
        g_order_events_expired.fetch_add(cleaned, std::memory_order_relaxed);
    }
    return cleaned;
}

void collect_active_order_ids(int venue_id, std::vector<std::string>& out) {
    OrdersLockGuard lock;
    for (const auto& kv : g_orders_by_client) {
        const auto& state = kv.second;
        if (!state || state->venue_id != venue_id)
            continue;
        if (!state->venue_order_id.empty()) {
            out.push_back(state->venue_order_id);
        } else if (!state->client_order_id.empty()) {
            out.push_back(state->client_order_id);
        }
    }
}

}  // namespace order_state

// =============================================================================
// C API Implementation
// =============================================================================

extern "C" bool venue_is_healthy(int venue_id) {
    order_state::OrdersLockGuard lock;
    auto it = order_state::g_order_stream_state.find(venue_id);
    if (it == order_state::g_order_stream_state.end()) {
        return true;  // No state = assume healthy (venue not configured for order stream)
    }
    const auto& state = it->second;
    // If never disconnected, healthy
    if (state.last_disconnect_ns == 0) return true;
    // If reconnected after last disconnect, check if enough time passed
    if (state.last_reconnect_ns > state.last_disconnect_ns) {
        // Reconnected - check if stabilization period passed
        int64_t now = static_cast<int64_t>(ticks_now_ns());
        return (now - state.last_reconnect_ns) > order_state::VENUE_PAUSE_AFTER_DISCONNECT_NS;
    }
    // Still disconnected
    return false;
}
