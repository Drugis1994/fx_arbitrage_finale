// apps/events/order_handler.cpp - Order event processing implementation
#include "order_handler.h"
#include "order_state.h"
#include "balance_cache.h"
#include "inventory_ledger.h"
#include "core/utils/timer.h"
#include "trading/risk/balance_poller.h"

namespace order_handler {

// =============================================================================
// Global State Definitions
// =============================================================================

int g_order_bus_to_cfg_id[order_bus::VENUE_COUNT] = {-1};

// =============================================================================
// Function Implementations
// =============================================================================

adapter::OrderEventType map_order_bus_type(order_bus::EventType type) {
    switch (type) {
        case order_bus::EventType::ACKED: return adapter::OrderEventType::ACKED;
        case order_bus::EventType::REJECTED: return adapter::OrderEventType::REJECTED;
        case order_bus::EventType::PARTIAL: return adapter::OrderEventType::PARTIAL;
        case order_bus::EventType::PARTIAL_CANCELED: return adapter::OrderEventType::CANCELED;
        case order_bus::EventType::FILLED: return adapter::OrderEventType::FILLED;
        case order_bus::EventType::CANCELED: return adapter::OrderEventType::CANCELED;
        case order_bus::EventType::EXPIRED: return adapter::OrderEventType::CANCELED;
        case order_bus::EventType::EXPIRED_STP: return adapter::OrderEventType::CANCELED;
        case order_bus::EventType::TIMEOUT: return adapter::OrderEventType::REJECTED;
        case order_bus::EventType::DISCONNECT: return adapter::OrderEventType::DISCONNECT;
        case order_bus::EventType::RECONNECT: return adapter::OrderEventType::RECONNECT;
        case order_bus::EventType::PENDING:
        case order_bus::EventType::AMENDED:
        default:
            return adapter::OrderEventType::ACKED;
    }
}

int order_bus_id_from_name(const std::string& name) {
    if (name == "binance") return order_bus::VENUE_BINANCE;
    if (name == "okx") return order_bus::VENUE_OKX;
    if (name == "kraken") return order_bus::VENUE_KRAKEN;
    if (name == "bybit") return order_bus::VENUE_BYBIT;
    if (name == "coinbase") return order_bus::VENUE_COINBASE;
    if (name == "gateio") return order_bus::VENUE_GATEIO;
    if (name == "kucoin") return order_bus::VENUE_KUCOIN;
    return -1;
}

int map_order_bus_venue_id(int venue_id) {
    if (venue_id >= 0 && venue_id < order_bus::VENUE_COUNT) {
        int mapped = g_order_bus_to_cfg_id[venue_id];
        if (mapped >= 0) return mapped;
    }
    return venue_id;
}

void on_order_event_v2(const order_bus::OrderEvent& ev, void* user) {
    adapter::OrderEvent out{};
    out.venue_id = map_order_bus_venue_id(ev.venue_id);
    out.type = map_order_bus_type(ev.type);
    if (ev.client_order_id[0]) out.client_order_id = ev.client_order_id;
    if (ev.venue_order_id[0]) out.venue_order_id = ev.venue_order_id;
    if (ev.symbol[0]) out.symbol = ev.symbol;
    out.side = ev.side;
    out.filled_qty = ev.filled_qty;
    out.remaining_qty = ev.remaining_qty;
    out.avg_price = ev.avg_price;
    out.last_fill_qty = ev.last_fill_qty;
    out.last_fill_price = ev.last_fill_price;
    out.commission = ev.commission;
    out.cumulative_quote = ev.cumulative_quote;
    out.ts_ns_local = ev.ts_local > 0 ? static_cast<int64_t>(tsc_to_ns_fast(static_cast<uint64_t>(ev.ts_local))) : 0;
    out.ts_ns_exchange = ev.ts_exchange;
    out.error_code = ev.error_code;
    on_order_event(out, user);
}

void on_order_event(const adapter::OrderEvent& ev, void* user) {
    (void)user;
    order_state::g_order_events_seen.fetch_add(1, std::memory_order_relaxed);

    // Lock-protected stream state updates (DISCONNECT/RECONNECT are rare, lock is acceptable)
    switch (ev.type) {
        case adapter::OrderEventType::DISCONNECT:
            { order_state::OrdersLockGuard lock; order_state::g_order_stream_state[ev.venue_id].last_disconnect_ns = ev.ts_ns_local; }
            return;
        case adapter::OrderEventType::RECONNECT:
            { order_state::OrdersLockGuard lock; order_state::g_order_stream_state[ev.venue_id].last_reconnect_ns = ev.ts_ns_local; }
            return;
        case adapter::OrderEventType::RESYNC_BEGIN:
            { order_state::OrdersLockGuard lock; order_state::g_order_stream_state[ev.venue_id].last_resync_begin_ns = ev.ts_ns_local; }
            return;
        case adapter::OrderEventType::RESYNC_DONE:
            { order_state::OrdersLockGuard lock; order_state::g_order_stream_state[ev.venue_id].last_resync_done_ns = ev.ts_ns_local; }
            return;
        default:
            break;
    }

    if (ev.client_order_id.empty() && ev.venue_order_id.empty()) {
        return;
    }

    // Build keys outside lock
    std::string client_key = ev.client_order_id.empty() ? "" : order_state::make_order_key(ev.venue_id, ev.client_order_id);
    std::string venue_key = ev.venue_order_id.empty() ? "" : order_state::make_order_key(ev.venue_id, ev.venue_order_id);

    // Lock scope for all map operations
    order_state::OrdersLockGuard lock;

    std::shared_ptr<OrderState> state;

    if (!client_key.empty()) {
        auto it = order_state::g_orders_by_client.find(client_key);
        if (it != order_state::g_orders_by_client.end()) {
            state = it->second;
        }
    }

    if (!state && !venue_key.empty()) {
        auto it = order_state::g_orders_by_venue.find(venue_key);
        if (it != order_state::g_orders_by_venue.end()) {
            state = it->second;
        }
    }

    if (!state) {
        state = std::make_shared<OrderState>();
        state->venue_id = ev.venue_id;
    }

    // Inventory ledger update (delta-based to avoid double counting)
    if (!ev.symbol.empty() && ev.side != 0) {
        double delta_qty = 0.0;
        double fill_px = 0.0;
        if (ev.last_fill_qty > 0.0) {
            delta_qty = ev.last_fill_qty;
            fill_px = ev.last_fill_price > 0.0 ? ev.last_fill_price : ev.avg_price;
        } else if (ev.filled_qty > 0.0 && ev.filled_qty > state->filled_qty) {
            delta_qty = ev.filled_qty - state->filled_qty;
            fill_px = ev.avg_price > 0.0 ? ev.avg_price : ev.last_fill_price;
        }
        if (delta_qty > 0.0 && fill_px > 0.0) {
            uint64_t fill_ts = ev.ts_ns_local > 0 ? static_cast<uint64_t>(ev.ts_ns_local) : timer::mono_ns();
            inventory_ledger_on_fill(ev.venue_id, ev.symbol.c_str(), ev.side,
                                     delta_qty, fill_px, ev.commission, fill_ts);
        }
    }

    if (!client_key.empty()) {
        state->client_order_id = ev.client_order_id;
        order_state::g_orders_by_client[client_key] = state;
    }

    if (!venue_key.empty()) {
        state->venue_order_id = ev.venue_order_id;
        order_state::g_orders_by_venue[venue_key] = state;
    }

    state->last_event = ev.type;
    state->ts_ns_local = ev.ts_ns_local;
    state->venue_seq = ev.venue_seq;
    state->error_code = ev.error_code;

    if (ev.type == adapter::OrderEventType::FILLED ||
        ev.type == adapter::OrderEventType::PARTIAL ||
        ev.type == adapter::OrderEventType::SNAPSHOT ||
        ev.filled_qty > 0.0) {
        state->filled_qty = ev.filled_qty;
    }
    if (ev.avg_price > 0.0) {
        state->avg_price = ev.avg_price;
    }
    if (ev.last_fill_qty > 0.0) {
        state->last_fill_qty = ev.last_fill_qty;
    }
    if (ev.last_fill_price > 0.0) {
        state->last_fill_price = ev.last_fill_price;
    }

    bool terminal = (ev.type == adapter::OrderEventType::FILLED ||
                     ev.type == adapter::OrderEventType::CANCELED ||
                     ev.type == adapter::OrderEventType::REJECTED);
    if (terminal) {
        order_state::g_order_events_terminal.fetch_add(1, std::memory_order_relaxed);
        if (!state->client_order_id.empty()) {
            order_state::g_orders_by_client.erase(order_state::make_order_key(ev.venue_id, state->client_order_id));
        }
        if (!state->venue_order_id.empty()) {
            order_state::g_orders_by_venue.erase(order_state::make_order_key(ev.venue_id, state->venue_order_id));
        }

        // HFT: Force balance cache refetch after order completes
        balance_cache_force_refetch(ev.venue_id);

        // Signal balance poller for immediate wakeup (event-driven)
        if (g_balance_poller) {
            g_balance_poller->signal_wakeup();
        }
    }
}

}  // namespace order_handler
