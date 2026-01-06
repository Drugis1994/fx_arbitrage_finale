#pragma once
/**
 * order_event_handler.h - Glue between OrderEventBus and State Stores
 *
 * Provides the drain callback that:
 * 1. Updates OrderStateStore (order lifecycle)
 * 2. Updates PositionTracker (net positions)
 * 3. Optionally logs to audit trail
 *
 * Usage:
 *   // At startup
 *   order_bus::install_handler();
 *
 *   // In main loop
 *   order_bus::drain_all();  // Automatically updates state stores
 */

#include "order_event_bus_core.h"
#include "order_state_store.h"
#include "position_tracker.h"
#include "utils/logger.h"
#include "order_journal.h"

namespace order_bus {

// =============================================================================
// Handler Configuration
// =============================================================================
struct HandlerConfig {
    bool update_order_state{true};
    bool update_positions{true};
    bool log_all_events{true};     // Log every event
    bool log_fills{true};          // Extra detail for fills
    bool log_rejects{true};        // Extra detail for rejects
    bool log_connection{true};     // Log disconnect/reconnect
};

// =============================================================================
// Default Handler Implementation
// =============================================================================
namespace detail {

inline HandlerConfig g_handler_config{};

inline void default_handler(const OrderEvent& ev, void* /*user*/) {
    auto& cfg = g_handler_config;

    // 1. Update order state store
    if (cfg.update_order_state) {
        get_order_store().apply_event(ev);
    }

    // 2. Update position tracker (only on fills)
    if (cfg.update_positions) {
        if (ev.type == EventType::FILLED ||
            ev.type == EventType::PARTIAL ||
            ev.type == EventType::PARTIAL_CANCELED) {
            get_position_tracker().apply_event(ev);
        }
    }

    // 3. Logging - ALL events get logged for audit trail
    if (cfg.log_all_events) {
        switch (ev.type) {
            case EventType::FILLED:
            case EventType::PARTIAL:
            case EventType::PARTIAL_CANCELED:
                if (cfg.log_fills) {
                    log_info("order", str::event_type(ev.type),
                             "[%s] %s %s %s qty=%.8f@%.6f (filled=%.8f avg=%.6f) "
                             "cid=%s vid=%s comm=%.8f",
                             str::venue(ev.venue_id),
                             str::side_short(ev.side),
                             ev.symbol,
                             str::event_type(ev.type),
                             ev.last_fill_qty, ev.last_fill_price,
                             ev.filled_qty, ev.avg_price,
                             ev.client_order_id, ev.venue_order_id,
                             ev.commission);
                }
                break;

            case EventType::REJECTED:
                if (cfg.log_rejects) {
                    log_warn("order", "REJECTED",
                             "[%s] %s %s REJECTED cid=%s error=%d",
                             str::venue(ev.venue_id),
                             str::side_short(ev.side),
                             ev.symbol,
                             ev.client_order_id, ev.error_code);
                }
                break;

            case EventType::ACKED:
                log_info("order", "ACKED",
                         "[%s] %s %s ACKED cid=%s vid=%s",
                         str::venue(ev.venue_id),
                         str::side_short(ev.side),
                         ev.symbol,
                         ev.client_order_id, ev.venue_order_id);
                break;

            case EventType::CANCELED:
                log_info("order", "CANCELED",
                         "[%s] %s %s CANCELED cid=%s filled=%.8f",
                         str::venue(ev.venue_id),
                         str::side_short(ev.side),
                         ev.symbol,
                         ev.client_order_id, ev.filled_qty);
                break;

            case EventType::EXPIRED:
            case EventType::EXPIRED_STP:
                log_info("order", str::event_type(ev.type),
                         "[%s] %s %s %s cid=%s filled=%.8f",
                         str::venue(ev.venue_id),
                         str::side_short(ev.side),
                         ev.symbol,
                         str::event_type(ev.type),
                         ev.client_order_id, ev.filled_qty);
                break;

            case EventType::AMENDED:
                log_info("order", "AMENDED",
                         "[%s] %s %s AMENDED cid=%s remaining=%.8f",
                         str::venue(ev.venue_id),
                         str::side_short(ev.side),
                         ev.symbol,
                         ev.client_order_id, ev.remaining_qty);
                break;

            case EventType::TIMEOUT:
                log_warn("order", "TIMEOUT",
                         "[%s] %s %s TIMEOUT cid=%s",
                         str::venue(ev.venue_id),
                         str::side_short(ev.side),
                         ev.symbol,
                         ev.client_order_id);
                break;

            case EventType::DISCONNECT:
                if (cfg.log_connection) {
                    log_warn("order", "DISCONNECT",
                             "[%s] WebSocket DISCONNECTED",
                             str::venue(ev.venue_id));
                }
                break;

            case EventType::RECONNECT:
                if (cfg.log_connection) {
                    log_info("order", "RECONNECT",
                             "[%s] WebSocket RECONNECTED",
                             str::venue(ev.venue_id));
                }
                break;

            case EventType::PENDING:
                log_debug("order", "PENDING",
                          "[%s] %s %s PENDING cid=%s",
                          str::venue(ev.venue_id),
                          str::side_short(ev.side),
                          ev.symbol,
                          ev.client_order_id);
                break;
        }
    }

    order_journal_log_bus_event(ev);
}

}  // namespace detail

// =============================================================================
// Public API
// =============================================================================

/**
 * Install the default handler that updates state stores.
 * Call once at startup before draining events.
 */
inline void install_handler(const HandlerConfig& cfg = {}) {
    detail::g_handler_config = cfg;
    set_callback(detail::default_handler, nullptr);
}

/**
 * Install a custom handler.
 * Your handler should call get_order_store().apply_event(ev) etc.
 */
inline void install_custom_handler(OrderEventCallback cb, void* user = nullptr) {
    set_callback(cb, user);
}

/**
 * Get current handler config (for modification).
 */
inline HandlerConfig& handler_config() {
    return detail::g_handler_config;
}

// =============================================================================
// Convenience: Combined state access
// =============================================================================
struct TradingState {
    OrderStateStore& orders;
    PositionTracker& positions;

    TradingState()
        : orders(get_order_store())
        , positions(get_position_tracker())
    {}

    // Quick accessors
    double net_position(int venue_id, const char* symbol) const {
        return positions.net_qty(venue_id, symbol);
    }

    size_t active_orders(int venue_id) const {
        return orders.active_count(venue_id);
    }

    double realized_pnl() const {
        return positions.total_realized_pnl_all();
    }
};

/**
 * Get combined trading state.
 */
inline TradingState& get_trading_state() {
    static TradingState instance;
    return instance;
}

}  // namespace order_bus
