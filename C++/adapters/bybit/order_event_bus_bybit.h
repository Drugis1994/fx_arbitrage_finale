#pragma once
/**
 * order_event_bus_bybit.h - Bybit order event publishing
 *
 * Bybit V5 order WS fields:
 *   "cumExecFee" = cumulative execution fee (required)
 */

#include "../order_event_bus/order_event_bus_core.h"

namespace order_bus {
namespace bybit {

constexpr int32_t VENUE_ID = VENUE_BYBIT;

// =============================================================================
// Generic publish (copies event with venue_id set)
// =============================================================================
inline bool publish(const OrderEvent& ev) {
    OrderEvent copy = ev;
    copy.venue_id = VENUE_ID;
    return publish_routed(copy);
}

// =============================================================================
// Fill events
// =============================================================================

/**
 * Publish a complete fill event.
 * @param commission Commission from API cumExecFee field (required)
 */
inline bool publish_fill(const char* client_id, const char* venue_id,
                         const char* symbol, int8_t side,
                         double filled_qty, double avg_price,
                         double commission) {
    OrderEvent ev{};
    ev.venue_id = VENUE_ID;
    ev.type = EventType::FILLED;
    ev.side = side;
    ev.filled_qty = filled_qty;
    ev.avg_price = avg_price;
    ev.last_fill_qty = filled_qty;
    ev.last_fill_price = avg_price;
    ev.commission = commission;
    ev.cumulative_quote = avg_price * filled_qty;
    ev.ts_local = timer::mono_ns();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

/**
 * Publish a partial fill event.
 * @param commission Commission from API cumExecFee field (required)
 */
inline bool publish_partial(const char* client_id, const char* venue_id,
                            const char* symbol, int8_t side,
                            double cumulative_qty, double avg_price,
                            double last_qty, double last_price,
                            double remaining_qty,
                            double commission) {
    OrderEvent ev{};
    ev.venue_id = VENUE_ID;
    ev.type = EventType::PARTIAL;
    ev.side = side;
    ev.filled_qty = cumulative_qty;
    ev.remaining_qty = remaining_qty;
    ev.avg_price = avg_price;
    ev.last_fill_qty = last_qty;
    ev.last_fill_price = last_price;
    ev.commission = commission;
    ev.cumulative_quote = avg_price * cumulative_qty;
    ev.ts_local = timer::mono_ns();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

/**
 * Publish a partial fill that was then canceled (Bybit-specific).
 * @param commission Commission from API cumExecFee field (required)
 */
inline bool publish_partial_canceled(const char* client_id, const char* venue_id,
                                     const char* symbol, int8_t side,
                                     double filled_qty, double avg_price,
                                     double commission) {
    OrderEvent ev{};
    ev.venue_id = VENUE_ID;
    ev.type = EventType::PARTIAL_CANCELED;
    ev.side = side;
    ev.filled_qty = filled_qty;
    ev.avg_price = avg_price;
    ev.last_fill_qty = filled_qty;
    ev.last_fill_price = avg_price;
    ev.commission = commission;
    ev.cumulative_quote = avg_price * filled_qty;
    ev.ts_local = timer::mono_ns();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

// =============================================================================
// Lifecycle events
// =============================================================================

inline bool publish_ack(const char* client_id, const char* venue_id,
                        const char* symbol = nullptr, int8_t side = 0) {
    OrderEvent ev{};
    ev.venue_id = VENUE_ID;
    ev.type = EventType::ACKED;
    ev.side = side;
    ev.ts_local = timer::mono_ns();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    if (symbol) copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

inline bool publish_reject(const char* client_id, int16_t error_code,
                           const char* symbol = nullptr, int8_t side = 0) {
    OrderEvent ev{};
    ev.venue_id = VENUE_ID;
    ev.type = EventType::REJECTED;
    ev.side = side;
    ev.error_code = error_code;
    ev.ts_local = timer::mono_ns();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    if (symbol) copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

inline bool publish_canceled(const char* client_id, const char* venue_id,
                             const char* symbol, int8_t side,
                             double filled_qty = 0.0) {
    OrderEvent ev{};
    ev.venue_id = VENUE_ID;
    ev.type = EventType::CANCELED;
    ev.side = side;
    ev.filled_qty = filled_qty;
    ev.ts_local = timer::mono_ns();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

inline bool publish_expired(const char* client_id, const char* venue_id,
                            const char* symbol, int8_t side,
                            double filled_qty = 0.0) {
    OrderEvent ev{};
    ev.venue_id = VENUE_ID;
    ev.type = EventType::EXPIRED;
    ev.side = side;
    ev.filled_qty = filled_qty;
    ev.ts_local = timer::mono_ns();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

// =============================================================================
// Connection events
// =============================================================================

inline bool publish_disconnect() {
    OrderEvent ev{};
    ev.venue_id = VENUE_ID;
    ev.type = EventType::DISCONNECT;
    ev.ts_local = timer::mono_ns();
    return publish_routed(ev);
}

inline bool publish_reconnect() {
    OrderEvent ev{};
    ev.venue_id = VENUE_ID;
    ev.type = EventType::RECONNECT;
    ev.ts_local = timer::mono_ns();
    return publish_routed(ev);
}

// =============================================================================
// Statistics
// =============================================================================

inline uint64_t published() { return published_count(VENUE_ID); }
inline uint64_t dropped() { return dropped_count(VENUE_ID); }

}  // namespace bybit
}  // namespace order_bus
