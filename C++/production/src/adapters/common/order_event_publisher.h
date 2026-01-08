#pragma once
/**
 * order_event_publisher.h - Generic order event publishing templates
 *
 * Provides venue-agnostic template functions for publishing order events.
 * Each venue-specific header uses these via template instantiation.
 *
 * Usage in venue-specific header:
 *   namespace order_bus::binance {
 *       constexpr int32_t VENUE_ID = VENUE_BINANCE;
 *       using namespace order_bus::generic;
 *       // All functions now available with VENUE_ID bound
 *   }
 */

#include "../order_event_bus/order_event_bus_core.h"

namespace order_bus {
namespace generic {

// =============================================================================
// Generic publish (copies event with venue_id set)
// =============================================================================
template<int32_t VenueID>
inline bool publish(const OrderEvent& ev) {
    OrderEvent copy = ev;
    copy.venue_id = VenueID;
    return publish_routed(copy);
}

// =============================================================================
// Fill events
// =============================================================================

template<int32_t VenueID>
inline bool publish_fill(const char* client_id, const char* venue_id,
                         const char* symbol, int8_t side,
                         double filled_qty, double avg_price,
                         double commission) {
    OrderEvent ev{};
    ev.venue_id = VenueID;
    ev.type = EventType::FILLED;
    ev.side = side;
    ev.filled_qty = filled_qty;
    ev.avg_price = avg_price;
    ev.last_fill_qty = filled_qty;
    ev.last_fill_price = avg_price;
    ev.commission = commission;
    ev.cumulative_quote = avg_price * filled_qty;
    ev.ts_local_cycles = tsc_cycles();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

template<int32_t VenueID>
inline bool publish_partial(const char* client_id, const char* venue_id,
                            const char* symbol, int8_t side,
                            double cumulative_qty, double avg_price,
                            double last_qty, double last_price,
                            double remaining_qty,
                            double commission) {
    OrderEvent ev{};
    ev.venue_id = VenueID;
    ev.type = EventType::PARTIAL;
    ev.side = side;
    ev.filled_qty = cumulative_qty;
    ev.remaining_qty = remaining_qty;
    ev.avg_price = avg_price;
    ev.last_fill_qty = last_qty;
    ev.last_fill_price = last_price;
    ev.commission = commission;
    ev.cumulative_quote = avg_price * cumulative_qty;
    ev.ts_local_cycles = tsc_cycles();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

// Bybit-specific: partial fill then canceled
template<int32_t VenueID>
inline bool publish_partial_canceled(const char* client_id, const char* venue_id,
                                     const char* symbol, int8_t side,
                                     double filled_qty, double avg_price,
                                     double commission) {
    OrderEvent ev{};
    ev.venue_id = VenueID;
    ev.type = EventType::PARTIAL_CANCELED;
    ev.side = side;
    ev.filled_qty = filled_qty;
    ev.avg_price = avg_price;
    ev.last_fill_qty = filled_qty;
    ev.last_fill_price = avg_price;
    ev.commission = commission;
    ev.cumulative_quote = avg_price * filled_qty;
    ev.ts_local_cycles = tsc_cycles();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

// =============================================================================
// Lifecycle events
// =============================================================================

template<int32_t VenueID>
inline bool publish_ack(const char* client_id, const char* venue_id,
                        const char* symbol = nullptr, int8_t side = 0) {
    OrderEvent ev{};
    ev.venue_id = VenueID;
    ev.type = EventType::ACKED;
    ev.side = side;
    ev.ts_local_cycles = tsc_cycles();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    if (symbol) copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

template<int32_t VenueID>
inline bool publish_reject(const char* client_id, int16_t error_code,
                           const char* symbol = nullptr, int8_t side = 0) {
    OrderEvent ev{};
    ev.venue_id = VenueID;
    ev.type = EventType::REJECTED;
    ev.side = side;
    ev.error_code = error_code;
    ev.ts_local_cycles = tsc_cycles();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    if (symbol) copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

template<int32_t VenueID>
inline bool publish_canceled(const char* client_id, const char* venue_id,
                             const char* symbol, int8_t side,
                             double filled_qty = 0.0) {
    OrderEvent ev{};
    ev.venue_id = VenueID;
    ev.type = EventType::CANCELED;
    ev.side = side;
    ev.filled_qty = filled_qty;
    ev.ts_local_cycles = tsc_cycles();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

// Standard expired (most venues)
template<int32_t VenueID>
inline bool publish_expired(const char* client_id, const char* venue_id,
                            const char* symbol, int8_t side,
                            double filled_qty = 0.0) {
    OrderEvent ev{};
    ev.venue_id = VenueID;
    ev.type = EventType::EXPIRED;
    ev.side = side;
    ev.filled_qty = filled_qty;
    ev.ts_local_cycles = tsc_cycles();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

// Binance-specific: expired with STP flag
template<int32_t VenueID>
inline bool publish_expired_stp(const char* client_id, const char* venue_id,
                                const char* symbol, int8_t side,
                                double filled_qty, bool stp) {
    OrderEvent ev{};
    ev.venue_id = VenueID;
    ev.type = stp ? EventType::EXPIRED_STP : EventType::EXPIRED;
    ev.side = side;
    ev.filled_qty = filled_qty;
    ev.ts_local_cycles = tsc_cycles();
    copy_str(client_id, ev.client_order_id, sizeof(ev.client_order_id));
    copy_str(venue_id, ev.venue_order_id, sizeof(ev.venue_order_id));
    copy_str(symbol, ev.symbol, sizeof(ev.symbol));
    return publish_routed(ev);
}

// =============================================================================
// Connection events
// =============================================================================

template<int32_t VenueID>
inline bool publish_disconnect() {
    OrderEvent ev{};
    ev.venue_id = VenueID;
    ev.type = EventType::DISCONNECT;
    ev.ts_local_cycles = tsc_cycles();
    return publish_routed(ev);
}

template<int32_t VenueID>
inline bool publish_reconnect() {
    OrderEvent ev{};
    ev.venue_id = VenueID;
    ev.type = EventType::RECONNECT;
    ev.ts_local_cycles = tsc_cycles();
    return publish_routed(ev);
}

// =============================================================================
// Statistics
// =============================================================================

template<int32_t VenueID>
inline uint64_t published() { return published_count(VenueID); }

template<int32_t VenueID>
inline uint64_t dropped() { return dropped_count(VenueID); }

}  // namespace generic

// =============================================================================
// Macro for venue-specific header (reduces each file to ~20 lines)
// =============================================================================
#define DEFINE_ORDER_EVENT_PUBLISHER(VENUE_NAME, VENUE_ID_CONST)                    \
namespace order_bus {                                                               \
namespace VENUE_NAME {                                                              \
                                                                                    \
constexpr int32_t VENUE_ID = VENUE_ID_CONST;                                        \
                                                                                    \
inline bool publish(const OrderEvent& ev) {                                         \
    return generic::publish<VENUE_ID>(ev);                                          \
}                                                                                   \
inline bool publish_fill(const char* client_id, const char* venue_id,               \
                         const char* symbol, int8_t side,                           \
                         double filled_qty, double avg_price, double commission) {  \
    return generic::publish_fill<VENUE_ID>(client_id, venue_id, symbol, side,       \
                                           filled_qty, avg_price, commission);      \
}                                                                                   \
inline bool publish_partial(const char* client_id, const char* venue_id,            \
                            const char* symbol, int8_t side,                        \
                            double cumulative_qty, double avg_price,                \
                            double last_qty, double last_price,                     \
                            double remaining_qty, double commission) {              \
    return generic::publish_partial<VENUE_ID>(client_id, venue_id, symbol, side,    \
                                              cumulative_qty, avg_price,            \
                                              last_qty, last_price,                 \
                                              remaining_qty, commission);           \
}                                                                                   \
inline bool publish_ack(const char* client_id, const char* venue_id,                \
                        const char* symbol = nullptr, int8_t side = 0) {            \
    return generic::publish_ack<VENUE_ID>(client_id, venue_id, symbol, side);       \
}                                                                                   \
inline bool publish_reject(const char* client_id, int16_t error_code,               \
                           const char* symbol = nullptr, int8_t side = 0) {         \
    return generic::publish_reject<VENUE_ID>(client_id, error_code, symbol, side);  \
}                                                                                   \
inline bool publish_canceled(const char* client_id, const char* venue_id,           \
                             const char* symbol, int8_t side,                       \
                             double filled_qty = 0.0) {                             \
    return generic::publish_canceled<VENUE_ID>(client_id, venue_id, symbol, side,   \
                                               filled_qty);                         \
}                                                                                   \
inline bool publish_expired(const char* client_id, const char* venue_id,            \
                            const char* symbol, int8_t side,                        \
                            double filled_qty = 0.0) {                              \
    return generic::publish_expired<VENUE_ID>(client_id, venue_id, symbol, side,    \
                                              filled_qty);                          \
}                                                                                   \
inline bool publish_disconnect() {                                                  \
    return generic::publish_disconnect<VENUE_ID>();                                 \
}                                                                                   \
inline bool publish_reconnect() {                                                   \
    return generic::publish_reconnect<VENUE_ID>();                                  \
}                                                                                   \
inline uint64_t published() { return generic::published<VENUE_ID>(); }              \
inline uint64_t dropped() { return generic::dropped<VENUE_ID>(); }                  \
                                                                                    \
}  /* namespace VENUE_NAME */                                                       \
}  /* namespace order_bus */

}  // namespace order_bus
