#pragma once

#include <cstddef>
#include <cstdint>
#include <string>
#include <thread>
#include "core/config/params.h"

namespace adapter {

enum class OrderEventType {
    ACKED,
    REJECTED,
    FILLED,
    PARTIAL,
    CANCELED,
    SNAPSHOT,
    DISCONNECT,
    RECONNECT,
    RESYNC_BEGIN,
    RESYNC_DONE
};

struct OrderEvent {
    int venue_id{0};
    std::string client_order_id;
    std::string venue_order_id;
    std::string symbol;
    OrderEventType type{OrderEventType::ACKED};
    int8_t side{0};              // 1=buy, -1=sell, 0=unknown
    double filled_qty{0.0};      // Cumulative filled quantity when available.
    double remaining_qty{0.0};   // Leaves quantity when available.
    double avg_price{0.0};
    double last_fill_qty{0.0};
    double last_fill_price{0.0};
    double commission{0.0};
    double cumulative_quote{0.0};
    int64_t ts_local_cycles{0};
    int64_t ts_exchange_ns{0};
    int64_t venue_seq{0};
    int error_code{0};
};

using OrderEventCallback = void(*)(const OrderEvent&, void* user);

// Register callback invoked by drain_order_events() on the consumer thread.
void set_order_event_callback(OrderEventCallback cb, void* user);

// Non-blocking publish (single-producer). Returns false if queue is full.
bool publish_order_event(const OrderEvent& ev);

// Set the single allowed publisher thread (IO thread). If unset, publish is not enforced.
void set_order_event_publish_thread_id(std::thread::id id);

// Drain queued events and invoke callback (if set). Returns count drained.
size_t drain_order_events(size_t max_events = params::buffers::ORDER_EVENT_DRAIN_BATCH);

uint64_t order_event_dropped();

}  // namespace adapter
