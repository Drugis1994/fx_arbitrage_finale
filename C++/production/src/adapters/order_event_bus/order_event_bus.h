#pragma once

#include <cstddef>
#include <cstdint>
#include <cstring>
#include <string_view>
#include <thread>

#include "config/params.h"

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

// Fixed buffer sizes for zero-allocation OrderEvent
// These sizes accommodate all known exchange formats with margin
constexpr size_t ORDER_ID_BUF_SIZE = params::buffers::ORDER_ID_BUF_SIZE;
constexpr size_t SYMBOL_BUF_SIZE = params::buffers::SYMBOL_BUF_SIZE;

struct OrderEvent {
    int venue_id{0};

    // Fixed-size buffers instead of std::string (saves ~150ns per event)
    char client_order_id[ORDER_ID_BUF_SIZE]{};
    char venue_order_id[ORDER_ID_BUF_SIZE]{};
    char symbol[SYMBOL_BUF_SIZE]{};

    OrderEventType type{OrderEventType::ACKED};
    int8_t side{0};              // 1=buy, -1=sell, 0=unknown
    double filled_qty{0.0};      // Cumulative filled quantity when available.
    double remaining_qty{0.0};   // Leaves quantity when available.
    double avg_price{0.0};
    double last_fill_qty{0.0};
    double last_fill_price{0.0};
    double commission{0.0};
    double cumulative_quote{0.0};
    int64_t ts_local_cycles{0};    // local monotonic timestamp (cycles)
    int64_t ts_exchange_ns{0}; // exchange timestamp (ns)
    int64_t venue_seq{0};
    int error_code{0};

    // Helper methods for safe assignment from string_view
    void set_client_order_id(std::string_view sv) {
        size_t len = sv.size() < ORDER_ID_BUF_SIZE ? sv.size() : ORDER_ID_BUF_SIZE - 1;
        std::memcpy(client_order_id, sv.data(), len);
        client_order_id[len] = '\0';
    }

    void set_venue_order_id(std::string_view sv) {
        size_t len = sv.size() < ORDER_ID_BUF_SIZE ? sv.size() : ORDER_ID_BUF_SIZE - 1;
        std::memcpy(venue_order_id, sv.data(), len);
        venue_order_id[len] = '\0';
    }

    void set_symbol(std::string_view sv) {
        size_t len = sv.size() < SYMBOL_BUF_SIZE ? sv.size() : SYMBOL_BUF_SIZE - 1;
        std::memcpy(symbol, sv.data(), len);
        symbol[len] = '\0';
    }

    // Getters returning string_view (zero-copy)
    std::string_view get_client_order_id() const { return client_order_id; }
    std::string_view get_venue_order_id() const { return venue_order_id; }
    std::string_view get_symbol() const { return symbol; }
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
