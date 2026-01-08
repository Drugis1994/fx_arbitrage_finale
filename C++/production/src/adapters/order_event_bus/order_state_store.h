#pragma once
/**
 * order_state_store.h - Per-venue order lifecycle tracking
 *
 * Tracks each order from submission to completion.
 * Updated by drain callback when OrderEvents arrive.
 *
 * Lock-free design: each venue has isolated storage.
 */

#include "order_event_types.h"
#include "infra/tsc_timer.h"
#include "utils/ticks.h"
#include "core/config/params.h"
#include <array>
#include <cstring>

namespace order_bus {

// =============================================================================
// Fast Order ID Key - Pack 24-char client_order_id into 3x uint64_t
// =============================================================================
struct OrderIdKey {
    uint64_t k[3]{0, 0, 0};

    OrderIdKey() = default;

    explicit OrderIdKey(const char* id) {
        // Pack up to 24 chars into 3x uint64_t
        for (int i = 0; i < 8 && id[i]; ++i)
            k[0] |= static_cast<uint64_t>(static_cast<unsigned char>(id[i])) << (i * 8);
        for (int i = 0; i < 8 && id[8 + i]; ++i)
            k[1] |= static_cast<uint64_t>(static_cast<unsigned char>(id[8 + i])) << (i * 8);
        for (int i = 0; i < 8 && id[16 + i]; ++i)
            k[2] |= static_cast<uint64_t>(static_cast<unsigned char>(id[16 + i])) << (i * 8);
    }

    bool operator==(const OrderIdKey& o) const {
        return k[0] == o.k[0] && k[1] == o.k[1] && k[2] == o.k[2];
    }
};

// =============================================================================
// Order Status (lifecycle states)
// =============================================================================
enum class OrderStatus : uint8_t {
    EMPTY = 0,      // Slot available
    PENDING,        // Submitted, awaiting ack
    ACKED,          // Acknowledged by exchange
    PARTIAL,        // Partially filled
    FILLED,         // Fully filled (terminal)
    REJECTED,       // Rejected by exchange (terminal)
    CANCELED,       // Canceled (terminal)
    EXPIRED,        // Expired (terminal)
    TIMEOUT         // Local timeout (terminal)
};

inline bool is_terminal(OrderStatus s) {
    return s >= OrderStatus::FILLED;
}

// =============================================================================
// Order State (per order)
// =============================================================================
struct alignas(params::tuning::CACHE_LINE) OrderState {
    // Identifiers
    OrderIdKey client_id_key{};   // Packed key for O(1) comparison
    char client_order_id[params::buffers::PACKED_ORDER_ID_SIZE]{};
    char venue_order_id[params::buffers::PACKED_ORDER_ID_SIZE]{};
    char symbol[params::buffers::COMPACT_SYMBOL_SIZE]{};
    int32_t venue_id{-1};
    int8_t side{0};              // 1=buy, -1=sell
    OrderStatus status{OrderStatus::EMPTY};
    int16_t error_code{0};

    // Quantities
    double original_qty{0.0};
    double filled_qty{0.0};
    double remaining_qty{0.0};
    double avg_price{0.0};
    double commission{0.0};

    // Timestamps (cycles)
    int64_t submit_time_cycles{0};
    int64_t ack_time_cycles{0};
    int64_t last_fill_time_cycles{0};
    int64_t complete_time_cycles{0};

    // Methods
    bool is_active() const { return status != OrderStatus::EMPTY && !is_terminal(status); }
    bool is_complete() const { return is_terminal(status); }
    double fill_ratio() const { return original_qty > 0 ? filled_qty / original_qty : 0.0; }
};

static_assert(sizeof(OrderState) <= 256, "OrderState should fit in 256 bytes (4 cache lines)");

// =============================================================================
// Per-Venue Order Store
// =============================================================================
constexpr size_t MAX_ORDERS_PER_VENUE = params::buffers::MAX_ORDERS_PER_VENUE;

struct VenueOrderStore {
    std::array<OrderState, MAX_ORDERS_PER_VENUE> orders{};
    size_t active_count{0};

    // Find by client_order_id - O(n) scan but O(1) per comparison using packed key
    OrderState* find(const char* client_id) {
        const OrderIdKey key(client_id);
        for (auto& o : orders) {
            if (o.status != OrderStatus::EMPTY && o.client_id_key == key) {
                return &o;
            }
        }
        return nullptr;
    }

    // Find empty slot
    OrderState* allocate() {
        for (auto& o : orders) {
            if (o.status == OrderStatus::EMPTY) {
                return &o;
            }
        }
        return nullptr;  // Full
    }

    // Reclaim terminal orders (call periodically)
    size_t gc() {
        size_t reclaimed = 0;
        for (auto& o : orders) {
            if (o.is_complete()) {
                o = OrderState{};  // Reset to empty
                ++reclaimed;
            }
        }
        active_count -= reclaimed;
        return reclaimed;
    }
};

// =============================================================================
// Global Order State Store
// =============================================================================
class OrderStateStore {
public:
    // Create a new order (called when submitting)
    OrderState* create_order(int32_t venue_id, const char* client_id,
                             const char* symbol, int8_t side, double qty) {
        if (venue_id < 0 || venue_id >= VENUE_COUNT) return nullptr;

        auto* state = stores_[venue_id].allocate();
        if (!state) return nullptr;  // Venue full

        state->client_id_key = OrderIdKey(client_id);
        copy_str(client_id, state->client_order_id, sizeof(state->client_order_id));
        copy_str(symbol, state->symbol, sizeof(state->symbol));
        state->venue_id = venue_id;
        state->side = side;
        state->original_qty = qty;
        state->remaining_qty = qty;
        state->status = OrderStatus::PENDING;
        state->submit_time_cycles = tsc_cycles();
        stores_[venue_id].active_count++;

        return state;
    }

    // Find order by client_id
    OrderState* find(int32_t venue_id, const char* client_id) {
        if (venue_id < 0 || venue_id >= VENUE_COUNT) return nullptr;
        return stores_[venue_id].find(client_id);
    }

    // Update from OrderEvent (called in drain callback)
    void apply_event(const OrderEvent& ev) {
        if (ev.venue_id < 0 || ev.venue_id >= VENUE_COUNT) return;

        // Find or create order
        OrderState* state = stores_[ev.venue_id].find(ev.client_order_id);
        if (!state) {
            // Order not found - might be from before restart, create it
            state = stores_[ev.venue_id].allocate();
            if (!state) return;  // No space
            state->client_id_key = OrderIdKey(ev.client_order_id);
            copy_str(ev.client_order_id, state->client_order_id, sizeof(state->client_order_id));
            copy_str(ev.symbol, state->symbol, sizeof(state->symbol));
            state->venue_id = ev.venue_id;
            state->side = ev.side;
            state->status = OrderStatus::PENDING;
            stores_[ev.venue_id].active_count++;
        }

        // Apply event
        int64_t now = (ev.ts_local_cycles > 0) ? ev.ts_local_cycles : static_cast<int64_t>(ticks_now_cycles());

        switch (ev.type) {
            case EventType::ACKED:
                if (state->status == OrderStatus::PENDING) {
                    state->status = OrderStatus::ACKED;
                    state->ack_time_cycles = now;
                    copy_str(ev.venue_order_id, state->venue_order_id, sizeof(state->venue_order_id));
                }
                break;

            case EventType::PARTIAL:
                state->status = OrderStatus::PARTIAL;
                state->filled_qty = ev.filled_qty;
                state->remaining_qty = ev.remaining_qty > 0 ? ev.remaining_qty : (state->original_qty - ev.filled_qty);
                state->avg_price = ev.avg_price;
                state->commission += ev.commission;
                state->last_fill_time_cycles = now;
                break;

            case EventType::FILLED:
                state->status = OrderStatus::FILLED;
                state->filled_qty = ev.filled_qty;
                state->remaining_qty = 0.0;
                state->avg_price = ev.avg_price;
                state->commission += ev.commission;
                state->last_fill_time_cycles = now;
                state->complete_time_cycles = now;
                stores_[ev.venue_id].active_count--;
                break;

            case EventType::PARTIAL_CANCELED:
                // Bybit-specific: partially filled then canceled
                state->status = OrderStatus::CANCELED;
                state->filled_qty = ev.filled_qty;
                state->remaining_qty = 0.0;
                state->avg_price = ev.avg_price;
                state->commission += ev.commission;
                state->complete_time_cycles = now;
                stores_[ev.venue_id].active_count--;
                break;

            case EventType::REJECTED:
                state->status = OrderStatus::REJECTED;
                state->error_code = ev.error_code;
                state->complete_time_cycles = now;
                stores_[ev.venue_id].active_count--;
                break;

            case EventType::CANCELED:
                state->status = OrderStatus::CANCELED;
                state->complete_time_cycles = now;
                stores_[ev.venue_id].active_count--;
                break;

            case EventType::EXPIRED:
                state->status = OrderStatus::EXPIRED;
                state->complete_time_cycles = now;
                stores_[ev.venue_id].active_count--;
                break;

            case EventType::TIMEOUT:
                state->status = OrderStatus::TIMEOUT;
                state->complete_time_cycles = now;
                stores_[ev.venue_id].active_count--;
                break;

            case EventType::EXPIRED_STP:
                // Self-trade prevention triggered (Binance)
                state->status = OrderStatus::EXPIRED;
                state->error_code = -2;  // STP indicator
                state->complete_time_cycles = now;
                stores_[ev.venue_id].active_count--;
                break;

            case EventType::AMENDED:
                // Order modified - update quantities but stay active
                if (ev.remaining_qty > 0) {
                    state->remaining_qty = ev.remaining_qty;
                    state->original_qty = ev.filled_qty + ev.remaining_qty;
                }
                break;

            case EventType::PENDING:
            case EventType::DISCONNECT:
            case EventType::RECONNECT:
            default:
                break;
        }
    }

    // Statistics
    size_t active_count(int32_t venue_id) const {
        if (venue_id < 0 || venue_id >= VENUE_COUNT) return 0;
        return stores_[venue_id].active_count;
    }

    size_t total_active() const {
        size_t sum = 0;
        for (int v = 0; v < VENUE_COUNT; ++v) sum += stores_[v].active_count;
        return sum;
    }

    // Garbage collect completed orders
    size_t gc(int32_t venue_id) {
        if (venue_id < 0 || venue_id >= VENUE_COUNT) return 0;
        return stores_[venue_id].gc();
    }

    size_t gc_all() {
        size_t sum = 0;
        for (int v = 0; v < VENUE_COUNT; ++v) sum += stores_[v].gc();
        return sum;
    }

private:
    VenueOrderStore stores_[VENUE_COUNT];
};

// =============================================================================
// Global instance
// =============================================================================
inline OrderStateStore& get_order_store() {
    static OrderStateStore instance;
    return instance;
}

}  // namespace order_bus
