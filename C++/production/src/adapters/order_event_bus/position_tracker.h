#pragma once
/**
 * position_tracker.h - Net position tracking per symbol per venue
 *
 * Tracks:
 * - Net position (long/short)
 * - Average entry price
 * - Realized P&L
 * - Total commission paid
 *
 * Updated by drain callback when fill events arrive.
 */

#include "order_event_types.h"
#include "core/config/params.h"
#include "utils/ticks.h"
#include <array>
#include <cstring>
#include <cmath>

namespace order_bus {

// =============================================================================
// Fast Symbol Key - Pack 16-char symbol into 2x uint64_t for O(1) comparison
// =============================================================================
struct SymbolKey {
    uint64_t k[2]{0, 0};

    SymbolKey() = default;

    explicit SymbolKey(const char* symbol) {
        // Pack up to 16 chars into 2x uint64_t
        for (int i = 0; i < 8 && symbol[i]; ++i)
            k[0] |= static_cast<uint64_t>(static_cast<unsigned char>(symbol[i])) << (i * 8);
        for (int i = 0; i < 8 && symbol[8 + i]; ++i)
            k[1] |= static_cast<uint64_t>(static_cast<unsigned char>(symbol[8 + i])) << (i * 8);
    }

    bool operator==(const SymbolKey& o) const { return k[0] == o.k[0] && k[1] == o.k[1]; }
};

// =============================================================================
// Configuration
// =============================================================================
constexpr size_t MAX_SYMBOLS = params::buffers::MAX_SYMBOLS_PER_VENUE;

// =============================================================================
// Position State (per symbol per venue)
// =============================================================================
struct Position {
    SymbolKey symbol_key{};       // Packed key for O(1) comparison
    char symbol[params::buffers::ORDER_EVENT_SYMBOL_SIZE]{}; // Match OrderEvent.symbol size
    double qty{0.0};              // Positive = long, negative = short
    double avg_entry{0.0};        // Weighted average entry price
    double realized_pnl{0.0};     // Closed P&L
    double unrealized_pnl{0.0};   // Open P&L (needs mark price update)
    double total_commission{0.0};
    double total_volume{0.0};     // Cumulative traded volume
    int64_t last_update_cycles{0};    // cycles
    uint32_t fill_count{0};

    bool is_flat() const { return std::abs(qty) < params::tuning::FLOAT_COMPARE_EPSILON; }
    bool is_long() const { return qty > params::tuning::FLOAT_COMPARE_EPSILON; }
    bool is_short() const { return qty < -params::tuning::FLOAT_COMPARE_EPSILON; }
};

// =============================================================================
// Per-Venue Position Store
// =============================================================================
struct VenuePositions {
    std::array<Position, MAX_SYMBOLS> positions{};
    size_t used{0};

    // Find by symbol - O(n) scan but O(1) per comparison using packed key
    Position* find(const char* symbol) {
        const SymbolKey key(symbol);
        for (size_t i = 0; i < used; ++i) {
            if (positions[i].symbol_key == key) {
                return &positions[i];
            }
        }
        return nullptr;
    }

    // Find or create
    Position* get_or_create(const char* symbol) {
        if (auto* p = find(symbol)) return p;
        if (used >= MAX_SYMBOLS) return nullptr;  // Full

        auto* p = &positions[used++];
        p->symbol_key = SymbolKey(symbol);
        copy_str(symbol, p->symbol, sizeof(p->symbol));
        return p;
    }
};

// =============================================================================
// Position Tracker
// =============================================================================
class PositionTracker {
public:
    /**
     * Apply a fill event.
     * side: 1=buy, -1=sell
     * qty: always positive
     * price: fill price
     */
    void apply_fill(int32_t venue_id, const char* symbol, int8_t side,
                    double qty, double price, double commission = 0.0) {
        if (venue_id < 0 || venue_id >= VENUE_COUNT) return;
        if (qty <= 0 || price <= 0) return;

        Position* pos = venues_[venue_id].get_or_create(symbol);
        if (!pos) return;

        // Signed quantity: positive for buy, negative for sell
        double signed_qty = (side > 0) ? qty : -qty;
        double old_qty = pos->qty;
        double new_qty = old_qty + signed_qty;

        // Calculate P&L when reducing/closing position
        if ((old_qty > 0 && signed_qty < 0) || (old_qty < 0 && signed_qty > 0)) {
            // Reducing position - realize P&L
            double reduce_qty = std::min(std::abs(signed_qty), std::abs(old_qty));
            double pnl = (price - pos->avg_entry) * reduce_qty;
            if (old_qty < 0) pnl = -pnl;  // Short position: profit when price drops
            pos->realized_pnl += pnl;
        }

        // Update average entry for new/increased position
        if (std::abs(new_qty) > std::abs(old_qty)) {
            // Increasing position - recalculate average
            double added_qty = std::abs(signed_qty);
            if (std::abs(old_qty) < params::tuning::FLOAT_COMPARE_EPSILON) {
                // New position
                pos->avg_entry = price;
            } else if ((old_qty > 0 && signed_qty > 0) || (old_qty < 0 && signed_qty < 0)) {
                // Adding to existing position
                pos->avg_entry = (pos->avg_entry * std::abs(old_qty) + price * added_qty) /
                                 (std::abs(old_qty) + added_qty);
            }
        }

        // Reset avg_entry if position closed and reopened
        if ((old_qty > 0 && new_qty < 0) || (old_qty < 0 && new_qty > 0)) {
            // Flipped sides
            pos->avg_entry = price;
        }

        if (std::abs(new_qty) < params::tuning::FLOAT_COMPARE_EPSILON) {
            // Position closed
            pos->avg_entry = 0.0;
            new_qty = 0.0;
        }

        pos->qty = new_qty;
        pos->total_commission += commission;
        pos->total_volume += qty * price;
        pos->fill_count++;
        pos->last_update_cycles = ticks_now_cycles();
    }

    /**
     * Apply from OrderEvent (convenience method for drain callback)
     */
    void apply_event(const OrderEvent& ev) {
        // Only process fill events
        if (ev.type != EventType::FILLED &&
            ev.type != EventType::PARTIAL &&
            ev.type != EventType::PARTIAL_CANCELED) return;

        if (ev.last_fill_qty <= 0) return;

        apply_fill(ev.venue_id, ev.symbol, ev.side,
                   ev.last_fill_qty, ev.last_fill_price, ev.commission);
    }

    /**
     * Update unrealized P&L with current mark price
     */
    void mark_to_market(int32_t venue_id, const char* symbol, double mark_price) {
        if (venue_id < 0 || venue_id >= VENUE_COUNT) return;

        Position* pos = venues_[venue_id].find(symbol);
        if (!pos || pos->is_flat()) return;

        if (pos->is_long()) {
            pos->unrealized_pnl = (mark_price - pos->avg_entry) * pos->qty;
        } else {
            pos->unrealized_pnl = (pos->avg_entry - mark_price) * std::abs(pos->qty);
        }
    }

    // Getters
    const Position* get(int32_t venue_id, const char* symbol) const {
        if (venue_id < 0 || venue_id >= VENUE_COUNT) return nullptr;
        return const_cast<VenuePositions&>(venues_[venue_id]).find(symbol);
    }

    double net_qty(int32_t venue_id, const char* symbol) const {
        auto* p = get(venue_id, symbol);
        return p ? p->qty : 0.0;
    }

    double total_realized_pnl(int32_t venue_id) const {
        if (venue_id < 0 || venue_id >= VENUE_COUNT) return 0.0;
        double sum = 0.0;
        for (size_t i = 0; i < venues_[venue_id].used; ++i) {
            sum += venues_[venue_id].positions[i].realized_pnl;
        }
        return sum;
    }

    double total_realized_pnl_all() const {
        double sum = 0.0;
        for (int v = 0; v < VENUE_COUNT; ++v) {
            sum += total_realized_pnl(v);
        }
        return sum;
    }

    double total_commission(int32_t venue_id) const {
        if (venue_id < 0 || venue_id >= VENUE_COUNT) return 0.0;
        double sum = 0.0;
        for (size_t i = 0; i < venues_[venue_id].used; ++i) {
            sum += venues_[venue_id].positions[i].total_commission;
        }
        return sum;
    }

    // Reset all positions (for testing/restart)
    void reset() {
        for (int v = 0; v < VENUE_COUNT; ++v) {
            venues_[v] = VenuePositions{};
        }
    }

private:
    VenuePositions venues_[VENUE_COUNT];
};

// =============================================================================
// Global instance
// =============================================================================
inline PositionTracker& get_position_tracker() {
    static PositionTracker instance;
    return instance;
}

}  // namespace order_bus
