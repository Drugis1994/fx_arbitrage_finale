#pragma once
// =============================================================================
// Tick Sizes - Fail-Closed Instrument Configuration
// =============================================================================
//
// CRITICAL DESIGN: Fail-closed policy
//   - Unknown symbols return supported=false
//   - This PREVENTS trading on misconfigured instruments
//   - NO "safe fallback" - that's dangerous, not safe
//   - TickTable MUST be initialized at startup via tick_init::init()
//
// Usage:
//   tick::TickInfo info = tick::get_info(1, "BTCUSDT");  // 1 = Binance
//   if (!info.supported) {
//       // DO NOT TRADE - unknown instrument
//       return;
//   }
//

#include <cstdint>
#include <string_view>
#include "ticks/tick_table.h"

namespace tick {

// =============================================================================
// TICK INFO STRUCTURE
// =============================================================================

struct TickInfo {
    double tick_size;    // Minimum price increment (e.g., 0.01 for BTCUSDT)
    double tick_recip;   // 1/tick_size for fast conversion (e.g., 100.0)
    double lot_size;     // Minimum quantity increment (e.g., 0.00001)
    double lot_recip;    // 1/lot_size for fast conversion
    bool supported;      // false = FAIL-CLOSED, do not trade
};

// =============================================================================
// QUANTITY ROUNDING
// =============================================================================

// Round quantity down to lot size (you can only trade whole lots)
inline double round_qty_down(double qty, double lot_recip) noexcept {
    return static_cast<double>(static_cast<int64_t>(qty * lot_recip)) / lot_recip;
}

// Round quantity to nearest lot
inline double round_qty(double qty, double lot_recip) noexcept {
    return static_cast<double>(static_cast<int64_t>(qty * lot_recip + 0.5)) / lot_recip;
}

// =============================================================================
// VENUE-AWARE LOOKUP (O(1) via TickTable)
// =============================================================================
// FAIL-CLOSED: Returns supported=false if symbol not found or TickTable not initialized

inline TickInfo get_info(uint8_t venue_id, const char* symbol) noexcept {
    auto entry = tick_table::get_info(venue_id, symbol);
    if (entry.supported) {
        return TickInfo{
            entry.tick_size,
            entry.tick_recip,
            entry.lot_size,
            entry.lot_recip,
            true
        };
    }
    // FAIL-CLOSED: Unknown symbol or TickTable not initialized
    return TickInfo{0.0, 0.0, 0.0, 0.0, false};
}

inline TickInfo get_info(uint8_t venue_id, std::string_view symbol) noexcept {
    auto entry = tick_table::get_info(venue_id, symbol);
    if (entry.supported) {
        return TickInfo{
            entry.tick_size,
            entry.tick_recip,
            entry.lot_size,
            entry.lot_recip,
            true
        };
    }
    // FAIL-CLOSED: Unknown symbol or TickTable not initialized
    return TickInfo{0.0, 0.0, 0.0, 0.0, false};
}

inline bool is_supported(uint8_t venue_id, const char* symbol) noexcept {
    return get_info(venue_id, symbol).supported;
}

// =============================================================================
// PRICE ROUNDING (side-correct)
// =============================================================================

// Round bid DOWN to tick (conservative for buying)
inline double round_bid(double price, double tick_recip) noexcept {
    return static_cast<double>(static_cast<int64_t>(price * tick_recip)) / tick_recip;
}

// Round ask UP to tick (conservative for selling)
inline double round_ask(double price, double tick_recip) noexcept {
    return static_cast<double>(static_cast<int64_t>(price * tick_recip + 0.999999999)) / tick_recip;
}

}  // namespace tick
