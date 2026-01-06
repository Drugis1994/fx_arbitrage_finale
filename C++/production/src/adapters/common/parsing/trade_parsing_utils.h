#pragma once
// =============================================================================
// Trade Parsing Utilities
// =============================================================================
// Consolidates trade-related parsing patterns across all WebSocket handlers.
//
// Zero runtime overhead - all functions are inline.

#include <string_view>
#include <cstring>

namespace adapter {
namespace trade_parse {

// -----------------------------------------------------------------------------
// Trade side parsing
// -----------------------------------------------------------------------------

/**
 * Parse trade side string to is_buy boolean.
 * Handles all venue-specific formats:
 *   - "buy", "BUY", "Buy" -> true
 *   - "sell", "SELL", "Sell" -> false
 *   - "b" (kraken) -> true
 *   - "s" (kraken) -> false
 */
[[nodiscard]] inline bool parse_side(std::string_view side) noexcept {
    if (side.empty()) return false;

    // Single char (kraken format)
    if (side.size() == 1) {
        return side[0] == 'b' || side[0] == 'B';
    }

    // Check first char for common patterns
    char c = side[0];
    return c == 'b' || c == 'B';
}

/**
 * Parse trade side to int (1 = buy, -1 = sell, 0 = unknown).
 * Matches venue_trade_t.is_buy format.
 */
[[nodiscard]] inline int parse_side_int(std::string_view side) noexcept {
    if (side.empty()) return 0;

    char c = side[0];
    if (c == 'b' || c == 'B') return 1;
    if (c == 's' || c == 'S') return -1;
    return 0;
}

// -----------------------------------------------------------------------------
// Venue-specific side values (for documentation/type safety)
// -----------------------------------------------------------------------------

namespace side {
    // Common values
    constexpr std::string_view BUY_LOWER = "buy";
    constexpr std::string_view SELL_LOWER = "sell";
    constexpr std::string_view BUY_UPPER = "BUY";
    constexpr std::string_view SELL_UPPER = "SELL";
    constexpr std::string_view BUY_TITLE = "Buy";
    constexpr std::string_view SELL_TITLE = "Sell";

    // Kraken format
    constexpr std::string_view BUY_KRAKEN = "b";
    constexpr std::string_view SELL_KRAKEN = "s";
}

} // namespace trade_parse
} // namespace adapter
