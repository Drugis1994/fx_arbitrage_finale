#pragma once
// ============================================================================
// Prebuilt Order Interface - Common base for all venue implementations
// ============================================================================
// Each venue has different API formats, so implementations are venue-specific.
// This header provides the common interface and shared utilities.
//
// Venue implementations:
// - adapters/binance/prebuilt_order.h    (symbol=X&side=Y&type=MARKET...)
// - adapters/bybit/bybit_prebuilt.h      (api_key=X&symbol=Y&side=Z...)
// - adapters/okx/okx_prebuilt.h          (JSON POST body)

#include "utilities/fast_u64.h"
#include "core/config/params.h"
#include <cstdint>
#include <string_view>

namespace adapter {

// =============================================================================
// Prebuilt Order Status - tracks lifecycle
// =============================================================================
enum class PrebuiltStatus : uint8_t {
    UNINITIALIZED = 0,
    INITIALIZED,      // Template built, ready for use
    STALE,           // Exchange info changed, needs rebuild
    ERROR            // Initialization failed
};

// =============================================================================
// Common order metadata (shared by all venues)
// =============================================================================
struct OrderMetadata {
    char symbol[params::buffers::VENUE_SYMBOL_BUFFER_SIZE];          // Venue symbol (e.g., "BTCUSDT")
    char canonical[params::buffers::VENUE_SYMBOL_BUFFER_SIZE];       // Canonical symbol (e.g., "BTC/USDT")
    char side[params::buffers::VENUE_SIDE_BUFFER_SIZE];              // "BUY" or "SELL"
    int qty_precision;        // Decimal places for quantity
    int price_precision;      // Decimal places for price
    double step_size;         // LOT_SIZE step for rounding
    double min_qty;           // Minimum order quantity
    double min_notional;      // MIN_NOTIONAL for validation
    PrebuiltStatus status;
};

// =============================================================================
// Helper: Round quantity to step size
// =============================================================================
[[gnu::always_inline]]
inline double round_to_step(double qty, double step) noexcept {
    if (step <= 0.0) return qty;
    return static_cast<double>(static_cast<int64_t>(qty / step)) * step;
}

// =============================================================================
// Helper: Validate order quantity
// =============================================================================
[[gnu::always_inline]]
inline bool validate_qty(double qty, double min_qty, double price, double min_notional) noexcept {
    if (qty < min_qty) return false;
    if (min_notional > 0.0 && price > 0.0 && qty * price < min_notional) return false;
    return true;
}

} // namespace adapter
