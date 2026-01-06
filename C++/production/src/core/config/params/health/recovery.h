#pragma once

#include <cstddef>
#include <cstdint>

namespace params {

// =============================================================================
// HEALTH - Recovery
// =============================================================================

namespace health {
    // Recovery
    constexpr int    MAX_ORPHAN_ORDERS       = 256;
    constexpr int    RECOVERY_MAX_VENUES     = 16;
    constexpr int    RECOVERY_REST_TIMEOUT_MS= 5000;   // REST API timeout for fetching orders
    constexpr uint64_t RECOVERY_MAX_ORPHAN_AGE_DEFAULT_NS = 0;  // 0 = no age filter
    constexpr double RECOVERY_MIN_ORPHAN_VALUE_DEFAULT_USD = 0.0; // 0 = report all
    constexpr size_t RECOVERY_VENUE_NAME_SIZE = 32;
    constexpr size_t RECOVERY_ERROR_SIZE     = 128;

    // Startup/Reconciliation
    constexpr int    MAX_VENUE_BALANCES      = 256;     // Max balances per fetch
    constexpr int    MAX_VENUE_ORDERS        = 256;     // Max orders per fetch
}

} // namespace params
