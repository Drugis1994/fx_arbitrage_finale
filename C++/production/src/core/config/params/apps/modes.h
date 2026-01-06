#pragma once

#include <cstddef>

namespace params {

// =============================================================================
// BOOTSTRAP - Oppstart og validering
// =============================================================================

namespace bootstrap {
    // Credential validation
    constexpr int CREDENTIAL_MAX_RETRIES        = 3;      // Max auth retries per venue
    constexpr int CREDENTIAL_RETRY_DELAY_MS     = 1000;   // Initial retry delay
    constexpr int CREDENTIAL_BACKOFF_MULTIPLIER = 2;      // Exponential backoff multiplier
}

// =============================================================================
// APPS - Modes and gating
// =============================================================================

namespace apps {
    // WebSocket reconnection
    constexpr int    RECONNECT_DELAY_MS      = 1000;   // Default reconnect delay
    constexpr int    RECONNECT_MAX_ATTEMPTS  = 0;      // 0 = infinite reconnects

    // Event loop draining
    constexpr size_t ORDER_EVENT_DRAIN_LIMIT = params::buffers::ORDER_EVENT_DRAIN_BATCH;     // Max order events per drain call

    // Pair arb gating
    constexpr int    PAIR_ARB_MIN_VENUES     = 2;      // Minimum venues needed for pair arb
    constexpr int    PAIR_ARB_USE_MARKET_EXIT = 1;     // Use market exit orders when true
}

} // namespace params
