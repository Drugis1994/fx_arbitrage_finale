#pragma once
// AdapterTraits - CRTP trait template for exchange adapters
// Extracted from base_adapter.h for better organization

#include "config/params.h"

namespace adapter {

// =============================================================================
// Adapter Traits - Specialized by each exchange
// =============================================================================
template<typename Derived>
struct AdapterTraits {
    // Must be specialized with:
    // static constexpr const char* name;
    // static constexpr const char* venue_key;
    // static constexpr const char* default_rest_url;
    // static constexpr const char* default_ws_url;
    // static constexpr int default_rate_limit;   // requests per second
    // static constexpr int default_rate_burst;   // burst capacity
};

} // namespace adapter
