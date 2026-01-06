#pragma once

#include <cstddef>

namespace params {

// =============================================================================
// HEALTH - Memory thresholds
// =============================================================================

namespace health {
    // Memory Usage Thresholds
    constexpr double MEMORY_WARNING_PCT      = 80.0;    // Memory usage warning threshold (%)
    constexpr size_t MEMORY_MAX_BYTES_DEFAULT = 0;      // 0 = disable max RSS check
    constexpr size_t MEMORY_CRITICAL_BYTES_DEFAULT = 0; // 0 = disable critical RSS check
}

} // namespace params
