#pragma once

#include <cstdint>

#include "../core/buffers.h"

namespace params {

// =============================================================================
// EXECUTION - Sync
// =============================================================================

namespace execution {
    constexpr int     TRIANGLE_MAX_CONCURRENT    = buffers::BURST_MAX_ACTIVE_LIMIT;
    constexpr int     TRI_UNWIND_MAX_RETRIES     = 3;
    constexpr uint64_t TRI_UNWIND_RETRY_DELAY_NS = 100'000'000ULL; // 100ms
}

} // namespace params
