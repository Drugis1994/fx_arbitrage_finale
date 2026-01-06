#pragma once

#include <cstdint>

namespace params {

// =============================================================================
// CONFIG - Konfigurasjonsstandarder
// =============================================================================

namespace config {
    constexpr int API_KEY_PREVIEW_LEN     = 4;  // Antall tegn som vises i nøkkellogg
    constexpr int DEFAULT_VENUE_ID_START  = 1;  // Auto-ID startverdi for venues
}

// =============================================================================
// INFRA - Infrastructure utilities (CPU/NUMA/IDs)
// =============================================================================

namespace infra {
    // CPU role identifiers
    constexpr int    THREAD_ROLE_INGESTION         = 0;
    constexpr int    THREAD_ROLE_ENGINE            = 1;
    constexpr int    THREAD_ROLE_EXECUTION         = 2;
    constexpr int    THREAD_ROLE_AUX_BASE          = 3;

    // Preferred P-core indices per role (Apple Silicon layout)
    constexpr int    ROLE_INGESTION_PCORE_INDEX    = 1;
    constexpr int    ROLE_ENGINE_PCORE_INDEX       = 2;
    constexpr int    ROLE_EXECUTION_PCORE_INDEX    = 3;
    constexpr int    ROLE_PCORE_FALLBACK_INDEX     = 0; // Fallback if preferred index unavailable
    constexpr int    AUX_PCORE_FALLBACK_START_INDEX = 4; // P-core start index for aux threads

    // NUMA heuristics
    constexpr int    NUMA_MIN_NODES                = 2; // Minimum nodes to treat as NUMA

    // Instrument registry
    constexpr int32_t INSTRUMENT_ID_INVALID        = -1; // Invalid instrument ID sentinel
}

} // namespace params
