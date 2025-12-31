#pragma once

// =============================================================================
// UNIVERSAL CONSTANTS - Single authoritative definitions
// =============================================================================

#ifdef __cplusplus
#include <cstdint>
#else
#include <stdint.h>
#endif

#ifdef __cplusplus
extern "C" {
#endif

// -----------------------------------------------------------------------------
// BASIS POINTS SCALE
// -----------------------------------------------------------------------------
// Used everywhere for fee/edge/slip calculations
// Convert rate to bps: rate * BPS_SCALE
// Convert bps to rate: bps / BPS_SCALE

#ifdef __cplusplus
static constexpr double BPS_SCALE = 10000.0;
#else
#define BPS_SCALE 10000.0
#endif

// -----------------------------------------------------------------------------
// INVALID COST SENTINEL
// -----------------------------------------------------------------------------
// Use NaN instead of magic numbers like 9999.0
// NaN propagates through calculations and catches errors early

#include <math.h>

// Use negative sentinel instead of NAN for -ffast-math compatibility
// NAN is broken with -ffast-math (isnan() always returns false)
#ifdef __cplusplus
static constexpr double INVALID_COST = -1e308;  // Large negative = always invalid for costs
#else
#define INVALID_COST (-1e308)
#endif

// Check if cost is valid: cost >= 0.0 (negative = invalid, including INVALID_COST)
#define IS_VALID_COST(x) ((x) >= 0.0)

// -----------------------------------------------------------------------------
// BUFFER SIZES
// -----------------------------------------------------------------------------
// Standard buffer sizes used throughout the codebase

#define SYMBOL_MAX_LEN      32
#define ORDER_ID_MAX_LEN    64
#define BUFFER_SMALL        64
#define BUFFER_MEDIUM       256
#define BUFFER_LARGE        512

// -----------------------------------------------------------------------------
// TIME CONVERSIONS
// -----------------------------------------------------------------------------

#ifdef __cplusplus
static constexpr uint64_t NS_PER_MS  = 1000000ULL;
static constexpr uint64_t NS_PER_SEC = 1000000000ULL;
static constexpr uint64_t MS_PER_SEC = 1000ULL;
#else
#define NS_PER_MS  1000000ULL
#define NS_PER_SEC 1000000000ULL
#define MS_PER_SEC 1000ULL
#endif

#ifdef __cplusplus
}
#endif
