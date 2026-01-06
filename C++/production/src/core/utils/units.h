#pragma once

// =============================================================================
// UNIVERSAL CONSTANTS - Single authoritative definitions
// =============================================================================

#ifdef __cplusplus
#include <cstdint>
#include <cstddef>
#else
#include <stdint.h>
#include <stddef.h>
#endif

// -----------------------------------------------------------------------------
// BASIS POINTS SCALE
// -----------------------------------------------------------------------------
// Used everywhere for fee/edge/slip calculations
// Convert rate to bps: rate * BPS_SCALE
// Convert bps to rate: bps / BPS_SCALE
// NOTE: C++ should use params::tuning::BPS_SCALE directly

#include "config/params.h"
static constexpr double BPS_SCALE = params::tuning::BPS_SCALE;

// -----------------------------------------------------------------------------
// INVALID COST SENTINEL
// -----------------------------------------------------------------------------
// Use NaN instead of magic numbers like 9999.0
// NaN propagates through calculations and catches errors early

#include <math.h>

// Use negative sentinel instead of NAN for -ffast-math compatibility
// NAN is broken with -ffast-math (isnan() always returns false)
static constexpr double INVALID_COST = params::tuning::INVALID_COST;  // Large negative = always invalid for costs

// Check if cost is valid: cost >= 0.0 (negative = invalid, including INVALID_COST)
#define IS_VALID_COST(x) ((x) >= 0.0)

// -----------------------------------------------------------------------------
// BUFFER SIZES
// -----------------------------------------------------------------------------
// Standard buffer sizes used throughout the codebase
// NOTE: Sourced from params::buffers for centralized control

static constexpr size_t SYMBOL_MAX_LEN   = params::buffers::PAIR_STR_SIZE;
static constexpr size_t ORDER_ID_MAX_LEN = params::buffers::ORDER_ID_MAX_LENGTH;
static constexpr size_t BUFFER_SMALL     = params::buffers::FORMAT_BUFFER_SIZE;
static constexpr size_t BUFFER_MEDIUM    = params::buffers::TEMP_FORMAT_BUFFER_LARGE;
static constexpr size_t BUFFER_LARGE     = params::buffers::TEMP_FORMAT_BUFFER_XLARGE;

// -----------------------------------------------------------------------------
// TIME CONVERSIONS
// -----------------------------------------------------------------------------
// Sourced from params::timing for centralized control

static constexpr uint64_t NS_PER_MS  = params::timing::NS_PER_MS;
static constexpr uint64_t NS_PER_SEC = params::timing::NS_PER_SEC;
static constexpr uint64_t MS_PER_SEC = params::timing::MS_PER_SEC;
