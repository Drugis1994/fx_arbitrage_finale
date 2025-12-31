#pragma once
/**
 * triangle_strategy.h - Triangle Arbitrage Strategy
 *
 * 3-leg intra-venue triangular arbitrage.
 * Pattern: Start → Mid → End → Start (e.g., USD → BTC → ETH → USD)
 *
 * Architecture:
 *   engine_t provides: price matrix, venue_ids, cells (shared data source)
 *   TriangleArbData provides: routes, fees, result buffer (strategy-specific)
 *
 * Implementation is in triangle_eval.cpp
 */

#include <vector>
#include "config/params.h"
#include "strategies/triangle_arb/triangle_data.h"

// Forward declare engine_t to avoid circular dependency
struct engine_t;

namespace strategies::triangle {

// =============================================================================
// STRATEGY CONSTANTS
// =============================================================================

constexpr int LEG_COUNT = 3;
constexpr int STRATEGY_ID = 1;
constexpr const char* STRATEGY_NAME = "triangle_arb";
constexpr int SIMD_BATCH_SIZE = params::tuning::SIMD_BATCH_SIZE;

// =============================================================================
// STRATEGY INTERFACE (NEW - Separated data)
// =============================================================================

/**
 * Evaluate all triangle routes.
 * Reads prices from engine, writes results to tri->result_rb.
 *
 * Performance: ~27-40ns per tick (SIMD batch processing)
 * Must be called with seqlock held for reading.
 *
 * @param e   Price source (engine provides matrix, venue_ids, cells)
 * @param tri Strategy data (routes, fees, result buffer)
 */
void eval_all(const engine_t* __restrict e, TriangleArbData* __restrict tri);

/**
 * Evaluate only routes affected by specific pairs.
 * More efficient when few pairs changed.
 */
void eval_affected(const engine_t* __restrict e, TriangleArbData* __restrict tri,
                   const std::vector<int>& affected_pairs);

}  // namespace strategies::triangle
