#pragma once
/**
 * pair_strategy.h - Cross-Venue Pair Arbitrage Strategy
 *
 * 2-leg cross-venue arbitrage: Buy on venue A, sell on venue B.
 * Pattern: Find pairs where bid(A) > ask(B) after fees.
 *
 * Implementation is in pair_eval.h/.cpp
 */

// Include the full implementation (defines namespace strategies::pair_arb)
#include "pair_eval.h"

namespace strategies::pair_arb {

// =============================================================================
// STRATEGY CONSTANTS
// =============================================================================

constexpr int LEG_COUNT = 2;
constexpr int STRATEGY_ID = 2;
constexpr const char* STRATEGY_NAME = "pair_arb";

}  // namespace strategies::pair_arb
