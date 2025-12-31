#pragma once
/**
 * strategy_traits.h - Common Strategy Interface and Traits
 *
 * Compile-time traits for arbitrage strategies.
 * Each strategy must specialize these traits.
 *
 * Usage:
 *   using traits = StrategyTraits<strategies::triangle::TriangleArb>;
 *   static_assert(traits::LEG_COUNT == 3);
 */

#include <cstdint>

namespace strategies {

// =============================================================================
// STRATEGY TRAIT CONCEPT
// =============================================================================

/**
 * Compile-time strategy traits.
 * Specialized by each strategy type.
 */
template<typename Strategy>
struct StrategyTraits {
    // Number of legs in the arbitrage (2 for pair, 3 for triangle)
    static constexpr int LEG_COUNT = 0;

    // Unique strategy ID for logging/metrics
    static constexpr int STRATEGY_ID = 0;

    // Human-readable strategy name
    static constexpr const char* STRATEGY_NAME = "unknown";

    // Evaluation mode: true = tick-triggered, false = batch
    static constexpr bool TICK_TRIGGERED = false;
};

// =============================================================================
// STRATEGY TYPE TAGS
// =============================================================================

namespace triangle {
    struct TriangleArb {};  // Tag type for triangle arbitrage
}

namespace pair_arb {
    struct PairArb {};  // Tag type for pair arbitrage
}

// =============================================================================
// SPECIALIZATIONS
// =============================================================================

/**
 * Triangle Arbitrage traits
 * 3-leg intra-venue triangular arbitrage
 */
template<>
struct StrategyTraits<triangle::TriangleArb> {
    static constexpr int LEG_COUNT = 3;
    static constexpr int STRATEGY_ID = 1;
    static constexpr const char* STRATEGY_NAME = "triangle_arb";
    static constexpr bool TICK_TRIGGERED = false;  // Batch evaluation
};

/**
 * Pair Arbitrage traits
 * 2-leg cross-venue arbitrage
 */
template<>
struct StrategyTraits<pair_arb::PairArb> {
    static constexpr int LEG_COUNT = 2;
    static constexpr int STRATEGY_ID = 2;
    static constexpr const char* STRATEGY_NAME = "pair_arb";
    static constexpr bool TICK_TRIGGERED = true;  // Tick-triggered evaluation
};

// =============================================================================
// HELPER CONCEPTS (C++20)
// =============================================================================

#if __cplusplus >= 202002L
template<typename T>
concept Strategy = requires {
    { StrategyTraits<T>::LEG_COUNT } -> std::convertible_to<int>;
    { StrategyTraits<T>::STRATEGY_ID } -> std::convertible_to<int>;
    { StrategyTraits<T>::STRATEGY_NAME } -> std::convertible_to<const char*>;
};
#endif

}  // namespace strategies
