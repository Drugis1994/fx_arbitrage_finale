#pragma once
/**
 * Triangle Reconciler - Async Order Event Processing & Imbalance Detection
 *
 * Responsibilities:
 * - Monitor ExecutionReports for active bursts
 * - Detect fill imbalances between legs
 * - Trigger unwind orders when necessary
 * - Calculate realized P&L
 *
 * Integration:
 * - Receives events via burst_on_order_event() callback
 * - Uses order_event_bus for event delivery
 * - Sends unwind orders via burst_send_exit_fn
 */

#ifndef TRIANGLE_RECONCILER_H
#define TRIANGLE_RECONCILER_H

#include "triangle_burst_executor.h"
#include "core/config/params.h"
#include "adapters/order_event_bus/order_event_types.h"
#include <cstdint>

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// Imbalance Types
// =============================================================================

/**
 * Type of imbalance detected in a burst.
 */
typedef enum imbalance_type_t {
    IMBALANCE_NONE = 0,          // All legs balanced
    IMBALANCE_LEG1_ONLY,         // Only Leg 1 filled (have mid ccy)
    IMBALANCE_LEG1_LEG2,         // Leg 1+2 filled (have end ccy)
    IMBALANCE_LEG2_LEG3,         // Leg 2+3 filled (missing start ccy)
    IMBALANCE_SCATTERED,         // Non-contiguous fills
    IMBALANCE_PARTIAL_ALL        // All legs partially filled, but unequal
} imbalance_type_t;

/**
 * Imbalance analysis result.
 */
typedef struct imbalance_info_t {
    imbalance_type_t type;

    // Which legs are filled
    uint8_t leg1_filled;         // 1 if fill > min_threshold
    uint8_t leg2_filled;
    uint8_t leg3_filled;

    // Fill details
    double fill_ratios[params::buffers::TRIANGLE_LEGS]; // Per-leg fill ratio (0.0 - 1.0)
    double min_fill_ratio;       // Minimum across all legs
    double max_fill_ratio;       // Maximum across all legs
    double imbalance_ratio;      // max - min

    // Net position after partial fills
    double net_position_mid_ccy;  // Units of middle currency held
    double net_position_end_ccy;  // Units of end currency held

    // Recommended action
    int should_unwind;           // 1 if unwind recommended
    int unwind_leg;              // Which leg to use for unwind (0-2, or -1 for direct)
    double unwind_qty;           // Quantity to unwind
} imbalance_info_t;

// =============================================================================
// Reconciler API
// =============================================================================

/**
 * Analyze imbalance for a burst state.
 * Called by reconciler thread after fills arrive.
 *
 * @param state  Burst state with current fill info
 * @param min_fill_threshold  Minimum fill ratio to consider "filled" (e.g., 0.1)
 * @param out    Output imbalance analysis
 */
void reconciler_analyze_imbalance(
    const burst_state_t* state,
    double min_fill_threshold,
    imbalance_info_t* out
);

/**
 * Calculate the optimal unwind path.
 * Determines which symbol and direction to use for unwinding.
 *
 * @param state       Burst state
 * @param imbalance   Imbalance analysis
 * @param out_symbol  Output: symbol for unwind order
 * @param out_side    Output: side for unwind order (1=BUY, -1=SELL)
 * @param out_qty     Output: quantity to unwind
 * @return 1 if unwind path found, 0 if unable to determine
 */
int reconciler_calculate_unwind(
    const burst_state_t* state,
    const imbalance_info_t* imbalance,
    char* out_symbol,       // Buffer of BURST_MAX_SYMBOL_LEN
    int8_t* out_side,
    double* out_qty
);

/**
 * Calculate realized P&L for a completed burst.
 * Takes into account partial fills and slippage.
 *
 * @param state  Completed burst state
 * @return Realized P&L in USD (negative = loss)
 */
double reconciler_calculate_pnl(const burst_state_t* state);

/**
 * Calculate total slippage across all legs.
 *
 * @param state          Burst state
 * @param expected_prices Expected prices for each leg (from original request)
 * @return Total slippage in basis points
 */
double reconciler_calculate_slippage(
    const burst_state_t* state,
    const double expected_prices[params::buffers::TRIANGLE_LEGS]
);

// =============================================================================
// Event Processing Hooks
// =============================================================================

/**
 * Process an order event for burst tracking.
 * Called from order_event_bus drain callback.
 * Thread-safe.
 *
 * @param ev  Order event from venue
 */
void burst_on_order_event(const order_bus::OrderEvent* ev);

/**
 * Register burst executor with order event bus.
 * Call during initialization to receive order events.
 */
void reconciler_register_with_event_bus(void);

/**
 * Unregister from order event bus.
 * Call during shutdown.
 */
void reconciler_unregister_from_event_bus(void);

#ifdef __cplusplus
}

// =============================================================================
// C++ Utilities
// =============================================================================

namespace burst {

/**
 * Imbalance analyzer with cached state.
 */
class ImbalanceAnalyzer {
public:
    explicit ImbalanceAnalyzer(double min_fill_threshold = params::risk::RECONCILER_MIN_FILL_THRESHOLD)
        : min_fill_threshold_(min_fill_threshold) {}

    imbalance_info_t analyze(const burst_state_t& state) {
        imbalance_info_t info;
        reconciler_analyze_imbalance(&state, min_fill_threshold_, &info);
        return info;
    }

    void set_threshold(double t) { min_fill_threshold_ = t; }

private:
    double min_fill_threshold_;
};

/**
 * P&L calculator with fee configuration.
 */
class PnLCalculator {
public:
    struct Config {
        double maker_fee_bps = 0.0;   // Must be set from venue API
        double taker_fee_bps = 0.0;   // Must be set from venue API
        bool use_vip_rates = false;
    };

    explicit PnLCalculator(const Config& cfg) : cfg_(cfg) {}

    /**
     * Calculate net P&L including fees.
     */
    double calculate(const burst_state_t& state) const {
        double gross_pnl = reconciler_calculate_pnl(&state);

        // Subtract fees (already tracked in state.legs[i].commission)
        double total_fees = 0;
        for (int i = 0; i < params::buffers::TRIANGLE_LEGS; ++i) {
            total_fees += state.legs[i].commission;
        }

        return gross_pnl - total_fees;
    }

    /**
     * Calculate expected P&L before execution.
     */
    double estimate(double notional_usd, double edge_bps, double expected_fill_ratio = 1.0) const {
        double gross = notional_usd * edge_bps / params::tuning::BPS_SCALE;
        double fees = notional_usd * cfg_.taker_fee_bps / params::tuning::BPS_SCALE * params::buffers::TRIANGLE_LEGS;
        return (gross - fees) * expected_fill_ratio;
    }

private:
    Config cfg_;
};

/**
 * Unwind strategy calculator.
 */
class UnwindStrategy {
public:
    enum class Mode {
        MARKET_EXIT,        // Use market orders for fastest exit
        AGGRESSIVE_IOC,     // IOC with aggressive pricing
        COMPLETE_CYCLE,     // Try to complete the triangle
        REVERSE_CYCLE       // Reverse the triangle path
    };

    struct UnwindPlan {
        Mode mode;
        char symbol[BURST_MAX_SYMBOL_LEN];
        int8_t side;
        double qty;
        double limit_price;  // 0 for market orders
        double estimated_slippage_bps;
    };

    UnwindStrategy(Mode preferred_mode = Mode::MARKET_EXIT)
        : preferred_mode_(preferred_mode) {}

    /**
     * Generate unwind plan based on current state.
     */
    UnwindPlan plan(const burst_state_t& state, const imbalance_info_t& imbalance) {
        UnwindPlan result{};
        result.mode = preferred_mode_;

        int8_t side;
        if (reconciler_calculate_unwind(&state, &imbalance,
                                        result.symbol, &side, &result.qty)) {
            result.side = side;
            result.limit_price = 0;  // Market order
            result.estimated_slippage_bps = estimate_slippage(result.qty);
        }

        return result;
    }

private:
    Mode preferred_mode_;

    double estimate_slippage(double qty) const {
        // Rough estimate based on typical liquidity (thresholds from params.h)
        // Could be improved with actual orderbook data
        if (qty < params::risk::SLIPPAGE_SMALL_QTY_THRESHOLD) return params::risk::SLIPPAGE_SMALL_BPS;
        if (qty < params::risk::SLIPPAGE_MEDIUM_QTY_THRESHOLD) return params::risk::SLIPPAGE_MEDIUM_BPS;
        return params::risk::SLIPPAGE_LARGE_BPS;
    }
};

}  // namespace burst

#endif  // __cplusplus
#endif  // TRIANGLE_RECONCILER_H
