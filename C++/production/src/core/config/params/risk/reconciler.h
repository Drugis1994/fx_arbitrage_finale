#pragma once

namespace params {

// =============================================================================
// RISK - Reconciler parameters
// =============================================================================

namespace risk {
    // Reconciler thresholds
    constexpr double RECONCILER_MIN_FILL_THRESHOLD   = 0.1;     // 10% minimum fill for reconciliation
    constexpr double RECONCILER_SMALL_ORDER_QTY      = 0.1;     // Small order quantity threshold; LEGACY / UNUSED
    constexpr double RECONCILER_MEDIUM_ORDER_QTY     = 1.0;     // Medium order quantity threshold; LEGACY / UNUSED
    constexpr double RECONCILER_URGENCY_SMALL        = 5.0;     // Urgency multiplier for small orders; LEGACY / UNUSED
    constexpr double RECONCILER_URGENCY_MEDIUM       = 10.0;    // Urgency multiplier for medium orders; LEGACY / UNUSED

    // Slippage estimation by order size (triangle_reconciler.h)
    constexpr double SLIPPAGE_SMALL_QTY_THRESHOLD    = 0.1;     // Orders < this are "small"
    constexpr double SLIPPAGE_MEDIUM_QTY_THRESHOLD   = 1.0;     // Orders < this are "medium"
    constexpr double SLIPPAGE_SMALL_BPS              = 5.0;     // Estimated slippage for small orders
    constexpr double SLIPPAGE_MEDIUM_BPS             = 10.0;    // Estimated slippage for medium orders
    constexpr double SLIPPAGE_LARGE_BPS              = 20.0;    // Estimated slippage for large orders
}

} // namespace params
