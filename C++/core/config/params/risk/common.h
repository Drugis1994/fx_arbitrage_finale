#pragma once

#include <cstdint>

namespace params {

// =============================================================================
// RISK - Common risk parameters
// =============================================================================

namespace risk {
    // Edge thresholds (basis points)
    constexpr double MIN_EDGE_BPS            = 5.0;     // Minimum edge for trade
    constexpr double MAX_EDGE_BPS            = 500.0;   // Suspekt hvis høyere (production guard); LEGACY / UNUSED (async/burst only)
    constexpr double MIN_SPREAD_BPS          = 5.0;     // Minimum spread for pair arb
    constexpr double MIN_EDGE_BPS_UNSET      = -9999.0; // Config default: no min edge
    constexpr double MAX_EDGE_BPS_UNSET      = 0.0;     // Config default: no max edge

    // Slippage limits (basis points)
    constexpr double MAX_SLIP_BPS            = 50.0;    // Max slippage per trade
    constexpr double MAX_SLIP_BPS_UNSET      = 9999.0;  // Config default: no slip limit
    constexpr double MAX_EXIT_SLIP_BPS       = 100.0;   // Max slippage på exit
    constexpr double MAX_EXIT_COST_BPS       = 50.0;    // Max exit kostnad

    // Position limits
    constexpr double MAX_NOTIONAL_USD        = 5000.0;  // Max posisjon per leg
    constexpr double MIN_ORDER_SIZE_USD      = 10.0;    // Minimum ordre størrelse
    constexpr double MIN_BALANCE_BUFFER      = 0.01;    // 1% reserve buffer
    constexpr double DEPTH_FACTOR            = 0.7;     // Depth simulering faktor
    constexpr double MIN_FILL_RATIO          = 0.95;    // 95% minimum fill
    constexpr double START_QTY_DEFAULT       = 5000.0;  // Default start quantity
    constexpr double MIN_VIABLE_SIZE         = 1e-8;    // Minimum viable order size; LEGACY / UNUSED (async/burst only)

    // Circuit breaker
    constexpr int    MAX_CONCURRENT_ORDERS   = 5;
    constexpr int    MAX_CONSECUTIVE_FAILS   = 3;
    constexpr int    MAX_CONSECUTIVE_SLOW    = 3;
    constexpr double DAILY_LOSS_LIMIT_USD    = -500.0;
    constexpr int    CIRCUIT_FAIL_COUNT      = 5;       // Fails i 60s window
    constexpr uint64_t CIRCUIT_WINDOW_NS     = 60'000'000'000ULL; // 60 sekunder

    // Inventory validation
    constexpr double MAX_ABS_DIFF            = 1.0;     // Max absolute difference
    constexpr double MAX_REL_DIFF            = 0.01;    // Max relative difference 1%

    // Retry attempts
    constexpr int    MAX_RETRY_ATTEMPTS      = 3;       // Max attempts for retryable operations

    // Balance Cache Defaults
    constexpr double BALANCE_BUFFER_DEFAULT      = 0.05;   // 5% default balance buffer
    constexpr int    BALANCE_AUTO_FETCH_ON_MISS  = 0;      // Auto-fetch balances on cache miss

    // Per-leg position limits
    constexpr double MAX_NOTIONAL_PER_LEG        = 10000.0; // $10k max per leg (Run.cpp); LEGACY / UNUSED
    constexpr double DEFAULT_MIN_EDGE_BPS        = 1.0;     // Fallback min edge when not specified

    // Trading bot specific limits (stricter than global defaults)
    constexpr double BOT_DAILY_LOSS_LIMIT_USD        = -250.0;  // Bot-specific daily loss limit
    constexpr double SLIPPAGE_WARNING_THRESHOLD_BPS  = 100.0;   // Warn if max_slip_bps exceeds this
    constexpr double LARGE_LOSS_WARNING_USD          = -1000.0; // Warn if daily_loss_limit below this

    // Balance constraint scaling
    constexpr double BALANCE_CONSTRAINT_MIN_RATIO    = 0.5;     // Skip if affordable < 50% of wanted

    // Default slippage for risk config
    constexpr double DEFAULT_MAX_SLIP_BPS            = 10.0;    // Conservative default slippage

    // Price validation bounds
    constexpr double MAX_VALID_PRICE                 = 1e15;    // Upper bound for valid prices (rejects Inf/huge values)

    // Depth verification unlimited qty cap
    constexpr double DEPTH_UNLIMITED_QTY             = 1e9;     // Effectively unlimited quantity
    constexpr double DEFAULT_MAX_QTY                 = 1e12;    // Default max order quantity (symbol_limits fallback)

    // Sentinel values for optimization loops
    constexpr double WORST_COST_SENTINEL             = 1e9;     // Initial "infinity" for min-cost search; LEGACY / UNUSED (async/burst only)
    constexpr double WORST_EDGE_SENTINEL             = -1e9;    // Initial "negative infinity" for max-edge search
    constexpr double WORST_PNL_SENTINEL              = -1e18;   // Initial "negative infinity" for max-PnL search
    constexpr double PNL_NEVER_SET_THRESHOLD         = -1e17;   // Threshold for "PnL was never updated from sentinel"
    constexpr double PRICE_INFINITY                  = 1e18;    // "Infinity" for min-price searches (larger than any real price)
    constexpr double TIME_INFINITY_MS                = 1e18;    // "Infinity" for min-time searches (in ms)
    constexpr double TIME_NEVER_SET_THRESHOLD        = 1e17;    // Threshold for "time was never updated from infinity sentinel"
}

} // namespace params
