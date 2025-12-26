#pragma once

// =============================================================================
// UNIFIED ERROR CODES - Typed enum for all error handling
// =============================================================================
//
// Usage:
//   arb_error_t err = risk_ctx_circuit_check(ctx);
//   if (arb_failed(err)) {
//       printf("Error: %s\n", arb_error_name(err));
//   }
//
// Design principles:
// - Return only the error code in hot path (no allocation, no strings)
// - Use out-params for details when needed (arb_error_info_t)
// - Backwards compatible: existing bool functions become thin wrappers
//

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// ERROR CODE TYPE
// =============================================================================

typedef enum arb_error {
    ARB_OK = 0,

    // -------------------------------------------------------------------------
    // RISK ERRORS (100-199)
    // Pre-trade checks, circuit breakers, validation
    // -------------------------------------------------------------------------
    ARB_ERR_CIRCUIT_BREAKER      = 102,  // Circuit breaker tripped (sliding window)
    ARB_ERR_NOTIONAL_EXCEEDED    = 103,  // Max notional per leg exceeded
    ARB_ERR_EDGE_BELOW_MIN       = 104,  // Edge below minimum threshold
    ARB_ERR_SLIP_EXCEEDED        = 105,  // Slippage exceeded max
    ARB_ERR_DATA_STALE           = 106,  // Quote data too old (max_data_gap_ms)
    ARB_ERR_CONSECUTIVE_FAILS    = 107,  // Too many consecutive order failures
    ARB_ERR_CONSECUTIVE_SLOW     = 108,  // Too many consecutive slow orders
    ARB_ERR_THROTTLE             = 109,  // Throttle interval not elapsed
    ARB_ERR_QUOTE_INVALID        = 110,  // Quote missing or invalid (bid/ask <= 0)
    ARB_ERR_MIN_NOTIONAL         = 111,  // Below exchange minimum notional
    ARB_ERR_DAILY_LOSS_LIMIT     = 112,  // Daily loss limit reached
    ARB_ERR_MAX_CONCURRENT_ORDERS = 113, // Too many active orders
    ARB_ERR_KILL_SWITCH          = 114,  // Global kill switch active

    // -------------------------------------------------------------------------
    // EXECUTION ERRORS (200-299)
    // Order placement, fills, venue issues
    // -------------------------------------------------------------------------
    ARB_ERR_PARTIAL_FILL         = 201,  // Order partially filled
    ARB_ERR_ORDER_REJECTED       = 202,  // Order rejected by venue
    ARB_ERR_ORDER_TIMEOUT        = 203,  // Order timed out
    ARB_ERR_VENUE_UNAVAILABLE    = 204,  // Venue not connected
    ARB_ERR_EDGE_DISAPPEARED     = 205,  // Edge gone before execution
    ARB_ERR_BALANCE_INSUFFICIENT = 206,  // Insufficient balance
    ARB_ERR_NO_EXIT_PATH         = 207,  // No valid exit path found

    // -------------------------------------------------------------------------
    // ENGINE ERRORS (300-399)
    // Core engine, ringbuffers, detection
    // -------------------------------------------------------------------------
    ARB_ERR_RINGBUFFER_FULL      = 301,  // Tick ringbuffer full (dropped)
    ARB_ERR_INVALID_INDICES      = 302,  // Currency indices out of bounds
    ARB_ERR_INVALID_PRICE        = 303,  // NaN/INF/negative price
    ARB_ERR_NOT_INITIALIZED      = 304,  // Module not initialized
    ARB_ERR_SEALED               = 305,  // Operation rejected after seal

    // -------------------------------------------------------------------------
    // ALLOCATION / GENERAL ERRORS (400-499)
    // -------------------------------------------------------------------------
    ARB_ERR_OOM                  = 401,  // Out of memory
    ARB_ERR_INVALID_ARG          = 402,  // Invalid argument (NULL, etc.)
    ARB_ERR_INTERNAL             = 499,  // Internal error (should not happen)

} arb_error_t;

// =============================================================================
// HELPER FUNCTIONS (inline for zero overhead)
// =============================================================================

static inline int arb_failed(arb_error_t err) {
    return err != ARB_OK;
}

static inline int arb_succeeded(arb_error_t err) {
    return err == ARB_OK;
}

// =============================================================================
// ERROR DETAILS (optional, for debugging/logging)
// =============================================================================

// Use when you need more context than just the error code
// Pass NULL to skip filling this struct in hot path
typedef struct arb_error_info {
    arb_error_t code;        // The error code
    int leg_idx;             // Which leg failed (0-2), -1 if N/A
    double threshold;        // The limit/threshold that was exceeded
    double observed;         // The actual value that triggered the error
} arb_error_info_t;

// =============================================================================
// ERROR NAME FUNCTION
// =============================================================================

// Get human-readable error name (for logging, not hot path)
// Returns static string, no allocation
[[gnu::cold]] const char* arb_error_name(arb_error_t err);

#ifdef __cplusplus
}
#endif
