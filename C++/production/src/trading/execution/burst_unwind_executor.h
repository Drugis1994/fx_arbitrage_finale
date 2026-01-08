/**
 * burst_unwind_executor.h - Advanced Position Unwinding for Burst Execution
 *
 * Replaces the existing exit_executor with HFT-optimized unwinding logic
 * designed specifically for triangular arbitrage partial fill recovery.
 *
 * Key Improvements over exit_executor:
 * ============================================================================
 * 1. ADAPTIVE ORDER TYPE SELECTION
 *    - Urgent: Aggressive Market/IOC (sub-100ms target)
 *    - Normal: Limit IOC with slippage tolerance
 *    - Patient: Post-only limit for rebates (when time permits)
 *
 * 2. MULTI-STRATEGY UNWIND MODES
 *    - IMMEDIATE: Market order, accept any price (emergency)
 *    - AGGRESSIVE_IOC: IOC at mid + spread, partial fills OK
 *    - COMPLETE_CYCLE: Try to finish the triangle (if profitable)
 *    - REVERSE_PATH: Unwind via reverse of original path
 *    - BEST_PATH: BFS find optimal exit (current behavior)
 *
 * 3. ORDER SLICING FOR LARGE POSITIONS
 *    - Splits large orders to reduce market impact
 *    - Adaptive slice size based on orderbook depth
 *    - Parallel execution when multiple paths available
 *
 * 4. LATENCY-AWARE URGENCY CALCULATION
 *    - Time since imbalance detected
 *    - Market volatility (spread widening)
 *    - Adverse price movement since signal
 *
 * 5. LOCK-FREE ASYNC EXECUTION
 *    - Non-blocking order submission
 *    - Event-driven fill tracking
 *    - Compatible with burst_executor reconciler
 *
 * References:
 * - NBER Working Paper w26706: Triangular arbitrage recovery tactics
 * - Implementation Shortfall algorithms for urgent liquidation
 * - IOC vs FOK trade-offs for partial fill handling
 *
 * Thread Safety:
 * - All public functions are thread-safe
 * - Uses atomic operations for state management
 * - Compatible with reconciler_thread from burst_executor
 */

#ifndef BURST_UNWIND_EXECUTOR_H
#define BURST_UNWIND_EXECUTOR_H

#include <stdint.h>
#include <stddef.h>
#include "core/config/params.h"

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// Configuration Constants (sourced from params.h)
// =============================================================================

static constexpr size_t UNWIND_MAX_SLICES    = params::buffers::UNWIND_SLICE_LIMIT;
static constexpr size_t UNWIND_MAX_PATHS     = params::buffers::UNWIND_PATH_LIMIT;
static constexpr size_t UNWIND_MAX_RETRIES   = params::buffers::UNWIND_RETRY_LIMIT;
static constexpr size_t UNWIND_SYMBOL_LEN    = params::buffers::CURRENCY_STR_SIZE;
static constexpr size_t UNWIND_ORDER_ID_LEN  = params::buffers::CLIENT_ORDER_ID_LEN;

// =============================================================================
// Unwind Strategy Modes
// =============================================================================

/**
 * Unwind execution strategy.
 * Selected based on urgency, position size, and market conditions.
 */
typedef enum unwind_mode_t {
    /**
     * IMMEDIATE: Emergency exit via market order.
     * - Use when: Position losing value rapidly, system shutdown
     * - Order type: Market order (no price limit)
     * - Expected slippage: High (5-50+ bps)
     * - Execution time: <50ms
     */
    UNWIND_MODE_IMMEDIATE = 0,

    /**
     * AGGRESSIVE_IOC: Fast exit with price limit.
     * - Use when: Normal imbalance, need quick resolution
     * - Order type: IOC at mid + 2*spread
     * - Expected slippage: Medium (5-20 bps)
     * - Execution time: <100ms
     * - Allows partial fills
     */
    UNWIND_MODE_AGGRESSIVE_IOC = 1,

    /**
     * COMPLETE_CYCLE: Try to finish the triangle.
     * - Use when: L1+L2 filled, L3 failed but still profitable
     * - Order type: IOC at original L3 price + tolerance
     * - If fails: Falls back to AGGRESSIVE_IOC
     * - May recover some of the original edge
     */
    UNWIND_MODE_COMPLETE_CYCLE = 2,

    /**
     * REVERSE_PATH: Unwind via exact reverse of filled path.
     * - Use when: L1 filled only, reverse L1 to recover start ccy
     * - Order type: IOC at bid - tolerance
     * - Predictable cost (no path-finding needed)
     */
    UNWIND_MODE_REVERSE_PATH = 3,

    /**
     * BEST_PATH: BFS find optimal multi-hop exit.
     * - Use when: Time permits, want to minimize cost
     * - Simulates multiple paths through orderbook depth
     * - May use 2-3 leg paths for better pricing
     * - Slowest but potentially cheapest
     */
    UNWIND_MODE_BEST_PATH = 4,

    /**
     * SLICED: Large position split into multiple orders.
     * - Use when: Position size > 10% of top-of-book
     * - Reduces market impact
     * - Can combine with other modes
     */
    UNWIND_MODE_SLICED = 5,

    UNWIND_MODE_COUNT
} unwind_mode_t;

// =============================================================================
// Order Types for Unwind
// =============================================================================

/**
 * Order type selection for unwind execution.
 */
typedef enum unwind_order_type_t {
    UNWIND_ORDER_MARKET = 0,     // Market order (immediate fill)
    UNWIND_ORDER_IOC = 1,        // Immediate-or-Cancel with limit
    UNWIND_ORDER_FOK = 2,        // Fill-or-Kill (all or nothing)
    UNWIND_ORDER_LIMIT = 3,      // Regular limit (for patient exits)
} unwind_order_type_t;

// =============================================================================
// Urgency Levels
// =============================================================================

/**
 * Urgency level determines mode selection and pricing aggressiveness.
 */
typedef enum unwind_urgency_t {
    UNWIND_URGENCY_LOW = 0,      // No rush, optimize for cost
    UNWIND_URGENCY_NORMAL = 1,   // Standard unwind, balance speed/cost
    UNWIND_URGENCY_HIGH = 2,     // Need to exit quickly
    UNWIND_URGENCY_CRITICAL = 3, // Emergency - accept any price
} unwind_urgency_t;

// =============================================================================
// Unwind Request
// =============================================================================

/**
 * Request to unwind a position.
 */
typedef struct unwind_request_t {
    // Position details
    uint64_t burst_id;               // Associated burst ID (0 if standalone)
    int32_t venue_id;                // Venue to execute on
    int16_t stuck_ccy_idx;           // Currency index we're holding
    int16_t target_ccy_idx;          // Currency we want to end up in
    double holding_qty;              // Amount we're holding

    // Original triangle info (for COMPLETE_CYCLE/REVERSE_PATH)
    int16_t original_path[params::buffers::TRIANGLE_LEGS + 1]; // [start, mid, end, start] currency indices
    int8_t legs_filled;              // Bitmask: bit 0=L1, bit 1=L2, bit 2=L3
    int8_t _pad1;
    double leg_fill_prices[params::buffers::TRIANGLE_LEGS]; // Actual fill prices of completed legs
    double leg_fill_qtys[params::buffers::TRIANGLE_LEGS];   // Actual fill quantities

    // Execution preferences
    unwind_mode_t preferred_mode;    // Preferred strategy (may be overridden)
    unwind_urgency_t urgency;        // Urgency level
    double max_slippage_bps;         // Maximum acceptable slippage
    double max_cost_bps;             // Maximum acceptable cost (for path selection)

    // Timing
    uint64_t imbalance_ts_cycles;        // When imbalance was detected (cycles)
    uint64_t deadline_cycles;            // Hard deadline (0 = no deadline, cycles)

    // Callbacks
    void* user_data;                 // User context for callbacks
} unwind_request_t;

// =============================================================================
// Unwind Result
// =============================================================================

/**
 * Result of an unwind execution.
 */
typedef struct unwind_result_t {
    // Outcome
    int success;                     // 1 if fully unwound, 0 otherwise
    int error_code;                  // Error code if failed

    // Execution details
    unwind_mode_t mode_used;         // Actual mode used
    int n_orders;                    // Number of orders placed
    int n_fills;                     // Number of fills received
    int n_retries;                   // Number of retries needed

    // Quantities
    double requested_qty;            // Original quantity to unwind
    double filled_qty;               // Total quantity filled
    double remaining_qty;            // Quantity still held (if partial)
    double final_target_qty;         // Amount received in target currency

    // Cost analysis
    double avg_price;                // Volume-weighted average price
    double expected_price;           // Expected price from simulation
    double slippage_bps;             // Actual vs expected (+ = worse)
    double cost_bps;                 // Total cost including fees

    // Timing
    uint64_t start_ts_cycles;            // Execution start (cycles)
    uint64_t end_ts_cycles;              // Execution end (cycles)
    uint64_t first_fill_ts_cycles;       // First fill received (cycles)
    uint64_t last_fill_ts_cycles;        // Last fill received (cycles)

    // Order details (for debugging)
    char order_ids[UNWIND_MAX_SLICES][UNWIND_ORDER_ID_LEN];
    int n_order_ids;
} unwind_result_t;

// =============================================================================
// Error Codes
// =============================================================================

#define UNWIND_OK               0   // Success
#define UNWIND_ERR_NO_PATH     -1   // No valid exit path found
#define UNWIND_ERR_NO_LIQUIDITY -2  // Insufficient liquidity
#define UNWIND_ERR_TIMEOUT     -3   // Execution timed out
#define UNWIND_ERR_REJECTED    -4   // Order rejected by venue
#define UNWIND_ERR_PARTIAL     -5   // Partial fill, position remains
#define UNWIND_ERR_SLIPPAGE    -6   // Slippage exceeded limit
#define UNWIND_ERR_NO_QUOTE    -7   // No fresh quote available
#define UNWIND_ERR_INVALID     -8   // Invalid request
#define UNWIND_ERR_BUSY        -9   // Executor busy (too many active)
#define UNWIND_ERR_NO_FILL    -10   // Order placed but no fill received

// =============================================================================
// Configuration
// =============================================================================

/**
 * Unwind executor configuration.
 */
typedef struct unwind_config_t {
    // Timing thresholds (ns input; convert to cycles)
    uint64_t urgent_after_ns;        // Escalate to urgent after this time
    uint64_t critical_after_ns;      // Escalate to critical after this time
    uint64_t order_timeout_ns;       // Per-order timeout

    // Slippage tolerances by urgency
    double slippage_low_bps;         // Max slippage for low urgency
    double slippage_normal_bps;      // Max slippage for normal urgency
    double slippage_high_bps;        // Max slippage for high urgency
    double slippage_critical_bps;    // Max slippage for critical (usually 0 = any)

    // Slicing thresholds
    double slice_threshold_pct;      // Slice if > this % of top-of-book
    int max_slices;                  // Max number of slices

    // Mode selection
    int enable_complete_cycle;       // Allow COMPLETE_CYCLE mode
    int enable_best_path;            // Allow BEST_PATH (slower but cheaper)
    int prefer_reverse_path;         // Prefer REVERSE_PATH when possible

    // Thread affinity
    int executor_core;               // CPU core for executor thread (-1 = any)
} unwind_config_t;

// =============================================================================
// Public API
// =============================================================================

/**
 * Get default configuration.
 */
unwind_config_t unwind_default_config(void);

/**
 * Initialize the unwind executor.
 * Call once at startup.
 */
int unwind_init(const unwind_config_t* cfg);

/**
 * Shutdown the unwind executor.
 * Waits for active unwinds to complete.
 */
void unwind_shutdown(void);

/**
 * Execute an unwind synchronously.
 * Blocks until completion or timeout.
 *
 * @param req    Unwind request
 * @param result Output result (must not be NULL)
 * @return UNWIND_OK on success, error code otherwise
 */
int unwind_execute_sync(const unwind_request_t* req, unwind_result_t* result);

/**
 * Submit an unwind asynchronously.
 * Returns immediately, result delivered via callback or polling.
 *
 * @param req    Unwind request
 * @return Unwind ID (>0) on success, 0 on failure
 */
uint64_t unwind_submit_async(const unwind_request_t* req);

/**
 * Poll for async unwind completion.
 *
 * @param unwind_id  ID returned by unwind_submit_async
 * @param result     Output result (if completed)
 * @return 1 if completed, 0 if still pending, -1 if not found
 */
int unwind_poll(uint64_t unwind_id, unwind_result_t* result);

/**
 * Cancel an async unwind.
 * Best-effort: may not cancel if already executing.
 *
 * @param unwind_id  ID to cancel
 * @return 1 if cancelled, 0 if too late
 */
int unwind_cancel(uint64_t unwind_id);

// =============================================================================
// Mode Selection Helpers
// =============================================================================

/**
 * Automatically select best unwind mode based on conditions.
 *
 * @param req              Unwind request
 * @param elapsed_cycles       Time since imbalance detected (cycles)
 * @param spread_bps       Current bid-ask spread
 * @param position_pct     Position as % of top-of-book
 * @return Recommended mode
 */
unwind_mode_t unwind_select_mode(
    const unwind_request_t* req,
    uint64_t elapsed_cycles,
    double spread_bps,
    double position_pct);

/**
 * Calculate urgency based on time elapsed and market conditions.
 *
 * @param imbalance_ts_cycles  When imbalance was detected (cycles)
 * @param adverse_move_bps Price moved against us (positive = bad)
 * @param spread_widened   1 if spread has widened significantly
 * @return Urgency level
 */
unwind_urgency_t unwind_calculate_urgency(
    uint64_t imbalance_ts_cycles,
    double adverse_move_bps,
    int spread_widened);

// =============================================================================
// Statistics
// =============================================================================

typedef struct unwind_stats_t {
    // Counts
    uint64_t total_unwinds;
    uint64_t successful_unwinds;
    uint64_t failed_unwinds;
    uint64_t partial_unwinds;

    // By mode
    uint64_t mode_counts[UNWIND_MODE_COUNT];

    // Costs
    double total_cost_usd;
    double total_slippage_bps;
    double worst_slippage_bps;
    double best_slippage_bps;

    // Timing
    uint64_t total_execution_cycles;  // cycles
    uint64_t min_execution_cycles;    // cycles
    uint64_t max_execution_cycles;    // cycles
    uint64_t avg_execution_cycles;    // cycles

    // Fill rates
    double avg_fill_ratio;
    uint64_t full_fills;
    uint64_t partial_fills;
    uint64_t no_fills;
} unwind_stats_t;

/**
 * Get current statistics.
 */
unwind_stats_t unwind_get_stats(void);

/**
 * Reset statistics.
 */
void unwind_reset_stats(void);

// =============================================================================
// Integration with Burst Executor
// =============================================================================

/**
 * Callback type for burst executor integration.
 * Called when burst imbalance is detected.
 *
 * @param state  Burst state with imbalance info
 * @param user   User context
 * @return 0 to let unwind_executor handle, 1 to handle externally
 */
struct burst_state_t;  // Forward declaration
typedef int (*burst_unwind_handler_fn)(const struct burst_state_t* state, void* user);

/**
 * Register as the unwind handler for burst_executor.
 * Replaces the default g_unwind_cb.
 */
void unwind_register_burst_handler(void);

/**
 * Create unwind request from burst state.
 * Helper for integration with burst_executor.
 */
unwind_request_t unwind_from_burst_state(const struct burst_state_t* state);

// =============================================================================
// Venue Integration API
// =============================================================================

struct venue_stream_t;  // Forward declaration

/**
 * Register a venue stream for order execution.
 * Must be called before using unwind on that venue.
 *
 * @param venue_id  Venue identifier (0-15)
 * @param stream    Venue stream for order execution
 */
void unwind_register_venue(int venue_id, struct venue_stream_t* stream);

/**
 * Price callback type.
 * @param venue_id  Venue to query
 * @param symbol    Symbol to get price for
 * @param bid       Output: best bid price
 * @param ask       Output: best ask price
 * @return 1 on success, 0 on failure
 */
typedef int (*unwind_get_price_fn)(int venue_id, const char* symbol, double* bid, double* ask);

/**
 * Set the price callback for getting current bid/ask.
 */
void unwind_set_price_callback(unwind_get_price_fn fn);

/**
 * Symbol mapping callback type.
 * @param venue_id    Venue to query
 * @param from_ccy    Source currency index
 * @param to_ccy      Target currency index
 * @param symbol      Output: venue symbol (must be 32+ bytes)
 * @param inverted    Output: 1 if pair is inverted (e.g., BTC/USD when selling USD)
 * @return 1 on success, 0 on failure
 */
typedef int (*unwind_get_symbol_fn)(int venue_id, int from_ccy, int to_ccy, char* symbol, int* inverted);

/**
 * Set the symbol mapping callback.
 */
void unwind_set_symbol_callback(unwind_get_symbol_fn fn);

/**
 * Order send callback type.
 * @param venue_id         Venue to send to
 * @param symbol           Symbol to trade
 * @param side             1=BUY, -1=SELL
 * @param qty              Order quantity
 * @param price            Limit price (0 for market)
 * @param client_order_id  Client order ID for tracking
 * @return 1 on success, 0 on failure
 */
typedef int (*unwind_send_order_fn)(int venue_id, const char* symbol, int8_t side,
                                     double qty, double price, const char* client_order_id);

/**
 * Set the order send callback (alternative to venue stream).
 */
void unwind_set_send_order_callback(unwind_send_order_fn fn);

#ifdef __cplusplus
}

#include "core/config/params.h"

// =============================================================================
// C++ RAII Wrapper
// =============================================================================

namespace unwind {

/**
 * RAII wrapper for unwind executor lifecycle.
 */
class UnwindExecutor {
public:
    explicit UnwindExecutor(const unwind_config_t& cfg = unwind_default_config()) {
        unwind_init(&cfg);
    }

    ~UnwindExecutor() {
        unwind_shutdown();
    }

    // Non-copyable
    UnwindExecutor(const UnwindExecutor&) = delete;
    UnwindExecutor& operator=(const UnwindExecutor&) = delete;

    // Movable
    UnwindExecutor(UnwindExecutor&&) = default;
    UnwindExecutor& operator=(UnwindExecutor&&) = default;

    unwind_result_t execute(const unwind_request_t& req) {
        unwind_result_t result{};
        unwind_execute_sync(&req, &result);
        return result;
    }

    uint64_t submit(const unwind_request_t& req) {
        return unwind_submit_async(&req);
    }

    unwind_stats_t stats() const {
        return unwind_get_stats();
    }
};

/**
 * Fluent builder for unwind requests.
 */
class UnwindRequestBuilder {
public:
    UnwindRequestBuilder() : req_{} {
        req_.preferred_mode = UNWIND_MODE_AGGRESSIVE_IOC;
        req_.urgency = UNWIND_URGENCY_NORMAL;
        req_.max_slippage_bps = params::risk::MAX_SLIP_BPS;
    }

    UnwindRequestBuilder& burst(uint64_t id) { req_.burst_id = id; return *this; }
    UnwindRequestBuilder& venue(int32_t v) { req_.venue_id = v; return *this; }
    UnwindRequestBuilder& stuck(int16_t ccy) { req_.stuck_ccy_idx = ccy; return *this; }
    UnwindRequestBuilder& target(int16_t ccy) { req_.target_ccy_idx = ccy; return *this; }
    UnwindRequestBuilder& qty(double q) { req_.holding_qty = q; return *this; }
    UnwindRequestBuilder& mode(unwind_mode_t m) { req_.preferred_mode = m; return *this; }
    UnwindRequestBuilder& urgency(unwind_urgency_t u) { req_.urgency = u; return *this; }
    UnwindRequestBuilder& max_slippage(double bps) { req_.max_slippage_bps = bps; return *this; }
    UnwindRequestBuilder& max_cost(double bps) { req_.max_cost_bps = bps; return *this; }
    UnwindRequestBuilder& deadline(uint64_t cycles) { req_.deadline_cycles = cycles; return *this; }

    UnwindRequestBuilder& original_path(int16_t start, int16_t mid, int16_t end) {
        req_.original_path[0] = start;
        req_.original_path[1] = mid;
        req_.original_path[params::buffers::TRIANGLE_LEGS - 1] = end;
        req_.original_path[params::buffers::TRIANGLE_LEGS] = start;
        return *this;
    }

    UnwindRequestBuilder& leg_filled(int leg, double price, double qty) {
        if (leg >= 0 && leg < params::buffers::TRIANGLE_LEGS) {
            req_.legs_filled |= (1 << leg);
            req_.leg_fill_prices[leg] = price;
            req_.leg_fill_qtys[leg] = qty;
        }
        return *this;
    }

    const unwind_request_t& build() const { return req_; }

private:
    unwind_request_t req_;
};

}  // namespace unwind

#endif  // __cplusplus
#endif  // BURST_UNWIND_EXECUTOR_H
