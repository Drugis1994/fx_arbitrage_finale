#pragma once
#include <stdint.h>
#include <stddef.h>
#include <stdbool.h>
#include "venue/venue_stream.h"
#include "utils/error_codes.h"
#include "execution/depth_simulator.h"

#ifdef __cplusplus
extern "C"
{
#endif

    // Snapshot pool forward declaration
    typedef struct snapshot_pool snapshot_pool_t;

    // ============================================================================
    // RISK CONFIGURATION
    // ============================================================================

    typedef struct
    {
        // Position limits
        double max_notional_per_leg;
        int max_concurrent_orders;

        // Edge/profit thresholds
        double min_edge_bps;
        double max_edge_bps;      // 0 = disabled (filter extreme edges)
        double daily_loss_limit;

        // Slippage control
        double max_slip_bps;

        // Latency/staleness limits
        double max_order_latency_ms;
        double max_data_gap_ms;
        double max_snap_age_ms;

        // Circuit breaker
        int max_consecutive_fails;
        int max_consecutive_slow;

        // Exit planning
        double max_exit_cost_bps;   // max acceptable exit cost (default 50)

        // Sizing
        double depth_factor;        // conservative depth usage (default 0.7)

        // Throttle
        uint64_t throttle_ns;       // min interval between trades (default 1ms)

        // Order execution
        uint64_t order_timeout_ns;  // max wait for order fill (default 5s)
        double max_exit_slip_bps;   // max slippage for exit orders (default 100)

        // Pre-trade validation
        double min_order_size_usd;  // minimum order size in USD equivalent (default 10)
        double min_balance_buffer;  // keep this much buffer (% of order), default 0.01 (1%)
    } RiskConfig;

    // ============================================================================
    // RISK CONTEXT (opaque struct, eliminates global state)
    // ============================================================================

    // Opaque context struct - internal implementation in C++
    typedef struct risk_ctx risk_ctx;

    // Context creation/destruction
    risk_ctx* risk_ctx_create(const RiskConfig *cfg);
    void risk_ctx_destroy(risk_ctx *ctx);

    // Get config from context
    RiskConfig risk_ctx_get_config(const risk_ctx *ctx);

    // ============================================================================
    // SYMBOL LIMITS (LOT_SIZE / MIN_NOTIONAL - Binance Exchange Filters)
    // Forward declared here because context-aware API uses them
    // ============================================================================

    // Per-symbol trading limits (from exchange info)
    typedef struct symbol_limits_t {
        double min_qty;         // LOT_SIZE minQty
        double max_qty;         // LOT_SIZE maxQty
        double step_size;       // LOT_SIZE stepSize - qty must be multiple of this
        double min_notional;    // MIN_NOTIONAL - qty * price must be >= this
        int price_precision;    // decimal places for price
        int qty_precision;      // decimal places for quantity
    } symbol_limits_t;

    // ============================================================================
    // EXIT PLANNING TYPES (forward declared for context-aware API)
    // ============================================================================

    typedef struct exit_analysis
    {
        double direct_cost_bps;      // L1-based cost estimate
        double via_cost_bps;         // L1-based cost via alternate route
        int via_ccy;                 // currency index for via route (-1 if none)
        int use_via;                 // 1 if via route is better (L1-based)

        // Depth-based analysis (more accurate for actual execution)
        double direct_final_qty;     // expected final qty via direct path
        double via_final_qty;        // expected final qty via alternate path
        double direct_edge_bps;      // edge (can be negative = loss)
        double via_edge_bps;         // edge via alternate path
        int best_path;               // 0=direct, 1=via, based on depth analysis
    } exit_analysis_t;

    typedef struct triangle_exits
    {
        exit_analysis_t from_mid;
        exit_analysis_t from_end;
        double max_exit_cost_bps;
        uint64_t computed_ns;
        int valid;
        int start_ccy, mid_ccy, end_ccy;  // stored for execute_exit
    } triangle_exits_t;

    // ============================================================================
    // CONTEXT-AWARE RISK API (per-bot isolation)
    // ============================================================================

    // --- Setup (call during bot init) ---
    void risk_ctx_set_runtime(risk_ctx *ctx, struct runtime_ctx *rt, int venue_id, int start_ccy, double fee_bps);
    void risk_ctx_set_venue(risk_ctx *ctx, venue_stream_t *venue);

    // --- Pre-trade Checks ---
    bool risk_ctx_check_notional(risk_ctx *ctx, double notional);
    bool risk_ctx_check_edge(risk_ctx *ctx, double edge_bps);
    bool risk_ctx_check_slip(risk_ctx *ctx, double plan_px, double fill_px);
    bool risk_ctx_check_min_notional(risk_ctx *ctx, const char *symbol, double qty, double price);

    // --- Symbol Limits ---
    void risk_ctx_set_symbol_limits(risk_ctx *ctx, const char *symbol, const symbol_limits_t *limits);
    symbol_limits_t risk_ctx_get_symbol_limits(risk_ctx *ctx, const char *symbol);

    // --- Order Lifecycle ---
    void risk_ctx_order_sent(risk_ctx *ctx);
    void risk_ctx_order_done(risk_ctx *ctx, double realized_pnl);
    void risk_ctx_order_cancel(risk_ctx *ctx);

    // --- Kill Switch ---
    void risk_kill_switch_trigger(const char *reason);
    bool risk_kill_switch_active(void);
    const char* risk_kill_switch_reason(void);
    void risk_kill_switch_reset(void);

    // --- Circuit Breaker ---
    void risk_ctx_record_fail(risk_ctx *ctx);
    void risk_ctx_record_slow(risk_ctx *ctx, double rtt_ms);
    void risk_ctx_record_success(risk_ctx *ctx);
    arb_error_t risk_ctx_circuit_check(risk_ctx *ctx);
    bool risk_ctx_circuit_tripped(risk_ctx *ctx);

    // --- Triangle Validation ---
    arb_error_t risk_ctx_quotes_check(risk_ctx *ctx, int mid_ccy, int end_ccy, int *out_failed_leg);
    arb_error_t risk_ctx_data_fresh_check(risk_ctx *ctx, int mid_ccy, int end_ccy, int *out_stale_leg);
    arb_error_t risk_ctx_validate_triangle_check(risk_ctx *ctx, int mid_ccy, int end_ccy, arb_error_info_t *out_info);

    // --- Exit Planning ---
    triangle_exits_t risk_ctx_plan_exits(risk_ctx *ctx, int mid_ccy, int end_ccy);
    bool risk_ctx_should_abort(risk_ctx *ctx, const triangle_exits_t *plan, int leg_completed);
    double risk_ctx_exit_cost(risk_ctx *ctx, const triangle_exits_t *plan, int leg_completed);

    // --- Throttle ---
    arb_error_t risk_ctx_can_trade_check(risk_ctx *ctx, uint64_t now_ns);
    void risk_ctx_mark_traded(risk_ctx *ctx, uint64_t now_ns);

    // --- Combined Gate ---
    arb_error_t risk_ctx_pre_execute_check(risk_ctx *ctx, int mid_ccy, int end_ccy, uint64_t now_ns, arb_error_info_t *out_info);
    bool risk_ctx_pre_execute(risk_ctx *ctx, int mid_ccy, int end_ccy, uint64_t now_ns);

    // --- Post-Leg Tracking ---
    void risk_ctx_post_leg(risk_ctx *ctx, int leg_num, double rtt_ms, double slip_bps, bool success);

    // ============================================================================
    // EXIT PLANNING (Smart unwind for failed legs)
    // Depth simulation functions are in depth_simulator.h
    // ============================================================================

    // Forward declarations
    struct runtime_ctx;

    // Depth-aware exit planning (uses actual orderbook depth)
    // Call this with the actual qty you're holding to get accurate exit analysis
    void risk_analyze_exit_with_depth(
        triangle_exits_t *plan,
        int stuck_at_leg,              // 1 = holding MID, 2 = holding END
        double holding_qty,            // qty we're holding in that currency
        double fee_bps,                // fee per leg (bps)
        depth_snapshot_t *snap_mid_start,   // MID→START orderbook (can be NULL)
        depth_snapshot_t *snap_end_start,   // END→START orderbook (can be NULL)
        depth_snapshot_t *snap_mid_end,     // MID→END orderbook (can be NULL)
        depth_snapshot_t *snap_end_mid      // END→MID orderbook (can be NULL)
    );

    // Execute the best exit path based on depth analysis
    // Returns: 0=direct executed, 1=via executed, -1=failed
    typedef struct exit_execution_result {
        int path_used;               // 0=direct, 1=via
        double final_qty;            // what we got back to start currency
        double loss_bps;             // loss relative to original position
        int success;                 // 1=ok, 0=failed
        int error_code;              // 0=ok, negative=error (see EXIT_ERR_*)
        double fill_price;           // actual fill price (for slippage calc)
        double expected_price;       // expected price from simulation
        double slippage_bps;         // actual slippage experienced
        uint64_t execution_ns;       // total execution time in nanoseconds
    } exit_execution_result_t;

    // Exit execution error codes
    #define EXIT_ERR_OK             0
    #define EXIT_ERR_NO_PATH       -1   // No valid exit path found
    #define EXIT_ERR_NO_VENUE      -2   // Venue not available
    #define EXIT_ERR_TIMEOUT       -3   // Order placement timed out
    #define EXIT_ERR_REJECTED      -4   // Order rejected by venue
    #define EXIT_ERR_PARTIAL       -5   // Partial fill (incomplete)
    #define EXIT_ERR_SLIPPAGE      -6   // Slippage exceeded threshold
    #define EXIT_ERR_FILL_MISMATCH -7   // Fill doesn't match order


    // ============================================================================
    // EXIT PATH FINDING
    // Types and depth_find_all_exit_paths are in depth_simulator.h
    // ============================================================================

    // Symbol lookup callback for exit execution
    // Returns venue symbol for trading from_ccy -> to_ccy
    // out_side: "buy" or "sell"
    // Returns NULL if no tradeable pair exists
    typedef const char* (*get_exit_symbol_fn)(
        int from_ccy, int to_ccy,
        const char **out_side,
        void *user_data
    );

    // Backwards compatibility alias for risk_find_all_exit_paths
    // Use depth_find_all_exit_paths from depth_simulator.h instead
    #define risk_find_all_exit_paths depth_find_all_exit_paths

#ifdef __cplusplus
}
#endif
