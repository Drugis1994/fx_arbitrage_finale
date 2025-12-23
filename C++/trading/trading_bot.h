#pragma once
#include <stdint.h>
#include <stddef.h>
#include <stdbool.h>
#include "runtime.h"
#include "instrument_registry.h"
#include "risk_controller.h"  // includes venue_stream.h

#ifdef __cplusplus
extern "C"
{
#endif

    typedef struct
    {
        uint64_t last_decision_ns;
    } TradeThrottle;

    typedef struct instr_cache_entry
    {
        char instrument[32];
        int inverted;
        int valid;
    } instr_cache_entry;

    typedef struct
    {
        double min_edge_bps;
        double max_notional_start;
        double max_slip_bps;
        double max_snap_age_ms;           // drop routes if snapshot older than this
        double max_ingest_to_decision_ms; // drop routes if latency exceeds this
        double max_order_latency_ms;      // drop/flag if venue RTT exceeds this
        double max_data_gap_ms;           // pause trading if no data/heartbeat
        uint64_t decision_min_interval_ns;
        bool print_decisions;
        int max_concurrent_orders;
        double daily_loss_limit;
        int max_consecutive_fails;
        int max_consecutive_slow;
        double max_exit_cost_bps;
        double depth_factor;
        uint64_t order_timeout_ns;
        double max_exit_slip_bps;
        double min_order_size_usd;
        double min_balance_buffer;
    } TradingConfig;

    typedef enum
    {
        BOT_STATE_IDLE = 0,
        BOT_STATE_PLAN,
        BOT_STATE_EXEC,
        BOT_STATE_UNWIND
    } BotState;

    // ============================================================================
    // ASYNC TRIANGLE EXECUTION - State Machine
    // ============================================================================

    typedef enum {
        TRI_STATE_IDLE = 0,       // No active execution
        TRI_STATE_L1_PENDING,     // L1 order sent, waiting for fill
        TRI_STATE_L1_DONE,        // L1 filled, ready to plan L2
        TRI_STATE_L2_PENDING,     // L2 order sent, waiting for fill
        TRI_STATE_L2_DONE,        // L2 filled, ready to plan L3
        TRI_STATE_L3_PENDING,     // L3 order sent, waiting for fill
        TRI_STATE_COMPLETE,       // All legs filled successfully
        TRI_STATE_UNWIND,         // Unwinding due to failure
        TRI_STATE_ABORT           // Aborted, cleanup done
    } tri_state_t;

    // Leg execution result (same as leg_exec_t but exposed for state machine)
    typedef struct {
        char instrument[32];
        const char* side;
        double planned_units;
        double planned_price;
        int inverted;
        double step_size;
        // Fill result
        double fill_size;
        double fill_price;
        double rtt_ms;
        double slip_bps;
        int rc;  // 0 = success
    } tri_leg_result_t;

    // Forward declare order_handle_t
    struct order_handle_t;

    // Async triangle execution context
    typedef struct tri_execution_t {
        tri_state_t state;

        // Triangle parameters
        int start_idx;
        int mid_idx;
        int end_idx;
        int leg1_inv;
        int leg2_inv;
        int leg3_inv;
        double start_amount;

        // Timing
        uint64_t start_ns;
        uint64_t l1_start_ns;
        uint64_t l2_start_ns;
        uint64_t l3_start_ns;

        // Current pending order
        struct order_handle_t* pending_order;

        // Leg results
        tri_leg_result_t l1;
        tri_leg_result_t l2;
        tri_leg_result_t l3;

        // Exit planning (pre-computed)
        triangle_exits_t exits;

        // Error tracking
        const char* error_msg;
        int error_code;

        // Callback when complete (optional)
        void (*on_complete)(struct tri_execution_t* exec, void* user);
        void* user_data;
    } tri_execution_t;

    // CircuitBreaker and LatencyStats removed - delegated to risk_controller API

    typedef struct
    {
        runtime_ctx *rt;
        int start_idx;
        int n_ccy;
        struct instr_cache_entry *pair_cache; // cached instrument/inversion per (from,to)
        venue_stream_t *venue; // selected execution venue (event-driven interface)
        int venue_id;
        instrument_registry *ireg; // canonical <-> venue symbol mapping
        TradingConfig cfg;
        TradeThrottle throttle;
        BotState state;
        risk_ctx *risk_context;  // Per-bot risk state (eliminates global state conflicts)

        // Async execution state machine (Phase 2)
        tri_execution_t* active_tri;  // Currently executing triangle (NULL if idle)
        bool use_async_execution;     // Enable async path (default: false for backwards compat)
    } TradingBot;

    TradingConfig trading_config_default(void);
    int trading_bot_init(TradingBot *bot, runtime_ctx *rt, const char *start_ccy, const TradingConfig *cfg_opt,
                         venue_stream_t *venue, int venue_id,
                         instrument_registry *ireg);
    size_t trading_bot_step(TradingBot *bot);

    // ============================================================================
    // ASYNC EXECUTION API (Phase 2)
    // ============================================================================

    // Enable/disable async execution mode
    void trading_bot_set_async(TradingBot *bot, bool enable);

    // Start async triangle execution (non-blocking)
    // Returns: 1 if execution started, 0 if rejected (bot busy or validation failed)
    int trading_bot_start_triangle_async(TradingBot *bot, int mid_idx, int end_idx,
                                          int leg1_inv, int leg2_inv, int leg3_inv);

    // Tick the state machine - call on every market data update
    // Returns: current state (TRI_STATE_IDLE when complete or no active execution)
    tri_state_t trading_bot_tick_async(TradingBot *bot);

    // Check if bot has active async execution
    bool trading_bot_is_executing(const TradingBot *bot);

    // Get current async execution context (NULL if idle)
    const tri_execution_t* trading_bot_get_execution(const TradingBot *bot);

#ifdef __cplusplus
}
#endif
