#pragma once
#include <stdint.h>
#include <stddef.h>
#include <stdbool.h>
#include "core/config/params.h"
#include "runtime/runtime.h"
#include "registry/instrument_registry.h"
#include "risk/risk_controller.h"  // includes venue_stream.h
#include "utils/ticks.h"

#ifdef __cplusplus
extern "C"
{
#endif

    typedef struct
    {
        uint64_t last_decision_cycles;  // cycles
    } TradeThrottle;

    typedef struct instr_cache_entry
    {
        char instrument[params::buffers::PAIR_STR_SIZE];
        uint8_t len;       // Cached strlen to avoid linear scan on hot path
        int8_t inverted;
        int8_t valid;
        int8_t _pad;       // Alignment padding
    } instr_cache_entry;

    typedef struct
    {
        double min_edge_bps;
        double max_edge_bps;
        double max_notional_start;
        double max_slip_bps;
        double max_snap_age_ms;           // drop routes if snapshot older than this
        double max_ingest_to_decision_ms; // drop routes if latency exceeds this
        double max_order_latency_ms;      // drop/flag if venue RTT exceeds this
        double max_data_gap_ms;           // pause trading if no data/heartbeat
        uint64_t decision_min_interval_ns;
        bool print_decisions;
        bool print_leg_details;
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
        char instrument[params::buffers::PAIR_STR_SIZE];
        const char* side;
        double planned_units;
        double planned_price;
        int inverted;
        double step_size;
        int from_idx;
        int to_idx;
        double reserved_amount;
        int balance_reserved;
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
        int route_id;
        double edge_bps;
        double start_amount;

        // Timing
        uint64_t start_cycles;     // cycles
        uint64_t l1_start_cycles;  // cycles
        uint64_t l2_start_cycles;  // cycles
        uint64_t l3_start_cycles;  // cycles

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
        bool trading_enabled;  // Gate new executions (fail-closed startup/reconcile)
        risk_ctx *risk_context;  // Per-bot risk state (eliminates global state conflicts)

        // Async execution state machine
        tri_execution_t embedded_tri; // Embedded execution context (no heap alloc)
        tri_execution_t* active_tri;  // Points to embedded_tri when active, NULL when idle

        // Cached fees (avoid runtime callback overhead)
        double cached_taker_fee_bps;

        // Cached cycle thresholds (precomputed at init)
        struct {
            tick_time_t max_quote_age_cycles;
            tick_time_t max_result_age_cycles;
            tick_time_t max_snap_age_cycles;
            tick_time_t max_ingest_to_decision_cycles;
            tick_time_t max_order_latency_cycles;
            tick_time_t max_data_gap_cycles;
            tick_time_t decision_min_interval_cycles;
            tick_time_t order_timeout_cycles;
        } timing;

        // Pre-allocated depth snapshot arrays (eliminates 3x calloc per trade)
        // Arrays are allocated once in trading_bot_init, reused in find_optimal_size
        depth_level_t *depth_bids_cache[params::buffers::DEPTH_CACHE_ARRAYS];
        depth_level_t *depth_asks_cache[params::buffers::DEPTH_CACHE_ARRAYS];
    } TradingBot;

    TradingConfig trading_config_default(void);
    int trading_bot_init(TradingBot *bot, runtime_ctx *rt, const char *start_ccy, const TradingConfig *cfg_opt,
                         venue_stream_t *venue, int venue_id,
                         instrument_registry *ireg);
    void trading_bot_cleanup(TradingBot *bot);  // Must call before bot goes out of scope
    size_t trading_bot_step(TradingBot *bot);
    int trading_bot_try_execute(TradingBot *bot, const result_t *r, uint64_t now_cycles); // cycles
    void trading_bot_set_trading_enabled(TradingBot *bot, bool enabled);
    bool trading_bot_is_trading_enabled(const TradingBot *bot);

    // ============================================================================
    // ASYNC EXECUTION API
    // ============================================================================

    // Start async triangle execution (non-blocking)
    // Returns: 1 if execution started, 0 if rejected (bot busy or validation failed)
    int trading_bot_start_triangle_async(TradingBot *bot, int mid_idx, int end_idx,
                                          int leg1_inv, int leg2_inv, int leg3_inv,
                                          int route_id, double edge_bps);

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
