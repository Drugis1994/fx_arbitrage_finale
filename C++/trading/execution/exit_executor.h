// trading/exit_executor.h - Exit path finding and execution for unwinding positions
#pragma once

#include <stdint.h>
#include <stddef.h>
#include "execution/depth_simulator.h"
#include "risk/risk_controller.h"  // For exit_execution_result_t, EXIT_ERR_* macros

#ifdef __cplusplus
extern "C" {
#endif

// ============================================================================
// EXIT EXECUTOR API
// ============================================================================

// Find and execute the best exit path from a stuck currency back to start currency.
// Uses depth simulation to rank paths, then executes the best one.
//
// @param bot          Trading bot (TradingBot*) with venue, runtime, and instrument registry
// @param stuck_ccy    Currency index we're stuck holding
// @param holding_qty  Amount we're holding in stuck_ccy
// @return             Execution result with final quantity and error info
exit_execution_result_t exit_find_and_execute_best(
    void *bot,
    int stuck_ccy,
    double holding_qty);

// Check if a quote timestamp is fresh enough for exit execution
// Uses the bot's max_snap_age_ms or max_data_gap_ms config
int exit_quote_is_fresh(const void *bot, uint64_t ts_ns);

// Get the maximum quote age in milliseconds for exit execution
double exit_get_max_quote_age_ms(const void *bot);

#ifdef __cplusplus
}
#endif
