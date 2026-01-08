#pragma once
// TradingBot internal types and helpers - shared between trading_bot*.cpp files
// NOT for external use - include trading_bot.h for public API

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdbool.h>
#include <math.h>
#include <stdint.h>
#include <string>

#include "bot/trading_bot.h"
#include "utils/units.h"
#include "utils/math_utils.h"
#include "runtime/runtime.h"
#include "utils/ticks.h"
#include "venue/venue_symbol_normalizer.h"
#include "risk/risk_controller.h"
#include "risk/balance_cache.h"
#include "venue/venue_types.h"
#include "execution/order_executor.h"
#include "logging/trade_log.h"
#include "utils/logger.h"
#include "config/params.h"
// exit_executor.h removed - unwind uses direct sync exits in trading_bot_async.cpp

// Venue health check (implemented in Run.cpp)
extern "C" bool venue_is_healthy(int venue_id);

// =============================================================================
// Constants
// =============================================================================
static const size_t DEPTH_LEVELS = params::buffers::DEPTH_LEVELS;

// =============================================================================
// Quote Staleness Check
// =============================================================================
inline bool is_quote_stale(uint64_t ts, uint64_t now_cycles, uint64_t max_age_cycles,
                           uint64_t *out_age_cycles) {
    if (max_age_cycles == 0 || ts == 0) {
        if (out_age_cycles) *out_age_cycles = 0;
        return false;
    }
    uint64_t age_cycles = (now_cycles >= ts) ? (now_cycles - ts) : 0;
    if (out_age_cycles) *out_age_cycles = age_cycles;
    return age_cycles > max_age_cycles;
}

// =============================================================================
// Currency/Symbol Helpers
// =============================================================================
inline bool is_usd_stable(const char *ccy) {
    if (!ccy) return false;
    static const char *STABLES[] = {"USD", "USDT", "USDC", "BUSD", "FDUSD", "TUSD",
                                    "USDP", "USDG", "GUSD", "PYUSD"};
    for (const char *s : STABLES) {
        if (strcmp(ccy, s) == 0)
            return true;
    }
    return false;
}

inline int find_ccy_idx(runtime_ctx *rt, const char *ccy) {
    if (!rt || !ccy)
        return -1;
    int n = runtime_ccy_count(rt);
    for (int i = 0; i < n; ++i) {
        const char *name = runtime_ccy_at(rt, i);
        if (name && strcmp(name, ccy) == 0)
            return i;
    }
    return -1;
}

inline int idx_of_ccy(runtime_ctx *rt, const char *ccy) {
    return find_ccy_idx(rt, ccy);
}

inline const char *bot_venue_name(const TradingBot *bot) {
    if (!bot || !bot->venue || !bot->venue->name)
        return "unknown";
    return bot->venue->name;
}

// =============================================================================
// Instrument Cache Helpers
// =============================================================================
inline instr_cache_entry *cache_slot(TradingBot *bot, int from_idx, int to_idx) {
    if (!bot || !bot->pair_cache || from_idx < 0 || to_idx < 0 ||
        from_idx >= bot->n_ccy || to_idx >= bot->n_ccy)
        return NULL;
    return &bot->pair_cache[(size_t)from_idx * (size_t)bot->n_ccy + (size_t)to_idx];
}

int cached_instrument(TradingBot *bot, int from_idx, int to_idx,
                      char *out_instr, size_t out_sz, int *out_inverted);
const char *venue_symbol(const TradingBot *bot, const char *canonical, int inverted);
const char *get_venue_symbol(const TradingBot *bot, const char *instrument, int inverted);

// =============================================================================
// Quote/Edge Helpers (for async execution)
// =============================================================================
bool async_get_bid_checked(TradingBot *bot, int from_idx, int to_idx, double *out_bid);
bool async_edge_recheck_two_legs(TradingBot *bot, int from_idx, int mid_idx, int to_idx,
                                  double amount_from, double start_amount, double *out_edge_bps);
bool async_edge_recheck_one_leg(TradingBot *bot, int from_idx, int to_idx,
                                 double amount_from, double start_amount, double *out_edge_bps);

// =============================================================================
// Balance Management
// =============================================================================
bool reserve_balance_for_leg(const TradingBot *bot,
                              int from_idx,
                              int inverted,
                              double qty,
                              double price,
                              double step_size,
                              double *out_reserved_amt,
                              const char **out_ccy);

void finalize_balance_for_leg(const TradingBot *bot,
                               int from_idx,
                               int inverted,
                               double reserved_amt,
                               const order_result_t *result);

// =============================================================================
// USD Estimation
// =============================================================================
bool estimate_start_usd(TradingBot *bot, double amount, double *out_usd);

// =============================================================================
// Trade Logging
// =============================================================================
void emit_trade_log(const TradingBot *bot, trade_log_type_t type,
                     int mid_idx, int end_idx,
                     double start_amt, double final_amt,
                     double edge_bps, int route_id, bool is_async);

// =============================================================================
// Depth Fetching
// =============================================================================
int fetch_depth_snapshot(const TradingBot *bot, const char *instrument, int inverted,
                          depth_snapshot_t *out);

// =============================================================================
// Async Leg Helpers
// =============================================================================
int async_plan_leg(TradingBot *bot, int from_idx, int to_idx, double amount_from,
                    tri_leg_result_t *out, uint64_t now_cycles = 0);
double async_filled_recv(const tri_leg_result_t *leg);
double async_net_recv(const tri_leg_result_t *leg, double fee_bps);
double async_spent_amount(const tri_leg_result_t *leg);
order_handle_t* async_submit_leg(TradingBot *bot, tri_leg_result_t *leg, const char *label);
int async_check_order(TradingBot *bot, order_handle_t *handle,
                       tri_leg_result_t *leg, const char *label);

// =============================================================================
// Execution Context Management
// =============================================================================
tri_execution_t* create_tri_execution(TradingBot *bot, int mid_idx, int end_idx,
                                       int leg1_inv, int leg2_inv, int leg3_inv,
                                       int route_id, double edge_bps);
void free_tri_execution(tri_execution_t* exec);
