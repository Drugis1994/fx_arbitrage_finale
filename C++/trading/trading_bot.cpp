/**
 * trading_bot.cpp - Thin Client for Triangular Arbitrage
 *
 * ARCHITECTURE: Thin Client / Fat Library
 * - All risk logic delegated to risk_controller (fat library)
 * - This file only handles: execution, venue I/O, instrument mapping
 *
 * FLOW:
 * 1. trading_bot_init() → risk_set_runtime(), risk_set_venue()
 * 2. trading_bot_step() → risk_pre_execute() gate → execute_triangle()
 * 3. execute_triangle() → risk_plan_exits() → place legs → risk_post_leg()
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdbool.h>
#include <math.h>
#include <stdint.h>
#include "units.h"
#include <string>

#include "trading_bot.h"
#include "runtime.h"
#include "ticks.h"
#include "venue_symbol_normalizer.h"
#include "risk_controller.h"
#include "balance_cache.h"
#include "venue_types.h"
#include "order_executor.h"

// ============================================================================
// HELPERS (minimal - only what can't be in fat library)
// ============================================================================

static int idx_of_ccy(runtime_ctx *rt, const char *ccy)
{
    if (!rt || !ccy)
        return -1;
    int n = runtime_ccy_count(rt);
    for (int i = 0; i < n; ++i)
    {
        const char *c = runtime_ccy_at(rt, i);
        if (c && strcmp(c, ccy) == 0)
            return i;
    }
    return -1;
}

// ============================================================================
// CONFIG
// ============================================================================

TradingConfig trading_config_default(void)
{
    return TradingConfig{
        .min_edge_bps = -9999.0,
        .max_notional_start = 5000.0,
        .max_slip_bps = 9999.0,
        .max_snap_age_ms = 0.0,
        .max_ingest_to_decision_ms = 0.0,
        .max_order_latency_ms = 0.0,
        .max_data_gap_ms = 0.0,
        .decision_min_interval_ns = 1ULL * 1000000ULL,
        .print_decisions = true,
        .max_concurrent_orders = 5,
        .daily_loss_limit = -500.0,
        .max_consecutive_fails = 3,
        .max_consecutive_slow = 3,
        .max_exit_cost_bps = 50.0,
        .depth_factor = 0.7,
        .order_timeout_ns = 5000000000ULL,
        .max_exit_slip_bps = 100.0,
        .min_order_size_usd = 10.0,
        .min_balance_buffer = 0.01};
}

// ============================================================================
// INSTRUMENT CACHE (venue-specific, stays in bot)
// ============================================================================

static instr_cache_entry *cache_slot(TradingBot *bot, int from_idx, int to_idx)
{
    if (!bot || !bot->pair_cache || from_idx < 0 || to_idx < 0 ||
        from_idx >= bot->n_ccy || to_idx >= bot->n_ccy)
        return NULL;
    return &bot->pair_cache[(size_t)from_idx * (size_t)bot->n_ccy + (size_t)to_idx];
}

static int cached_instrument(TradingBot *bot, int from_idx, int to_idx,
                             char *out_instr, size_t out_sz, int *out_inverted)
{
    instr_cache_entry *slot = cache_slot(bot, from_idx, to_idx);
    if (!slot)
        return 0;

    if (slot->valid)
    {
        strncpy(out_instr, slot->instrument, out_sz);
        out_instr[out_sz - 1] = '\0';
        if (out_inverted)
            *out_inverted = slot->inverted;
        return 1;
    }

    int inverted = 0;
    if (!runtime_find_streamed_pair(bot->rt, from_idx, to_idx, out_instr, out_sz, &inverted))
        return 0;

    strncpy(slot->instrument, out_instr, sizeof(slot->instrument) - 1);
    slot->inverted = inverted;
    slot->valid = 1;
    if (out_inverted)
        *out_inverted = inverted;
    return 1;
}

// ============================================================================
// LEG PLANNING & EXECUTION (venue I/O, stays in bot)
// ============================================================================

typedef struct
{
    char instrument[32];
    const char *side;
    double units;
    double recv_est;
    double plan_px;
    int inverted;
    double step_size;  // Cached for hot path - avoids hash lookup in place_leg()
} leg_plan_t;

typedef struct
{
    leg_plan_t plan;
    venue_fill_t fill;
} leg_exec_t;

static int plan_leg(TradingBot *bot, int from_idx, int to_idx, double amount_from, leg_plan_t *out)
{
    if (!bot || !out || amount_from <= 0.0)
        return 0;

    int inverted = 0;
    if (!cached_instrument(bot, from_idx, to_idx, out->instrument, sizeof(out->instrument), &inverted))
        return 0;
    out->inverted = inverted;

    // Cache step_size for hot path (avoids hash lookup in place_leg)
    symbol_limits_t lim = risk_ctx_get_symbol_limits(bot->risk_context, out->instrument);
    out->step_size = lim.step_size > 0.0 ? lim.step_size : 1e-8;

    double bid = NAN, ask = NAN;
    uint64_t ts = 0;
    if (!runtime_venue_best(bot->rt, bot->venue_id, from_idx, to_idx, &bid, &ask, &ts))
        return 0;

    // === SAFETY: Stale quote validation ===
    // Reject quotes older than max_snap_age_ms to avoid trading on stale data
    if (bot->cfg.max_snap_age_ms > 0.0 && ts > 0)
    {
        uint64_t now = ticks_now_ns();
        double age_ms = (double)(now - ts) / 1e6;
        if (age_ms > bot->cfg.max_snap_age_ms)
        {
            fprintf(stderr, "  plan_leg: quote too old (%.1fms > %.1fms max) for %s\n",
                    age_ms, bot->cfg.max_snap_age_ms, out->instrument);
            return 0;
        }
    }

    if (inverted == 0)
    {
        if (!(bid > 0.0))
            return 0;
        out->side = "sell";
        out->units = amount_from;  // Keep raw fractional - round in place_leg()
        out->recv_est = out->units * bid;
        out->plan_px = bid;
    }
    else
    {
        if (!(ask > 0.0))
            return 0;
        out->side = "buy";
        out->units = amount_from / ask;  // Keep raw fractional - round in place_leg()
        out->recv_est = out->units;
        out->plan_px = ask;
    }
    return out->units > 0.0 ? 1 : 0;
}

static const char *venue_symbol(const TradingBot *bot, const char *canonical, int inverted)
{
    if (!bot || !canonical)
        return NULL;
    const char *venue_sym = instrument_to_venue_dir(bot->ireg, bot->venue_id, canonical, inverted);
    if (venue_sym)
        return venue_sym;

    // Fallback to alias
    if (bot->venue && bot->venue->name)
    {
        static thread_local char buf[64];
        std::string alt = sym_to_venue(canonical, bot->venue->name);
        if (!alt.empty() && alt != canonical)
        {
            strncpy(buf, alt.c_str(), sizeof(buf) - 1);
            return buf;
        }
    }
    return NULL;
}

// ============================================================================
// DEPTH VALIDATION (pre-execution VWAP check)
// ============================================================================

static const size_t DEPTH_LEVELS = 20;

static int fetch_depth_snapshot(const TradingBot *bot, const char *instrument, int inverted,
                                 depth_snapshot_t *out)
{
    if (!bot || !bot->venue || !bot->venue->get_depth_snapshot || !out)
        return 0;

    char canon[64];
    instrument_canonicalize(instrument, canon, sizeof(canon));
    const char *venue_sym = venue_symbol(bot, canon, inverted);
    if (!venue_sym)
        return 0;

    // Allocate if needed
    if (!out->bids || !out->asks)
    {
        out->bids = (depth_level_t *)calloc(DEPTH_LEVELS, sizeof(depth_level_t));
        out->asks = (depth_level_t *)calloc(DEPTH_LEVELS, sizeof(depth_level_t));
        out->max_bids = DEPTH_LEVELS;
        out->max_asks = DEPTH_LEVELS;
    }

    // Fetch from venue (venue uses venue_depth_level_t, we use depth_level_t - same layout)
    size_t n_bids = 0, n_asks = 0;
    int rc = bot->venue->get_depth_snapshot(
        bot->venue, venue_sym,
        (venue_depth_level_t *)out->bids, &n_bids,
        (venue_depth_level_t *)out->asks, &n_asks,
        DEPTH_LEVELS);

    if (rc != 0)
        return 0;

    out->n_bids = n_bids;
    out->n_asks = n_asks;
    out->ready = (n_bids > 0 && n_asks > 0) ? 1 : 0;
    out->ts_ns = ticks_now_ns();
    strncpy(out->pair, canon, sizeof(out->pair) - 1);

    return out->ready;
}

static void free_depth_snapshot(depth_snapshot_t *snap)
{
    if (snap)
    {
        free(snap->bids);
        free(snap->asks);
        memset(snap, 0, sizeof(*snap));
    }
}

// Find optimal trade size based on order book depth
// Returns: optimal starting quantity (0 if no profitable trade possible)
// Populates out_result with simulation at optimal size
static double find_optimal_size(TradingBot *bot,
                                 const char *instr1, const char *instr2, const char *instr3,
                                 int leg1_inv, int leg2_inv, int leg3_inv,
                                 double max_qty, double min_qty, double min_edge_bps,
                                 depth_result_t *out_result)
{
    if (!bot)
        return 0.0;

    depth_snapshot_t snap1 = {0}, snap2 = {0}, snap3 = {0};
    double optimal_qty = 0.0;
    double fee_bps = (bot->venue && bot->venue->get_taker_fee_bps)
                         ? bot->venue->get_taker_fee_bps(bot->venue)
                         : 10.0;

    // Fetch depth for all 3 legs
    if (!fetch_depth_snapshot(bot, instr1, leg1_inv, &snap1))
    {
        fprintf(stderr, "  Depth fetch failed for L1: %s\n", instr1);
        goto cleanup;
    }
    if (!fetch_depth_snapshot(bot, instr2, leg2_inv, &snap2))
    {
        fprintf(stderr, "  Depth fetch failed for L2: %s\n", instr2);
        goto cleanup;
    }
    if (!fetch_depth_snapshot(bot, instr3, leg3_inv, &snap3))
    {
        fprintf(stderr, "  Depth fetch failed for L3: %s\n", instr3);
        goto cleanup;
    }

    // Find maximum size that maintains edge above threshold
    optimal_qty = depth_find_max_size(
        &snap1, &snap2, &snap3,
        leg1_inv, leg2_inv, leg3_inv,
        fee_bps,
        min_edge_bps,
        max_qty,
        min_qty,
        out_result);

    if (optimal_qty > 0.0 && out_result)
    {
        printf("  Depth: optimal_size=%.2f edge=%.2fbps (L1=%.6f L2=%.6f L3=%.6f)\n",
               optimal_qty, out_result->realized_edge_bps,
               out_result->vwap_leg1, out_result->vwap_leg2, out_result->vwap_leg3);
    }
    else
    {
        fprintf(stderr, "  Depth: no profitable size found (min_edge=%.2fbps)\n", min_edge_bps);
    }

cleanup:
    free_depth_snapshot(&snap1);
    free_depth_snapshot(&snap2);
    free_depth_snapshot(&snap3);
    return optimal_qty;
}

static int place_leg(const TradingBot *bot, const leg_plan_t *leg, leg_exec_t *exec,
                     const char *label, double *out_rtt_ms, double *out_slip_bps)
{
    if (!bot || !bot->venue || !leg || !leg->instrument[0] || !(leg->units > 0.0))
        return -1;

    if (exec)
    {
        memset(exec, 0, sizeof(*exec));
        exec->plan = *leg;
    }

    char canon[64];
    instrument_canonicalize(leg->instrument, canon, sizeof(canon));
    const char *venue_instr = venue_symbol(bot, canon, leg->inverted);
    if (!venue_instr)
    {
        fprintf(stderr, "  %s: missing venue symbol for %s\n", label, canon);
        return -2;
    }

    // Build order request with all validation parameters
    order_request_t req = {};
    req.venue = bot->venue;
    req.symbol = venue_instr;
    req.side = leg->side;
    req.qty = leg->units;
    req.type = ORDER_TYPE_MARKET;
    req.step_size = leg->step_size;
    req.plan_price = leg->plan_px;
    req.max_slip_bps = bot->cfg.max_slip_bps;

    // Execute order via centralized order executor
    order_result_t result = order_execute(&req);

    if (out_rtt_ms)
        *out_rtt_ms = result.rtt_ms;

    if (out_slip_bps)
        *out_slip_bps = result.slip_bps;

    // Handle errors
    if (result.rc != ORDER_OK)
    {
        fprintf(stderr, "  %s: order failed rc=%d (%s)\n",
                label, result.rc, result.error_msg ? result.error_msg : "unknown");
        if (exec)
            exec->fill = result.fill;
        return result.rc;
    }

    if (exec)
        exec->fill = result.fill;

    printf("  %s: %s %s %.2f @ %.6f (slip=%.2fbps, rtt=%.1fms)\n",
           label, leg->instrument, leg->side, result.fill.size, result.fill.price,
           result.slip_bps, result.rtt_ms);

    return 0;
}

static double filled_recv_amount(const leg_exec_t *exec)
{
    if (!exec || !(exec->fill.size > 0.0))
        return 0.0;
    return exec->plan.inverted == 0 ? exec->fill.size * exec->fill.price : exec->fill.size;
}

static const char *opposite_side(const char *side)
{
    if (!side)
        return NULL;
    return strcmp(side, "buy") == 0 ? "sell" : "buy";
}

static int unwind_leg(const TradingBot *bot, const leg_exec_t *exec, const char *reason)
{
    if (!bot || !exec || !(exec->fill.size > 0.0))
        return 0;
    const char *opp = opposite_side(exec->plan.side);
    if (!opp)
        return -1;

    fprintf(stderr, "  UNWIND %s due to %s: %s %s %.2f\n",
            exec->plan.instrument, reason, exec->plan.instrument, opp, exec->fill.size);

    char canon[64];
    instrument_canonicalize(exec->plan.instrument, canon, sizeof(canon));
    const char *venue_instr = venue_symbol(bot, canon, exec->plan.inverted);
    if (!venue_instr)
        return -2;

    // Execute unwind via centralized order executor (no step_size for emergency unwind)
    order_result_t result = order_execute_market(bot->venue, venue_instr, opp,
                                                  exec->fill.size, 0.0);
    return result.rc;
}

// ============================================================================
// EXIT PATH EXECUTION (generalized multi-leg unwind)
// ============================================================================

/**
 * Execute an exit path found by risk_find_all_exit_paths()
 * This is the actual order execution - no simulation.
 *
 * @param bot          Trading bot with venue and instrument registry
 * @param path         Exit path from risk_find_all_exit_paths()
 * @param holding_qty  Quantity we're holding in path->hops[0] currency
 * @return             Final quantity received in start currency, or 0.0 on failure
 */
static exit_execution_result_t execute_exit_path(
    const TradingBot *bot,
    const exit_path_t *path,
    double holding_qty)
{
    exit_execution_result_t result = {0};
    result.success = 0;
    result.path_used = -1;
    result.final_qty = 0.0;
    result.error_code = EXIT_ERR_NO_PATH;

    if (!bot || !bot->venue || !path || !path->valid || path->n_hops < 2)
        return result;

    if (holding_qty <= 0.0)
        return result;

    uint64_t exec_start = ticks_now_ns();
    double current_qty = holding_qty;
    double fee_mult = 1.0;  // Fee applied per leg by venue

    // Get fee from venue if available
    if (bot->venue->get_taker_fee_bps)
    {
        double fee_bps = bot->venue->get_taker_fee_bps(bot->venue);
        fee_mult = 1.0 - fee_bps / BPS_SCALE;
    }

    fprintf(stderr, "[EXIT] Executing %d-leg path: ", path->n_hops - 1);
    for (int i = 0; i < path->n_hops; ++i)
    {
        const char *ccy = runtime_ccy_at(bot->rt, path->hops[i]);
        fprintf(stderr, "%s%s", ccy ? ccy : "?", (i < path->n_hops - 1) ? " → " : "\n");
    }
    fprintf(stderr, "[EXIT] Starting qty: %.6f\n", holding_qty);

    // Execute each leg
    for (int i = 0; i < path->n_hops - 1; ++i)
    {
        int from_ccy = path->hops[i];
        int to_ccy = path->hops[i + 1];

        // Look up instrument for this currency pair
        char instr[32];
        int inverted = 0;
        if (!cached_instrument((TradingBot *)bot, from_ccy, to_ccy, instr, sizeof(instr), &inverted))
        {
            fprintf(stderr, "[EXIT] Leg %d failed: no instrument for %d → %d\n",
                    i + 1, from_ccy, to_ccy);
            result.error_code = EXIT_ERR_NO_PATH;
            result.final_qty = current_qty;
            return result;
        }

        // Get venue symbol
        char canon[64];
        instrument_canonicalize(instr, canon, sizeof(canon));
        const char *venue_instr = venue_symbol(bot, canon, inverted);
        if (!venue_instr)
        {
            fprintf(stderr, "[EXIT] Leg %d failed: no venue symbol for %s\n", i + 1, canon);
            result.error_code = EXIT_ERR_NO_PATH;
            result.final_qty = current_qty;
            return result;
        }

        // Determine side: inverted=0 → sell, inverted=1 → buy
        const char *side = (inverted == 0) ? "sell" : "buy";

        // Calculate order quantity
        double order_qty = current_qty;
        if (inverted == 1)
        {
            // For BUY, we need to estimate how much to buy based on current_qty as cost
            // Get ask price from runtime
            double bid = NAN, ask = NAN;
            uint64_t ts = 0;
            if (runtime_venue_best(bot->rt, bot->venue_id, from_ccy, to_ccy, &bid, &ask, &ts) && ask > 0.0)
            {
                order_qty = current_qty / ask;  // Convert cost to quantity
            }
        }

        fprintf(stderr, "[EXIT] Leg %d: %s %s %.6f\n", i + 1, side, venue_instr, order_qty);

        // Place market order via centralized order executor
        order_result_t order_res = order_execute_market(bot->venue, venue_instr, side,
                                                         order_qty, 0.0);

        if (order_res.rc != ORDER_OK)
        {
            fprintf(stderr, "[EXIT] Leg %d failed: rc=%d %s (%.1fms)\n",
                    i + 1, order_res.rc,
                    order_res.error_msg ? order_res.error_msg : "",
                    order_res.rtt_ms);
            result.error_code = (order_res.rc == ORDER_ERR_NO_FILL) ? EXIT_ERR_PARTIAL : EXIT_ERR_REJECTED;
            result.final_qty = current_qty;
            return result;
        }

        venue_fill_t fill = order_res.fill;
        double rtt_ms = order_res.rtt_ms;

        // Calculate received amount
        double received = 0.0;
        if (inverted == 0)
        {
            // SELL: received = qty * price
            received = fill.size * fill.price;
        }
        else
        {
            // BUY: received = qty (we bought the to_ccy)
            received = fill.size;
        }

        current_qty = received * fee_mult;

        fprintf(stderr, "[EXIT] Leg %d complete: filled %.6f @ %.6f → %.6f (%.1fms)\n",
                i + 1, fill.size, fill.price, current_qty, rtt_ms);

        // Track for slippage calculation (first leg only for now)
        if (i == 0)
        {
            result.fill_price = fill.price;
        }
    }

    // Success
    result.execution_ns = ticks_now_ns() - exec_start;
    result.final_qty = current_qty;
    result.loss_bps = ((current_qty / holding_qty) - 1.0) * BPS_SCALE;
    result.success = 1;
    result.error_code = EXIT_ERR_OK;
    result.path_used = 0;  // Path index from caller

    fprintf(stderr, "[EXIT] Complete: %.6f → %.6f (%.2f bps) in %.2fms\n",
            holding_qty, current_qty, result.loss_bps,
            (double)result.execution_ns / 1e6);

    return result;
}

/**
 * Find and execute the best exit path using risk_find_all_exit_paths()
 *
 * @param bot           Trading bot
 * @param stuck_ccy     Currency index we're stuck holding
 * @param holding_qty   Amount we're holding
 * @return              Execution result
 */
static exit_execution_result_t find_and_execute_best_exit(
    TradingBot *bot,
    int stuck_ccy,
    double holding_qty)
{
    exit_execution_result_t result = {0};
    result.success = 0;
    result.error_code = EXIT_ERR_NO_PATH;

    if (!bot || stuck_ccy < 0 || holding_qty <= 0.0)
        return result;

    // Callback to get depth snapshots for exit path finding
    auto get_snap = [](int from_ccy, int to_ccy, void *user_data) -> exit_snapshot_t
    {
        exit_snapshot_t es = {NULL, 0};
        TradingBot *b = (TradingBot *)user_data;
        if (!b)
            return es;

        // Check if we have an instrument for this pair
        char instr[32];
        int inverted = 0;
        if (!cached_instrument(b, from_ccy, to_ccy, instr, sizeof(instr), &inverted))
            return es;

        // Allocate and fetch depth snapshot
        static thread_local depth_snapshot_t snap = {0};
        if (!snap.bids)
        {
            snap.bids = (depth_level_t *)calloc(DEPTH_LEVELS, sizeof(depth_level_t));
            snap.asks = (depth_level_t *)calloc(DEPTH_LEVELS, sizeof(depth_level_t));
            snap.max_bids = DEPTH_LEVELS;
            snap.max_asks = DEPTH_LEVELS;
        }

        if (!fetch_depth_snapshot(b, instr, inverted, &snap))
            return es;

        es.snap = &snap;
        es.inverted = inverted;
        return es;
    };

    // Get fee from venue - must be available since bot initialization requires it
    double fee_bps = 0.0;
    if (bot->venue && bot->venue->get_taker_fee_bps) {
        fee_bps = bot->venue->get_taker_fee_bps(bot->venue);
    }
    if (fee_bps <= 0.0) {
        fprintf(stderr, "[EXIT] ERROR: No fee information available for exit path calculation\n");
        return result;  // Cannot calculate exit without fees
    }

    // Find all possible exit paths
    int n_currencies = runtime_ccy_count(bot->rt);
    exit_paths_result_t paths = risk_find_all_exit_paths(
        stuck_ccy,
        bot->start_idx,
        holding_qty,
        n_currencies,
        3,  // max_hops: direct, 2-leg, 3-leg
        fee_bps,
        get_snap,
        bot);

    if (paths.n_paths == 0 || paths.best_path_idx < 0)
    {
        fprintf(stderr, "[EXIT] No valid exit paths found from ccy %d to %d\n",
                stuck_ccy, bot->start_idx);
        return result;
    }

    fprintf(stderr, "[EXIT] Found %d paths, best is #%d with final_qty=%.6f\n",
            paths.n_paths, paths.best_path_idx, paths.best_final_qty);

    // Execute the best path
    const exit_path_t *best = &paths.paths[paths.best_path_idx];
    result = execute_exit_path(bot, best, holding_qty);
    result.path_used = paths.best_path_idx;
    result.expected_price = best->final_qty;  // Store expected for slippage calc

    if (result.success && result.expected_price > 0.0)
    {
        result.slippage_bps = ((result.final_qty / result.expected_price) - 1.0) * BPS_SCALE;
    }

    return result;
}

// ============================================================================
// TRIANGLE EXECUTION
// ============================================================================

static int execute_triangle(TradingBot *bot, int mid_idx, int end_idx,
                            int leg1_inv, int leg2_inv, int leg3_inv)
{
    bot->state = BOT_STATE_PLAN;
    double start_amt = bot->cfg.max_notional_start;
    if (!(start_amt > 0.0))
        return 0;

    // PRE-TRADE: Plan exits before committing (using per-bot context)
    triangle_exits_t exits = risk_ctx_plan_exits(bot->risk_context, mid_idx, end_idx);
    if (!exits.valid)
    {
        fprintf(stderr, "  Exit planning failed - aborting\n");
        return 0;
    }

    // Plan all legs
    leg_plan_t l1 = {0}, l2 = {0}, l3 = {0};
    if (!plan_leg(bot, bot->start_idx, mid_idx, start_amt, &l1))
        return 0;
    if (!plan_leg(bot, mid_idx, end_idx, l1.recv_est, &l2))
        return 0;
    if (!plan_leg(bot, end_idx, bot->start_idx, l2.recv_est, &l3))
        return 0;

    // Notional check (using per-bot context)
    if (!risk_ctx_check_notional(bot->risk_context, l1.plan_px * l1.units) ||
        !risk_ctx_check_notional(bot->risk_context, l2.plan_px * l2.units) ||
        !risk_ctx_check_notional(bot->risk_context, l3.plan_px * l3.units))
    {
        fprintf(stderr, "  Notional limit exceeded\n");
        return 0;
    }

    // PRE-EXECUTION: Find optimal trade size based on order book depth
    depth_result_t depth_result = {0};
    double optimal_size = find_optimal_size(bot,
                                             l1.instrument, l2.instrument, l3.instrument,
                                             leg1_inv, leg2_inv, leg3_inv,
                                             start_amt,                  // max_qty
                                             1.0,                        // min_qty
                                             bot->cfg.min_edge_bps,      // min edge threshold
                                             &depth_result);
    if (optimal_size <= 0.0)
    {
        // No profitable size found - insufficient liquidity or edge
        return 0;
    }

    // Re-plan legs with optimal size if smaller than initial
    if (optimal_size < start_amt)
    {
        if (!plan_leg(bot, bot->start_idx, mid_idx, optimal_size, &l1))
            return 0;
        if (!plan_leg(bot, mid_idx, end_idx, l1.recv_est, &l2))
            return 0;
        if (!plan_leg(bot, end_idx, bot->start_idx, l2.recv_est, &l3))
            return 0;
    }

    printf("TRI-ARB:\n");
    printf("  Plan: %s %s %.2f | %s %s %.2f | %s %s %.2f\n",
           l1.instrument, l1.side, l1.units,
           l2.instrument, l2.side, l2.units,
           l3.instrument, l3.side, l3.units);

    leg_exec_t e1 = {0}, e2 = {0}, e3 = {0};
    double rtt_ms = 0.0, slip_bps = 0.0;

    // ===== LEG 1 =====
    bot->state = BOT_STATE_EXEC;
    risk_ctx_order_sent(bot->risk_context);

    int rc1 = place_leg(bot, &l1, &e1, "L1", &rtt_ms, &slip_bps);
    risk_ctx_post_leg(bot->risk_context, 1, rtt_ms, slip_bps, rc1 == 0);

    if (rc1 != 0)
    {
        risk_ctx_order_cancel(bot->risk_context);
        if (e1.fill.size > 0.0)
            unwind_leg(bot, &e1, "L1 failed");
        bot->state = BOT_STATE_UNWIND;
        return 0;
    }

    risk_ctx_order_done(bot->risk_context, 0.0);

    // Check if we should abort based on exit cost
    if (risk_ctx_should_abort(bot->risk_context, &exits, 1))
    {
        fprintf(stderr, "  Abort after L1: exit cost too high\n");
        unwind_leg(bot, &e1, "exit cost");
        risk_ctx_order_cancel(bot->risk_context);
        bot->state = BOT_STATE_UNWIND;
        return 0;
    }

    // ===== LEG 2 =====
    double mid_amt = filled_recv_amount(&e1);
    if (!plan_leg(bot, mid_idx, end_idx, mid_amt, &l2))
    {
        fprintf(stderr, "  L2 plan failed - finding best exit from MID (%.4f)\n", mid_amt);
        risk_ctx_order_cancel(bot->risk_context);
        // We're holding MID currency - find best path home
        if (mid_amt > 0.0)
        {
            exit_execution_result_t exit_result = find_and_execute_best_exit(bot, mid_idx, mid_amt);
            if (!exit_result.success)
            {
                fprintf(stderr, "  Smart exit failed, falling back to simple unwind\n");
                unwind_leg(bot, &e1, "L2 plan failed");
            }
        }
        bot->state = BOT_STATE_UNWIND;
        return 0;
    }

    risk_ctx_order_sent(bot->risk_context);
    int rc2 = place_leg(bot, &l2, &e2, "L2", &rtt_ms, &slip_bps);
    risk_ctx_post_leg(bot->risk_context, 2, rtt_ms, slip_bps, rc2 == 0);

    if (rc2 != 0)
    {
        risk_ctx_order_cancel(bot->risk_context);
        risk_ctx_order_cancel(bot->risk_context);
        // We're holding MID currency from L1 - find best path home
        double holding_mid = filled_recv_amount(&e1);
        if (holding_mid > 0.0)
        {
            fprintf(stderr, "  L2 failed - finding best exit from MID (%.4f)\n", holding_mid);
            exit_execution_result_t exit_result = find_and_execute_best_exit(bot, mid_idx, holding_mid);
            if (!exit_result.success)
            {
                fprintf(stderr, "  Smart exit failed, falling back to simple unwind\n");
                if (e2.fill.size > 0.0)
                    unwind_leg(bot, &e2, "L2 failed");
                unwind_leg(bot, &e1, "L2 cascade");
            }
        }
        bot->state = BOT_STATE_UNWIND;
        return 0;
    }

    risk_ctx_order_done(bot->risk_context, 0.0);

    if (risk_ctx_should_abort(bot->risk_context, &exits, 2))
    {
        fprintf(stderr, "  Abort after L2: exit cost too high\n");
        risk_ctx_order_cancel(bot->risk_context);
        risk_ctx_order_cancel(bot->risk_context);
        // We're holding END currency from L2 - find best path home
        double holding_end = filled_recv_amount(&e2);
        if (holding_end > 0.0)
        {
            fprintf(stderr, "  Finding best exit from END (%.4f)\n", holding_end);
            exit_execution_result_t exit_result = find_and_execute_best_exit(bot, end_idx, holding_end);
            if (!exit_result.success)
            {
                fprintf(stderr, "  Smart exit failed, falling back to simple unwind\n");
                unwind_leg(bot, &e2, "exit cost");
                unwind_leg(bot, &e1, "exit cascade");
            }
        }
        bot->state = BOT_STATE_UNWIND;
        return 0;
    }

    // ===== LEG 3 =====
    double end_amt = filled_recv_amount(&e2);
    if (!plan_leg(bot, end_idx, bot->start_idx, end_amt, &l3))
    {
        fprintf(stderr, "  L3 plan failed - finding best exit from END (%.4f)\n", end_amt);
        risk_ctx_order_cancel(bot->risk_context);
        risk_ctx_order_cancel(bot->risk_context);
        // We're holding END currency - find best path home
        if (end_amt > 0.0)
        {
            exit_execution_result_t exit_result = find_and_execute_best_exit(bot, end_idx, end_amt);
            if (!exit_result.success)
            {
                fprintf(stderr, "  Smart exit failed, falling back to simple unwind\n");
                unwind_leg(bot, &e2, "L3 plan failed");
                unwind_leg(bot, &e1, "L3 cascade");
            }
        }
        bot->state = BOT_STATE_UNWIND;
        return 0;
    }

    risk_ctx_order_sent(bot->risk_context);
    int rc3 = place_leg(bot, &l3, &e3, "L3", &rtt_ms, &slip_bps);
    risk_ctx_post_leg(bot->risk_context, 3, rtt_ms, slip_bps, rc3 == 0);

    if (rc3 != 0)
    {
        risk_ctx_order_cancel(bot->risk_context);
        risk_ctx_order_cancel(bot->risk_context);
        risk_ctx_order_cancel(bot->risk_context);
        // We're holding END currency - find best path home
        // Note: end_amt is what we had, but if L3 partially filled we have less
        double remaining_end = end_amt;
        if (e3.fill.size > 0.0)
        {
            // L3 partially filled - we got some START back, holding less END
            remaining_end = end_amt - e3.fill.size;
        }
        if (remaining_end > 0.0)
        {
            fprintf(stderr, "  L3 failed - finding best exit from END (%.4f)\n", remaining_end);
            exit_execution_result_t exit_result = find_and_execute_best_exit(bot, end_idx, remaining_end);
            if (!exit_result.success)
            {
                fprintf(stderr, "  Smart exit failed, falling back to simple unwind\n");
                if (e3.fill.size > 0.0)
                    unwind_leg(bot, &e3, "L3 failed");
                unwind_leg(bot, &e2, "L3 cascade");
                unwind_leg(bot, &e1, "L3 cascade");
            }
        }
        bot->state = BOT_STATE_UNWIND;
        return 0;
    }

    // SUCCESS
    double final_amt = filled_recv_amount(&e3);
    double realized_pnl = final_amt - start_amt;

    printf("  COMPLETE: start=%.2f final=%.2f pnl=%.4f\n", start_amt, final_amt, realized_pnl);

    // Single call with total realized PnL for the complete triangle
    risk_ctx_order_done(bot->risk_context, realized_pnl);
    bot->state = BOT_STATE_IDLE;
    return 1;
}

// ============================================================================
// INITIALIZATION
// ============================================================================

int trading_bot_init(TradingBot *bot, runtime_ctx *rt, const char *start_ccy,
                     const TradingConfig *cfg_opt, venue_stream_t *venue,
                     int venue_id, instrument_registry *ireg)
{
    if (!bot || !rt || !start_ccy || !venue || !ireg)
        return 0;

    memset(bot, 0, sizeof(*bot));
    bot->rt = rt;
    bot->cfg = cfg_opt ? *cfg_opt : trading_config_default();
    bot->start_idx = idx_of_ccy(rt, start_ccy);
    bot->n_ccy = runtime_ccy_count(rt);

    if (bot->start_idx < 0 || bot->n_ccy <= 0)
    {
        fprintf(stderr, "trading_bot_init: invalid start_ccy or ccy count\n");
        return 0;
    }

    bot->pair_cache = (instr_cache_entry *)calloc(
        (size_t)bot->n_ccy * (size_t)bot->n_ccy, sizeof(instr_cache_entry));
    if (!bot->pair_cache)
        return 0;

    bot->venue = venue;
    bot->venue_id = venue_id;
    bot->ireg = ireg;
    bot->state = BOT_STATE_IDLE;
    bot->active_tri = nullptr;
    bot->use_async_execution = false;  // Default to sync for backwards compat

    // Initialize fat library - get dynamic fees from venue
    double taker_fee_bps = 0.0;
    double maker_fee_bps = 0.0;

    if (venue->get_taker_fee_bps) {
        taker_fee_bps = venue->get_taker_fee_bps(venue);
    }
    if (venue->get_maker_fee_bps) {
        maker_fee_bps = venue->get_maker_fee_bps(venue);
    }

    if (taker_fee_bps <= 0.0) {
        // CRITICAL: Fees must be fetched from venue API - no hardcoded defaults
        // Without accurate fees, edge calculations will be wrong and trades may lose money
        fprintf(stderr, "[trading_bot] ERROR: Venue did not provide trading fees.\n");
        fprintf(stderr, "[trading_bot] Ensure API credentials are configured and venue supports fee fetching.\n");
        fprintf(stderr, "[trading_bot] Cannot initialize trading bot without accurate fee information.\n");
        return 0;  // Fail initialization - don't trade without knowing fees
    }

    // Set venue-level fees in risk controller (BATCH G)
    risk_set_venue_fees(taker_fee_bps, maker_fee_bps);
    fprintf(stderr, "[trading_bot] Venue fees: taker=%.2f bps, maker=%.2f bps\n",
            taker_fee_bps, maker_fee_bps);

    RiskConfig rcfg = {
        .max_notional_per_leg = bot->cfg.max_notional_start,
        .max_concurrent_orders = bot->cfg.max_concurrent_orders,
        .min_edge_bps = bot->cfg.min_edge_bps,
        .daily_loss_limit = bot->cfg.daily_loss_limit,
        .max_slip_bps = bot->cfg.max_slip_bps,
        .max_order_latency_ms = bot->cfg.max_order_latency_ms,
        .max_data_gap_ms = bot->cfg.max_data_gap_ms,
        .max_snap_age_ms = bot->cfg.max_snap_age_ms,
        .max_consecutive_fails = bot->cfg.max_consecutive_fails,
        .max_consecutive_slow = bot->cfg.max_consecutive_slow,
        .max_exit_cost_bps = bot->cfg.max_exit_cost_bps,
        .depth_factor = bot->cfg.depth_factor,
        .throttle_ns = bot->cfg.decision_min_interval_ns,
        .order_timeout_ns = bot->cfg.order_timeout_ns,
        .max_exit_slip_bps = bot->cfg.max_exit_slip_bps,
        .min_order_size_usd = bot->cfg.min_order_size_usd,
        .min_balance_buffer = bot->cfg.min_balance_buffer};

    // Create per-bot risk context (eliminates global state conflicts for multi-venue)
    bot->risk_context = risk_ctx_create(&rcfg);
    if (!bot->risk_context) {
        fprintf(stderr, "[trading_bot] ERROR: Failed to create risk context\n");
        free(bot->pair_cache);
        return 0;
    }
    risk_ctx_set_runtime(bot->risk_context, rt, venue_id, bot->start_idx, taker_fee_bps);
    risk_ctx_set_venue(bot->risk_context, venue);

    // Also init global for backwards compat with any code still using global API
    risk_init(&rcfg);
    risk_set_runtime(rt, venue_id, bot->start_idx, taker_fee_bps);
    risk_set_venue(venue);

    // Initialize balance cache (write-once, before workers start)
    balance_cache_config_t bcfg = {
        .min_fetch_interval_ns = 1000000000ULL,    // 1 second
        .rate_limit_backoff_ns = 5000000000ULL,    // 5 seconds
        .auto_fetch_on_miss = 0
    };
    balance_cache_init(&bcfg);
    balance_cache_register_venue(venue_id);

    return 1;
}

// ============================================================================
// MAIN STEP LOOP
// ============================================================================

size_t trading_bot_step(TradingBot *bot)
{
    if (!bot || !bot->rt)
        return 0;

    uint64_t now_ns = ticks_now_ns();

    // ===== ASYNC: Tick active execution first =====
    if (bot->use_async_execution && bot->active_tri) {
        tri_state_t state = trading_bot_tick_async(bot);
        // If still executing, don't process new signals
        if (state != TRI_STATE_IDLE) {
            return 0;
        }
    }

    const size_t CHUNK = 512;
    result_t tmp[CHUNK];
    size_t total = 0;
    int placed = 0;

    while (1)
    {
        size_t nrows = 0;
        if (!runtime_poll(bot->rt, tmp, CHUNK, &nrows) || nrows == 0)
            break;

        for (size_t k = 0; k < nrows; ++k)
        {
            result_t *r = &tmp[k];
            int mid_idx = r->mid_i - 1;
            int end_idx = r->end_i - 1;

            if (mid_idx < 0 || end_idx < 0)
                continue;

            // ===== SINGLE GATE CHECK (per-bot context) =====
            if (!risk_ctx_pre_execute(bot->risk_context, mid_idx, end_idx, now_ns))
                continue;

            // ===== EDGE CHECK =====
            double edge_bps = r->edge * BPS_SCALE;
            if (!risk_ctx_check_edge(bot->risk_context, edge_bps))
                continue;

            // ===== LATENCY CHECK =====
            double ingest_ms = (double)r->ingest_to_decision_ns / 1e6;
            if (bot->cfg.max_ingest_to_decision_ms > 0.0 &&
                ingest_ms > bot->cfg.max_ingest_to_decision_ms)
                continue;

            total++;

            if (bot->cfg.print_decisions)
            {
                const char *start_ccy = runtime_ccy_at(bot->rt, bot->start_idx);
                const char *mid_ccy = runtime_ccy_at(bot->rt, mid_idx);
                const char *end_ccy = runtime_ccy_at(bot->rt, end_idx);
                printf("SIGNAL: %s->%s->%s->%s edge=%.2fbps ingest=%.1fms\n",
                       start_ccy, mid_ccy, end_ccy, start_ccy, edge_bps, ingest_ms);
            }

            // ===== EXECUTE =====
            if (!placed)
            {
                int ok = 0;

                if (bot->use_async_execution) {
                    // ASYNC PATH: Non-blocking execution via state machine
                    ok = trading_bot_start_triangle_async(bot, mid_idx, end_idx,
                                                           r->leg1_inverted, r->leg2_inverted, r->leg3_inverted);
                    // Note: risk_ctx_mark_traded called in tick_async when complete
                } else {
                    // SYNC PATH: Blocking execution (original behavior)
                    ok = execute_triangle(bot, mid_idx, end_idx,
                                          r->leg1_inverted, r->leg2_inverted, r->leg3_inverted);
                    if (ok) {
                        risk_ctx_mark_traded(bot->risk_context, now_ns);
                    }
                }

                if (ok)
                    placed = 1;
            }
        }

        if (placed)
            break;
    }

    return total;
}

// ============================================================================
// ASYNC TRIANGLE EXECUTION - State Machine Implementation
// ============================================================================

void trading_bot_set_async(TradingBot *bot, bool enable)
{
    if (bot) {
        bot->use_async_execution = enable;
        if (enable) {
            fprintf(stderr, "[trading_bot] Async execution ENABLED\n");
        }
    }
}

bool trading_bot_is_executing(const TradingBot *bot)
{
    return bot && bot->active_tri && bot->active_tri->state != TRI_STATE_IDLE;
}

const tri_execution_t* trading_bot_get_execution(const TradingBot *bot)
{
    return bot ? bot->active_tri : nullptr;
}

// Helper: Create and initialize execution context
static tri_execution_t* create_tri_execution(TradingBot *bot, int mid_idx, int end_idx,
                                              int leg1_inv, int leg2_inv, int leg3_inv)
{
    auto* exec = new tri_execution_t();
    memset(exec, 0, sizeof(*exec));

    exec->state = TRI_STATE_IDLE;
    exec->start_idx = bot->start_idx;
    exec->mid_idx = mid_idx;
    exec->end_idx = end_idx;
    exec->leg1_inv = leg1_inv;
    exec->leg2_inv = leg2_inv;
    exec->leg3_inv = leg3_inv;
    exec->start_amount = bot->cfg.max_notional_start;
    exec->start_ns = ticks_now_ns();

    return exec;
}

// Helper: Free execution context
static void free_tri_execution(tri_execution_t* exec)
{
    if (exec) {
        if (exec->pending_order) {
            order_free_handle(exec->pending_order);
        }
        delete exec;
    }
}

// Helper: Plan a leg for async execution
static int async_plan_leg(TradingBot *bot, int from_idx, int to_idx, double amount_from,
                           tri_leg_result_t *out)
{
    if (!bot || !out || amount_from <= 0.0)
        return 0;

    int inverted = 0;
    if (!cached_instrument(bot, from_idx, to_idx, out->instrument, sizeof(out->instrument), &inverted))
        return 0;
    out->inverted = inverted;

    // Cache step_size
    symbol_limits_t lim = risk_ctx_get_symbol_limits(bot->risk_context, out->instrument);
    out->step_size = lim.step_size > 0.0 ? lim.step_size : 1e-8;

    double bid = NAN, ask = NAN;
    uint64_t ts = 0;
    if (!runtime_venue_best(bot->rt, bot->venue_id, from_idx, to_idx, &bid, &ask, &ts))
        return 0;

    // Stale quote validation
    if (bot->cfg.max_snap_age_ms > 0.0 && ts > 0) {
        uint64_t now = ticks_now_ns();
        double age_ms = (double)(now - ts) / 1e6;
        if (age_ms > bot->cfg.max_snap_age_ms) {
            return 0;
        }
    }

    if (inverted == 0) {
        if (!(bid > 0.0)) return 0;
        out->side = "sell";
        out->planned_units = amount_from;
        out->planned_price = bid;
    } else {
        if (!(ask > 0.0)) return 0;
        out->side = "buy";
        out->planned_units = amount_from / ask;
        out->planned_price = ask;
    }
    return out->planned_units > 0.0 ? 1 : 0;
}

// Helper: Get filled receive amount
static double async_filled_recv(const tri_leg_result_t *leg)
{
    if (!leg || !(leg->fill_size > 0.0))
        return 0.0;
    return leg->inverted == 0 ? leg->fill_size * leg->fill_price : leg->fill_size;
}

// Helper: Submit order for a leg asynchronously
static order_handle_t* async_submit_leg(TradingBot *bot, tri_leg_result_t *leg, const char *label)
{
    if (!bot || !bot->venue || !leg || !leg->instrument[0] || !(leg->planned_units > 0.0))
        return nullptr;

    char canon[64];
    instrument_canonicalize(leg->instrument, canon, sizeof(canon));
    const char *venue_instr = venue_symbol(bot, canon, leg->inverted);
    if (!venue_instr) {
        fprintf(stderr, "  %s ASYNC: missing venue symbol for %s\n", label, canon);
        return nullptr;
    }

    // Build order request
    order_request_t req = {};
    req.venue = bot->venue;
    req.symbol = venue_instr;
    req.side = leg->side;
    req.qty = leg->planned_units;
    req.type = ORDER_TYPE_MARKET;
    req.step_size = leg->step_size;
    req.plan_price = leg->planned_price;
    req.max_slip_bps = bot->cfg.max_slip_bps;

    // Submit async (no callback - we'll poll)
    order_handle_t* handle = order_execute_async(&req, nullptr, nullptr);
    if (handle) {
        printf("  %s ASYNC: submitted %s %s %.4f\n", label, leg->instrument, leg->side, leg->planned_units);
    }
    return handle;
}

// Helper: Check pending order and update leg result
// Returns: 1 if complete (success or failure), 0 if still pending
static int async_check_order(order_handle_t *handle, tri_leg_result_t *leg, const char *label)
{
    if (!handle || !leg)
        return 1;  // No order = complete (error)

    int status = order_poll_async(handle);
    if (status == ASYNC_ORDER_PENDING)
        return 0;  // Still waiting

    // Order complete - get result
    order_result_t result = order_await(handle, 0);  // Non-blocking since already complete

    leg->fill_size = result.fill.size;
    leg->fill_price = result.fill.price;
    leg->rtt_ms = result.rtt_ms;
    leg->slip_bps = result.slip_bps;
    leg->rc = result.rc;

    if (result.rc == ORDER_OK) {
        printf("  %s ASYNC: filled %.4f @ %.6f (slip=%.2fbps, rtt=%.1fms)\n",
               label, leg->fill_size, leg->fill_price, leg->slip_bps, leg->rtt_ms);
    } else {
        fprintf(stderr, "  %s ASYNC: FAILED rc=%d %s\n", label, result.rc,
                result.error_msg ? result.error_msg : "");
    }

    return 1;  // Complete
}

int trading_bot_start_triangle_async(TradingBot *bot, int mid_idx, int end_idx,
                                      int leg1_inv, int leg2_inv, int leg3_inv)
{
    if (!bot || !bot->use_async_execution)
        return 0;

    // Check if already executing
    if (trading_bot_is_executing(bot)) {
        fprintf(stderr, "[async] Already executing triangle, rejecting new signal\n");
        return 0;
    }

    // Create execution context
    tri_execution_t* exec = create_tri_execution(bot, mid_idx, end_idx, leg1_inv, leg2_inv, leg3_inv);
    if (!exec)
        return 0;

    // PRE-TRADE: Plan exits before committing
    exec->exits = risk_ctx_plan_exits(bot->risk_context, mid_idx, end_idx);
    if (!exec->exits.valid) {
        fprintf(stderr, "  [async] Exit planning failed - aborting\n");
        free_tri_execution(exec);
        return 0;
    }

    // Plan L1
    if (!async_plan_leg(bot, bot->start_idx, mid_idx, exec->start_amount, &exec->l1)) {
        fprintf(stderr, "  [async] L1 plan failed\n");
        free_tri_execution(exec);
        return 0;
    }

    // Notional check for L1
    if (!risk_ctx_check_notional(bot->risk_context, exec->l1.planned_price * exec->l1.planned_units)) {
        fprintf(stderr, "  [async] Notional limit exceeded for L1\n");
        free_tri_execution(exec);
        return 0;
    }

    printf("TRI-ARB ASYNC: %s->%s->%s->%s\n",
           runtime_ccy_at(bot->rt, bot->start_idx),
           runtime_ccy_at(bot->rt, mid_idx),
           runtime_ccy_at(bot->rt, end_idx),
           runtime_ccy_at(bot->rt, bot->start_idx));

    // Submit L1 order
    bot->state = BOT_STATE_EXEC;
    risk_ctx_order_sent(bot->risk_context);
    exec->l1_start_ns = ticks_now_ns();
    exec->pending_order = async_submit_leg(bot, &exec->l1, "L1");

    if (!exec->pending_order) {
        fprintf(stderr, "  [async] Failed to submit L1\n");
        risk_ctx_order_cancel(bot->risk_context);
        free_tri_execution(exec);
        bot->state = BOT_STATE_IDLE;
        return 0;
    }

    exec->state = TRI_STATE_L1_PENDING;
    bot->active_tri = exec;
    return 1;
}

tri_state_t trading_bot_tick_async(TradingBot *bot)
{
    if (!bot || !bot->active_tri)
        return TRI_STATE_IDLE;

    tri_execution_t* exec = bot->active_tri;

    switch (exec->state) {
        case TRI_STATE_IDLE:
            // Nothing to do
            break;

        case TRI_STATE_L1_PENDING: {
            if (!async_check_order(exec->pending_order, &exec->l1, "L1"))
                break;  // Still pending

            // L1 complete
            order_free_handle(exec->pending_order);
            exec->pending_order = nullptr;

            double rtt_ms = (double)(ticks_now_ns() - exec->l1_start_ns) / 1e6;
            risk_ctx_post_leg(bot->risk_context, 1, rtt_ms, exec->l1.slip_bps, exec->l1.rc == 0);

            if (exec->l1.rc != ORDER_OK) {
                // L1 failed
                risk_ctx_order_cancel(bot->risk_context);
                exec->state = TRI_STATE_ABORT;
                exec->error_msg = "L1 failed";
                break;
            }

            risk_ctx_order_done(bot->risk_context, 0.0);

            // Check if we should abort
            if (risk_ctx_should_abort(bot->risk_context, &exec->exits, 1)) {
                fprintf(stderr, "  [async] Abort after L1: exit cost too high\n");
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "Exit cost too high after L1";
                break;
            }

            exec->state = TRI_STATE_L1_DONE;
            // Fall through to start L2
        }
        [[fallthrough]];

        case TRI_STATE_L1_DONE: {
            // Plan and submit L2
            double mid_amt = async_filled_recv(&exec->l1);
            if (!async_plan_leg(bot, exec->mid_idx, exec->end_idx, mid_amt, &exec->l2)) {
                fprintf(stderr, "  [async] L2 plan failed\n");
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L2 plan failed";
                break;
            }

            risk_ctx_order_sent(bot->risk_context);
            exec->l2_start_ns = ticks_now_ns();
            exec->pending_order = async_submit_leg(bot, &exec->l2, "L2");

            if (!exec->pending_order) {
                risk_ctx_order_cancel(bot->risk_context);
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L2 submit failed";
                break;
            }

            exec->state = TRI_STATE_L2_PENDING;
            break;
        }

        case TRI_STATE_L2_PENDING: {
            if (!async_check_order(exec->pending_order, &exec->l2, "L2"))
                break;  // Still pending

            // L2 complete
            order_free_handle(exec->pending_order);
            exec->pending_order = nullptr;

            double rtt_ms = (double)(ticks_now_ns() - exec->l2_start_ns) / 1e6;
            risk_ctx_post_leg(bot->risk_context, 2, rtt_ms, exec->l2.slip_bps, exec->l2.rc == 0);

            if (exec->l2.rc != ORDER_OK) {
                risk_ctx_order_cancel(bot->risk_context);
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L2 failed";
                break;
            }

            risk_ctx_order_done(bot->risk_context, 0.0);

            if (risk_ctx_should_abort(bot->risk_context, &exec->exits, 2)) {
                fprintf(stderr, "  [async] Abort after L2: exit cost too high\n");
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "Exit cost too high after L2";
                break;
            }

            exec->state = TRI_STATE_L2_DONE;
            // Fall through to start L3
        }
        [[fallthrough]];

        case TRI_STATE_L2_DONE: {
            // Plan and submit L3
            double end_amt = async_filled_recv(&exec->l2);
            if (!async_plan_leg(bot, exec->end_idx, exec->start_idx, end_amt, &exec->l3)) {
                fprintf(stderr, "  [async] L3 plan failed\n");
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L3 plan failed";
                break;
            }

            risk_ctx_order_sent(bot->risk_context);
            exec->l3_start_ns = ticks_now_ns();
            exec->pending_order = async_submit_leg(bot, &exec->l3, "L3");

            if (!exec->pending_order) {
                risk_ctx_order_cancel(bot->risk_context);
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L3 submit failed";
                break;
            }

            exec->state = TRI_STATE_L3_PENDING;
            break;
        }

        case TRI_STATE_L3_PENDING: {
            if (!async_check_order(exec->pending_order, &exec->l3, "L3"))
                break;  // Still pending

            // L3 complete
            order_free_handle(exec->pending_order);
            exec->pending_order = nullptr;

            double rtt_ms = (double)(ticks_now_ns() - exec->l3_start_ns) / 1e6;
            risk_ctx_post_leg(bot->risk_context, 3, rtt_ms, exec->l3.slip_bps, exec->l3.rc == 0);

            if (exec->l3.rc != ORDER_OK) {
                risk_ctx_order_cancel(bot->risk_context);
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L3 failed";
                break;
            }

            // SUCCESS!
            double final_amt = async_filled_recv(&exec->l3);
            double realized_pnl = final_amt - exec->start_amount;

            printf("  ASYNC COMPLETE: start=%.2f final=%.2f pnl=%.4f total_time=%.1fms\n",
                   exec->start_amount, final_amt, realized_pnl,
                   (double)(ticks_now_ns() - exec->start_ns) / 1e6);

            risk_ctx_order_done(bot->risk_context, realized_pnl);
            exec->state = TRI_STATE_COMPLETE;
            break;
        }

        case TRI_STATE_UNWIND: {
            // TODO: Implement async unwind using find_and_execute_best_exit
            // For now, log and abort
            fprintf(stderr, "  [async] UNWIND needed: %s\n", exec->error_msg ? exec->error_msg : "unknown");
            exec->state = TRI_STATE_ABORT;
            break;
        }

        case TRI_STATE_COMPLETE:
        case TRI_STATE_ABORT: {
            // Cleanup
            uint64_t total_time = ticks_now_ns() - exec->start_ns;
            if (exec->state == TRI_STATE_COMPLETE) {
                risk_ctx_mark_traded(bot->risk_context, ticks_now_ns());
            }
            printf("  [async] Execution finished in %.1fms (state=%d)\n",
                   (double)total_time / 1e6, (int)exec->state);

            free_tri_execution(exec);
            bot->active_tri = nullptr;
            bot->state = BOT_STATE_IDLE;
            return TRI_STATE_IDLE;
        }
    }

    return exec->state;
}
