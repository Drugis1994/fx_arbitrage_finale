// trading/exit_executor.cpp - Exit path finding and execution
#include "bot/trading_bot.h"  // Must be first - defines TradingBot struct
#include "execution/exit_executor.h"
#include "runtime/runtime.h"
#include "utils/ticks.h"
#include "risk/risk_controller.h"
#include "execution/order_executor.h"
#include "utils/math_utils.h"
#include "utils/logger.h"
#include "venue/venue_symbol_normalizer.h"

#include <stdio.h>
#include <string.h>
#include <math.h>

// ============================================================================
// INTERNAL HELPERS
// ============================================================================

// Forward declaration for internal recursion
static exit_execution_result_t find_and_execute_best_exit_internal(
    TradingBot *bot,
    int stuck_ccy,
    double holding_qty,
    int depth);

// Internal helpers that use TradingBot*
static double exit_get_max_quote_age_ms_internal(const TradingBot *bot)
{
    if (!bot)
        return 0.0;
    if (bot->cfg.max_snap_age_ms > 0.0)
        return bot->cfg.max_snap_age_ms;
    if (bot->cfg.max_data_gap_ms > 0.0)
        return bot->cfg.max_data_gap_ms;
    return 0.0;
}

static int exit_quote_is_fresh_internal(const TradingBot *bot, uint64_t ts)
{
    double max_age_ms = exit_get_max_quote_age_ms_internal(bot);
    if (max_age_ms <= 0.0 || ts == 0)
        return 1;
    uint64_t now = ticks_now_ns();
    if (now < ts)
        return 1;
    double age_ms = (double)(now - ts) / 1e6;
    return age_ms <= max_age_ms;
}

// Get venue symbol from raw instrument (handles canonicalization)
static const char *exit_get_venue_symbol(const TradingBot *bot, const char *instrument, int inverted)
{
    if (!bot || !instrument)
        return NULL;
    char canon[64];
    instrument_canonicalize(instrument, canon, sizeof(canon));

    const char *venue_sym = instrument_to_venue_dir(bot->ireg, bot->venue_id, canon, inverted);
    if (venue_sym)
        return venue_sym;

    // Fallback to alias
    if (bot->venue && bot->venue->name) {
        static thread_local char buf[64];
        std::string alt = sym_to_venue(canon, bot->venue->name);
        if (!alt.empty() && alt != canon) {
            size_t len = alt.size();
            size_t copy_len = len < sizeof(buf) - 1 ? len : sizeof(buf) - 1;
            memcpy(buf, alt.c_str(), copy_len);
            buf[copy_len] = '\0';
            return buf;
        }
    }
    return NULL;
}

// Cached instrument lookup - uses bot's pair cache
static int exit_cached_instrument(TradingBot *bot, int from_idx, int to_idx,
                                   char *out_instr, size_t out_sz, int *out_inverted)
{
    if (!bot || !bot->pair_cache || from_idx < 0 || to_idx < 0 ||
        from_idx >= bot->n_ccy || to_idx >= bot->n_ccy)
        return 0;

    instr_cache_entry *slot = &bot->pair_cache[(size_t)from_idx * (size_t)bot->n_ccy + (size_t)to_idx];

    // Fast path: cached hit
    if (slot->valid) {
        size_t copy_len = slot->len < out_sz - 1 ? slot->len : out_sz - 1;
        memcpy(out_instr, slot->instrument, copy_len);
        out_instr[copy_len] = '\0';
        if (out_inverted)
            *out_inverted = slot->inverted;
        return 1;
    }

    // Slow path: cache miss - populate cache
    int inverted = 0;
    if (!runtime_find_streamed_pair(bot->rt, from_idx, to_idx, out_instr, out_sz, &inverted))
        return 0;

    size_t len = strlen(out_instr);
    size_t copy_len = len < sizeof(slot->instrument) - 1 ? len : sizeof(slot->instrument) - 1;
    memcpy(slot->instrument, out_instr, copy_len);
    slot->instrument[copy_len] = '\0';
    slot->len = static_cast<uint8_t>(copy_len);
    slot->inverted = static_cast<int8_t>(inverted);
    slot->valid = 1;
    if (out_inverted)
        *out_inverted = inverted;
    return 1;
}

// Fetch depth snapshot for exit path simulation
static const size_t EXIT_DEPTH_LEVELS = 5;

static int exit_fetch_depth_snapshot(const TradingBot *bot, const char *instrument, int inverted,
                                      depth_snapshot_t *out)
{
    if (!bot || !bot->venue || !bot->venue->get_depth_snapshot || !out)
        return 0;

    const char *venue_sym = exit_get_venue_symbol(bot, instrument, inverted);
    if (!venue_sym)
        return 0;

    // Allocate if needed
    if (!out->bids || !out->asks) {
        out->bids = (depth_level_t *)calloc(EXIT_DEPTH_LEVELS, sizeof(depth_level_t));
        out->asks = (depth_level_t *)calloc(EXIT_DEPTH_LEVELS, sizeof(depth_level_t));
        out->max_bids = EXIT_DEPTH_LEVELS;
        out->max_asks = EXIT_DEPTH_LEVELS;
    }

    size_t n_bids = 0, n_asks = 0;
    int rc = bot->venue->get_depth_snapshot(
        bot->venue, venue_sym,
        (venue_depth_level_t *)out->bids, &n_bids,
        (venue_depth_level_t *)out->asks, &n_asks,
        EXIT_DEPTH_LEVELS);

    if (rc != 0)
        return 0;

    // Bounds check
    if (n_bids > out->max_bids) n_bids = out->max_bids;
    if (n_asks > out->max_asks) n_asks = out->max_asks;

    out->n_bids = n_bids;
    out->n_asks = n_asks;
    out->ready = (n_bids > 0 && n_asks > 0) ? 1 : 0;
    out->ts_ns = ticks_now_ns();

    size_t len = strlen(instrument);
    size_t copy_len = len < sizeof(out->pair) - 1 ? len : sizeof(out->pair) - 1;
    memcpy(out->pair, instrument, copy_len);
    out->pair[copy_len] = '\0';

    return out->ready;
}

// ============================================================================
// EXIT PATH EXECUTION
// ============================================================================

/**
 * Execute an exit path found by risk_find_all_exit_paths()
 * This is the actual order execution - no simulation.
 */
static exit_execution_result_t execute_exit_path(
    TradingBot *bot,
    const exit_path_t *path,
    double holding_qty,
    int fallback_depth)
{
    exit_execution_result_t result = {};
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
    double fee_mult = fee_multiplier(bot->cached_taker_fee_bps);

    // Build path string for logging
    char path_str[128] = "";
    int pos = 0;
    for (int i = 0; i < path->n_hops && pos < 120; ++i) {
        const char *ccy = runtime_ccy_at(bot->rt, path->hops[i]);
        pos += snprintf(path_str + pos, sizeof(path_str) - pos, "%s%s",
                        ccy ? ccy : "?", (i < path->n_hops - 1) ? "->" : "");
    }
    log_info("trading", "exit_start", "%d-leg path: %s qty=%.6f", path->n_hops - 1, path_str, holding_qty);

    // Execute each leg
    for (int i = 0; i < path->n_hops - 1; ++i) {
        int from_ccy = path->hops[i];
        int to_ccy = path->hops[i + 1];

        // Look up instrument for this currency pair
        char instr[32];
        int inverted = 0;
        if (!exit_cached_instrument(bot, from_ccy, to_ccy, instr, sizeof(instr), &inverted)) {
            log_warn("trading", "exit_no_instr", "Leg %d: no instrument for %d->%d", i + 1, from_ccy, to_ccy);
            result.error_code = EXIT_ERR_NO_PATH;
            result.final_qty = current_qty;
            return result;
        }

        // Get venue symbol
        const char *venue_instr = exit_get_venue_symbol(bot, instr, inverted);
        if (!venue_instr) {
            log_warn("trading", "exit_no_symbol", "Leg %d: no venue symbol for %s", i + 1, instr);
            result.error_code = EXIT_ERR_NO_PATH;
            result.final_qty = current_qty;
            return result;
        }

        // Determine side: inverted=0 -> sell, inverted=1 -> buy
        const char *side = (inverted == 0) ? "sell" : "buy";

        double bid = NAN, ask = NAN;
        uint64_t ts = 0;
        double plan_px = 0.0;
        if (runtime_venue_best(bot->rt, bot->venue_id, from_ccy, to_ccy, &bid, &ask, &ts)) {
            if (exit_quote_is_fresh_internal(bot, ts))
                plan_px = inverted ? ask : bid;
        }
        if (!(plan_px > 0.0)) {
            log_warn("trading", "exit_no_quote", "Leg %d: no fresh quote for %d->%d",
                     i + 1, from_ccy, to_ccy);
            result.error_code = EXIT_ERR_NO_PATH;
            result.final_qty = current_qty;
            if (fallback_depth > 0) {
                return find_and_execute_best_exit_internal(bot, from_ccy, current_qty, fallback_depth - 1);
            }
            return result;
        }

        // Calculate order quantity
        double order_qty = current_qty;
        if (inverted == 1 && plan_px > 0.0) {
            order_qty = current_qty / plan_px;
        }

        symbol_limits_t lim = risk_ctx_get_symbol_limits(bot->risk_context, instr);
        double valid_qty = (lim.step_size > 0.0) ? round_qty_down(order_qty, lim.step_size) : order_qty;
        if (lim.step_size > 0.0 && !(valid_qty > 0.0)) {
            log_warn("trading", "exit_qty_zero", "Leg %d: qty rounds to zero for %s", i + 1, instr);
            result.error_code = EXIT_ERR_REJECTED;
            result.final_qty = current_qty;
            return result;
        }
        if (lim.min_notional > 0.0 && plan_px > 0.0) {
            double notional = valid_qty * plan_px;
            if (notional < lim.min_notional) {
                log_warn("trading", "exit_min_notional", "Leg %d: notional %.8f < min_notional %.8f for %s",
                         i + 1, notional, lim.min_notional, instr);
                result.error_code = EXIT_ERR_REJECTED;
                result.final_qty = current_qty;
                return result;
            }
        }

        log_info("trading", "exit_leg", "Leg %d: %s %s %.6f", i + 1, side, venue_instr, valid_qty);

        order_request_t req = {};
        req.venue = bot->venue;
        req.symbol = venue_instr;
        req.side = side;
        req.qty = valid_qty;
        req.type = ORDER_TYPE_MARKET;
        req.step_size = lim.step_size;
        req.min_notional = lim.min_notional;
        req.plan_price = plan_px;
        req.max_slip_bps = bot->cfg.max_exit_slip_bps;

        // Place market order via centralized order executor
        order_result_t order_res = order_execute(&req);

        if (order_res.rc != ORDER_OK) {
            log_warn("trading", "exit_leg_failed", "Leg %d: rc=%d %s (%.1fms)",
                     i + 1, order_res.rc,
                     order_res.error_msg ? order_res.error_msg : "",
                     order_res.rtt_ms);
            result.error_code = (order_res.rc == ORDER_ERR_NO_FILL) ? EXIT_ERR_PARTIAL : EXIT_ERR_REJECTED;
            result.final_qty = current_qty;
            if (fallback_depth > 0) {
                return find_and_execute_best_exit_internal(bot, from_ccy, current_qty, fallback_depth - 1);
            }
            return result;
        }

        venue_fill_t fill = order_res.fill;
        double rtt_ms = order_res.rtt_ms;

        // Calculate received amount
        double received = 0.0;
        if (inverted == 0) {
            received = fill.size * fill.price;
        } else {
            received = fill.size;
        }

        current_qty = received * fee_mult;

        log_info("trading", "exit_leg_done", "Leg %d: filled %.6f @ %.6f -> %.6f (%.1fms)",
                 i + 1, fill.size, fill.price, current_qty, rtt_ms);

        // Track for slippage calculation (first leg only)
        if (i == 0) {
            result.fill_price = fill.price;
        }
    }

    // Success
    result.execution_ns = ticks_now_ns() - exec_start;
    result.final_qty = current_qty;
    result.loss_bps = calc_edge_bps(current_qty, holding_qty);
    result.success = 1;
    result.error_code = EXIT_ERR_OK;
    result.path_used = 0;

    log_info("trading", "exit_complete", "%.6f -> %.6f (%.2f bps) in %.2fms",
             holding_qty, current_qty, result.loss_bps,
             (double)result.execution_ns / 1e6);

    return result;
}

/**
 * Find and execute the best exit path using risk_find_all_exit_paths()
 */
static exit_execution_result_t find_and_execute_best_exit_internal(
    TradingBot *bot,
    int stuck_ccy,
    double holding_qty,
    int depth)
{
    exit_execution_result_t result = {};
    result.success = 0;
    result.error_code = EXIT_ERR_NO_PATH;

    if (!bot || stuck_ccy < 0 || holding_qty <= 0.0)
        return result;

    // Callback to get depth snapshots for exit path finding
    auto get_snap = [](int from_ccy, int to_ccy, void *user_data) -> exit_snapshot_t {
        exit_snapshot_t es = {NULL, 0};
        TradingBot *b = (TradingBot *)user_data;
        if (!b)
            return es;

        double bid = 0.0, ask = 0.0;
        uint64_t ts = 0;
        if (!runtime_venue_best(b->rt, b->venue_id, from_ccy, to_ccy, &bid, &ask, &ts))
            return es;
        if (!exit_quote_is_fresh_internal(b, ts))
            return es;

        // Check if we have an instrument for this pair
        char instr[32];
        int inverted = 0;
        if (!exit_cached_instrument(b, from_ccy, to_ccy, instr, sizeof(instr), &inverted))
            return es;

        // Allocate and fetch depth snapshot
        static thread_local depth_snapshot_t snap = {};
        if (!snap.bids) {
            snap.bids = (depth_level_t *)calloc(EXIT_DEPTH_LEVELS, sizeof(depth_level_t));
            snap.asks = (depth_level_t *)calloc(EXIT_DEPTH_LEVELS, sizeof(depth_level_t));
            snap.max_bids = EXIT_DEPTH_LEVELS;
            snap.max_asks = EXIT_DEPTH_LEVELS;
        }

        if (!exit_fetch_depth_snapshot(b, instr, inverted, &snap))
            return es;

        es.snap = &snap;
        es.inverted = inverted;
        return es;
    };

    // Use cached fee
    double fee_bps = bot->cached_taker_fee_bps;
    if (fee_bps <= 0.0) {
        fee_bps = 20.0;  // Conservative fallback for emergency exit
        log_warn("trading", "exit_fee_fallback", "no fees available, using %.2fbps fallback", fee_bps);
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

    if (paths.n_paths == 0 || paths.best_path_idx < 0) {
        log_warn("trading", "exit_no_paths", "no valid exit paths from ccy %d to %d", stuck_ccy, bot->start_idx);
        return result;
    }

    log_info("trading", "exit_paths", "found %d paths, best=#%d final_qty=%.6f",
             paths.n_paths, paths.best_path_idx, paths.best_final_qty);

    int max_attempts = paths.n_paths;
    if (max_attempts > 3)
        max_attempts = 3;

    for (int i = 0; i < max_attempts; ++i) {
        const exit_path_t *path = &paths.paths[i];
        if (!path->valid)
            continue;
        result = execute_exit_path(bot, path, holding_qty, depth);
        result.path_used = i;
        result.expected_price = path->final_qty;

        if (result.success && result.expected_price > 0.0) {
            result.slippage_bps = calc_edge_bps(result.final_qty, result.expected_price);
            return result;
        }
    }

    return result;
}

// ============================================================================
// PUBLIC API (use void* to avoid circular dependency with trading_bot.h)
// ============================================================================

exit_execution_result_t exit_find_and_execute_best(
    void *bot_ptr,
    int stuck_ccy,
    double holding_qty)
{
    return find_and_execute_best_exit_internal((TradingBot *)bot_ptr, stuck_ccy, holding_qty, 1);
}

int exit_quote_is_fresh(const void *bot_ptr, uint64_t ts_ns)
{
    return exit_quote_is_fresh_internal((const TradingBot *)bot_ptr, ts_ns);
}

double exit_get_max_quote_age_ms(const void *bot_ptr)
{
    return exit_get_max_quote_age_ms_internal((const TradingBot *)bot_ptr);
}
