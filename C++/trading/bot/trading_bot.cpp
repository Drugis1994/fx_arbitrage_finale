/**
 * trading_bot.cpp - Thin Client for Triangular Arbitrage
 *
 * ARCHITECTURE: Thin Client / Fat Library
 * - All risk logic delegated to risk_controller (fat library)
 * - This file only handles: execution, venue I/O, instrument mapping
 *
 * This file has been modularized. Components are in:
 * - trading_bot_internal.h   : Internal types and helper declarations
 * - trading_bot_helpers.cpp  : Helper functions (balance, USD estimation, logging)
 * - trading_bot_async.cpp    : Async triangle execution state machine
 */

#include "bot/trading_bot_internal.h"

// =============================================================================
// CONFIG
// =============================================================================

TradingConfig trading_config_default(void) {
    return TradingConfig{
        .min_edge_bps = 5.0,
        .max_edge_bps = 0.0,
        .max_notional_start = 5000.0,
        .max_slip_bps = 50.0,
        .max_snap_age_ms = 100.0,
        .max_ingest_to_decision_ms = 0.0,
        .max_order_latency_ms = 0.0,
        .max_data_gap_ms = 0.0,
        .decision_min_interval_ns = 1ULL * 1000000ULL,
        .print_decisions = false,
        .max_concurrent_orders = 5,
        .daily_loss_limit = -250.0,
        .max_consecutive_fails = 3,
        .max_consecutive_slow = 3,
        .max_exit_cost_bps = 50.0,
        .depth_factor = 0.7,
        .order_timeout_ns = 5000000000ULL,
        .max_exit_slip_bps = 100.0,
        .min_order_size_usd = 10.0,
        .min_balance_buffer = 0.01};
}

// =============================================================================
// INITIALIZATION
// =============================================================================

int trading_bot_init(TradingBot *bot, runtime_ctx *rt, const char *start_ccy,
                     const TradingConfig *cfg_opt, venue_stream_t *venue,
                     int venue_id, instrument_registry *ireg) {
    if (!bot || !rt || !start_ccy || !venue || !ireg)
        return 0;

    memset(bot, 0, sizeof(*bot));
    bot->rt = rt;
    bot->cfg = cfg_opt ? *cfg_opt : trading_config_default();

    // Validate config - warn about dangerous values
    if (bot->cfg.min_edge_bps < 0.0) {
        log_warn("trading", "config_danger", "min_edge_bps=%.1f allows negative edge trades!", bot->cfg.min_edge_bps);
    }
    if (bot->cfg.max_slip_bps > 100.0) {
        log_warn("trading", "config_danger", "max_slip_bps=%.1f allows excessive slippage!", bot->cfg.max_slip_bps);
    }
    if (bot->cfg.max_snap_age_ms <= 0.0) {
        log_warn("trading", "config_danger", "max_snap_age_ms disabled - stale data not rejected");
    }
    if (bot->cfg.daily_loss_limit < -1000.0) {
        log_warn("trading", "config_danger", "daily_loss_limit=%.1f allows large losses!", bot->cfg.daily_loss_limit);
    }

    bot->start_idx = idx_of_ccy(rt, start_ccy);
    bot->n_ccy = runtime_ccy_count(rt);

    if (bot->start_idx < 0 || bot->n_ccy <= 0) {
        log_error("trading", "init_failed", "invalid start_ccy or ccy count");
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
    bot->trading_enabled = true;
    bot->active_tri = nullptr;

    // Get dynamic fees from venue
    double taker_fee_bps = 0.0;
    double maker_fee_bps = 0.0;

    if (venue->get_taker_fee_bps) {
        taker_fee_bps = venue->get_taker_fee_bps(venue);
    }
    if (venue->get_maker_fee_bps) {
        maker_fee_bps = venue->get_maker_fee_bps(venue);
    }

    bot->cached_taker_fee_bps = taker_fee_bps;

    if (taker_fee_bps <= 0.0) {
        log_error("trading", "no_fees", "venue did not provide trading fees - check API credentials");
        return 0;
    }

    log_info("trading", "fees_loaded", "taker=%.2f bps, maker=%.2f bps", taker_fee_bps, maker_fee_bps);

    RiskConfig rcfg = {
        .max_notional_per_leg = bot->cfg.max_notional_start,
        .max_concurrent_orders = bot->cfg.max_concurrent_orders,
        .min_edge_bps = bot->cfg.min_edge_bps,
        .max_edge_bps = bot->cfg.max_edge_bps,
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

    bot->risk_context = risk_ctx_create(&rcfg);
    if (!bot->risk_context) {
        log_error("trading", "init_failed", "failed to create risk context");
        free(bot->pair_cache);
        return 0;
    }
    risk_ctx_set_runtime(bot->risk_context, rt, venue_id, bot->start_idx, taker_fee_bps);
    risk_ctx_set_venue(bot->risk_context, venue);

    // Initialize balance cache
    balance_cache_config_t bcfg = {
        .min_fetch_interval_ns = 1000000000ULL,
        .rate_limit_backoff_ns = 5000000000ULL,
        .stale_threshold_ns = 10000000000ULL,
        .min_balance_buffer = bot->cfg.min_balance_buffer,
        .auto_fetch_on_miss = 0
    };
    balance_cache_init(&bcfg);
    balance_cache_register_venue(venue_id);

    // Pre-allocate depth snapshot arrays
    for (int i = 0; i < 3; ++i) {
        bot->depth_bids_cache[i] = (depth_level_t *)calloc(DEPTH_LEVELS, sizeof(depth_level_t));
        bot->depth_asks_cache[i] = (depth_level_t *)calloc(DEPTH_LEVELS, sizeof(depth_level_t));
    }

    return 1;
}

// =============================================================================
// MAIN STEP LOOP
// =============================================================================

int trading_bot_try_execute(TradingBot *bot, const result_t *r, uint64_t now_ns) {
    if (!bot || !r)
        return 0;
    if (!bot->trading_enabled)
        return 0;

    const int venue_id = bot->venue_id;
    if (r->leg1_venue_id != venue_id || r->leg2_venue_id != venue_id || r->leg3_venue_id != venue_id)
        return 0;

    if (!venue_is_healthy(venue_id)) [[unlikely]] {
        if (bot->cfg.print_decisions) {
            log_warn("trading", "venue_unhealthy", "v%d: paused (recent disconnect)", venue_id);
        }
        return 0;
    }

    int mid_idx = r->mid_i - 1;
    int end_idx = r->end_i - 1;
    if (mid_idx < 0 || end_idx < 0)
        return 0;

    arb_error_info_t pre_info{};
    arb_error_t pre_err = risk_ctx_pre_execute_check(bot->risk_context, mid_idx, end_idx, now_ns, &pre_info);
    if (arb_failed(pre_err)) {
        if (bot->cfg.print_decisions) {
            log_warn("trading", "pre_execute_blocked",
                     "blocked: %s (leg=%d thr=%.4f obs=%.4f)",
                     arb_error_name(pre_err),
                     pre_info.leg_idx, pre_info.threshold, pre_info.observed);
        }
        return 0;
    }

    double edge_bps = rate_to_bps(r->edge);
    if (!risk_ctx_check_edge(bot->risk_context, edge_bps))
        return 0;

    double ingest_ms = (double)r->ingest_to_decision_ns / 1e6;
    if (bot->cfg.max_ingest_to_decision_ms > 0.0 &&
        ingest_ms > bot->cfg.max_ingest_to_decision_ms)
        return 0;

    if (bot->cfg.print_decisions) {
        const char *start_ccy = runtime_ccy_at(bot->rt, bot->start_idx);
        const char *mid_ccy = runtime_ccy_at(bot->rt, mid_idx);
        const char *end_ccy = runtime_ccy_at(bot->rt, end_idx);
        printf("SIGNAL: %s->%s->%s->%s edge=%.2fbps ingest=%.1fms\n",
               start_ccy, mid_ccy, end_ccy, start_ccy, edge_bps, ingest_ms);
    }

    if (trading_bot_start_triangle_async(bot, mid_idx, end_idx,
                                         result_leg1_inverted(r), result_leg2_inverted(r), result_leg3_inverted(r),
                                         r->route_id, edge_bps))
        return 1;

    return 0;
}

void trading_bot_set_trading_enabled(TradingBot *bot, bool enabled) {
    if (!bot)
        return;
    bot->trading_enabled = enabled;
}

bool trading_bot_is_trading_enabled(const TradingBot *bot) {
    return bot ? bot->trading_enabled : false;
}

size_t trading_bot_step(TradingBot *bot) {
    if (!bot || !bot->rt) [[unlikely]]
        return 0;

    uint64_t now_ns = ticks_now_ns();

    // Tick active execution first
    if (bot->active_tri) {
        tri_state_t state = trading_bot_tick_async(bot);
        if (state != TRI_STATE_IDLE) {
            return 0;
        }
    }

    const size_t CHUNK = 512;
    result_t tmp[CHUNK];
    int placed = 0;

    while (1) {
        size_t nrows = 0;
        if (!runtime_poll(bot->rt, tmp, CHUNK, &nrows) || nrows == 0)
            break;

        for (size_t k = 0; k < nrows; ++k) {
            result_t *r = &tmp[k];
            if (!placed && trading_bot_try_execute(bot, r, now_ns)) [[unlikely]]
                placed = 1;
        }

        if (placed)
            break;
    }

    return placed ? 1 : 0;
}

// =============================================================================
// QUERY FUNCTIONS
// =============================================================================

bool trading_bot_is_executing(const TradingBot *bot) {
    return bot && bot->active_tri && bot->active_tri->state != TRI_STATE_IDLE;
}

const tri_execution_t* trading_bot_get_execution(const TradingBot *bot) {
    return bot ? bot->active_tri : nullptr;
}

// =============================================================================
// CLEANUP
// =============================================================================

void trading_bot_cleanup(TradingBot *bot) {
    if (!bot)
        return;

    if (bot->active_tri) {
        if (bot->active_tri->pending_order) {
            order_free_handle(bot->active_tri->pending_order);
            bot->active_tri->pending_order = nullptr;
        }
        free_tri_execution(bot->active_tri);
        bot->active_tri = nullptr;
    }

    for (int i = 0; i < 3; ++i) {
        free(bot->depth_bids_cache[i]);
        free(bot->depth_asks_cache[i]);
        bot->depth_bids_cache[i] = nullptr;
        bot->depth_asks_cache[i] = nullptr;
    }

    if (bot->pair_cache) {
        free(bot->pair_cache);
        bot->pair_cache = nullptr;
    }

    if (bot->risk_context) {
        risk_ctx_destroy(bot->risk_context);
        bot->risk_context = nullptr;
    }

    bot->rt = nullptr;
    bot->venue = nullptr;
    bot->ireg = nullptr;
    bot->state = BOT_STATE_IDLE;
}
