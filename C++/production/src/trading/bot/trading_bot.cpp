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
#include "trading/bot/tri_audit.h"
#include "infra/tsc_timer.h"
#include "health/metrics.h"

#include <unordered_map>

// =============================================================================
// CONFIG
// =============================================================================

TradingConfig trading_config_default(void) {
    return TradingConfig{
        .min_edge_bps = params::risk::MIN_EDGE_BPS,
        .max_edge_bps = params::risk::MAX_EDGE_BPS_UNSET,  // Disabled by default
        .max_notional_start = params::risk::START_QTY_DEFAULT,
        .max_slip_bps = params::risk::MAX_SLIP_BPS,
        .max_snap_age_ms = params::timing::MAX_SNAP_AGE_MS,
        .max_ingest_to_decision_ms = params::timing::MAX_INGEST_TO_DECISION_MS_UNSET,
        .max_order_latency_ms = params::timing::MAX_ORDER_LATENCY_MS_UNSET,
        .max_data_gap_ms = params::timing::MAX_DATA_GAP_MS_UNSET,
        .decision_min_interval_ns = params::timing::DECISION_MIN_NS,
        .print_decisions = false,
        .print_leg_details = params::apps::TRI_PRINT_LEG_DETAILS,
        .max_concurrent_orders = params::risk::MAX_CONCURRENT_ORDERS,
        .daily_loss_limit = params::risk::BOT_DAILY_LOSS_LIMIT_USD,
        .max_consecutive_fails = params::risk::MAX_CONSECUTIVE_FAILS,
        .max_consecutive_slow = params::risk::MAX_CONSECUTIVE_SLOW,
        .max_exit_cost_bps = params::risk::MAX_EXIT_COST_BPS,
        .depth_factor = params::risk::DEPTH_FACTOR,
        .order_timeout_ns = params::timing::ORDER_TIMEOUT_NS,
        .max_exit_slip_bps = params::risk::MAX_EXIT_SLIP_BPS,
        .min_order_size_usd = params::risk::MIN_ORDER_SIZE_USD,
        .min_balance_buffer = params::risk::MIN_BALANCE_BUFFER};
}

namespace {
struct QuoteHashState {
    uint64_t hash;
    int count;
};

uint64_t fnv1a64(const char *s) {
    if (!s) return 0;
    uint64_t h = 1469598103934665603ULL;
    while (*s) {
        h ^= static_cast<uint8_t>(*s++);
        h *= 1099511628211ULL;
    }
    return h;
}

uint64_t hash_quote_key(const char *pair, double bid, double ask) {
    uint64_t h = fnv1a64(pair);
    uint64_t b = 0;
    uint64_t a = 0;
    memcpy(&b, &bid, sizeof(b));
    memcpy(&a, &ask, sizeof(a));
    h ^= b + 0x9e3779b97f4a7c15ULL + (h << 6) + (h >> 2);
    h ^= a + 0x9e3779b97f4a7c15ULL + (h << 6) + (h >> 2);
    return h;
}
}  // namespace

static void print_signal_leg_details(TradingBot *bot, int mid_idx, int end_idx, uint64_t now_cycles) {
    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        if (!bot || !bot->cfg.print_leg_details)
            return;
        if (now_cycles == 0)
            return;

    double start_amount = bot->cfg.max_notional_start;
    if (bot->cfg.depth_factor > 0.0 && bot->cfg.depth_factor <= 1.0) {
        start_amount *= bot->cfg.depth_factor;
    }
    if (!(start_amount > 0.0))
        return;

    const tick_time_t max_quote_age_cycles = bot->timing.max_quote_age_cycles;

    tri_leg_result_t l1{};
    tri_leg_result_t l2{};
    tri_leg_result_t l3{};
    const double fee_bps = bot->cached_taker_fee_bps;
    const double fee_mult = fee_multiplier(fee_bps);

    if (!async_plan_leg(bot, bot->start_idx, mid_idx, start_amount, &l1, now_cycles))
        return;
    double l1_gross = compute_filled_recv(l1.inverted, l1.planned_units, l1.planned_price);
    double l1_net = l1_gross * fee_mult;

    if (!async_plan_leg(bot, mid_idx, end_idx, l1_net, &l2, now_cycles))
        return;
    double l2_gross = compute_filled_recv(l2.inverted, l2.planned_units, l2.planned_price);
    double l2_net = l2_gross * fee_mult;

    if (!async_plan_leg(bot, end_idx, bot->start_idx, l2_net, &l3, now_cycles))
        return;
    double l3_gross = compute_filled_recv(l3.inverted, l3.planned_units, l3.planned_price);
    double l3_net = l3_gross * fee_mult;

    bool signal_invalid = false;
    bool stale_price = false;
    bool peg_artefakt = false;
    bool fee_sign_bug = false;
    bool side_bug = false;
    bool pegged_asset = false;

    static std::unordered_map<uint64_t, QuoteHashState> hash_state;

    auto log_leg_audit = [&](const char *label, const tri_leg_result_t *leg, double gross, double net) {
        const char *from = runtime_ccy_at(bot->rt, leg->from_idx);
        const char *to = runtime_ccy_at(bot->rt, leg->to_idx);
        if (!from) from = "?";
        if (!to) to = "?";

        int base_idx = leg->inverted == 0 ? leg->from_idx : leg->to_idx;
        int quote_idx = leg->inverted == 0 ? leg->to_idx : leg->from_idx;
        runtime_audit_quote_t aq{};
        bool have_aq = runtime_audit_get(bot->rt, bot->venue_id, base_idx, quote_idx, &aq) != 0;

        double bid = have_aq ? aq.bid : 0.0;
        double ask = have_aq ? aq.ask : 0.0;
        double mid = (bid > 0.0 && ask > 0.0) ? (bid + ask) * 0.5 : 0.0;
        uint64_t local_cycles = have_aq && aq.ts_local_cycles ? aq.ts_local_cycles : 0;
        uint64_t local_ns = local_cycles ? tsc_to_ns(local_cycles) : 0;
        double quote_age_ms = -1.0;
        if (local_cycles > 0 && now_cycles >= local_cycles) {
            tick_time_t age_cycles = now_cycles - local_cycles;
            quote_age_ms = ticks_cycles_to_ms_f(age_cycles);
            if (max_quote_age_cycles > 0 && age_cycles > max_quote_age_cycles) {
                signal_invalid = true;
            }
        }

        const char *pair = leg->instrument[0] ? leg->instrument : "?";
        uint64_t key = (static_cast<uint64_t>(static_cast<uint32_t>(bot->venue_id)) << 32) |
                       (static_cast<uint64_t>(static_cast<uint16_t>(base_idx)) << 16) |
                       static_cast<uint16_t>(quote_idx);
        auto &state = hash_state[key];
        if (have_aq) {
            uint64_t h = hash_quote_key(pair, bid, ask);
            if (state.count == 0 || state.hash != h) {
                state.hash = h;
                state.count = 1;
            } else {
                state.count += 1;
            }
            if (state.count >= params::apps::TRI_AUDIT_STALE_HASH_THRESHOLD) {
                stale_price = true;
            }
        } else {
            state.count = 0;
        }

        const char *side = leg->side ? leg->side : "?";
        const char *formula = (leg->inverted == 0) ? "to=from*bid" : "to=from/ask";
        if ((leg->inverted == 0 && strcmp(side, "sell") != 0) ||
            (leg->inverted != 0 && strcmp(side, "buy") != 0)) {
            side_bug = true;
        }

        if ((strstr(from, "USDG") != nullptr || strstr(to, "USDG") != nullptr) &&
            have_aq && fabs(bid - ask) <= params::tuning::FLOAT_COMPARE_EPSILON) {
            pegged_asset = true;
        }

        double fee_amt = gross - net;
        double spent = (leg->inverted == 0) ? leg->planned_units
                                            : (leg->planned_units * leg->planned_price);
        fprintf(stderr,
                "TRI_SIGNAL_LEG %s flow=%s->%s pair=%s side=%s bid=%.8f ask=%.8f mid=%.8f exec_px=%.8f fee_bps=%.2f "
                "ex_ts=%llu local_ts_ns=%llu quote_age_ms=%.2f source=%s hash_count=%d formula=%s units=%.6f spend=%.6f gross=%.6f "
                "fee=%.6f net=%.6f\n",
                label, from, to, pair, side,
                bid, ask, mid, leg->planned_price, fee_bps,
                static_cast<unsigned long long>(have_aq ? aq.ts_exchange_cycles : 0ULL),
                static_cast<unsigned long long>(local_ns),
                quote_age_ms,
                have_aq ? venue_quote_source_str(aq.source) : "UNKNOWN",
                state.count, formula,
                leg->planned_units, spent, gross, fee_amt, net);
    };

    log_leg_audit("L1", &l1, l1_gross, l1_net);
    log_leg_audit("L2", &l2, l2_gross, l2_net);
    log_leg_audit("L3", &l3, l3_gross, l3_net);

    tri_leg_result_t z1{}, z2{}, z3{};
    double gross_return_0 = 0.0;
    double net_return_0 = 0.0;
    auto plan_with_fee = [&](double fee, tri_leg_result_t *a, tri_leg_result_t *b, tri_leg_result_t *c,
                             double *gross_out, double *net_out) -> bool {
        if (!async_plan_leg(bot, bot->start_idx, mid_idx, start_amount, a, now_cycles))
            return false;
        double g1 = compute_filled_recv(a->inverted, a->planned_units, a->planned_price);
        double n1 = g1 * fee_multiplier(fee);
        if (!async_plan_leg(bot, mid_idx, end_idx, n1, b, now_cycles))
            return false;
        double g2 = compute_filled_recv(b->inverted, b->planned_units, b->planned_price);
        double n2 = g2 * fee_multiplier(fee);
        if (!async_plan_leg(bot, end_idx, bot->start_idx, n2, c, now_cycles))
            return false;
        double g3 = compute_filled_recv(c->inverted, c->planned_units, c->planned_price);
        double n3 = g3 * fee_multiplier(fee);
        if (gross_out) *gross_out = g3;
        if (net_out) *net_out = n3;
        return true;
    };

    bool ok_0 = plan_with_fee(params::apps::TRI_AUDIT_FEE_BPS_0, &z1, &z2, &z3, &gross_return_0, &net_return_0);
    if (ok_0) {
        if (gross_return_0 > start_amount) {
            peg_artefakt = true;
        }
        const char *start_ccy = runtime_ccy_at(bot->rt, bot->start_idx);
        const char *mid_ccy = runtime_ccy_at(bot->rt, mid_idx);
        const char *end_ccy = runtime_ccy_at(bot->rt, end_idx);
        if (!start_ccy) start_ccy = "?";
        if (!mid_ccy) mid_ccy = "?";
        if (!end_ccy) end_ccy = "?";
        fprintf(stderr,
                "TRI_AUDIT_ALGEBRA route=%s->%s->%s->%s start=%.6f gross_return=%.6f net_return=%.6f fee_bps=%.2f\n",
                start_ccy, mid_ccy, end_ccy, start_ccy,
                start_amount, gross_return_0, net_return_0,
                params::apps::TRI_AUDIT_FEE_BPS_0);
        fprintf(stderr,
                "TRI_AUDIT_FEE_RUN fee_bps=%.2f gross_return=%.6f fee_drag=%.6f net_return=%.6f\n",
                params::apps::TRI_AUDIT_FEE_BPS_0, gross_return_0,
                gross_return_0 - net_return_0, net_return_0);
    } else {
        fprintf(stderr, "TRI_AUDIT_ALGEBRA status=PLAN_FAIL\n");
    }

    double gross_return_40 = 0.0, net_return_40 = 0.0;
    double gross_return_80 = 0.0, net_return_80 = 0.0;
    bool ok_40 = plan_with_fee(params::apps::TRI_AUDIT_FEE_BPS_1, &z1, &z2, &z3, &gross_return_40, &net_return_40);
    bool ok_80 = plan_with_fee(params::apps::TRI_AUDIT_FEE_BPS_2, &z1, &z2, &z3, &gross_return_80, &net_return_80);

    if (ok_40) {
        double fee_drag = gross_return_40 - net_return_40;
        fprintf(stderr,
                "TRI_AUDIT_FEE_RUN fee_bps=%.2f gross_return=%.6f fee_drag=%.6f net_return=%.6f\n",
                params::apps::TRI_AUDIT_FEE_BPS_1, gross_return_40, fee_drag, net_return_40);
    } else {
        fprintf(stderr, "TRI_AUDIT_FEE_RUN fee_bps=%.2f status=PLAN_FAIL\n",
                params::apps::TRI_AUDIT_FEE_BPS_1);
    }
    if (ok_80) {
        double fee_drag = gross_return_80 - net_return_80;
        fprintf(stderr,
                "TRI_AUDIT_FEE_RUN fee_bps=%.2f gross_return=%.6f fee_drag=%.6f net_return=%.6f\n",
                params::apps::TRI_AUDIT_FEE_BPS_2, gross_return_80, fee_drag, net_return_80);
    } else {
        fprintf(stderr, "TRI_AUDIT_FEE_RUN fee_bps=%.2f status=PLAN_FAIL\n",
                params::apps::TRI_AUDIT_FEE_BPS_2);
    }
    if (ok_0 && ok_40 && ok_80) {
        const double eps = params::tuning::FLOAT_COMPARE_EPSILON;
        if ((net_return_40 > net_return_0 + eps) || (net_return_80 > net_return_40 + eps)) {
            fee_sign_bug = true;
        }
    }

    double edge_bps = calc_edge_bps(l3_net, start_amount);
    if (tri_audit_signal_during_freeze()) {
        fprintf(stderr, "TRI_AUDIT_FLAG STATE_REUSE_BUG\n");
    }
    if (stale_price) {
        fprintf(stderr, "TRI_AUDIT_FLAG STALE_PRICE\n");
    }
    if (signal_invalid) {
        fprintf(stderr, "TRI_AUDIT_FLAG SIGNAL_INVALID\n");
    }
    if (peg_artefakt) {
        fprintf(stderr, "TRI_AUDIT_FLAG PEG_ARTEFAKT\n");
    }
    if (fee_sign_bug) {
        fprintf(stderr, "TRI_AUDIT_FLAG FEE_SIGN_BUG\n");
    }
    if (side_bug) {
        fprintf(stderr, "TRI_AUDIT_FLAG SIDE_BUG\n");
    }
    if (pegged_asset) {
        fprintf(stderr, "TRI_AUDIT_FLAG PEGGED_ASSET\n");
    }

    fprintf(stderr,
            "TRI_SIGNAL_SUMMARY start=%.6f final=%.6f edge=%.2fbps fee=%.2fbps\n",
            start_amount, l3_net, edge_bps, fee_bps);

    tri_audit_request_freeze(now_cycles);
    } else {
        (void)bot;
        (void)mid_idx;
        (void)end_idx;
        (void)now_cycles;
    }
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
    if (bot->cfg.max_slip_bps > params::risk::SLIPPAGE_WARNING_THRESHOLD_BPS) {
        log_warn("trading", "config_danger", "max_slip_bps=%.1f allows excessive slippage!", bot->cfg.max_slip_bps);
    }
    if (bot->cfg.max_snap_age_ms <= 0.0) {
        log_warn("trading", "config_danger", "max_snap_age_ms disabled - stale data not rejected");
    }
    if (bot->cfg.daily_loss_limit < params::risk::LARGE_LOSS_WARNING_USD) {
        log_warn("trading", "config_danger", "daily_loss_limit=%.1f allows large losses!", bot->cfg.daily_loss_limit);
    }

    // Precompute cycle thresholds for hot path
    bot->timing.max_quote_age_cycles =
        ticks_ns_to_cycles(static_cast<uint64_t>(params::timing::MAX_QUOTE_AGE_MS * params::timing::NS_PER_MS));
    bot->timing.max_result_age_cycles =
        ticks_ns_to_cycles(params::timing::RESULT_MAX_AGE_NS);
    bot->timing.max_snap_age_cycles = (bot->cfg.max_snap_age_ms > 0.0)
        ? ticks_ns_to_cycles(static_cast<uint64_t>(bot->cfg.max_snap_age_ms * params::timing::NS_PER_MS))
        : 0;
    bot->timing.max_ingest_to_decision_cycles = (bot->cfg.max_ingest_to_decision_ms > 0.0)
        ? ticks_ns_to_cycles(static_cast<uint64_t>(bot->cfg.max_ingest_to_decision_ms * params::timing::NS_PER_MS))
        : 0;
    bot->timing.max_order_latency_cycles = (bot->cfg.max_order_latency_ms > 0.0)
        ? ticks_ns_to_cycles(static_cast<uint64_t>(bot->cfg.max_order_latency_ms * params::timing::NS_PER_MS))
        : 0;
    bot->timing.max_data_gap_cycles = (bot->cfg.max_data_gap_ms > 0.0)
        ? ticks_ns_to_cycles(static_cast<uint64_t>(bot->cfg.max_data_gap_ms * params::timing::NS_PER_MS))
        : 0;
    bot->timing.decision_min_interval_cycles = ticks_ns_to_cycles(bot->cfg.decision_min_interval_ns);
    bot->timing.order_timeout_cycles = ticks_ns_to_cycles(bot->cfg.order_timeout_ns);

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
        .min_fetch_interval_ns = params::timing::BALANCE_MIN_FETCH_NS,
        .rate_limit_backoff_ns = params::timing::BALANCE_RATE_LIMIT_NS,
        .stale_threshold_ns = params::timing::BALANCE_STALE_THRESHOLD_NS,
        .min_balance_buffer = bot->cfg.min_balance_buffer,
        .auto_fetch_on_miss = params::risk::BALANCE_AUTO_FETCH_ON_MISS
    };
    balance_cache_init(&bcfg);
    balance_cache_register_venue(venue_id);

    // Pre-allocate depth snapshot arrays
    for (int i = 0; i < params::buffers::DEPTH_CACHE_ARRAYS; ++i) {
        bot->depth_bids_cache[i] = (depth_level_t *)calloc(DEPTH_LEVELS, sizeof(depth_level_t));
        bot->depth_asks_cache[i] = (depth_level_t *)calloc(DEPTH_LEVELS, sizeof(depth_level_t));
    }

    return 1;
}

// =============================================================================
// MAIN STEP LOOP
// =============================================================================

int trading_bot_try_execute(TradingBot *bot, const result_t *r, uint64_t now_cycles) {
    if (!bot || !r)
        return 0;
    if (!bot->trading_enabled)
        return 0;

    const int venue_id = bot->venue_id;
    if (r->leg1_venue_id != venue_id || r->leg2_venue_id != venue_id || r->leg3_venue_id != venue_id)
        return 0;

    const tick_time_t max_result_age_cycles = bot->timing.max_result_age_cycles;
    if (r->ts_cycles > 0 && max_result_age_cycles > 0) {
        uint64_t age_cycles = (now_cycles > r->ts_cycles) ? (now_cycles - r->ts_cycles) : 0;
        if (age_cycles > max_result_age_cycles) {
            if constexpr (params::apps::ENABLE_HOT_LOGGING) {
                if (bot->cfg.print_decisions) {
                    log_warn("trading", "stale_result", "v%d: result age %.3fms > %.3fms",
                             venue_id,
                             ticks_cycles_to_ms_f(age_cycles),
                             ticks_cycles_to_ms_f(max_result_age_cycles));
                }
            }
            metrics::inc_result_age_dropped();
            return 0;
        }
    }

    if (!venue_is_healthy(venue_id)) [[unlikely]] {
        if constexpr (params::apps::ENABLE_HOT_LOGGING) {
            if (bot->cfg.print_decisions) {
                log_warn("trading", "venue_unhealthy", "v%d: paused (recent disconnect)", venue_id);
            }
        }
        return 0;
    }

    int mid_idx = r->mid_i - 1;
    int end_idx = r->end_i - 1;
    if (mid_idx < 0 || end_idx < 0)
        return 0;

    arb_error_info_t pre_info{};
    arb_error_t pre_err = risk_ctx_pre_execute_check(bot->risk_context, mid_idx, end_idx, now_cycles, &pre_info);
    if (arb_failed(pre_err)) {
        if constexpr (params::apps::ENABLE_HOT_LOGGING) {
            if (bot->cfg.print_decisions) {
                log_warn("trading", "pre_execute_blocked",
                         "blocked: %s (leg=%d thr=%.4f obs=%.4f)",
                         arb_error_name(pre_err),
                         pre_info.leg_idx, pre_info.threshold, pre_info.observed);
            }
        }
        return 0;
    }

    double edge_bps = rate_to_bps(r->edge);
    if (!risk_ctx_check_edge(bot->risk_context, edge_bps))
        return 0;

    if (bot->timing.max_ingest_to_decision_cycles > 0 &&
        r->ingest_to_decision_cycles > bot->timing.max_ingest_to_decision_cycles)
        return 0;

    const tick_time_t max_quote_age_cycles = bot->timing.max_quote_age_cycles;
    auto is_blocking_quote = [&](int from_idx, int to_idx, int inverted) -> bool {
        int base_idx = (inverted == 0) ? from_idx : to_idx;
        int quote_idx = (inverted == 0) ? to_idx : from_idx;
        runtime_audit_quote_t aq{};
        if (runtime_audit_get(bot->rt, venue_id, base_idx, quote_idx, &aq) == 0)
            return false;
        if (aq.ts_local_cycles == 0)
            return false;
        uint64_t local_cycles = aq.ts_local_cycles;
        if (local_cycles > 0 && now_cycles >= local_cycles) {
            tick_time_t age_cycles = now_cycles - local_cycles;
            if (max_quote_age_cycles > 0 && age_cycles > max_quote_age_cycles)
                return true;
        }
        return false;
    };

    bool block_signal =
        is_blocking_quote(bot->start_idx, mid_idx, result_leg1_inverted(r)) ||
        is_blocking_quote(mid_idx, end_idx, result_leg2_inverted(r)) ||
        is_blocking_quote(end_idx, bot->start_idx, result_leg3_inverted(r));
    if (block_signal)
        return 0;

    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        if (bot->cfg.print_decisions) {
            const char *start_ccy = runtime_ccy_at(bot->rt, bot->start_idx);
            const char *mid_ccy = runtime_ccy_at(bot->rt, mid_idx);
            const char *end_ccy = runtime_ccy_at(bot->rt, end_idx);
            double ingest_ms = ticks_cycles_to_ms_f(r->ingest_to_decision_cycles);
            printf("SIGNAL: %s->%s->%s->%s edge=%.2fbps ingest=%.1fms\n",
                   start_ccy, mid_ccy, end_ccy, start_ccy, edge_bps, ingest_ms);
        }
    }

    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        if (bot->cfg.print_leg_details) {
            tri_audit_note_signal(now_cycles);
        }
    }

    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        print_signal_leg_details(bot, mid_idx, end_idx, now_cycles);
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

    uint64_t last_result_cycles = 0;

    // Tick active execution first
    if (bot->active_tri) {
        tri_state_t state = trading_bot_tick_async(bot);
        if (state != TRI_STATE_IDLE) {
            return 0;
        }
    }

    constexpr size_t CHUNK = params::tuning::POLL_CHUNK_SIZE;
    result_t tmp[CHUNK];
    int placed = 0;

    // Single consumer: main loop drains runtime results with bounded batches.
    for (size_t batch = 0; batch < params::tuning::POLL_MAX_BATCHES_SYNC; ++batch) {
        size_t nrows = 0;
        if (!runtime_poll(bot->rt, tmp, CHUNK, &nrows) || nrows == 0)
            break;

        for (size_t k = 0; k < nrows; ++k) {
            result_t *r = &tmp[k];
            uint64_t now_cycles = r->ts_cycles;
            if (now_cycles == 0) [[unlikely]]
                continue;
            last_result_cycles = now_cycles;
            if (!placed && trading_bot_try_execute(bot, r, now_cycles)) [[unlikely]]
                placed = 1;
        }

        if (placed)
            break;
    }

    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        if (bot->cfg.print_leg_details && last_result_cycles != 0) {
            uint64_t audit_now = last_result_cycles;
            if (tri_audit_start_freeze_if_requested(audit_now)) {
                size_t drained = 0;
                for (size_t batch = 0; batch < params::tuning::POLL_MAX_BATCHES_SYNC; ++batch) {
                    size_t nrows = 0;
                    if (!runtime_poll(bot->rt, tmp, CHUNK, &nrows) || nrows == 0)
                        break;
                    drained += nrows;
                }
                uint64_t until_cycles = tri_audit_freeze_until_cycles();
                fprintf(stderr,
                        "TRI_AUDIT_FREEZE start_ns=%llu until_ns=%llu drained=%zu\n",
                        static_cast<unsigned long long>(tsc_to_ns(audit_now)),
                        static_cast<unsigned long long>(tsc_to_ns(until_cycles)),
                        drained);
            }
            if (tri_audit_freeze_completed(audit_now)) {
                fprintf(stderr, "TRI_AUDIT_FREEZE_DONE now_ns=%llu\n",
                        static_cast<unsigned long long>(tsc_to_ns(audit_now)));
            }
        }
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

    for (int i = 0; i < params::buffers::DEPTH_CACHE_ARRAYS; ++i) {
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
