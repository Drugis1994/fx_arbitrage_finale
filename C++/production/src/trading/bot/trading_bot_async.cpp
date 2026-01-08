/**
 * trading_bot_async.cpp - Async Triangle Execution State Machine
 * Extracted from trading_bot.cpp for better organization
 */

#include "bot/trading_bot_internal.h"
#include "execution/depth_simulator.h"
#include "execution/order_executor_usockets_adapter.h"
#include "core/config/params.h"
#include "risk/balance_poller.h"
#include "risk/inventory_ledger.h"

// =============================================================================
// Execution Context Management
// =============================================================================

tri_execution_t* create_tri_execution(TradingBot *bot, int mid_idx, int end_idx,
                                       int leg1_inv, int leg2_inv, int leg3_inv,
                                       int route_id, double edge_bps) {
    // Use embedded struct instead of heap allocation (~200-400ns savings)
    tri_execution_t* exec = &bot->embedded_tri;
    memset(exec, 0, sizeof(*exec));

    exec->state = TRI_STATE_IDLE;
    exec->start_idx = bot->start_idx;
    exec->mid_idx = mid_idx;
    exec->end_idx = end_idx;
    exec->leg1_inv = leg1_inv;
    exec->leg2_inv = leg2_inv;
    exec->leg3_inv = leg3_inv;
    exec->route_id = route_id;
    exec->edge_bps = edge_bps;
    exec->start_amount = bot->cfg.max_notional_start;
    exec->start_cycles = ticks_now_cycles();

    return exec;
}

void free_tri_execution(tri_execution_t* exec) {
    if (exec) {
        if (exec->pending_order) {
            order_free_handle(exec->pending_order);
            exec->pending_order = nullptr;
        }
        exec->state = TRI_STATE_IDLE;
    }
}

static double planned_gross_recv(const tri_leg_result_t *leg) {
    if (!leg)
        return 0.0;
    return compute_filled_recv(leg->inverted, leg->planned_units, leg->planned_price);
}

static double planned_spent_amount(const tri_leg_result_t *leg) {
    if (!leg || !(leg->planned_units > 0.0))
        return 0.0;
    if (leg->inverted == 0)
        return leg->planned_units;
    if (leg->planned_price > 0.0)
        return leg->planned_units * leg->planned_price;
    return 0.0;
}

static void log_leg_plan(const TradingBot *bot, const tri_leg_result_t *leg,
                         const char *label, double fee_bps) {
    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        if (!bot || !leg || !bot->cfg.print_leg_details)
            return;
        const char *from = runtime_ccy_at(bot->rt, leg->from_idx);
        const char *to = runtime_ccy_at(bot->rt, leg->to_idx);
        if (!from) from = "?";
        if (!to) to = "?";
        double gross = planned_gross_recv(leg);
        double net = gross * fee_multiplier(fee_bps);
        double fee_amt = gross - net;
        double spent = planned_spent_amount(leg);
        fprintf(stderr,
                "TRI_LEG_PLAN %s %s->%s pair=%s side=%s price=%.8f units=%.6f spend=%.6f gross=%.6f fee=%.6f(%.2fbps) net=%.6f\n",
                label, from, to,
                leg->instrument[0] ? leg->instrument : "?",
                leg->side ? leg->side : "?",
                leg->planned_price, leg->planned_units, spent, gross, fee_amt, fee_bps, net);
    } else {
        (void)bot;
        (void)leg;
        (void)label;
        (void)fee_bps;
    }
}

static void log_leg_fill(const TradingBot *bot, const tri_leg_result_t *leg,
                         const char *label, double fee_bps) {
    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        if (!bot || !leg || !bot->cfg.print_leg_details)
            return;
        if (!(leg->fill_size > 0.0) || !(leg->fill_price > 0.0))
            return;
        const char *from = runtime_ccy_at(bot->rt, leg->from_idx);
        const char *to = runtime_ccy_at(bot->rt, leg->to_idx);
        if (!from) from = "?";
        if (!to) to = "?";
        double gross = compute_filled_recv(leg->inverted, leg->fill_size, leg->fill_price);
        double net = gross * fee_multiplier(fee_bps);
        double fee_amt = gross - net;
        double spent = async_spent_amount(leg);
        fprintf(stderr,
                "TRI_LEG_FILL %s %s->%s pair=%s side=%s fill=%.6f @ %.8f spend=%.6f gross=%.6f fee=%.6f(%.2fbps) net=%.6f slip=%.2fbps rtt=%.1fms\n",
                label, from, to,
                leg->instrument[0] ? leg->instrument : "?",
                leg->side ? leg->side : "?",
                leg->fill_size, leg->fill_price, spent, gross, fee_amt, fee_bps, net,
                leg->slip_bps, leg->rtt_ms);
    } else {
        (void)bot;
        (void)leg;
        (void)label;
        (void)fee_bps;
    }
}

// =============================================================================
// Async Leg Planning
// =============================================================================

static double async_find_optimal_size(TradingBot *bot,
                                      int mid_idx, int end_idx,
                                      int leg1_inv, int leg2_inv, int leg3_inv,
                                      double max_start_qty, double min_start_qty,
                                      depth_result_t *out_result)
{
    if (!bot || !bot->venue || !bot->venue->get_depth_snapshot)
        return 0.0;
    if (!(max_start_qty > 0.0) || !(min_start_qty > 0.0))
        return 0.0;

    char instr1[params::buffers::PAIR_STR_SIZE] = {0};
    char instr2[params::buffers::PAIR_STR_SIZE] = {0};
    char instr3[params::buffers::PAIR_STR_SIZE] = {0};
    int inv1 = 0, inv2 = 0, inv3 = 0;

    if (!cached_instrument(bot, bot->start_idx, mid_idx, instr1, sizeof(instr1), &inv1))
        return 0.0;
    if (!cached_instrument(bot, mid_idx, end_idx, instr2, sizeof(instr2), &inv2))
        return 0.0;
    if (!cached_instrument(bot, end_idx, bot->start_idx, instr3, sizeof(instr3), &inv3))
        return 0.0;

    if (inv1 != leg1_inv || inv2 != leg2_inv || inv3 != leg3_inv) {
        log_warn("trading", "depth_inv_mismatch",
                 "v%d: depth inversion mismatch L1(%d!=%d) L2(%d!=%d) L3(%d!=%d)",
                 bot->venue_id, inv1, leg1_inv, inv2, leg2_inv, inv3, leg3_inv);
    }

    symbol_limits_t lim1 = risk_ctx_get_symbol_limits(bot->risk_context, instr1);
    symbol_limits_t lim2 = risk_ctx_get_symbol_limits(bot->risk_context, instr2);
    symbol_limits_t lim3 = risk_ctx_get_symbol_limits(bot->risk_context, instr3);
    double step_leg1 = lim1.step_size > 0.0 ? lim1.step_size : 0.0;
    double step_leg2 = lim2.step_size > 0.0 ? lim2.step_size : 0.0;
    double step_leg3 = lim3.step_size > 0.0 ? lim3.step_size : 0.0;

    depth_snapshot_t snap1 = {};
    depth_snapshot_t snap2 = {};
    depth_snapshot_t snap3 = {};
    snap1.bids = bot->depth_bids_cache[0];
    snap1.asks = bot->depth_asks_cache[0];
    snap1.max_bids = snap1.max_asks = params::buffers::DEPTH_LEVELS;
    snap2.bids = bot->depth_bids_cache[1];
    snap2.asks = bot->depth_asks_cache[1];
    snap2.max_bids = snap2.max_asks = params::buffers::DEPTH_LEVELS;
    snap3.bids = bot->depth_bids_cache[2];
    snap3.asks = bot->depth_asks_cache[2];
    snap3.max_bids = snap3.max_asks = params::buffers::DEPTH_LEVELS;

    if (!fetch_depth_snapshot(bot, instr1, leg1_inv, &snap1))
        return 0.0;
    if (!fetch_depth_snapshot(bot, instr2, leg2_inv, &snap2))
        return 0.0;
    if (!fetch_depth_snapshot(bot, instr3, leg3_inv, &snap3))
        return 0.0;

    return depth_find_max_size(&snap1, &snap2, &snap3,
                               leg1_inv, leg2_inv, leg3_inv,
                               bot->cached_taker_fee_bps,
                               bot->cfg.min_edge_bps,
                               max_start_qty,
                               min_start_qty,
                               step_leg1, step_leg2, step_leg3,
                               out_result);
}

int async_plan_leg(TradingBot *bot, int from_idx, int to_idx, double amount_from,
                    tri_leg_result_t *out, uint64_t now_cycles) {
    if (!bot || !out || amount_from <= 0.0) [[unlikely]]
        return 0;

    int inverted = 0;
    if (!cached_instrument(bot, from_idx, to_idx, out->instrument, sizeof(out->instrument), &inverted)) {
        const char *from = runtime_ccy_at(bot->rt, from_idx);
        const char *to = runtime_ccy_at(bot->rt, to_idx);
        log_warn("trading", "async_no_instrument",
                 "v%d: no streamed instrument for %s->%s", bot->venue_id, from ? from : "?", to ? to : "?");
        if constexpr (params::apps::ENABLE_HOT_LOGGING) {
            if (bot->cfg.print_leg_details) {
                fprintf(stderr, "TRI_LEG_PLAN_FAIL %s->%s reason=no_instrument\n",
                        from ? from : "?", to ? to : "?");
            }
        }
        return 0;
    }
    out->inverted = inverted;
    out->from_idx = from_idx;
    out->to_idx = to_idx;
    out->reserved_amount = 0.0;
    out->balance_reserved = 0;

    symbol_limits_t lim = risk_ctx_get_symbol_limits(bot->risk_context, out->instrument);
    out->step_size = lim.step_size > 0.0 ? lim.step_size : params::risk::MIN_VIABLE_SIZE;

    double bid = NAN, ask = NAN;
    uint64_t ts = 0;
    if (!runtime_venue_best(bot->rt, bot->venue_id, from_idx, to_idx, &bid, &ask, &ts)) {
        log_warn("trading", "async_no_quote", "v%d: no quote for %s", bot->venue_id, out->instrument);
        if constexpr (params::apps::ENABLE_HOT_LOGGING) {
            if (bot->cfg.print_leg_details) {
                fprintf(stderr, "TRI_LEG_PLAN_FAIL pair=%s reason=no_quote\n",
                        out->instrument[0] ? out->instrument : "?");
            }
        }
        return 0;
    }

    uint64_t now = now_cycles ? now_cycles : ticks_now_cycles();
    uint64_t age_cycles = 0;
    if (is_quote_stale(ts, now, bot->timing.max_snap_age_cycles, &age_cycles)) {
        double age_ms = ticks_cycles_to_ms_f(age_cycles);
        double max_ms = ticks_cycles_to_ms_f(bot->timing.max_snap_age_cycles);
        log_warn("trading", "async_stale_quote",
                 "v%d: quote too old (%.1fms > %.1fms) for %s",
                 bot->venue_id, age_ms, max_ms, out->instrument);
        if constexpr (params::apps::ENABLE_HOT_LOGGING) {
            if (bot->cfg.print_leg_details) {
                fprintf(stderr, "TRI_LEG_PLAN_FAIL pair=%s reason=stale_quote age_ms=%.1f max_ms=%.1f\n",
                        out->instrument[0] ? out->instrument : "?", age_ms, max_ms);
            }
        }
        return 0;
    }

    if (inverted == 0) {
        if (!(bid > 0.0)) {
            log_warn("trading", "async_bad_bid", "v%d: invalid bid=%.8f for %s", bot->venue_id, bid, out->instrument);
            if constexpr (params::apps::ENABLE_HOT_LOGGING) {
                if (bot->cfg.print_leg_details) {
                    fprintf(stderr, "TRI_LEG_PLAN_FAIL pair=%s reason=bad_bid bid=%.8f\n",
                            out->instrument[0] ? out->instrument : "?", bid);
                }
            }
            return 0;
        }
        out->side = "sell";
        out->planned_units = amount_from;
        out->planned_price = bid;
    } else {
        if (!(ask > 0.0)) {
            log_warn("trading", "async_bad_ask", "v%d: invalid ask=%.8f for %s", bot->venue_id, ask, out->instrument);
            if constexpr (params::apps::ENABLE_HOT_LOGGING) {
                if (bot->cfg.print_leg_details) {
                    fprintf(stderr, "TRI_LEG_PLAN_FAIL pair=%s reason=bad_ask ask=%.8f\n",
                            out->instrument[0] ? out->instrument : "?", ask);
                }
            }
            return 0;
        }
        out->side = "buy";
        out->planned_units = amount_from / ask;
        out->planned_price = ask;
    }
    if (!(out->planned_units > 0.0)) {
        log_warn("trading", "async_zero_units", "v%d: planned units=%.8f <= 0 for %s", bot->venue_id, out->planned_units, out->instrument);
        if constexpr (params::apps::ENABLE_HOT_LOGGING) {
            if (bot->cfg.print_leg_details) {
                fprintf(stderr, "TRI_LEG_PLAN_FAIL pair=%s reason=zero_units units=%.8f\n",
                        out->instrument[0] ? out->instrument : "?", out->planned_units);
            }
        }
        return 0;
    }
    return 1;
}

// =============================================================================
// Fill Amount Helpers
// =============================================================================

double async_filled_recv(const tri_leg_result_t *leg) {
    if (!leg)
        return 0.0;
    return compute_filled_recv(leg->inverted, leg->fill_size, leg->fill_price);
}

double async_net_recv(const tri_leg_result_t *leg, double fee_bps) {
    if (!leg)
        return 0.0;
    if (fee_bps < 0.0 || fee_bps >= params::tuning::BPS_SCALE)
        return 0.0;
    double gross = compute_filled_recv(leg->inverted, leg->fill_size, leg->fill_price);
    if (gross <= 0.0)
        return 0.0;
    return gross * fee_multiplier(fee_bps);
}

double async_spent_amount(const tri_leg_result_t *leg) {
    if (!leg || !(leg->fill_size > 0.0))
        return 0.0;
    if (leg->inverted == 0)
        return leg->fill_size;
    if (leg->fill_price > 0.0)
        return leg->fill_size * leg->fill_price;
    return 0.0;
}

// =============================================================================
// Order Submission
// =============================================================================

order_handle_t* async_submit_leg(TradingBot *bot, tri_leg_result_t *leg, const char *label) {
    if (!bot || !bot->venue || !leg || !leg->instrument[0] || !(leg->planned_units > 0.0))
        return nullptr;

    const char *venue_instr = get_venue_symbol(bot, leg->instrument, leg->inverted);
    if (!venue_instr) {
        log_warn("trading", "async_no_symbol", "%s: no venue symbol for %s", label, leg->instrument);
        return nullptr;
    }

    double valid_qty = round_qty_down(leg->planned_units, leg->step_size);
    if (leg->step_size > 0.0 && !(valid_qty > 0.0)) {
        log_warn("trading", "async_qty_zero", "%s: qty rounds to zero for %s", label, leg->instrument);
        return nullptr;
    }
    symbol_limits_t lim = risk_ctx_get_symbol_limits(bot->risk_context, leg->instrument);
    if (lim.min_notional > 0.0 && leg->planned_price > 0.0) {
        double notional = valid_qty * leg->planned_price;
        if (notional < lim.min_notional) {
            log_warn("trading", "async_min_notional",
                     "%s: notional %.8f < min_notional %.8f for %s",
                     label, notional, lim.min_notional, leg->instrument);
            return nullptr;
        }
    }

    double reserved_amt = 0.0;
    if (!reserve_balance_for_leg(bot, leg->from_idx, leg->inverted,
                                 leg->planned_units, leg->planned_price, leg->step_size,
                                 &reserved_amt, nullptr)) {
        log_warn("trading", "async_balance_blocked", "%s: balance check failed for %s",
                 label, leg->instrument);
        return nullptr;
    }

    order_request_t req = {};
    req.venue = bot->venue;
    req.symbol = venue_instr;
    req.side = leg->side;
    req.qty = leg->planned_units;
    req.type = ORDER_TYPE_MARKET;
    req.step_size = leg->step_size;
    req.min_notional = lim.min_notional;
    req.plan_price = leg->planned_price;
    req.max_slip_bps = bot->cfg.max_slip_bps;

    order_handle_t* handle = order_execute_async_usockets(&req);
    if (!handle) {
        order_result_t fail_result{};
        fail_result.rc = ORDER_ERR_VENUE_FAIL;
        finalize_balance_for_leg(bot, leg->from_idx, leg->inverted, reserved_amt, &fail_result);
        log_warn("trading", "async_submit_failed", "%s: order_submit failed (%s)",
                 label, order_execute_usockets_last_error() ? order_execute_usockets_last_error() : "unknown");
        return nullptr;
    }
    leg->reserved_amount = reserved_amt;
    leg->balance_reserved = 1;
    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        if (handle && bot->cfg.print_decisions) {
            log_debug("trading", "async_submit", "%s: %s %s %.4f", label, leg->instrument, leg->side, leg->planned_units);
        }
    }
    return handle;
}

// =============================================================================
// Order Completion Processing
// =============================================================================

static int process_completed_order(TradingBot *bot, order_handle_t *handle,
                                    tri_leg_result_t *leg, const char *label,
                                    int final_status, uint64_t now) {
    order_result_t result = {};
    result.valid_qty = handle->valid_qty;

    uint64_t done_cycles = handle->venue_order ? handle->venue_order->complete_time_cycles : 0;
    if (done_cycles == 0) {
        done_cycles = now;
    }
    uint64_t rtt_cycles = done_cycles - handle->submit_cycles;
    result.rtt_ms = ticks_cycles_to_ms_f(rtt_cycles);

    if (final_status == ASYNC_ORDER_FILLED || final_status == ASYNC_ORDER_PARTIAL) {
        result.rc = (final_status == ASYNC_ORDER_FILLED) ? ORDER_OK : ORDER_ERR_VENUE_FAIL;
        result.error_msg = (final_status == ASYNC_ORDER_PARTIAL) ? "Partial fill" : nullptr;
        result.fill = handle->venue_order->fill;
        if (handle->request.plan_price > 0.0 && result.fill.price > 0.0) {
            double raw_slip = ((result.fill.price - handle->request.plan_price) /
                               handle->request.plan_price) * params::tuning::BPS_SCALE;
            if (handle->request.side && (handle->request.side[0] == 's' ||
                                         handle->request.side[0] == 'S')) {
                result.slip_bps = -raw_slip;
            } else {
                result.slip_bps = raw_slip;
            }
            if (handle->request.max_slip_bps > 0.0 && result.slip_bps > handle->request.max_slip_bps) {
                result.rc = ORDER_ERR_SLIPPAGE;
                result.error_msg = "Slippage exceeded (async)";
            }
        }
    } else if (final_status == ASYNC_ORDER_TIMEOUT) {
        result.rc = ORDER_ERR_TIMEOUT;
        result.error_msg = handle->venue_order ? handle->venue_order->error_msg : "Async order timeout";
    } else {
        result.rc = ORDER_ERR_VENUE_FAIL;
        result.error_msg = handle->venue_order ? handle->venue_order->error_msg : "Order failed";
    }

    leg->fill_size = result.fill.size;
    leg->fill_price = result.fill.price;
    leg->rtt_ms = result.rtt_ms;
    leg->slip_bps = result.slip_bps;
    leg->rc = result.rc;

    if (leg->balance_reserved && leg->reserved_amount > 0.0) {
        finalize_balance_for_leg(bot, leg->from_idx, leg->inverted, leg->reserved_amount, &result);
        leg->balance_reserved = 0;
    }

    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        if (bot && bot->cfg.print_leg_details) {
            log_leg_fill(bot, leg, label, bot->cached_taker_fee_bps);
        }
    }

    if (result.rc == ORDER_OK) {
        if constexpr (params::apps::ENABLE_HOT_LOGGING) {
            if (bot && bot->cfg.print_decisions)
                log_debug("trading", "async_fill", "%s: %.4f @ %.6f slip=%.2fbps rtt=%.1fms",
                          label, leg->fill_size, leg->fill_price, leg->slip_bps, leg->rtt_ms);
        }
    } else {
        log_warn("trading", "async_order_failed", "%s: rc=%d %s", label, result.rc,
                 result.error_msg ? result.error_msg : "");
    }

    return 1;
}

int async_check_order(TradingBot *bot, order_handle_t *handle,
                       tri_leg_result_t *leg, const char *label) {
    if (!handle || !leg)
        return 1;

    order_socket_executor_adapter_poll();

    uint64_t now = ticks_now_cycles();

    // EVENT-DRIVEN PATH: Check atomic signal first
    if (handle->fill_ready.load(std::memory_order_acquire)) [[likely]] {
        int status = handle->fill_status.load(std::memory_order_acquire);
        return process_completed_order(bot, handle, leg, label, status, now);
    }

    // FALLBACK PATH: Poll REST status
    int status = order_poll_async(handle);
    if (status == ASYNC_ORDER_PENDING) {
        if (bot && bot->timing.order_timeout_cycles > 0 &&
            (now - handle->submit_cycles) > bot->timing.order_timeout_cycles) {
            handle->venue_order->complete_time_cycles = now;
            handle->venue_order->error_msg = "Async order timeout";
            async_order_status_update(handle->venue_order, ASYNC_ORDER_TIMEOUT);
            status = ASYNC_ORDER_TIMEOUT;
            if (bot && bot->venue && bot->venue->cancel_order) {
                const char* oid = handle->venue_order->fill.order_id;
                if (oid && *oid) {
                    std::string cancel_id = oid;
                    if (bot->venue->name && strcmp(bot->venue->name, "binance") == 0 &&
                        handle->request.symbol && handle->request.symbol[0]) {
                        cancel_id = std::string(handle->request.symbol) + "|" + oid;
                    }
                    int crc = bot->venue->cancel_order(bot->venue, cancel_id.c_str());
                    if (crc != 0) {
                        log_warn("trading", "async_cancel_failed",
                                 "%s: cancel failed order_id=%s", label, oid);
                    }
                } else {
                    log_warn("trading", "async_cancel_missing_id",
                             "%s: timeout without order_id (cannot cancel)", label);
                }
            }
        } else {
            return 0;  // Still waiting
        }
    }

    return process_completed_order(bot, handle, leg, label, status, now);
}

// =============================================================================
// Sync Unwind (direct market/IOC exit, no burst executor)
// =============================================================================

static bool unwind_execute_leg(TradingBot *bot,
                               int from_idx, int to_idx,
                               double amount_from,
                               const char *label) {
    if (!bot || !bot->venue || !(amount_from > 0.0))
        return false;

    tri_leg_result_t leg{};
    if (!async_plan_leg(bot, from_idx, to_idx, amount_from, &leg)) {
        log_warn("trading", "unwind_plan_failed", "%s: plan failed", label);
        return false;
    }

    const char *venue_instr = get_venue_symbol(bot, leg.instrument, leg.inverted);
    if (!venue_instr) {
        log_warn("trading", "unwind_symbol_missing", "%s: no venue symbol for %s", label, leg.instrument);
        return false;
    }

    double qty = round_qty_down(leg.planned_units, leg.step_size);
    if (leg.step_size > 0.0 && !(qty > 0.0)) {
        log_warn("trading", "unwind_qty_zero", "%s: qty rounds to zero for %s", label, leg.instrument);
        return false;
    }

    symbol_limits_t lim = risk_ctx_get_symbol_limits(bot->risk_context, leg.instrument);
    if (lim.min_notional > 0.0 && leg.planned_price > 0.0) {
        double notional = qty * leg.planned_price;
        if (notional < lim.min_notional) {
            log_warn("trading", "unwind_min_notional",
                     "%s: notional %.8f < min_notional %.8f for %s",
                     label, notional, lim.min_notional, leg.instrument);
            return false;
        }
    }

    venue_fill_t fill{};
    int rc = -1;
    if (bot->venue->place_market) {
        rc = bot->venue->place_market(bot->venue, venue_instr, leg.side, qty, &fill);
    } else if (bot->venue->place_ioc && leg.planned_price > 0.0) {
        rc = bot->venue->place_ioc(bot->venue, venue_instr, leg.side, qty, leg.planned_price, &fill);
    } else {
        log_warn("trading", "unwind_no_order_type", "%s: no market/IOC support on venue", label);
        return false;
    }

    if (rc != 0) {
        log_warn("trading", "unwind_send_failed", "%s: order failed", label);
        return false;
    }

    if (fill.size > 0.0 && fill.price > 0.0) {
        int8_t side = (leg.side[0] == 'b' || leg.side[0] == 'B') ? 1 : -1;
        inventory_ledger_on_fill(bot->venue_id, leg.instrument, side,
                                 fill.size, fill.price, fill.commission, ticks_now_cycles());
    }

    balance_cache_force_refetch(bot->venue_id);
    if (g_balance_poller) {
        g_balance_poller->signal_wakeup();
    }

    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        if (bot->cfg.print_decisions) {
            log_info("trading", "unwind_sent", "%s: %s %s %.6f",
                     label, leg.instrument, leg.side, qty);
        }
    }
    return true;
}

// =============================================================================
// Start Async Triangle
// =============================================================================

int trading_bot_start_triangle_async(TradingBot *bot, int mid_idx, int end_idx,
                                      int leg1_inv, int leg2_inv, int leg3_inv,
                                      int route_id, double edge_bps) {
    if (!bot)
        return 0;

    if (trading_bot_is_executing(bot)) {
        log_warn("trading", "async_busy", "already executing triangle, rejecting new signal");
        return 0;
    }

    tri_execution_t* exec = create_tri_execution(bot, mid_idx, end_idx, leg1_inv, leg2_inv, leg3_inv,
                                                 route_id, edge_bps);
    if (!exec)
        return 0;

    exec->exits = risk_ctx_plan_exits(bot->risk_context, mid_idx, end_idx);
    if (!exec->exits.valid) {
        log_warn("trading", "async_exit_failed", "exit planning failed - aborting");
        free_tri_execution(exec);
        return 0;
    }

    double usd_per_unit = 0.0;
    const bool require_usd_min = (bot->cfg.min_order_size_usd > 0.0);
    if (require_usd_min) {
        if (!estimate_start_usd(bot, 1.0, &usd_per_unit) || !(usd_per_unit > 0.0)) {
            log_warn("trading", "min_order_usd_unknown",
                     "v%d: cannot estimate USD notional for start currency", bot->venue_id);
            free_tri_execution(exec);
            return 0;
        }
    }

    double depth_factor = bot->cfg.depth_factor;
    if (!(depth_factor > 0.0 && depth_factor <= 1.0))
        depth_factor = 1.0;
    double max_start_qty = exec->start_amount * depth_factor;
    double min_start_qty = require_usd_min ? (bot->cfg.min_order_size_usd / usd_per_unit) : params::risk::MIN_VIABLE_SIZE;
    if (min_start_qty < params::risk::MIN_VIABLE_SIZE)
        min_start_qty = params::risk::MIN_VIABLE_SIZE;
    if (max_start_qty < min_start_qty) {
        log_warn("trading", "depth_size_invalid",
                 "v%d: max_start_qty %.6f < min_start_qty %.6f",
                 bot->venue_id, max_start_qty, min_start_qty);
        free_tri_execution(exec);
        return 0;
    }

    depth_result_t depth_result = {};
    double optimal_size = async_find_optimal_size(bot, mid_idx, end_idx,
                                                  leg1_inv, leg2_inv, leg3_inv,
                                                  max_start_qty, min_start_qty,
                                                  &depth_result);
    if (!(optimal_size > 0.0)) {
        log_info("trading", "depth_no_profit",
                 "v%d: no profitable size found (min_edge=%.2fbps)",
                 bot->venue_id, bot->cfg.min_edge_bps);
        free_tri_execution(exec);
        return 0;
    }
    if (bot->cfg.max_edge_bps > 0.0 && depth_result.realized_edge_bps > bot->cfg.max_edge_bps) {
        log_warn("trading", "depth_edge_max",
                 "v%d: depth edge %.2fbps > max_edge_bps %.2f",
                 bot->venue_id, depth_result.realized_edge_bps, bot->cfg.max_edge_bps);
        free_tri_execution(exec);
        return 0;
    }

    exec->start_amount = optimal_size;

    if (require_usd_min) {
        double usd_notional = exec->start_amount * usd_per_unit;
        if (usd_notional < bot->cfg.min_order_size_usd) {
            log_warn("trading", "min_order_usd",
                     "v%d: notional %.4f < min_order_size_usd %.4f",
                     bot->venue_id, usd_notional, bot->cfg.min_order_size_usd);
            free_tri_execution(exec);
            return 0;
        }
    }

    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        if (bot->cfg.print_decisions) {
            log_debug("trading", "depth_optimal",
                      "v%d: size=%.6f edge=%.2fbps L1=%.6f L2=%.6f L3=%.6f",
                      bot->venue_id, optimal_size, depth_result.realized_edge_bps,
                      depth_result.vwap_leg1, depth_result.vwap_leg2, depth_result.vwap_leg3);
        }
    }

    if (!async_plan_leg(bot, bot->start_idx, mid_idx, exec->start_amount, &exec->l1)) {
        log_warn("trading", "async_l1_plan_failed", "L1 plan failed");
        free_tri_execution(exec);
        return 0;
    }

    if (!risk_ctx_check_notional(bot->risk_context, exec->l1.planned_price * exec->l1.planned_units)) {
        log_warn("trading", "async_notional", "notional limit exceeded for L1");
        free_tri_execution(exec);
        return 0;
    }

    const char *venue_name = bot_venue_name(bot);
    const char *start_ccy = runtime_ccy_at(bot->rt, bot->start_idx);
    const char *mid_ccy = runtime_ccy_at(bot->rt, mid_idx);
    const char *end_ccy = runtime_ccy_at(bot->rt, end_idx);
    if (!start_ccy) start_ccy = "???";
    if (!mid_ccy) mid_ccy = "???";
    if (!end_ccy) end_ccy = "???";

    emit_trade_log(bot, TRADE_LOG_TRI_START, mid_idx, end_idx,
                   exec->start_amount, 0.0, exec->edge_bps, exec->route_id, true);
    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        log_info("trading", "tri_start_async", "venue=%s id=%d %s->%s->%s->%s",
                 venue_name, bot->venue_id, start_ccy, mid_ccy, end_ccy, start_ccy);
        printf("TRI-ARB ASYNC v%d(%s): %s->%s->%s->%s\n",
               bot->venue_id, venue_name, start_ccy, mid_ccy, end_ccy, start_ccy);
        log_leg_plan(bot, &exec->l1, "L1", bot->cached_taker_fee_bps);
    }

    bot->state = BOT_STATE_EXEC;
    risk_ctx_order_sent(bot->risk_context);
    exec->l1_start_cycles = ticks_now_cycles();
    exec->pending_order = async_submit_leg(bot, &exec->l1, "L1");

    if (!exec->pending_order) {
        log_warn("trading", "async_l1_submit_failed", "failed to submit L1");
        risk_ctx_order_cancel(bot->risk_context);
        free_tri_execution(exec);
        bot->state = BOT_STATE_IDLE;
        return 0;
    }

    exec->state = TRI_STATE_L1_PENDING;
    bot->active_tri = exec;
    return 1;
}

// =============================================================================
// Async State Machine Tick
// =============================================================================

tri_state_t trading_bot_tick_async(TradingBot *bot) {
    if (!bot || !bot->active_tri) [[unlikely]]
        return TRI_STATE_IDLE;

    tri_execution_t* exec = bot->active_tri;

    switch (exec->state) {
        case TRI_STATE_IDLE:
            break;

        case TRI_STATE_L1_PENDING: {
            if (!async_check_order(bot, exec->pending_order, &exec->l1, "L1"))
                break;

            order_free_handle(exec->pending_order);
            exec->pending_order = nullptr;

            uint64_t rtt_cycles = ticks_now_cycles() - exec->l1_start_cycles;
            risk_ctx_post_leg(bot->risk_context, 1, rtt_cycles, exec->l1.slip_bps, exec->l1.rc == 0);

            if (exec->l1.rc != ORDER_OK) {
                risk_ctx_order_cancel(bot->risk_context);
                if (async_filled_recv(&exec->l1) > 0.0) {
                    exec->state = TRI_STATE_UNWIND;
                    exec->error_msg = "L1 failed (partial fill)";
                } else {
                    exec->state = TRI_STATE_ABORT;
                    exec->error_msg = "L1 failed";
                }
                break;
            }

            risk_ctx_order_done(bot->risk_context, 0.0);

            if (risk_kill_switch_active()) {
                log_warn("trading", "kill_switch", "kill switch active after L1");
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "Kill switch active";
                break;
            }

            if (risk_ctx_should_abort(bot->risk_context, &exec->exits, 1)) {
                log_warn("trading", "async_abort_l1", "exit cost too high");
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "Exit cost too high after L1";
                break;
            }

            exec->state = TRI_STATE_L1_DONE;
        }
        [[fallthrough]];

        case TRI_STATE_L1_DONE: {
            double mid_amt = async_net_recv(&exec->l1, bot->cached_taker_fee_bps);
            if (!(mid_amt > 0.0)) {
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L1 net amount invalid";
                break;
            }
            double edge_bps = 0.0;
            if (!async_edge_recheck_two_legs(bot, exec->mid_idx, exec->end_idx, exec->start_idx,
                                             mid_amt, exec->start_amount, &edge_bps)) {
                log_warn("trading", "edge_recheck_l2", "edge dropped (%.2fbps) before L2", edge_bps);
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "Edge dropped before L2";
                break;
            }
            if (!async_plan_leg(bot, exec->mid_idx, exec->end_idx, mid_amt, &exec->l2)) {
                log_warn("trading", "async_l2_plan_failed", "L2 plan failed");
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L2 plan failed";
                break;
            }
            if (!risk_ctx_check_notional(bot->risk_context, exec->l2.planned_price * exec->l2.planned_units)) {
                log_warn("trading", "async_notional", "notional limit exceeded for L2");
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L2 notional limit exceeded";
                break;
            }

            if constexpr (params::apps::ENABLE_HOT_LOGGING) {
                log_leg_plan(bot, &exec->l2, "L2", bot->cached_taker_fee_bps);
            }

            risk_ctx_order_sent(bot->risk_context);
            exec->l2_start_cycles = ticks_now_cycles();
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
            if (!async_check_order(bot, exec->pending_order, &exec->l2, "L2"))
                break;

            order_free_handle(exec->pending_order);
            exec->pending_order = nullptr;

            uint64_t rtt_cycles = ticks_now_cycles() - exec->l2_start_cycles;
            risk_ctx_post_leg(bot->risk_context, 2, rtt_cycles, exec->l2.slip_bps, exec->l2.rc == 0);

            if (exec->l2.rc != ORDER_OK) {
                risk_ctx_order_cancel(bot->risk_context);
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L2 failed";
                break;
            }

            risk_ctx_order_done(bot->risk_context, 0.0);

            if (risk_kill_switch_active()) {
                log_warn("trading", "kill_switch", "kill switch active after L2");
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "Kill switch active";
                break;
            }

            if (risk_ctx_should_abort(bot->risk_context, &exec->exits, 2)) {
                log_warn("trading", "async_abort_l2", "exit cost too high");
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "Exit cost too high after L2";
                break;
            }

            exec->state = TRI_STATE_L2_DONE;
        }
        [[fallthrough]];

        case TRI_STATE_L2_DONE: {
            double end_amt = async_net_recv(&exec->l2, bot->cached_taker_fee_bps);
            if (!(end_amt > 0.0)) {
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L2 net amount invalid";
                break;
            }
            double edge_bps = 0.0;
            if (!async_edge_recheck_one_leg(bot, exec->end_idx, exec->start_idx,
                                            end_amt, exec->start_amount, &edge_bps)) {
                log_warn("trading", "edge_recheck_l3", "edge dropped (%.2fbps) before L3", edge_bps);
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "Edge dropped before L3";
                break;
            }
            if (!async_plan_leg(bot, exec->end_idx, exec->start_idx, end_amt, &exec->l3)) {
                log_warn("trading", "async_l3_plan_failed", "L3 plan failed");
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L3 plan failed";
                break;
            }
            if (!risk_ctx_check_notional(bot->risk_context, exec->l3.planned_price * exec->l3.planned_units)) {
                log_warn("trading", "async_notional", "notional limit exceeded for L3");
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L3 notional limit exceeded";
                break;
            }

            if constexpr (params::apps::ENABLE_HOT_LOGGING) {
                log_leg_plan(bot, &exec->l3, "L3", bot->cached_taker_fee_bps);
            }

            risk_ctx_order_sent(bot->risk_context);
            exec->l3_start_cycles = ticks_now_cycles();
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
            if (!async_check_order(bot, exec->pending_order, &exec->l3, "L3"))
                break;

            order_free_handle(exec->pending_order);
            exec->pending_order = nullptr;

            uint64_t rtt_cycles = ticks_now_cycles() - exec->l3_start_cycles;
            risk_ctx_post_leg(bot->risk_context, 3, rtt_cycles, exec->l3.slip_bps, exec->l3.rc == 0);

            if (exec->l3.rc != ORDER_OK) {
                risk_ctx_order_cancel(bot->risk_context);
                exec->state = TRI_STATE_UNWIND;
                exec->error_msg = "L3 failed";
                break;
            }

            double final_amt = async_filled_recv(&exec->l3);
            double realized_pnl = final_amt - exec->start_amount;

            emit_trade_log(bot, TRADE_LOG_TRI_COMPLETE, exec->mid_idx, exec->end_idx,
                           exec->start_amount, final_amt, exec->edge_bps, exec->route_id, true);
            if constexpr (params::apps::ENABLE_HOT_LOGGING) {
                log_info("trading", "tri_complete_async", "venue=%s id=%d start=%.2f final=%.2f pnl=%.4f",
                         bot_venue_name(bot), bot->venue_id,
                         exec->start_amount, final_amt, realized_pnl);
                printf("  ASYNC COMPLETE v%d(%s): start=%.2f final=%.2f pnl=%.4f total_time=%.1fms\n",
                       bot->venue_id, bot_venue_name(bot),
                       exec->start_amount, final_amt, realized_pnl,
                       ticks_cycles_to_ms_f(ticks_now_cycles() - exec->start_cycles));
            }

            risk_ctx_order_done(bot->risk_context, realized_pnl);
            exec->state = TRI_STATE_COMPLETE;
            break;
        }

        case TRI_STATE_UNWIND: {
            log_warn("trading", "async_unwind", "UNWIND needed: %s", exec->error_msg ? exec->error_msg : "unknown");

            double mid_recv = async_filled_recv(&exec->l1);
            double mid_spent = async_spent_amount(&exec->l2);
            double mid_remaining = mid_recv - mid_spent;
            if (mid_remaining < 0.0)
                mid_remaining = 0.0;

            double end_recv = async_filled_recv(&exec->l2);
            double end_spent = async_spent_amount(&exec->l3);
            double end_remaining = end_recv - end_spent;
            if (end_remaining < 0.0)
                end_remaining = 0.0;

            if (end_remaining > 0.0) {
                log_warn("trading", "async_unwind_end", "exit END %.6f -> START", end_remaining);
                if (!unwind_execute_leg(bot, exec->end_idx, bot->start_idx, end_remaining, "UNWIND_END")) {
                    log_warn("trading", "async_unwind_failed", "END exit failed");
                }
            }

            if (mid_remaining > 0.0) {
                log_warn("trading", "async_unwind_mid", "exit MID %.6f -> START", mid_remaining);
                if (!unwind_execute_leg(bot, exec->mid_idx, bot->start_idx, mid_remaining, "UNWIND_MID")) {
                    log_warn("trading", "async_unwind_failed", "MID exit failed");
                }
            }

            exec->state = TRI_STATE_ABORT;
            break;
        }

        case TRI_STATE_COMPLETE:
        case TRI_STATE_ABORT: {
            uint64_t total_time = ticks_now_cycles() - exec->start_cycles;
            if (exec->state == TRI_STATE_COMPLETE) {
                risk_ctx_mark_traded(bot->risk_context, ticks_now_cycles());
            }
            if constexpr (params::apps::ENABLE_HOT_LOGGING) {
                printf("  [async] v%d(%s) finished in %.1fms (state=%d)\n",
                       bot->venue_id, bot_venue_name(bot),
                       ticks_cycles_to_ms_f(total_time), (int)exec->state);
            }

            free_tri_execution(exec);
            bot->active_tri = nullptr;
            bot->state = BOT_STATE_IDLE;
            return TRI_STATE_IDLE;
        }
    }

    return exec->state;
}
