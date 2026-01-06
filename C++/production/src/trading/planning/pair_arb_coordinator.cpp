/**
 * pair_arb_coordinator.cpp - Cross-Venue Pair Arbitrage State Machine
 *
 * Sequential 2-leg execution:
 * 1. LEG1_PENDING: Buy order on buy_venue
 * 2. LEG1_DONE: Prepare sell order
 * 3. LEG2_PENDING: Sell order on sell_venue
 * 4. COMPLETE: Both filled successfully
 * 5. UNWIND: Leg1 filled but Leg2 failed - market sell on buy_venue
 */

#include "pair_arb_coordinator.h"
#include "risk/balance_cache.h"
#include "utils/ticks.h"
#include "utils/logger.h"
#include "utils/math_utils.h"  // fee_multiplier()
#include "core/config/params.h"
#include <cstring>
#include <cstdio>
#include <cmath>
#include <algorithm>

// =============================================================================
// State Name Helper
// =============================================================================

const char* pair_arb_state_name(PairArbState state) {
    switch (state) {
        case PairArbState::IDLE:         return "IDLE";
        case PairArbState::LEG1_PENDING: return "LEG1_PENDING";
        case PairArbState::LEG1_DONE:    return "LEG1_DONE";
        case PairArbState::LEG2_PENDING: return "LEG2_PENDING";
        case PairArbState::COMPLETE:     return "COMPLETE";
        case PairArbState::UNWIND:       return "UNWIND";
        case PairArbState::ABORT:        return "ABORT";
        default:                          return "UNKNOWN";
    }
}

// =============================================================================
// Internal Helpers
// =============================================================================

namespace {

// Get venue symbol for a pair (canonical -> venue format)
const char* get_venue_symbol(venue_stream_t* stream, const char* canonical_pair) {
    if (!stream || !canonical_pair) return nullptr;
    // For now, assume canonical format matches venue format
    // In production, use instrument_registry for proper mapping
    return canonical_pair;
}

// Release balance reservation
void release_leg_balance(PairArbCoordinator* c, PairArbLegResult* leg, int venue_id, const char* currency) {
    if (leg->balance_reserved && leg->reserved_amount > 0.0) {
        balance_cache_release(venue_id, currency, leg->reserved_amount);
        leg->balance_reserved = false;
        leg->reserved_amount = 0.0;
    }
}

// Free pending order handle
void free_pending_order(PairArbExecution* exec) {
    if (exec->pending_order) {
        order_free_handle(exec->pending_order);
        exec->pending_order = nullptr;
    }
}

// Cleanup execution and reset to IDLE
void cleanup_execution(PairArbCoordinator* c, PairArbExecution* exec) {
    free_pending_order(exec);

    // Release any remaining balance reservations
    if (exec->from_idx >= 0 && exec->to_idx >= 0) {
        const char* base_ccy = runtime_ccy_at(c->rt, exec->from_idx);
        const char* quote_ccy = runtime_ccy_at(c->rt, exec->to_idx);

        if (quote_ccy) {
            release_leg_balance(c, &exec->leg1, exec->buy_venue_id, quote_ccy);
        }
        if (base_ccy) {
            release_leg_balance(c, &exec->leg2, exec->sell_venue_id, base_ccy);
        }
    }

    exec->state = PairArbState::IDLE;
    exec->error_msg = nullptr;
    exec->error_code = 0;
}

// Submit async order for a leg
order_handle_t* submit_leg_order(PairArbCoordinator* c, PairArbExecution* exec,
                                  venue_stream_t* stream, PairArbLegResult* leg) {
    if (!stream || !leg) return nullptr;

    order_request_t req{};
    req.venue = stream;
    req.symbol = leg->symbol;
    req.side = leg->side;
    req.qty = leg->planned_qty;
    req.type = ORDER_TYPE_MARKET;
    req.step_size = leg->step_size;
    req.max_slip_bps = c->cfg.max_slip_bps;
    req.plan_price = leg->planned_price;

    return order_execute_async(&req, nullptr, nullptr);
}

// Check if order is complete and extract result
// Returns: 1 if complete, 0 if still pending
int check_order_complete(order_handle_t* handle, PairArbLegResult* leg) {
    if (!handle || !leg) return 0;

    // Fast path: check atomic flag first
    if (!handle->fill_ready.load(std::memory_order_acquire)) {
        return 0;
    }

    // Order is ready - extract result
    int status = handle->fill_status.load(std::memory_order_relaxed);

    if (status == 1) {  // ASYNC_ORDER_FILLED
        // Get fill from venue order
        async_order_t* vo = handle->venue_order;
        if (vo) {
            leg->fill_qty = vo->fill.size;
            leg->fill_price = vo->fill.price;
            leg->fee_paid = vo->fill.commission;
        }
        leg->rtt_ms = static_cast<double>(ticks_now_ns() - handle->submit_ns) / params::timing::NS_TO_MS_DIVISOR;
        leg->slip_bps = order_calc_slippage_bps(leg->planned_price, leg->fill_price);
        leg->rc = 0;
        return 1;
    } else {
        // Order failed or was rejected
        leg->rc = -1;
        return 1;
    }
}

// =============================================================================
// State Machine Tick Functions
// =============================================================================

// Tick LEG1_PENDING: waiting for buy order fill
int tick_leg1_pending(PairArbCoordinator* c, PairArbExecution* exec, uint64_t now) {
    // Check timeout
    if (now - exec->leg1_submit_ns > c->cfg.order_timeout_ns) {
        log_warn("pair_arb", "leg1_timeout",
                 "%s: Leg1 buy timeout after %.1fms",
                 exec->pair, static_cast<double>(now - exec->leg1_submit_ns) / params::timing::NS_TO_MS_DIVISOR);
        exec->error_msg = "Leg1 timeout";
        exec->error_code = -7;

        // Cancel order if possible
        if (exec->pending_order && exec->pending_order->venue_order) {
            // TODO: Cancel order via venue API
        }

        // No fills, just abort
        c->stats.leg1_failures++;
        exec->state = PairArbState::ABORT;
        return 1;
    }

    // Check if order is complete
    if (!check_order_complete(exec->pending_order, &exec->leg1)) {
        return 0;  // Still pending
    }

    exec->leg1_fill_ns = now;
    free_pending_order(exec);

    if (exec->leg1.rc != 0) {
        // Leg1 failed - just abort (no inventory stuck)
        log_warn("pair_arb", "leg1_failed",
                 "%s: Leg1 buy failed on v%d",
                 exec->pair, exec->buy_venue_id);
        c->stats.leg1_failures++;
        exec->state = PairArbState::ABORT;
        return 1;
    }

    // Leg1 filled successfully
    c->stats.leg1_fills++;

    if (c->cfg.print_decisions) {
        log_info("pair_arb", "leg1_filled",
                 "%s: bought %.6f @ %.4f on v%d (rtt=%.1fms, slip=%.2fbps)",
                 exec->pair, exec->leg1.fill_qty, exec->leg1.fill_price,
                 exec->buy_venue_id, exec->leg1.rtt_ms, exec->leg1.slip_bps);
    }

    exec->state = PairArbState::LEG1_DONE;
    return 1;
}

// Tick LEG1_DONE: prepare and submit Leg2 sell order
int tick_leg1_done(PairArbCoordinator* c, PairArbExecution* exec, uint64_t now) {
    // Check kill switch between legs
    // TODO: if (risk_kill_switch_active()) { exec->state = PairArbState::UNWIND; return 1; }

    // Calculate sell quantity (what we received from Leg1 minus fees)
    double buy_fee_bps = c->venue_fee_bps[exec->buy_venue_id];
    double received = exec->leg1.fill_qty * fee_multiplier(buy_fee_bps);

    if (received <= 0.0) {
        log_warn("pair_arb", "no_inventory",
                 "%s: No inventory to sell after Leg1 fees", exec->pair);
        exec->error_msg = "Zero inventory after fees";
        exec->state = PairArbState::UNWIND;
        return 1;
    }

    // Prepare Leg2 sell order
    std::strncpy(exec->leg2.symbol, exec->pair, sizeof(exec->leg2.symbol) - 1);
    exec->leg2.symbol[sizeof(exec->leg2.symbol) - 1] = '\0';
    exec->leg2.side = "sell";
    exec->leg2.planned_qty = received;
    exec->leg2.planned_price = exec->sell_price;
    exec->leg2.step_size = 0.0;  // TODO: Get from symbol limits

    // Reserve base currency on sell venue
    const char* base_ccy = runtime_ccy_at(c->rt, exec->from_idx);
    if (base_ccy) {
        // We already have the inventory (from Leg1), so no balance check needed
        // But track reservation for cleanup
        exec->leg2.reserved_amount = received;
        exec->leg2.balance_reserved = true;
    }

    // Submit Leg2 sell order
    exec->leg2_submit_ns = now;
    exec->pending_order = submit_leg_order(c, exec, exec->sell_stream, &exec->leg2);

    if (!exec->pending_order) {
        log_warn("pair_arb", "leg2_submit_failed",
                 "%s: Leg2 sell order submission failed", exec->pair);
        exec->error_msg = "Leg2 submission failed";
        exec->state = PairArbState::UNWIND;
        return 1;
    }

    if (c->cfg.print_decisions) {
        log_info("pair_arb", "leg2_submitted",
                 "%s: selling %.6f @ %.4f on v%d",
                 exec->pair, exec->leg2.planned_qty, exec->leg2.planned_price, exec->sell_venue_id);
    }

    exec->state = PairArbState::LEG2_PENDING;
    return 1;
}

// Tick LEG2_PENDING: waiting for sell order fill
int tick_leg2_pending(PairArbCoordinator* c, PairArbExecution* exec, uint64_t now) {
    // Check timeout
    if (now - exec->leg2_submit_ns > c->cfg.order_timeout_ns) {
        log_warn("pair_arb", "leg2_timeout",
                 "%s: Leg2 sell timeout after %.1fms - STUCK INVENTORY",
                 exec->pair, static_cast<double>(now - exec->leg2_submit_ns) / params::timing::NS_TO_MS_DIVISOR);
        exec->error_msg = "Leg2 timeout";
        exec->error_code = -7;

        c->stats.leg2_failures++;
        exec->state = PairArbState::UNWIND;
        return 1;
    }

    // Check if order is complete
    if (!check_order_complete(exec->pending_order, &exec->leg2)) {
        return 0;  // Still pending
    }

    exec->leg2_fill_ns = now;
    free_pending_order(exec);

    if (exec->leg2.rc != 0) {
        // Leg2 failed - stuck inventory!
        log_warn("pair_arb", "leg2_failed",
                 "%s: Leg2 sell failed on v%d - STUCK INVENTORY",
                 exec->pair, exec->sell_venue_id);
        c->stats.leg2_failures++;
        exec->state = PairArbState::UNWIND;
        return 1;
    }

    // Success! Both legs filled
    c->stats.leg2_fills++;

    // Calculate PnL
    double buy_cost = exec->leg1.fill_qty * exec->leg1.fill_price;
    double buy_fee = buy_cost * (c->venue_fee_bps[exec->buy_venue_id] / params::tuning::BPS_SCALE);
    double sell_proceeds = exec->leg2.fill_qty * exec->leg2.fill_price;
    double sell_fee = sell_proceeds * (c->venue_fee_bps[exec->sell_venue_id] / params::tuning::BPS_SCALE);

    exec->realized_pnl = sell_proceeds - sell_fee - buy_cost - buy_fee;
    c->stats.total_pnl += exec->realized_pnl;

    if (exec->realized_pnl > c->stats.best_trade_pnl) {
        c->stats.best_trade_pnl = exec->realized_pnl;
    }
    if (exec->realized_pnl < c->stats.worst_trade_pnl) {
        c->stats.worst_trade_pnl = exec->realized_pnl;
    }

    if (c->cfg.print_decisions) {
        log_info("pair_arb", "complete",
                 "%s: sold %.6f @ %.4f on v%d (rtt=%.1fms, slip=%.2fbps) PnL=$%.4f",
                 exec->pair, exec->leg2.fill_qty, exec->leg2.fill_price,
                 exec->sell_venue_id, exec->leg2.rtt_ms, exec->leg2.slip_bps,
                 exec->realized_pnl);
    }

    exec->state = PairArbState::COMPLETE;
    return 1;
}

// Tick UNWIND: sell inventory on buy_venue to recover
int tick_unwind(PairArbCoordinator* c, PairArbExecution* exec, uint64_t now) {
    // If we have inventory from Leg1 but Leg2 failed, market sell on buy_venue
    if (exec->leg1.fill_qty > 0.0 && exec->leg2.rc != 0) {
        // Calculate inventory to sell
        double buy_fee_bps = c->venue_fee_bps[exec->buy_venue_id];
        double inventory = exec->leg1.fill_qty * fee_multiplier(buy_fee_bps);

        if (inventory > 0.0) {
            log_warn("pair_arb", "unwind_attempt",
                     "%s: Attempting unwind - selling %.6f on buy_venue v%d",
                     exec->pair, inventory, exec->buy_venue_id);

            // Submit market sell on buy_venue
            order_request_t req{};
            req.venue = exec->buy_stream;
            req.symbol = exec->pair;
            req.side = "sell";
            req.qty = inventory;
            req.type = ORDER_TYPE_MARKET;

            order_result_t result = order_execute(&req);

            if (result.rc == 0) {
                // Unwind successful
                double unwind_proceeds = result.fill.size * result.fill.price;
                double unwind_fee = unwind_proceeds * (buy_fee_bps / params::tuning::BPS_SCALE);
                double buy_cost = exec->leg1.fill_qty * exec->leg1.fill_price;
                double buy_fee = buy_cost * (buy_fee_bps / params::tuning::BPS_SCALE);

                exec->realized_pnl = unwind_proceeds - unwind_fee - buy_cost - buy_fee;
                c->stats.total_pnl += exec->realized_pnl;
                c->stats.unwinds++;

                log_warn("pair_arb", "unwind_success",
                         "%s: Unwind complete - recovered $%.4f",
                         exec->pair, exec->realized_pnl);
            } else {
                // Unwind failed - manual intervention needed!
                c->stats.unwind_failures++;
                log_error("pair_arb", "unwind_failed",
                          "%s: UNWIND FAILED - MANUAL INTERVENTION REQUIRED - %.6f stuck on v%d",
                          exec->pair, inventory, exec->buy_venue_id);
            }
        }
    }

    exec->state = PairArbState::ABORT;
    return 1;
}

}  // anonymous namespace

// =============================================================================
// Public API Implementation
// =============================================================================

int pair_arb_coordinator_init(PairArbCoordinator* c,
                               runtime_ctx* rt,
                               instrument_registry* ireg,
                               const PairArbConfig* cfg) {
    if (!c || !rt) return -1;

    std::memset(c, 0, sizeof(*c));
    c->rt = rt;
    c->ireg = ireg;
    c->cfg = cfg ? *cfg : pair_arb_config_default();
    c->trading_enabled = false;  // Fail-closed
    c->n_active = 0;
    c->n_venues = 0;

    // Initialize all executions to IDLE
    for (int i = 0; i < PAIR_ARB_MAX_CONCURRENT; ++i) {
        c->executions[i].state = PairArbState::IDLE;
    }

    return 0;
}

void pair_arb_coordinator_destroy(PairArbCoordinator* c) {
    if (!c) return;

    // Cleanup any active executions
    for (int i = 0; i < PAIR_ARB_MAX_CONCURRENT; ++i) {
        if (c->executions[i].state != PairArbState::IDLE) {
            cleanup_execution(c, &c->executions[i]);
        }
    }
}

void pair_arb_coordinator_add_venue(PairArbCoordinator* c,
                                     int venue_id,
                                     venue_stream_t* stream,
                                     double fee_bps) {
    if (!c || venue_id < 0 || venue_id >= params::buffers::PAIR_ARB_MAX_VENUES) return;

    c->venue_streams[venue_id] = stream;
    c->venue_fee_bps[venue_id] = fee_bps;
    c->venue_enabled[venue_id] = (stream != nullptr);
    if (stream) c->n_venues++;
}

void pair_arb_coordinator_set_trading_enabled(PairArbCoordinator* c, bool enabled) {
    if (c) c->trading_enabled = enabled;
}

bool pair_arb_coordinator_is_trading_enabled(const PairArbCoordinator* c) {
    return c && c->trading_enabled;
}

bool pair_arb_coordinator_can_accept(const PairArbCoordinator* c) {
    if (!c || !c->trading_enabled) return false;

    for (int i = 0; i < PAIR_ARB_MAX_CONCURRENT; ++i) {
        if (c->executions[i].state == PairArbState::IDLE) {
            return true;
        }
    }
    return false;
}

int pair_arb_coordinator_submit(PairArbCoordinator* c, const pair_arb_result* opp) {
    if (!c || !opp) return -1;
    if (!c->trading_enabled) {
        c->stats.rejected++;
        return -1;
    }

    // Validate venues
    int buy_id = opp->buy_venue_id;
    int sell_id = opp->sell_venue_id;

    if (buy_id < 0 || buy_id >= params::buffers::PAIR_ARB_MAX_VENUES ||
        sell_id < 0 || sell_id >= params::buffers::PAIR_ARB_MAX_VENUES) {
        c->stats.rejected++;
        return -1;
    }

    venue_stream_t* buy_stream = c->venue_streams[buy_id];
    venue_stream_t* sell_stream = c->venue_streams[sell_id];

    if (!buy_stream || !sell_stream) {
        c->stats.rejected++;
        return -1;
    }

    // Find free execution slot
    int slot = -1;
    for (int i = 0; i < PAIR_ARB_MAX_CONCURRENT; ++i) {
        if (c->executions[i].state == PairArbState::IDLE) {
            slot = i;
            break;
        }
    }
    if (slot < 0) {
        c->stats.rejected++;
        return -1;
    }

    // Validate edge
    if (opp->net_spread_bps < c->cfg.min_edge_bps) {
        c->stats.rejected++;
        return -1;
    }
    if (opp->net_spread_bps > c->cfg.max_edge_bps) {
        log_warn("pair_arb", "suspicious_edge",
                 "%s: Edge %.2f bps too high (max=%.2f) - rejecting",
                 opp->pair, opp->net_spread_bps, c->cfg.max_edge_bps);
        c->stats.rejected++;
        return -1;
    }

    // Validate notional
    double notional = opp->quantity * opp->buy_price;
    if (notional < c->cfg.min_notional_usd || notional > c->cfg.max_notional_usd) {
        c->stats.rejected++;
        return -1;
    }

    // Reserve balance for Leg1 (quote currency on buy venue)
    const char* quote_ccy = runtime_ccy_at(c->rt, opp->to_idx);
    double quote_needed = opp->quantity * opp->buy_price * (1.0 + c->cfg.balance_buffer);

    if (!balance_cache_reserve(buy_id, quote_ccy, quote_needed)) {
        log_warn("pair_arb", "insufficient_balance",
                 "%s: Insufficient %s balance on v%d for %.4f",
                 opp->pair, quote_ccy ? quote_ccy : "?", buy_id, quote_needed);
        c->stats.rejected++;
        return -1;
    }

    // Initialize execution
    PairArbExecution* exec = &c->executions[slot];
    std::memset(exec, 0, sizeof(*exec));

    std::strncpy(exec->pair, opp->pair, sizeof(exec->pair) - 1);
    exec->pair[sizeof(exec->pair) - 1] = '\0';
    exec->from_idx = opp->from_idx;
    exec->to_idx = opp->to_idx;
    exec->buy_venue_id = buy_id;
    exec->sell_venue_id = sell_id;
    exec->buy_stream = buy_stream;
    exec->sell_stream = sell_stream;
    exec->planned_qty = opp->quantity;
    exec->buy_price = opp->buy_price;
    exec->sell_price = opp->sell_price;
    exec->expected_edge_bps = opp->net_spread_bps;
    exec->expected_pnl = opp->pnl;
    exec->start_ns = ticks_now_ns();

    // Prepare Leg1 buy order
    std::strncpy(exec->leg1.symbol, opp->pair, sizeof(exec->leg1.symbol) - 1);
    exec->leg1.symbol[sizeof(exec->leg1.symbol) - 1] = '\0';
    exec->leg1.side = "buy";
    exec->leg1.planned_qty = opp->quantity;
    exec->leg1.planned_price = opp->buy_price;
    exec->leg1.step_size = 0.0;  // TODO: Get from symbol limits
    exec->leg1.reserved_amount = quote_needed;
    exec->leg1.balance_reserved = true;

    // Submit Leg1 buy order
    exec->leg1_submit_ns = ticks_now_ns();
    exec->pending_order = submit_leg_order(c, exec, buy_stream, &exec->leg1);

    if (!exec->pending_order) {
        // Release balance and abort
        balance_cache_release(buy_id, quote_ccy, quote_needed);
        exec->leg1.balance_reserved = false;
        exec->state = PairArbState::ABORT;
        c->stats.rejected++;
        return -1;
    }

    exec->state = PairArbState::LEG1_PENDING;
    c->n_active++;
    c->stats.total_attempts++;

    if (c->cfg.print_decisions) {
        log_info("pair_arb", "submitted",
                 "%s: buy %.6f @ %.4f on v%d, sell on v%d (edge=%.2fbps)",
                 opp->pair, opp->quantity, opp->buy_price, buy_id, sell_id, opp->net_spread_bps);
    }

    return slot;
}

size_t pair_arb_coordinator_step(PairArbCoordinator* c) {
    if (!c) return 0;

    uint64_t now = ticks_now_ns();
    size_t transitions = 0;

    for (int i = 0; i < PAIR_ARB_MAX_CONCURRENT; ++i) {
        PairArbExecution* exec = &c->executions[i];

        switch (exec->state) {
            case PairArbState::IDLE:
                break;

            case PairArbState::LEG1_PENDING:
                transitions += tick_leg1_pending(c, exec, now);
                break;

            case PairArbState::LEG1_DONE:
                transitions += tick_leg1_done(c, exec, now);
                break;

            case PairArbState::LEG2_PENDING:
                transitions += tick_leg2_pending(c, exec, now);
                break;

            case PairArbState::UNWIND:
                transitions += tick_unwind(c, exec, now);
                break;

            case PairArbState::COMPLETE:
            case PairArbState::ABORT:
                // Final states - cleanup and reset
                cleanup_execution(c, exec);
                c->n_active--;
                transitions++;
                break;
        }
    }

    return transitions;
}

const PairArbExecution* pair_arb_coordinator_get_execution(const PairArbCoordinator* c, int idx) {
    if (!c || idx < 0 || idx >= PAIR_ARB_MAX_CONCURRENT) return nullptr;
    return &c->executions[idx];
}

PairArbStats pair_arb_coordinator_get_stats(const PairArbCoordinator* c) {
    if (!c) return {};
    return c->stats;
}
