// pair_arb_depth_verifier.cpp - Implementation of depth verification step
//
// Called from main loop to verify signals from PairArbCache.
// Drains signal queue, fetches depth, runs simulation, returns verified results.
//
// OPTIMIZATION v2: Uses SIMD-optimized flat orderbook for ~16ns verification.
// See flat_orderbook.h for the SIMD implementation.
// Before: ~536ns (T3 with cumulative depth)
// After:  ~16ns (flat orderbook with ARM NEON SIMD) - now faster than T2!

#include "pair_arb_depth_verifier.h"
#include "pair_arb_planner.h"
#include "orderbook/flat_orderbook.h"     // SIMD-optimized verification (~16ns)
#include "utils/ticks.h"
#include "utils/fast_math.h"  // fast_isfinite (works with -ffast-math)
#include "utils/math_utils.h" // fee_multiplier(), round_qty_down()
#include "adapters/common/ticks/tick_table.h"  // lot_size lookup
#include "adapters/common/adapter_state.h"  // T3 Fast Path: CommonState for FlatOrderbook
#include "trading/risk/balance_cache.h"  // balance constraint check
#include "trading/execution/pair_arb_executor.h"  // Pair arb order execution
#include "apps/loop/statistics.h"   // T3 metrics tracking
#include "core/utils/timer.h"  // mono_ns() for latency measurement
#include "core/config/params.h"
#include <cstring>
#include <algorithm>

// =============================================================================
// Depth Verification - Core Algorithm (Legacy - for verify_pair_arb_depth)
// =============================================================================

/**
 * Verify pair arbitrage opportunity through depth simulation.
 *
 * DYNAMICALLY SIZES the order based on available profitable depth.
 * Walks both order books incrementally to find the maximum quantity
 * where the trade remains profitable after slippage and fees.
 *
 * Algorithm:
 * 1. Walk buy asks and sell bids level by level
 * 2. At each increment, calculate marginal and cumulative spread
 * 3. Stop when marginal spread goes negative (no longer profitable)
 * 4. Return the optimal quantity with depth-adjusted VWAPs
 *
 * @param result        In/out: pair_arb_result (quantity is max cap, not target)
 * @param buy_depth     Order book for buy venue (we walk asks)
 * @param sell_depth    Order book for sell venue (we walk bids)
 * @param min_spread_bps Minimum net spread after depth simulation
 * @param min_fill_ratio Minimum fill ratio (0.0-1.0) - unused with dynamic sizing
 * @return 1 if verified profitable, 0 if rejected
 */
int verify_pair_arb_depth(pair_arb_result* result,
                           const depth_snapshot_t* buy_depth,
                           const depth_snapshot_t* sell_depth,
                           double min_spread_bps,
                           double /*min_fill_ratio*/) {
    if (!result || !buy_depth || !sell_depth) return 0;
    if (buy_depth->n_asks == 0 || sell_depth->n_bids == 0) return 0;

    // No artificial quantity cap - depth profitability and balance are the real limits
    // The algorithm stops naturally when marginal spread goes negative
    constexpr double max_qty = params::risk::DEPTH_UNLIMITED_QTY;

    double buy_fee_mult = fee_multiplier(result->buy_fee_bps);
    double sell_fee_mult = fee_multiplier(result->sell_fee_bps);
    double combined_fee_mult = buy_fee_mult * sell_fee_mult;

    // -------------------------------------------------------------------------
    // Incremental walk: find maximum profitable quantity
    // -------------------------------------------------------------------------
    // We use a granular approach: walk the smaller of the two sides
    // and check profitability at each increment

    size_t buy_idx = 0;   // Current ask level
    size_t sell_idx = 0;  // Current bid level
    double buy_level_remaining = 0.0;
    double sell_level_remaining = 0.0;

    double total_buy_qty = 0.0;
    double total_buy_cost = 0.0;
    double total_sell_qty = 0.0;
    double total_sell_proceeds = 0.0;

    // Best profitable state (we'll roll back to this if we go negative)
    double best_qty = 0.0;
    double best_buy_cost = 0.0;
    double best_sell_proceeds = 0.0;
    double best_net_spread_bps = 0.0;

    // Minimum viable quantity (avoid dust trades)
    constexpr double MIN_QTY = params::risk::PAIR_MIN_QTY;

    while (buy_idx < buy_depth->n_asks && sell_idx < sell_depth->n_bids) {
        // Get current prices
        double buy_price = buy_depth->asks[buy_idx].price;
        double sell_price = sell_depth->bids[sell_idx].price;

        if (buy_price <= 0.0 || sell_price <= 0.0 ||
            !fast_isfinite(buy_price) || !fast_isfinite(sell_price)) {
            // Skip invalid levels
            if (buy_price <= 0.0 || !fast_isfinite(buy_price)) {
                buy_idx++;
                buy_level_remaining = 0.0;
            }
            if (sell_price <= 0.0 || !fast_isfinite(sell_price)) {
                sell_idx++;
                sell_level_remaining = 0.0;
            }
            continue;
        }

        // Check if this marginal trade is profitable
        // EXACT fee formula: (sell/buy * combined_fee_mult - 1) * 10000
        double marginal_spread_bps = ((sell_price / buy_price) * combined_fee_mult - 1.0) * params::tuning::BPS_SCALE;

        if (marginal_spread_bps < min_spread_bps) {
            // Marginal trade not profitable - stop here
            break;
        }

        // Initialize remaining if at start of level
        if (buy_level_remaining <= 0.0) {
            buy_level_remaining = buy_depth->asks[buy_idx].quantity;
        }
        if (sell_level_remaining <= 0.0) {
            sell_level_remaining = sell_depth->bids[sell_idx].quantity;
        }

        // How much can we trade at current levels?
        // On sell side, we sell (buy_qty * buy_fee_mult) after fees
        // So effective sell capacity = sell_remaining / buy_fee_mult
        double effective_sell_cap = sell_level_remaining / buy_fee_mult;
        double increment = std::min(buy_level_remaining, effective_sell_cap);

        // Cap at max quantity
        if (total_buy_qty + increment > max_qty) {
            increment = max_qty - total_buy_qty;
        }

        if (increment <= 0.0) break;

        // Execute this increment
        double buy_cost_inc = increment * buy_price;
        double sell_qty_inc = increment * buy_fee_mult;  // After buy fees
        double sell_proceeds_inc = sell_qty_inc * sell_price;

        total_buy_qty += increment;
        total_buy_cost += buy_cost_inc;
        total_sell_qty += sell_qty_inc;
        total_sell_proceeds += sell_proceeds_inc;

        // Update remaining at current levels
        buy_level_remaining -= increment;
        sell_level_remaining -= sell_qty_inc;

        // Move to next level if exhausted
        if (buy_level_remaining <= 0.0) {
            buy_idx++;
            buy_level_remaining = 0.0;
        }
        if (sell_level_remaining <= 0.0) {
            sell_idx++;
            sell_level_remaining = 0.0;
        }

        // Calculate cumulative spread
        if (total_buy_qty >= MIN_QTY && total_buy_cost > 0.0) {
            double cum_buy_vwap = total_buy_cost / total_buy_qty;
            double cum_sell_vwap = total_sell_proceeds / total_sell_qty;
            // EXACT fee formula: (sell/buy * combined_fee_mult - 1) * 10000
            double cum_net_bps = ((cum_sell_vwap / cum_buy_vwap) * combined_fee_mult - 1.0) * params::tuning::BPS_SCALE;

            // Only update best if cumulative is still profitable
            if (cum_net_bps >= min_spread_bps) {
                best_qty = total_buy_qty;
                best_buy_cost = total_buy_cost;
                best_sell_proceeds = total_sell_proceeds;
                best_net_spread_bps = cum_net_bps;
            }
        }

        // Check if we hit max quantity
        if (total_buy_qty >= max_qty) break;
    }

    // -------------------------------------------------------------------------
    // Validate result
    // -------------------------------------------------------------------------
    if (best_qty < MIN_QTY) {
        return 0;  // No profitable quantity found
    }

    double buy_vwap = best_buy_cost / best_qty;
    double sell_qty = best_qty * buy_fee_mult;
    double sell_vwap = best_sell_proceeds / sell_qty;
    double gross_spread_bps = ((sell_vwap / buy_vwap) - 1.0) * params::tuning::BPS_SCALE;
    double net_proceeds = best_sell_proceeds * sell_fee_mult;
    double pnl = net_proceeds - best_buy_cost;

    // -------------------------------------------------------------------------
    // Update result with depth-verified optimal values
    // -------------------------------------------------------------------------
    result->buy_price = buy_vwap;
    result->sell_price = sell_vwap;
    result->quantity = best_qty;  // OPTIMAL quantity based on depth
    result->gross_spread_bps = gross_spread_bps;
    result->net_spread_bps = best_net_spread_bps;
    result->pnl = pnl;

    return 1;  // Verified profitable
}

// =============================================================================
// Signal Queue Processing (T3 Production Path - SIMD Only)
// =============================================================================

size_t pair_arb_verify_step(PairArbDepthVerifier* v, pair_arb_result* out, size_t cap) {
    if (!v || !v->cache || !v->get_venue_stream || !out || cap == 0)
        return 0;

    // T3 Metrics: Capture time at start of verify step
    uint64_t verify_start_ns = timer::mono_ns();

    // Drain signals from queue
    PairArbSignal signals[params::buffers::PAIR_ARB_SIGNAL_QUEUE];
    size_t n_signals = pair_arb_cache_drain_signals(v->cache, signals, params::buffers::PAIR_ARB_SIGNAL_QUEUE);

    if (n_signals == 0)
        return 0;

    // T3 Metrics: Track queue depth (update max atomically)
    uint64_t old_max = stats::g_t3_queue_depth_max.load(std::memory_order_relaxed);
    while (n_signals > old_max) {
        if (stats::g_t3_queue_depth_max.compare_exchange_weak(old_max, n_signals, std::memory_order_relaxed))
            break;
    }

    size_t n_verified = 0;

    for (size_t i = 0; i < n_signals && n_verified < cap; ++i) {
        const PairArbSignal& sig = signals[i];

        // T3 Metrics: Calculate queue latency (time from queue to now)
        if (sig.queued_ts_ns > 0) {
            uint64_t queue_lat = verify_start_ns - sig.queued_ts_ns;
            stats::g_t3_queue_latency_sum_ns.fetch_add(queue_lat, std::memory_order_relaxed);
            stats::g_t3_queue_latency_count.fetch_add(1, std::memory_order_relaxed);
            // Update max queue latency atomically
            uint64_t old_lat_max = stats::g_t3_queue_latency_max_ns.load(std::memory_order_relaxed);
            while (queue_lat > old_lat_max) {
                if (stats::g_t3_queue_latency_max_ns.compare_exchange_weak(old_lat_max, queue_lat, std::memory_order_relaxed))
                    break;
            }
        }

        // Look up pair_str from cache (hot path doesn't copy it for performance)
        const char* pair_str = v->cache->pairs[sig.pair_id].pair_str;

        // Find venue streams
        venue_stream_t* buy_stream = v->get_venue_stream(sig.buy_venue_id, v->venue_user);
        venue_stream_t* sell_stream = v->get_venue_stream(sig.sell_venue_id, v->venue_user);

        if (!buy_stream || !sell_stream)
            continue;

        // =====================================================================
        // T3 PRODUCTION PATH: Pre-computed FlatOrderbook from adapter (SIMD)
        // =====================================================================
        // ~15ns latency via seqlock read of pre-computed depth data.
        // Requires: instrument_ids set in signal, adapter state available.
        // If not available, skip signal (no fallback - production must be configured correctly).

        flat_ob::FlatOrderbook buy_flat, sell_flat;

        // Validate instrument_ids are set
        if (sig.buy_instrument_id < 0 || sig.sell_instrument_id < 0)
            continue;

        // Get buy venue's pre-computed FlatOrderbook (asks - we buy at these prices)
        if (!buy_stream->get_adapter_state)
            continue;
        auto* buy_state = static_cast<adapter::CommonState*>(
            buy_stream->get_adapter_state(buy_stream));
        if (!buy_state)
            continue;

        flat_ob::FlatOrderbook buy_asks_flat, buy_bids_flat;
        if (!buy_state->get_flat_book_fast(sig.buy_instrument_id, buy_asks_flat, buy_bids_flat))
            continue;
        buy_flat = buy_asks_flat;

        // Get sell venue's pre-computed FlatOrderbook (bids - we sell at these prices)
        if (!sell_stream->get_adapter_state)
            continue;
        auto* sell_state = static_cast<adapter::CommonState*>(
            sell_stream->get_adapter_state(sell_stream));
        if (!sell_state)
            continue;

        flat_ob::FlatOrderbook sell_asks_flat, sell_bids_flat;
        if (!sell_state->get_flat_book_fast(sig.sell_instrument_id, sell_asks_flat, sell_bids_flat))
            continue;
        sell_flat = sell_bids_flat;

        // Compute depth availability for result metadata
        double buy_depth_avail = buy_flat.total_qty;
        double sell_depth_avail = sell_flat.total_qty;

        // Configure SIMD verification
        flat_ob::FastPairArbConfig fast_cfg;
        fast_cfg.min_spread_bps = v->cfg.min_spread_bps;
        fast_cfg.buy_fee_bps = v->venue_fee_bps[sig.buy_venue_id];
        fast_cfg.sell_fee_bps = v->venue_fee_bps[sig.sell_venue_id];
        fast_cfg.min_qty = params::risk::PAIR_MIN_QTY;
        fast_cfg.init();  // Pre-compute fee multipliers

        // T3 Metrics: Time the SIMD verification
        uint64_t simd_start_ns = timer::mono_ns();

        // Run SIMD verification using flat orderbook
        flat_ob::FastPairArbResult fast_result = flat_ob::verify_pair_arb_simd(&buy_flat, &sell_flat, fast_cfg);

        // T3 Metrics: Record SIMD verification latency
        uint64_t simd_lat = timer::mono_ns() - simd_start_ns;
        stats::g_t3_verify_latency_sum_ns.fetch_add(simd_lat, std::memory_order_relaxed);
        stats::g_t3_verify_latency_count.fetch_add(1, std::memory_order_relaxed);

        // Build result from signal and fast verification
        pair_arb_result result{};
        std::strncpy(result.pair, pair_str, sizeof(result.pair) - 1);
        result.pair[sizeof(result.pair) - 1] = '\0';
        result.from_idx = sig.i0;
        result.to_idx = sig.j0;
        result.buy_venue_id = sig.buy_venue_id;
        result.sell_venue_id = sig.sell_venue_id;
        result.buy_price = fast_result.buy_vwap;  // Use depth-adjusted VWAP
        result.sell_price = fast_result.sell_vwap;
        result.buy_ts_ns = sig.buy_ts_ns;
        result.sell_ts_ns = sig.sell_ts_ns;
        result.quantity = fast_result.optimal_qty;  // Optimal qty from depth simulation
        result.gross_spread_bps = sig.gross_bps;
        result.net_spread_bps = fast_result.net_spread_bps;
        result.buy_fee_bps = fast_cfg.buy_fee_bps;
        result.sell_fee_bps = fast_cfg.sell_fee_bps;
        result.pnl = fast_result.pnl;

        // Check if verified profitable
        int rc = fast_result.profitable ? 1 : 0;

        // T3 Metrics: Track verified vs rejected
        if (rc != 1) {
            stats::g_t3_signals_rejected.fetch_add(1, std::memory_order_relaxed);
            continue;  // Skip rejected signals
        }
        stats::g_t3_signals_verified.fetch_add(1, std::memory_order_relaxed);

        // =================================================================
        // LOT SIZE ROUNDING - ensure tradeable quantity
        // =================================================================
        // Look up lot_size from tick_table (use buy venue's lot size)
        tick_table::TickEntry tick_info = tick_table::get_info(
            static_cast<uint8_t>(sig.buy_venue_id), pair_str);

        double lot_size = tick_info.lot_size;
        if (lot_size > 0.0 && tick_info.supported) {
            double rounded_qty = round_qty_down(result.quantity, lot_size);
            if (rounded_qty <= 0.0) {
                continue;  // Quantity rounds to zero - skip
            }
            result.quantity = rounded_qty;
            result.lot_size = lot_size;

            // Recalculate PnL with rounded quantity
            // PnL = qty * (sell_vwap - buy_vwap) * fee_multipliers
            double buy_fm = fee_multiplier(result.buy_fee_bps);
            double sell_fm = fee_multiplier(result.sell_fee_bps);
            double sell_qty = result.quantity * buy_fm;
            double net_proceeds = sell_qty * result.sell_price * sell_fm;
            double buy_cost = result.quantity * result.buy_price;
            result.pnl = net_proceeds - buy_cost;
        }

        // =================================================================
        // DEPTH METADATA - for priority scoring & analysis
        // =================================================================
        result.buy_depth_available = buy_depth_avail;
        result.sell_depth_available = sell_depth_avail;
        result.bottleneck_depth = std::min(buy_depth_avail, sell_depth_avail);
        result.depth_verified = 1;

        // =================================================================
        // EXPECTED PNL SCORING - prioritize by USD profit potential
        // =================================================================
        if (v->cfg.use_expected_pnl) {
            // Expected PnL = min(depth) * net_margin * mid_price
            // This scores larger, profitable opportunities higher
            double net_margin_pct = result.net_spread_bps / params::tuning::BPS_SCALE;
            double mid_price = (result.buy_price + result.sell_price) * 0.5;
            result.expected_pnl_usd = result.bottleneck_depth * net_margin_pct * mid_price;
        }

        // =================================================================
        // BALANCE CONSTRAINT CHECK - verify we can execute
        // =================================================================
        // For pair arb: BUY base on venue A (need QUOTE), SELL base on venue B (need BASE)
        if (v->cfg.check_balance && v->rt) {
            const char* base_ccy = runtime_ccy_at(v->rt, result.from_idx);
            const char* quote_ccy = runtime_ccy_at(v->rt, result.to_idx);

            double buffer = 1.0 + v->cfg.balance_buffer;
            bool balance_ok = true;

            // Check QUOTE balance on buy venue (need quote currency to buy base)
            if (quote_ccy) {
                double quote_needed = result.quantity * result.buy_price * buffer;
                double quote_free = 0.0, quote_total = 0.0;
                if (balance_cache_get(result.buy_venue_id, quote_ccy, &quote_free, &quote_total)) {
                    if (quote_free < quote_needed) {
                        // Insufficient quote - try to scale down quantity
                        double max_affordable_base = quote_free / (result.buy_price * buffer);
                        if (max_affordable_base < result.quantity * params::risk::BALANCE_CONSTRAINT_MIN_RATIO) {
                            balance_ok = false;  // Less than threshold - skip entirely
                        } else if (max_affordable_base < result.quantity) {
                            // Constrain to affordable amount (re-round to lot size)
                            double constrained = max_affordable_base;
                            if (result.lot_size > 0.0) {
                                constrained = round_qty_down(constrained, result.lot_size);
                            }
                            if (constrained <= 0.0) {
                                balance_ok = false;
                            } else {
                                result.quantity = constrained;
                                // Recalc PnL with constrained qty
                                double buy_fm = fee_multiplier(result.buy_fee_bps);
                                double sell_fm = fee_multiplier(result.sell_fee_bps);
                                double sell_qty = result.quantity * buy_fm;
                                result.pnl = (sell_qty * result.sell_price * sell_fm) -
                                             (result.quantity * result.buy_price);
                            }
                        }
                    }
                }
                // Note: if balance_cache_get returns 0 (no cache), we proceed
                // The coordinator will do final balance check before execution
            }

            // Check BASE balance on sell venue (need base currency to sell)
            if (balance_ok && base_ccy) {
                double base_needed = result.quantity * buffer;
                double base_free = 0.0, base_total = 0.0;
                if (balance_cache_get(result.sell_venue_id, base_ccy, &base_free, &base_total)) {
                    if (base_free < base_needed) {
                        double max_sellable = base_free / buffer;
                        if (max_sellable < result.quantity * params::risk::BALANCE_CONSTRAINT_MIN_RATIO) {
                            balance_ok = false;
                        } else if (max_sellable < result.quantity) {
                            double constrained = max_sellable;
                            if (result.lot_size > 0.0) {
                                constrained = round_qty_down(constrained, result.lot_size);
                            }
                            if (constrained <= 0.0) {
                                balance_ok = false;
                            } else {
                                result.quantity = constrained;
                                double buy_fm = fee_multiplier(result.buy_fee_bps);
                                double sell_fm = fee_multiplier(result.sell_fee_bps);
                                double sell_qty = result.quantity * buy_fm;
                                result.pnl = (sell_qty * result.sell_price * sell_fm) -
                                             (result.quantity * result.buy_price);
                            }
                        }
                    }
                }
            }

            if (!balance_ok) {
                continue;  // Skip - insufficient balance
            }
        }

        out[n_verified++] = result;
    }

    return n_verified;
}
