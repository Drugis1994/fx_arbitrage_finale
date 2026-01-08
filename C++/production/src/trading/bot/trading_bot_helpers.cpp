/**
 * trading_bot_helpers.cpp - Helper functions for TradingBot
 * Extracted from trading_bot.cpp for better organization
 */

#include "bot/trading_bot_internal.h"
#include "core/config/params.h"

// =============================================================================
// Instrument Cache Functions
// =============================================================================

int cached_instrument(TradingBot *bot, int from_idx, int to_idx,
                      char *out_instr, size_t out_sz, int *out_inverted) {
    instr_cache_entry *slot = cache_slot(bot, from_idx, to_idx);
    if (!slot) [[unlikely]]
        return 0;

    // Fast path: cached hit (99% of calls after warmup)
    if (slot->valid) [[likely]] {
        size_t copy_len = slot->len < out_sz - 1 ? slot->len : out_sz - 1;
        memcpy(out_instr, slot->instrument, copy_len);
        out_instr[copy_len] = '\0';
        if (out_inverted)
            *out_inverted = slot->inverted;
        return 1;
    }

    // Slow path: cache miss - populate cache (including length)
    int inverted = 0;
    if (!runtime_find_streamed_pair(bot->rt, from_idx, to_idx, out_instr, out_sz, &inverted)) [[unlikely]]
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

const char *venue_symbol(const TradingBot *bot, const char *canonical, int inverted) {
    if (!bot || !canonical)
        return NULL;
    const char *venue_sym = instrument_to_venue_dir(bot->ireg, bot->venue_id, canonical, inverted);
    if (venue_sym)
        return venue_sym;

    if (bot->venue && bot->venue->name) {
        static thread_local char buf[params::buffers::TEMP_FORMAT_BUFFER];
        std::string alt = sym_to_venue(canonical, bot->venue->name);
        if (!alt.empty() && alt != canonical) {
            size_t len = alt.size();
            size_t copy_len = len < sizeof(buf) - 1 ? len : sizeof(buf) - 1;
            memcpy(buf, alt.c_str(), copy_len);
            buf[copy_len] = '\0';
            return buf;
        }
    }
    return NULL;
}

const char *get_venue_symbol(const TradingBot *bot, const char *instrument, int inverted) {
    if (!bot || !instrument)
        return NULL;
    char canon[params::buffers::TEMP_FORMAT_BUFFER];
    instrument_canonicalize(instrument, canon, sizeof(canon));
    return venue_symbol(bot, canon, inverted);
}

// =============================================================================
// Quote/Edge Helpers
// =============================================================================

bool async_get_bid_checked(TradingBot *bot, int from_idx, int to_idx, double *out_bid) {
    if (!bot || !bot->rt || !out_bid)
        return false;
    double bid = 0.0, ask = 0.0;
    uint64_t ts = 0;
    if (!runtime_venue_best(bot->rt, bot->venue_id, from_idx, to_idx, &bid, &ask, &ts))
        return false;
    if (is_quote_stale(ts, ticks_now_cycles(), bot->timing.max_snap_age_cycles, nullptr))
        return false;
    if (!(bid > 0.0))
        return false;
    *out_bid = bid;
    return true;
}

bool async_edge_recheck_two_legs(TradingBot *bot, int from_idx, int mid_idx, int to_idx,
                                  double amount_from, double start_amount, double *out_edge_bps) {
    if (!bot || !(amount_from > 0.0) || !(start_amount > 0.0))
        return false;
    double bid1 = 0.0, bid2 = 0.0;
    if (!async_get_bid_checked(bot, from_idx, mid_idx, &bid1))
        return false;
    if (!async_get_bid_checked(bot, mid_idx, to_idx, &bid2))
        return false;
    double fee_mult = fee_multiplier(bot->cached_taker_fee_bps);
    double mid_amt = amount_from * bid1 * fee_mult;
    double final_amt = mid_amt * bid2 * fee_mult;
    if (!(final_amt > 0.0))
        return false;
    double edge_bps = calc_edge_bps(final_amt, start_amount);
    if (out_edge_bps)
        *out_edge_bps = edge_bps;
    return risk_ctx_check_edge(bot->risk_context, edge_bps);
}

bool async_edge_recheck_one_leg(TradingBot *bot, int from_idx, int to_idx,
                                 double amount_from, double start_amount, double *out_edge_bps) {
    if (!bot || !(amount_from > 0.0) || !(start_amount > 0.0))
        return false;
    double bid = 0.0;
    if (!async_get_bid_checked(bot, from_idx, to_idx, &bid))
        return false;
    double fee_mult = fee_multiplier(bot->cached_taker_fee_bps);
    double final_amt = amount_from * bid * fee_mult;
    if (!(final_amt > 0.0))
        return false;
    double edge_bps = calc_edge_bps(final_amt, start_amount);
    if (out_edge_bps)
        *out_edge_bps = edge_bps;
    return risk_ctx_check_edge(bot->risk_context, edge_bps);
}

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
                              const char **out_ccy) {
    if (!bot || !bot->rt || from_idx < 0) [[unlikely]]
        return false;

    const char *ccy = runtime_ccy_at(bot->rt, from_idx);
    if (!ccy || !ccy[0]) [[unlikely]]
        return false;

    double valid_qty = round_qty_down(qty, step_size);
    if (!(valid_qty > 0.0)) [[unlikely]]
        return false;

    double reserve_amt = (inverted == 0) ? valid_qty : (valid_qty * price);
    if (!(reserve_amt > 0.0)) [[unlikely]]
        return false;

    double free = 0.0, total = 0.0;
    uint64_t age_cycles = 0;
    if (!balance_cache_get_with_age(bot->venue_id, ccy, &free, &total, &age_cycles)) {
        log_warn("trading", "balance_missing", "v%d: no balance cache for %s",
                 bot->venue_id, ccy);
        balance_cache_force_refetch(bot->venue_id);
        return false;
    }
    uint64_t stale_cycles = balance_cache_stale_threshold_cycles();
    if (stale_cycles > 0 && age_cycles > stale_cycles) {
        log_warn("trading", "balance_stale", "v%d: %s balance stale (%.1fms > %.1fms)",
                 bot->venue_id, ccy,
                 ticks_cycles_to_ms_f(age_cycles), ticks_cycles_to_ms_f(stale_cycles));
        balance_cache_force_refetch(bot->venue_id);
        return false;
    }

    if (!balance_cache_reserve(bot->venue_id, ccy, reserve_amt)) {
        log_warn("trading", "balance_insufficient", "v%d: insufficient %s for %.8f",
                 bot->venue_id, ccy, reserve_amt);
        return false;
    }

    if (out_reserved_amt)
        *out_reserved_amt = reserve_amt;
    if (out_ccy)
        *out_ccy = ccy;
    return true;
}

void finalize_balance_for_leg(const TradingBot *bot,
                               int from_idx,
                               int inverted,
                               double reserved_amt,
                               const order_result_t *result) {
    if (!bot || reserved_amt <= 0.0 || !result)
        return;

    const char *ccy = runtime_ccy_at(bot->rt, from_idx);
    if (!ccy || !ccy[0])
        return;

    if (result->rc == ORDER_OK) {
        double cost = (inverted == 0)
            ? result->fill.size
            : (result->fill.size * result->fill.price);
        if (cost > 0.0) {
            balance_cache_apply_fill(bot->venue_id, ccy, cost, reserved_amt);
        } else {
            balance_cache_release(bot->venue_id, ccy, reserved_amt);
        }
    } else {
        balance_cache_release(bot->venue_id, ccy, reserved_amt);
    }
}

// =============================================================================
// USD Estimation
// =============================================================================

bool estimate_start_usd(TradingBot *bot, double amount, double *out_usd) {
    if (!bot || !bot->rt || !(amount > 0.0) || !out_usd)
        return false;
    const char *start_ccy = runtime_ccy_at(bot->rt, bot->start_idx);
    if (!start_ccy || !start_ccy[0])
        return false;
    if (is_usd_stable(start_ccy)) {
        *out_usd = amount;
        return true;
    }

    static const char *USD_TARGETS[] = {"USD", "USDT", "USDC", "BUSD", "FDUSD", "TUSD",
                                        "USDP", "USDG", "GUSD", "PYUSD"};
    int target_idx[params::buffers::USD_TARGETS_MAX];
    int n_targets = 0;
    for (const char *target : USD_TARGETS) {
        int idx = find_ccy_idx(bot->rt, target);
        if (idx >= 0 && n_targets < (int)(sizeof(target_idx) / sizeof(target_idx[0])))
            target_idx[n_targets++] = idx;
    }
    if (n_targets == 0)
        return false;

    double best = 0.0;

    // Direct conversion: START -> USD stable (filter -> compact)
    double direct_bid[params::buffers::USD_TARGETS_MAX];
    int n_direct = 0;
    for (int i = 0; i < n_targets; ++i) {
        double bid = 0.0;
        if (!async_get_bid_checked(bot, bot->start_idx, target_idx[i], &bid))
            continue;
        direct_bid[n_direct] = bid;
        ++n_direct;
    }
    for (int i = 0; i < n_direct; ++i) {
        double est = amount * direct_bid[i];
        if (est > best)
            best = est;
    }

    // Two-hop conversion: START -> MID -> USD stable (filter -> compact)
    int mid_idx_buf[params::buffers::MAX_CURRENCIES];
    double mid_bid[params::buffers::MAX_CURRENCIES];
    int n_mid = 0;
    int n_ccy = runtime_ccy_count(bot->rt);
    for (int mid_idx = 0; mid_idx < n_ccy; ++mid_idx) {
        if (mid_idx == bot->start_idx)
            continue;
        double bid1 = 0.0;
        if (!async_get_bid_checked(bot, bot->start_idx, mid_idx, &bid1))
            continue;
        if (!(bid1 > 0.0))
            continue;
        mid_idx_buf[n_mid] = mid_idx;
        mid_bid[n_mid] = bid1;
        ++n_mid;
    }
    for (int mi = 0; mi < n_mid; ++mi) {
        int mid_idx = mid_idx_buf[mi];
        double bid1 = mid_bid[mi];
        double hop_bid[params::buffers::USD_TARGETS_MAX];
        int n_hop = 0;
        for (int i = 0; i < n_targets; ++i) {
            int to_idx = target_idx[i];
            if (to_idx == mid_idx)
                continue;
            double bid2 = 0.0;
            if (!async_get_bid_checked(bot, mid_idx, to_idx, &bid2))
                continue;
            hop_bid[n_hop] = bid2;
            ++n_hop;
        }
        for (int i = 0; i < n_hop; ++i) {
            double est = amount * bid1 * hop_bid[i];
            if (est > best)
                best = est;
        }
    }

    if (best > 0.0) {
        *out_usd = best;
        return true;
    }
    return false;
}

// =============================================================================
// Trade Logging
// =============================================================================

void emit_trade_log(const TradingBot *bot, trade_log_type_t type,
                     int mid_idx, int end_idx,
                     double start_amt, double final_amt,
                     double edge_bps, int route_id, bool is_async) {
    if (!bot)
        return;
    const char *venue_name = bot_venue_name(bot);
    const char *start_ccy = runtime_ccy_at(bot->rt, bot->start_idx);
    const char *mid_ccy = runtime_ccy_at(bot->rt, mid_idx);
    const char *end_ccy = runtime_ccy_at(bot->rt, end_idx);
    if (!start_ccy) start_ccy = "???";
    if (!mid_ccy) mid_ccy = "???";
    if (!end_ccy) end_ccy = "???";

    trade_log_event_t ev{};
    ev.type = type;
    ev.ts_cycles = ticks_now_cycles();
    ev.venue_id = bot->venue_id;
    ev.route_id = route_id;
    ev.is_async = is_async ? 1 : 0;

    auto copy_str = [](char* dst, size_t n, const char* src) {
        size_t len = strlen(src);
        size_t cpy = (len < n - 1) ? len : n - 1;
        memcpy(dst, src, cpy);
        dst[cpy] = '\0';
    };
    copy_str(ev.venue, sizeof(ev.venue), venue_name);
    copy_str(ev.start_ccy, sizeof(ev.start_ccy), start_ccy);
    copy_str(ev.mid_ccy, sizeof(ev.mid_ccy), mid_ccy);
    copy_str(ev.end_ccy, sizeof(ev.end_ccy), end_ccy);
    ev.start_amount = start_amt;
    ev.final_amount = final_amt;
    ev.edge_bps = edge_bps;
    if (type == TRADE_LOG_TRI_COMPLETE && start_amt > 0.0) {
        ev.pnl = final_amt - start_amt;
        ev.realized_bps = (ev.pnl / start_amt) * params::tuning::BPS_SCALE;
    }
    trade_log_emit(&ev);
}

// =============================================================================
// Depth Fetching
// =============================================================================

int fetch_depth_snapshot(const TradingBot *bot, const char *instrument, int inverted,
                          depth_snapshot_t *out) {
    if (!bot || !bot->venue || !bot->venue->get_depth_snapshot || !out)
        return 0;

    const char *venue_sym = get_venue_symbol(bot, instrument, inverted);
    if (!venue_sym)
        return 0;

    if (!out->bids || !out->asks) {
        out->bids = (depth_level_t *)calloc(DEPTH_LEVELS, sizeof(depth_level_t));
        out->asks = (depth_level_t *)calloc(DEPTH_LEVELS, sizeof(depth_level_t));
        out->max_bids = DEPTH_LEVELS;
        out->max_asks = DEPTH_LEVELS;
    }

    size_t n_bids = 0, n_asks = 0;
    int rc = bot->venue->get_depth_snapshot(
        bot->venue, venue_sym,
        (venue_depth_level_t *)out->bids, &n_bids,
        (venue_depth_level_t *)out->asks, &n_asks,
        DEPTH_LEVELS);

    if (rc != 0) [[unlikely]]
        return 0;

    if (n_bids > out->max_bids) [[unlikely]] {
        if constexpr (params::apps::ENABLE_HOT_LOGGING) {
            fprintf(stderr, "trading_bot: WARNING depth overflow bids %zu -> %zu\n", n_bids, out->max_bids);
        }
        n_bids = out->max_bids;
    }
    if (n_asks > out->max_asks) [[unlikely]] {
        if constexpr (params::apps::ENABLE_HOT_LOGGING) {
            fprintf(stderr, "trading_bot: WARNING depth overflow asks %zu -> %zu\n", n_asks, out->max_asks);
        }
        n_asks = out->max_asks;
    }

    out->n_bids = n_bids;
    out->n_asks = n_asks;
    out->ready = (n_bids > 0 && n_asks > 0) ? 1 : 0;
    out->ts_cycles = ticks_now_cycles();

    size_t len = strlen(instrument);
    size_t copy_len = len < sizeof(out->pair) - 1 ? len : sizeof(out->pair) - 1;
    memcpy(out->pair, instrument, copy_len);
    out->pair[copy_len] = '\0';

    return out->ready;
}
