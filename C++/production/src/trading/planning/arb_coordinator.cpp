#include "planning/arb_coordinator.h"

#include <algorithm>
#include <array>
#include <cassert>
#include <string.h>
#include <string>
#include <stdlib.h>
#include "utils/ticks.h"
#include "core/config/params.h"

// O(1) bot lookup using pre-computed venue_to_bot_idx table
// Eliminates O(n) linear search on every result processing
[[gnu::hot, gnu::always_inline]]
static inline int find_bot_idx(const ArbCoordinator *c, int venue_id)
{
    if (!c) [[unlikely]] return -1;
    if (venue_id >= 0 && venue_id < ArbCoordinator::MAX_VENUE_LOOKUP) [[likely]] {
        return c->venue_to_bot_idx[venue_id];
    }
    return -1;
}

int arb_coordinator_init(ArbCoordinator *c, runtime_ctx *rt, instrument_registry *ireg,
                         const char *start_ccy, const TradingConfig *cfg_opt)
{
    if (!c || !rt || !ireg || !start_ccy)
        return 0;
    c->rt = rt;
    c->ireg = ireg;
    c->base_cfg = cfg_opt ? *cfg_opt : trading_config_default();
    c->start_ccy = start_ccy;
    c->bots.clear();
    c->venue_ids.clear();
    c->venue_names.clear();
    c->next_bot_idx = 0;

    // Reset O(1) lookup table
    for (int i = 0; i < ArbCoordinator::MAX_VENUE_LOOKUP; ++i) {
        c->venue_to_bot_idx[i] = -1;
    }

    // Validate start_ccy exists
    int idx = -1;
    int n = runtime_ccy_count(rt);
    for (int i = 0; i < n; ++i)
    {
        const char *cname = runtime_ccy_at(rt, i);
        if (cname && strcmp(cname, start_ccy) == 0)
        {
            idx = i;
            break;
        }
    }
    return idx >= 0;
}

int arb_coordinator_add_bot(ArbCoordinator *c, const char *venue_name, int venue_id,
                            venue_stream_t *stream,
                            const char *start_ccy,
                            const TradingConfig *cfg_opt)
{
    if (!c || !stream || !c->rt || !c->ireg)
        return 0;
    TradingBot bot;
    TradingConfig cfg = c->base_cfg;
    if (cfg_opt)
        cfg = *cfg_opt;
    const char *start_ccy_use = (start_ccy && *start_ccy) ? start_ccy : c->start_ccy.c_str();
    if (!trading_bot_init(&bot, c->rt, start_ccy_use, &cfg, stream, venue_id, c->ireg))
        return 0;

    // Record bot index BEFORE push_back (size() gives the index)
    int bot_idx = static_cast<int>(c->bots.size());

    c->bots.push_back(bot);
    c->venue_ids.push_back(venue_id);
    c->venue_names.push_back(venue_name ? venue_name : "");

    // Populate O(1) lookup table for fast venue->bot resolution
    if (venue_id >= 0 && venue_id < ArbCoordinator::MAX_VENUE_LOOKUP) {
        c->venue_to_bot_idx[venue_id] = bot_idx;
    }

    return 1;
}

size_t arb_coordinator_step(ArbCoordinator *c)
{
    if (!c) [[unlikely]]
        return 0;
    if (c->bots.empty()) [[unlikely]]
        return 0;

    if (c->bots.size() == 1)
        return trading_bot_step(&c->bots[0]);

    const size_t n = c->bots.size();
#ifndef NDEBUG
    assert(n <= ArbCoordinator::MAX_VENUE_LOOKUP);
#endif
    std::array<uint8_t, ArbCoordinator::MAX_VENUE_LOOKUP> busy{};
    std::array<uint8_t, ArbCoordinator::MAX_VENUE_LOOKUP> placed{};

    uint64_t now_cycles = ticks_now_cycles();
    for (size_t i = 0; i < n; ++i)
    {
        TradingBot &bot = c->bots[i];
        if (bot.active_tri) {
            tri_state_t state = trading_bot_tick_async(&bot);
            if (state != TRI_STATE_IDLE)
                busy[i] = 1;
        }
    }

    size_t placed_total = 0;
    constexpr size_t CHUNK = params::tuning::POLL_CHUNK_SIZE;
    result_t tmp[CHUNK];

    // Single consumer: main loop drains runtime results with bounded batches.
    for (size_t batch = 0; batch < params::tuning::POLL_MAX_BATCHES_SYNC; ++batch) {
        size_t nrows = 0;
        if (!runtime_poll(c->rt, tmp, CHUNK, &nrows) || nrows == 0)
            break;

        for (size_t k = 0; k < nrows; ++k)
        {
            const result_t *r = &tmp[k];
            int idx = find_bot_idx(c, r->leg1_venue_id);
            if (idx < 0)
                continue;
            if (busy[idx] || placed[idx])
                continue;

            if (trading_bot_try_execute(&c->bots[idx], r, now_cycles))
            {
                placed[idx] = 1;
                placed_total++;
                if (placed_total == n)
                    break;
            }
        }

        if (placed_total == n)
            break;
    }

    return placed_total;
}

void arb_coordinator_reset(ArbCoordinator *c)
{
    if (!c)
        return;
    for (auto &b : c->bots)
    {
        if (b.risk_context)
        {
            risk_ctx_destroy(b.risk_context);
            b.risk_context = nullptr;
        }
        if (b.pair_cache)
        {
            free(b.pair_cache);
            b.pair_cache = nullptr;
        }
    }
    c->bots.clear();
    c->venue_ids.clear();
    c->venue_names.clear();
    c->next_bot_idx = 0;

    // Reset O(1) lookup table
    for (int i = 0; i < ArbCoordinator::MAX_VENUE_LOOKUP; ++i) {
        c->venue_to_bot_idx[i] = -1;
    }
}

void arb_coordinator_destroy(ArbCoordinator *c)
{
    if (!c)
        return;
    arb_coordinator_reset(c);
    c->rt = nullptr;
    c->ireg = nullptr;
}

void arb_coordinator_set_trading_enabled(ArbCoordinator *c, int venue_id, bool enabled)
{
    if (!c)
        return;
    int idx = find_bot_idx(c, venue_id);
    if (idx < 0 || static_cast<size_t>(idx) >= c->bots.size())
        return;
    trading_bot_set_trading_enabled(&c->bots[idx], enabled);
}

void arb_coordinator_set_all_trading_enabled(ArbCoordinator *c, bool enabled)
{
    if (!c)
        return;
    for (auto &bot : c->bots) {
        trading_bot_set_trading_enabled(&bot, enabled);
    }
}
