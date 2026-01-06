#pragma once
#include <stddef.h>
#include <stdint.h>
#include <vector>
#include <string>

#include "bot/trading_bot.h"
#include "venue/venue_stream.h"
#include "registry/instrument_registry.h"
#include "core/config/params.h"

// ArbCoordinator manages multiple venue-bound TradingBot instances.
// It does not split a single triangle across venues (non-atomic), but
// lets you run multiple executors in one place with shared throttling.
struct ArbCoordinator
{
    runtime_ctx *rt;
    instrument_registry *ireg;
    std::vector<TradingBot> bots;
    std::vector<int> venue_ids;
    std::vector<std::string> venue_names;
    TradingConfig base_cfg;
    std::string start_ccy;
    size_t next_bot_idx; // round-robin step order

    // O(1) venue_id -> bot index lookup (initialized to -1 = not registered)
    // Eliminates O(n) linear search in find_bot_idx() hot path
    static constexpr int MAX_VENUE_LOOKUP = params::buffers::MAX_VENUES;
    int venue_to_bot_idx[MAX_VENUE_LOOKUP] = {-1, -1, -1, -1, -1, -1, -1, -1,
                                               -1, -1, -1, -1, -1, -1, -1, -1};
};

// Create with a base trading config; start_ccy must exist in runtime.
int arb_coordinator_init(ArbCoordinator *c, runtime_ctx *rt, instrument_registry *ireg,
                         const char *start_ccy, const TradingConfig *cfg_opt);

// Add a venue-bound bot. Optional per-venue overrides may be applied before call.
int arb_coordinator_add_bot(ArbCoordinator *c, const char *venue_name, int venue_id,
                            venue_stream_t *stream,
                            const char *start_ccy,
                            const TradingConfig *cfg_opt);

// Step through bots (round-robin) and let them act on current engine results.
size_t arb_coordinator_step(ArbCoordinator *c);

void arb_coordinator_reset(ArbCoordinator *c);
void arb_coordinator_destroy(ArbCoordinator *c);
void arb_coordinator_set_trading_enabled(ArbCoordinator *c, int venue_id, bool enabled);
void arb_coordinator_set_all_trading_enabled(ArbCoordinator *c, bool enabled);
