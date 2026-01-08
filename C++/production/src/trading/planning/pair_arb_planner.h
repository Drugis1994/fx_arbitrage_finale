#pragma once
#include <vector>
#include <string>
#include <stdint.h>
#include <unordered_map>

#include "runtime/runtime.h"
#include "config/params.h"

// Configuration for cross-venue pair arbitrage
struct pair_arb_cfg
{
    double min_spread_bps = params::risk::MIN_SPREAD_BPS;   // Minimum spread to emit (bps)
    double max_age_ms = params::timing::MAX_QUOTE_AGE_MS;   // Max allowed age per quote
    double quantity = params::risk::PAIR_DEFAULT_QTY; // Size to trade (in base currency)
    double fee_bps = 0.0;            // Must be set per venue - no default
    double max_skew_ms = params::timing::MAX_SKEW_MS;       // Max timestamp difference between venues

    // Per-venue fee overrides
    std::unordered_map<int, double> fee_bps_by_venue;
};

// Result of pair arbitrage opportunity
struct pair_arb_result
{
    char pair[params::buffers::PAIR_STR_SIZE];  // Canonical pair (e.g., "BTC/USD")
    int from_idx;               // From currency index (0-based)
    int to_idx;                 // To currency index (0-based)

    int buy_venue_id;           // Venue to buy on (has cheaper ask)
    int sell_venue_id;          // Venue to sell on (has higher bid)

    double buy_price;           // Ask price on buy venue (VWAP after depth walk)
    double sell_price;          // Bid price on sell venue (VWAP after depth walk)

    uint64_t buy_ts_cycles;         // Timestamp of buy quote (cycles)
    uint64_t sell_ts_cycles;        // Timestamp of sell quote (cycles)

    double quantity;            // Size to trade (dynamically sized based on depth)
    double gross_spread_bps;    // Raw spread before fees
    double net_spread_bps;      // Spread after fees
    double pnl;                 // Expected profit in quote currency

    double buy_fee_bps;         // Fee on buy side
    double sell_fee_bps;        // Fee on sell side

    // =========================================================================
    // DEPTH & SIZING METADATA (set by depth verifier)
    // =========================================================================
    double buy_depth_available;   // Total depth available on buy side (asks)
    double sell_depth_available;  // Total depth available on sell side (bids)
    double bottleneck_depth;      // min(buy_depth, sell_depth) - limiting factor
    double expected_pnl_usd;      // bottleneck_depth * net_margin for priority scoring
    double lot_size;              // Lot size used for rounding
    int depth_verified;           // 1 = verified through L2 depth walk, 0 = L1 only
};

// Find cross-venue pair arbitrage opportunities
// Looks for same pair quoted on different venues with profitable spread
// Example: BTC/USD bid=$50,100 on Binance, ask=$50,000 on Kraken → buy Kraken, sell Binance
size_t plan_pair_arbitrage(const runtime_ctx *rt,
                           const std::vector<std::string> &pairs,
                           const std::vector<int> &venues,
                           const pair_arb_cfg &cfg,
                           std::vector<pair_arb_result> &out);
