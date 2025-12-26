#pragma once
#include <vector>
#include <string>
#include <stdint.h>
#include <unordered_map>

#include "runtime/runtime.h"

// Configuration for cross-venue pair arbitrage
struct pair_arb_cfg
{
    double min_spread_bps = 5.0;     // Minimum spread to emit (bps)
    double max_age_ms = 100.0;       // Max allowed age per quote
    double quantity = 1.0;           // Size to trade (in base currency)
    double fee_bps = 0.0;            // Must be set per venue - no default
    double max_skew_ms = 200.0;      // Max timestamp difference between venues

    // Per-venue fee overrides
    std::unordered_map<int, double> fee_bps_by_venue;
};

// Result of pair arbitrage opportunity
struct pair_arb_result
{
    char pair[32];              // Canonical pair (e.g., "BTC/USD")
    int from_idx;               // From currency index (0-based)
    int to_idx;                 // To currency index (0-based)

    int buy_venue_id;           // Venue to buy on (has cheaper ask)
    int sell_venue_id;          // Venue to sell on (has higher bid)

    double buy_price;           // Ask price on buy venue
    double sell_price;          // Bid price on sell venue

    uint64_t buy_ts_ns;         // Timestamp of buy quote
    uint64_t sell_ts_ns;        // Timestamp of sell quote

    double quantity;            // Size to trade
    double gross_spread_bps;    // Raw spread before fees
    double net_spread_bps;      // Spread after fees
    double pnl;                 // Expected profit

    double buy_fee_bps;         // Fee on buy side
    double sell_fee_bps;        // Fee on sell side
};

// Find cross-venue pair arbitrage opportunities
// Looks for same pair quoted on different venues with profitable spread
// Example: BTC/USD bid=$50,100 on Binance, ask=$50,000 on Kraken → buy Kraken, sell Binance
size_t plan_pair_arbitrage(const runtime_ctx *rt,
                           const std::vector<std::string> &pairs,
                           const std::vector<int> &venues,
                           const pair_arb_cfg &cfg,
                           std::vector<pair_arb_result> &out);
