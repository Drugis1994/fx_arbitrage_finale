#include "planning/pair_arb_planner.h"
#include "utils/ticks.h"
#include "utils/units.h"
#include "utils/math_utils.h"   // Shared math utilities
#include "utils/fast_math.h"    // fast_recip for division optimization
#include "utils/memory_pool.h"  // A1: FixedArray for stack-allocated VenueQuote
#include <cmath>
#include <algorithm>
#include <cstring>

// NOTE: bps() function replaced by bps_to_rate() from math_utils.h

size_t plan_pair_arbitrage(const runtime_ctx *rt,
                           const std::vector<std::string> &pairs,
                           const std::vector<int> &venues,
                           const pair_arb_cfg &cfg,
                           std::vector<pair_arb_result> &out)
{
    if (!rt || pairs.empty() || venues.size() < 2) [[unlikely]]
        return 0;

    const uint64_t now_ns = ticks_now_ns();
    size_t added = 0;

    // Pre-cache fees for all venues using O(1) direct indexing by venue_id
    // Venue IDs are 0-15 (ENGINE_MAX_VENUES), so direct array indexing is safe
    constexpr size_t MAX_VENUE_ID = 16;
    double fee_by_venue_id[MAX_VENUE_ID];

    // Initialize all to default fee
    for (size_t i = 0; i < MAX_VENUE_ID; ++i) {
        fee_by_venue_id[i] = cfg.fee_bps;
    }

    // Override with per-venue fees from config (cold path - only at function start)
    for (const auto& [vid, fee] : cfg.fee_bps_by_venue) {
        if (vid >= 0 && static_cast<size_t>(vid) < MAX_VENUE_ID) {
            fee_by_venue_id[vid] = fee;
        }
    }

    // O(1) fee lookup - direct array access, no loop!
    auto get_fee_cached = [&](int venue_id) -> double {
        if (venue_id >= 0 && static_cast<size_t>(venue_id) < MAX_VENUE_ID) [[likely]] {
            return fee_by_venue_id[venue_id];
        }
        return cfg.fee_bps;  // Fallback for out-of-range (should not happen)
    };

    // For each pair, check all venue combinations
    for (const auto &pair_str : pairs)
    {
        // Parse pair (format: "BTC/USD")
        size_t slash_pos = pair_str.find('/');
        if (slash_pos == std::string::npos)
            continue;

        // Stack buffers - avoids heap allocation from substr()
        // Currency symbols are typically 3-6 chars (BTC, USDT, etc.)
        char from_buf[16], to_buf[16];
        size_t from_len = (slash_pos < sizeof(from_buf) - 1) ? slash_pos : sizeof(from_buf) - 1;
        size_t to_len = pair_str.size() - slash_pos - 1;
        to_len = (to_len < sizeof(to_buf) - 1) ? to_len : sizeof(to_buf) - 1;
        std::memcpy(from_buf, pair_str.data(), from_len);
        from_buf[from_len] = '\0';
        std::memcpy(to_buf, pair_str.data() + slash_pos + 1, to_len);
        to_buf[to_len] = '\0';

        // Find currency indices - O(1) hash lookup instead of O(n) linear search
        int from_idx = runtime_get_ccy_index(rt, from_buf);
        int to_idx = runtime_get_ccy_index(rt, to_buf);

        if (from_idx < 0 || to_idx < 0)
            continue;

        // Check if this pair is streamed
        char buf[32];
        int inverted = 0;
        if (!runtime_find_streamed_pair(rt, from_idx, to_idx, buf, sizeof(buf), &inverted))
            continue;

        // Collect quotes from all venues for this pair
        // Pre-compute fee multipliers to avoid redundant calculations in O(n²) loop
        // A1: Stack-allocated fixed array (max 16 venues = ENGINE_MAX_VENUES)
        // Benefits: Zero heap allocation, better cache locality
        struct VenueQuote
        {
            int venue_id;
            double bid;
            double ask;
            double fee_bps;   // Original fee in basis points (for result reporting)
            double fee_mult;  // Pre-computed: 1 - fee_bps/10000
            uint64_t ts_ns;
        };
        constexpr size_t MAX_VENUE_QUOTES = 16;  // ENGINE_MAX_VENUES
        FixedArray<VenueQuote, MAX_VENUE_QUOTES> quotes;

        for (int venue_id : venues)
        {
            double bid = 0.0, ask = 0.0;
            uint64_t ts = 0;

            if (!runtime_venue_best(rt, venue_id, from_idx, to_idx, &bid, &ask, &ts))
                continue;

            // CRITICAL FIX: The matrix stores ASK as 1/exchange_ask (optimized for triangle arb).
            // For pair arb we need the actual exchange ask price, so we invert it back.
            // Matrix convention: ask[row][col] = cost in "row" to buy 1 "col"
            // For ETH/USDT: ask = 0.000333 (cost in ETH to buy 1 USDT)
            // We need: ask = 3001 (cost in USDT to buy 1 ETH)
            double exchange_ask = (ask > 0.0) ? fast_recip(ask) : 0.0;

            // Check staleness
            double age_ms = (ts > 0 && now_ns > ts) ? (double)(now_ns - ts) / 1e6 : 0.0;
            if (cfg.max_age_ms > 0 && age_ms > cfg.max_age_ms) [[unlikely]]
                continue;

            if (!(bid > 0.0 && exchange_ask > 0.0) || !fast_isfinite(bid) || !fast_isfinite(exchange_ask)) [[unlikely]]
                continue;

            // Pre-compute fee multiplier (avoids redundant lookup in O(n²) comparison loop)
            double venue_fee_bps = get_fee_cached(venue_id);
            double venue_fee_mult = fee_multiplier(venue_fee_bps);

            quotes.push_back({venue_id, bid, exchange_ask, venue_fee_bps, venue_fee_mult, ts});
        }

        if (quotes.size() < 2)
            continue;

        // Find best arbitrage opportunity across all venue pairs
        pair_arb_result best{};
        bool found = false;

        for (size_t i = 0; i < quotes.size(); ++i)
        {
            for (size_t j = 0; j < quotes.size(); ++j)
            {
                if (i == j)
                    continue;

                const auto &buy_venue = quotes[i];   // Buy here (use ask)
                const auto &sell_venue = quotes[j];  // Sell here (use bid)

                // Check venue skew (timestamp difference) - branchless min/max
                uint64_t ts_a = buy_venue.ts_ns, ts_b = sell_venue.ts_ns;
                uint64_t skew_ns = (ts_a > ts_b) ? (ts_a - ts_b) : (ts_b - ts_a);
                double skew_ms = (double)skew_ns * 1e-6;
                if (cfg.max_skew_ms > 0 && skew_ms > cfg.max_skew_ms) [[unlikely]]
                    continue;

                // Calculate spread
                double buy_price = buy_venue.ask;    // We pay the ask
                double sell_price = sell_venue.bid;  // We receive the bid

                // Fast path: most pairs don't have arbitrage
                if (sell_price <= buy_price) [[likely]]
                    continue;

                // Use pre-computed fee multipliers from VenueQuote
                double fee_mult_buy = buy_venue.fee_mult;
                double fee_mult_sell = sell_venue.fee_mult;

                // Net multiplier: (bid/ask) * (1 - fee_buy) * (1 - fee_sell)
                // This is exact, not the approximation (gross - fee_sum)
                double net_mult = (sell_price / buy_price) * fee_mult_buy * fee_mult_sell;
                double net_spread_bps = rate_to_bps(net_mult - 1.0);

                if (net_spread_bps < cfg.min_spread_bps) [[likely]]
                    continue;

                // Only compute gross spread if we have a potential opportunity
                double gross_spread_bps_val = gross_spread_bps(sell_price, buy_price);

                // Calculate PnL using fee-on-output model:
                // 1. Spend (buy_price * quantity) quote to buy
                // 2. Receive (quantity * fee_mult_buy) base after buy fee
                // 3. Sell that base, receive (base * sell_price * fee_mult_sell) quote
                double quantity = cfg.quantity;
                double notional = buy_price * quantity;  // Quote spent
                double base_after_fee = quantity * fee_mult_buy;  // Base received after buy fee
                double quote_received = base_after_fee * sell_price * fee_mult_sell;  // Quote after sell fee
                double pnl = quote_received - notional;

                // Keep best opportunity for this pair
                if (!found || net_spread_bps > best.net_spread_bps)
                {
                    // memcpy + null term faster than snprintf for known-size strings
                    size_t len = pair_str.size();
                    size_t copy_len = len < sizeof(best.pair) - 1 ? len : sizeof(best.pair) - 1;
                    std::memcpy(best.pair, pair_str.c_str(), copy_len);
                    best.pair[copy_len] = '\0';
                    best.from_idx = from_idx;
                    best.to_idx = to_idx;
                    best.buy_venue_id = buy_venue.venue_id;
                    best.sell_venue_id = sell_venue.venue_id;
                    best.buy_price = buy_price;
                    best.sell_price = sell_price;
                    best.buy_ts_ns = buy_venue.ts_ns;
                    best.sell_ts_ns = sell_venue.ts_ns;
                    best.quantity = quantity;
                    best.gross_spread_bps = gross_spread_bps_val;
                    best.net_spread_bps = net_spread_bps;
                    best.pnl = pnl;
                    best.buy_fee_bps = buy_venue.fee_bps;
                    best.sell_fee_bps = sell_venue.fee_bps;
                    found = true;
                }
            }
        }

        if (found)
        {
            out.push_back(best);
            added++;
        }
    }

    // Sort by net spread descending
    std::sort(out.begin(), out.end(),
              [](const pair_arb_result &a, const pair_arb_result &b) {
                  return a.net_spread_bps > b.net_spread_bps;
              });

    return added;
}
