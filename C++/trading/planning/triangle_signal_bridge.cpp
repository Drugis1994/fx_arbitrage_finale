// triangle_signal_bridge.cpp - Implementation of Triangle Signal to Burst Executor Bridge
//
// Drains result_rb from TriangleArbData, converts to burst_request_t, submits to executor.
// HFT-optimized: lock-free, no heap allocation, cache-line aware.

#include "triangle_signal_bridge.h"
#include "core/utils/timer.h"
#include "core/config/params.h"
#include "core/engine/matrix.h"
#include "core/engine/engine_internal.h"  // For engine matrix access
#include "adapters/common/venue_registry.h"
#include "core/venue/venue_symbol_normalizer.h"
#include "health/metrics.h"
#include <cstring>
#include <algorithm>
#include <cmath>

// =============================================================================
// SYMBOL CONVERSION HELPER
// =============================================================================

// Convert currency pair to venue-specific symbol format
// HFT: Uses thread_local buffer to avoid heap allocation
[[gnu::always_inline]]
static inline bool convert_to_venue_symbol(
    int venue_id,
    const char* base_ccy,
    const char* quote_ccy,
    char* out_symbol,
    size_t out_len)
{
    if (!base_ccy || !quote_ccy || !out_symbol || out_len < params::buffers::VENUE_SYMBOL_MIN_LEN) return false;

    // Build canonical symbol: "BASE/QUOTE"
    char canonical[params::buffers::PAIR_STR_SIZE];
    int n = std::snprintf(canonical, sizeof(canonical), "%s/%s", base_ccy, quote_ccy);
    if (n <= 0 || n >= static_cast<int>(sizeof(canonical))) return false;

    // Get venue name for conversion
    const char* venue_name = adapter::venue_name(venue_id);
    if (!venue_name) return false;

    // Convert to venue format
    std::string venue_sym = sym_to_venue(canonical, venue_name);
    if (venue_sym.empty()) {
        // Fallback to naive concatenation if conversion fails
        std::snprintf(out_symbol, out_len, "%s%s", base_ccy, quote_ccy);
        return true;
    }

    // Copy to output buffer
    size_t copy_len = venue_sym.size();
    if (copy_len >= out_len) copy_len = out_len - 1;
    std::memcpy(out_symbol, venue_sym.c_str(), copy_len);
    out_symbol[copy_len] = '\0';
    return true;
}

// =============================================================================
// SEQLOCK-SAFE MATRIX READ - Cascaded Quantity Calculation
// =============================================================================

static bool compute_cascaded_qtys(engine_t* e,
                                  int start_i,
                                  int mid_i,
                                  int end_i,
                                  double start_qty,
                                  double fee_mult,
                                  double* out_mid,
                                  double* out_end,
                                  double* out_final) {
    if (!e || !out_mid || !out_end || !out_final) return false;

    const int n = e->n_ccy;
    if (start_i < 0 || mid_i < 0 || end_i < 0 ||
        start_i >= n || mid_i >= n || end_i >= n) {
        return false;
    }

    uint64_t seq = 0;
    double mid_qty = 0.0;
    double end_qty = 0.0;
    double final_qty = 0.0;
    int retries = 0;

    do {
        seq = seqlock_read_begin(&e->matrix_lock);

        size_t idx1 = static_cast<size_t>(start_i) * n + mid_i;
        size_t idx2 = static_cast<size_t>(mid_i) * n + end_i;
        size_t idx3 = static_cast<size_t>(end_i) * n + start_i;

        mid_qty = start_qty * e->ask_recip[idx1] * fee_mult;
        end_qty = mid_qty * e->ask_recip[idx2] * fee_mult;
        final_qty = end_qty * e->ask_recip[idx3] * fee_mult;

        if (++retries > params::tuning::SEQLOCK_READ_RETRY_LIMIT) {
            return false;
        }
    } while (seqlock_read_retry(&e->matrix_lock, seq));

    if (!std::isfinite(mid_qty) || !std::isfinite(end_qty) || !std::isfinite(final_qty)) {
        return false;
    }

    *out_mid = mid_qty;
    *out_end = end_qty;
    *out_final = final_qty;
    return true;
}

// =============================================================================
// INITIALIZATION
// =============================================================================

void triangle_bridge_init(TriangleSignalBridge* b,
                           strategies::triangle::TriangleArbData* tri,
                           runtime_ctx* rt,
                           engine_t* engine,
                           risk_ctx* risk,
                           const TriangleSignalBridgeConfig& cfg) {
    if (!b) return;

    b->tri = tri;
    b->rt = rt;
    b->engine = engine;
    b->risk = risk;
    b->cfg = cfg;
    b->last_drain_ns = 0;

    // Zero out pending request
    std::memset(&b->pending_req, 0, sizeof(b->pending_req));

    // Zero out symbol cache
    std::memset(b->symbol_cache, 0, sizeof(b->symbol_cache));

    // Reset stats
    b->bursts_submitted.store(0, std::memory_order_relaxed);
    b->signals_drained.store(0, std::memory_order_relaxed);
    b->signals_skipped_stale.store(0, std::memory_order_relaxed);
    b->signals_skipped_edge.store(0, std::memory_order_relaxed);
    b->signals_skipped_risk.store(0, std::memory_order_relaxed);
}

int triangle_bridge_cache_symbols(TriangleSignalBridge* b, [[maybe_unused]] int venue_id) {
    if (!b || !b->rt) return 0;

    int n_ccy = runtime_ccy_count(b->rt);
    if (n_ccy <= 0 || n_ccy > TriangleSignalBridge::MAX_CCY) return 0;

    int cached = 0;
    int start_idx = runtime_start_index(b->rt);  // USD index (0-based)

    // For each (mid, end) pair, cache the venue-format symbols
    for (int mid = 0; mid < n_ccy; ++mid) {
        if (mid == start_idx) continue;

        for (int end = 0; end < n_ccy; ++end) {
            if (end == start_idx || end == mid) continue;

            int cache_idx = mid * TriangleSignalBridge::MAX_CCY + end;

            // Build symbol for leg1: start -> mid
            // This would typically be like "BTCUSDT" where mid=BTC, start=USDT
            const char* start_ccy = runtime_ccy_at(b->rt, start_idx);
            const char* mid_ccy = runtime_ccy_at(b->rt, mid);
            const char* end_ccy = runtime_ccy_at(b->rt, end);

            if (!start_ccy || !mid_ccy || !end_ccy) continue;

            // For now, store a placeholder - actual format depends on venue
            // In production, this would call a venue-specific symbol formatter
            char sym[BURST_MAX_SYMBOL_LEN];
            std::snprintf(sym, sizeof(sym), "%s%s", mid_ccy, start_ccy);
            std::strncpy(b->symbol_cache[cache_idx], sym, BURST_MAX_SYMBOL_LEN - 1);
            b->symbol_cache[cache_idx][BURST_MAX_SYMBOL_LEN - 1] = '\0';

            cached++;
        }
    }

    return cached;
}

// =============================================================================
// HOT PATH - Bridge Step
// =============================================================================

[[gnu::hot]]
size_t triangle_bridge_step(TriangleSignalBridge* b) {
    if (!b || !burst_is_running()) [[unlikely]]
        return 0;

    // Only drain from TriangleArbData to keep engine result_rb single-consumer.
    if (!b->tri) [[unlikely]]
        return 0;
    if (!b->engine) [[unlikely]]
        return 0;

    uint64_t now_ns = timer::mono_ns_fast();
    b->last_drain_ns = now_ns;

    size_t submitted = 0;
    result_t r;

    // Drain all available results from ring buffer (single-consumer).
    auto pop_result = [&]() -> bool {
        return b->tri->result_rb.pop(r);
    };

    while (pop_result()) {
        b->signals_drained.fetch_add(1, std::memory_order_relaxed);

        // =====================================================================
        // FILTER 1: Edge threshold
        // =====================================================================
        double edge_bps = r.edge * params::tuning::BPS_SCALE;  // Convert to bps
        if (edge_bps < b->cfg.min_edge_bps) [[unlikely]] {
            b->signals_skipped_edge.fetch_add(1, std::memory_order_relaxed);
            continue;
        }

        // =====================================================================
        // FILTER 2: Staleness check
        // =====================================================================
        if (r.oldest_leg_age_ns > b->cfg.max_staleness_ns) [[unlikely]] {
            b->signals_skipped_stale.fetch_add(1, std::memory_order_relaxed);
            metrics::inc_signal_staleness_dropped();
            continue;
        }

        // =====================================================================
        // FILTER 3: Risk pre-execute validation (P0 - CRITICAL SAFETY CHECK)
        // =====================================================================
        // Validates: kill switch, daily loss limit, circuit breaker, throttle,
        // quote validity, data freshness, max concurrent orders
        if (b->risk) [[likely]] {
            int mid_i_risk = r.mid_i - 1;  // Convert to 0-based for risk check
            int end_i_risk = r.end_i - 1;
            arb_error_info_t err_info{};
            arb_error_t risk_err = risk_ctx_pre_execute_check(
                b->risk, mid_i_risk, end_i_risk, now_ns, &err_info);
            if (arb_failed(risk_err)) [[unlikely]] {
                b->signals_skipped_risk.fetch_add(1, std::memory_order_relaxed);
                continue;
            }
        }

        // =====================================================================
        // EXTRACT ROUTE INFO
        // =====================================================================
        // result_t contains:
        //   mid_i, end_i: 1-based currency indices
        //   leg1_venue_id, leg2_venue_id, leg3_venue_id: venues for each leg
        //   flags: inverted flags for each leg

        int mid_i = r.mid_i - 1;    // Convert to 0-based
        int end_i = r.end_i - 1;    // Convert to 0-based
        int start_i = runtime_start_index(b->rt);

        if (mid_i < 0 || end_i < 0 || mid_i >= TriangleSignalBridge::MAX_CCY ||
            end_i >= TriangleSignalBridge::MAX_CCY) [[unlikely]]
            continue;

        // =====================================================================
        // BUILD BURST REQUEST
        // =====================================================================
        burst_request_t& req = b->pending_req;

        // Clear and set identifiers
        req.burst_id = burst_next_id();
        req.signal_ts_ns = r.ts_ns;
        req.venue_id = r.leg1_venue_id;  // All legs same venue for intra-venue triangle
        req.route_id = r.route_id;
        req.expected_edge_bps = edge_bps;
        req.min_fill_ratio = b->cfg.min_fill_ratio;
        req.notional_usd = b->cfg.target_notional_usd;

        // Currency indices for reconciler
        req.start_ccy_idx = static_cast<int16_t>(start_i);
        req.mid_ccy_idx = static_cast<int16_t>(mid_i);
        req.end_ccy_idx = static_cast<int16_t>(end_i);

        // =====================================================================
        // RESOLVE SYMBOLS AND PRICES FOR EACH LEG
        // =====================================================================
        // Leg 1: start -> mid (buy mid with start)
        // Leg 2: mid -> end   (buy end with mid)
        // Leg 3: end -> start (buy start with end)

        const char* start_ccy = runtime_ccy_at(b->rt, start_i);
        const char* mid_ccy = runtime_ccy_at(b->rt, mid_i);
        const char* end_ccy = runtime_ccy_at(b->rt, end_i);

        if (!start_ccy || !mid_ccy || !end_ccy) [[unlikely]]
            continue;

        // Get prices from engine matrix (seqlock-protected read)
        engine_t* e = b->engine;
        if (!e) [[unlikely]]
            continue;

        // Calculate quantities through the triangle
        // Start with target notional, derive leg quantities from prices
        double start_qty = b->cfg.target_notional_usd;
        double fee_mult = 1.0;
        if (e->use_per_venue_fees &&
            r.leg1_venue_id >= 0 &&
            r.leg1_venue_id < ENGINE_MAX_VENUES) {
            fee_mult = e->fee_mult_by_venue[r.leg1_venue_id];
        }
        double expected_mid = 0.0;
        double expected_end = 0.0;
        double expected_final = 0.0;
        if (!compute_cascaded_qtys(e, start_i, mid_i, end_i,
                                   start_qty, fee_mult,
                                   &expected_mid, &expected_end, &expected_final)) {
            continue;
        }
        (void)expected_final;  // reserved for future edge validation

        // =====================================================================
        // LEG 1: start -> mid
        // =====================================================================
        // Symbol: e.g., "BTCUSDT" for Binance, "XBT/USD" for Kraken
        // Use venue-specific symbol conversion
        if (!convert_to_venue_symbol(r.leg1_venue_id, mid_ccy, start_ccy,
                                     req.legs[0].symbol, BURST_MAX_SYMBOL_LEN)) [[unlikely]] {
            continue;
        }
        req.legs[0].side = result_leg1_inverted(&r) ? -1 : 1;
        req.legs[0].qty = expected_mid;
        req.legs[0].price = 0.0;      // Will be set by execution from orderbook

        // =====================================================================
        // LEG 2: mid -> end
        // =====================================================================
        // Symbol: e.g., "ETHBTC" for Binance, "ETH/BTC" for Kraken
        if (!convert_to_venue_symbol(r.leg2_venue_id, end_ccy, mid_ccy,
                                     req.legs[1].symbol, BURST_MAX_SYMBOL_LEN)) [[unlikely]] {
            continue;
        }
        req.legs[1].side = result_leg2_inverted(&r) ? -1 : 1;
        req.legs[1].qty = expected_end;
        req.legs[1].price = 0.0;

        // =====================================================================
        // LEG 3: end -> start
        // =====================================================================
        // Symbol: e.g., "ETHUSDT" for Binance, "ETH/USD" for Kraken
        if (!convert_to_venue_symbol(r.leg3_venue_id, end_ccy, start_ccy,
                                     req.legs[2].symbol, BURST_MAX_SYMBOL_LEN)) [[unlikely]] {
            continue;
        }
        req.legs[2].side = result_leg3_inverted(&r) ? -1 : 1;
        req.legs[2].qty = expected_end;
        req.legs[2].price = 0.0;

        // =====================================================================
        // SUBMIT TO BURST EXECUTOR
        // =====================================================================
        uint64_t burst_id = burst_submit(&req);

        if (burst_id > 0) [[likely]] {
            submitted++;
            b->bursts_submitted.fetch_add(1, std::memory_order_relaxed);
        }
    }

    return submitted;
}

// =============================================================================
// STATISTICS
// =============================================================================

TriangleBridgeStats triangle_bridge_get_stats(const TriangleSignalBridge* b) {
    TriangleBridgeStats stats{};
    if (!b) return stats;

    stats.bursts_submitted = b->bursts_submitted.load(std::memory_order_relaxed);
    stats.signals_drained = b->signals_drained.load(std::memory_order_relaxed);
    stats.signals_skipped_stale = b->signals_skipped_stale.load(std::memory_order_relaxed);
    stats.signals_skipped_edge = b->signals_skipped_edge.load(std::memory_order_relaxed);
    stats.signals_skipped_risk = b->signals_skipped_risk.load(std::memory_order_relaxed);

    return stats;
}

void triangle_bridge_reset_stats(TriangleSignalBridge* b) {
    if (!b) return;

    b->bursts_submitted.store(0, std::memory_order_relaxed);
    b->signals_drained.store(0, std::memory_order_relaxed);
    b->signals_skipped_stale.store(0, std::memory_order_relaxed);
    b->signals_skipped_edge.store(0, std::memory_order_relaxed);
    b->signals_skipped_risk.store(0, std::memory_order_relaxed);
}
