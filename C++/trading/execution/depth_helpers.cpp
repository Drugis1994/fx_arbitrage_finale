// depth_helpers.cpp - Implementation of depth snapshot helpers
//
// Bridges between venue orderbook API and depth_find_max_pnl_incremental()
// for triangle sizing optimization.

#include "depth_helpers.h"
#include "depth_simulator.h"
#include "core/config/params.h"
#include "core/venue/venue_stream.h"
#include "core/venue/venue_types.h"
#include "core/engine/results.h"
#include "core/runtime/runtime.h"
#include "core/utils/timer.h"
#include "core/venue/venue_symbol_normalizer.h"
#include "adapters/common/venue_registry.h"
#include <cstring>
#include <cstdio>

namespace depth_helpers {

// =============================================================================
// Symbol Name Construction (same logic as triangle_seq_coordinator.cpp)
// =============================================================================

static bool to_venue_symbol(int venue_id, const char* base, const char* quote, char* out, size_t len) {
    if (!base || !quote || !out || len < 16) return false;

    char canonical[32];
    std::snprintf(canonical, sizeof(canonical), "%s/%s", base, quote);

    const char* venue_name = adapter::venue_name(venue_id);
    if (!venue_name) {
        std::snprintf(out, len, "%s%s", base, quote);
        return true;
    }

    std::string venue_sym = sym_to_venue(canonical, venue_name);
    if (venue_sym.empty()) {
        std::snprintf(out, len, "%s%s", base, quote);
        return true;
    }

    std::strncpy(out, venue_sym.c_str(), len - 1);
    out[len - 1] = '\0';
    return true;
}

// =============================================================================
// Depth Snapshot Conversion
// =============================================================================

static depth_snapshot_t* build_snapshot_for_leg(
    venue_stream_t* stream,
    const char* symbol,
    size_t max_levels
) {
    if (!stream || !stream->get_depth_snapshot || !symbol) {
        return nullptr;
    }

    // Allocate depth snapshot
    depth_snapshot_t* snap = depth_snapshot_create(max_levels);
    if (!snap) return nullptr;

    // Temporary buffer for venue API (venue_depth_level_t)
    venue_depth_level_t* venue_bids = new venue_depth_level_t[max_levels];
    venue_depth_level_t* venue_asks = new venue_depth_level_t[max_levels];
    size_t n_bids = 0, n_asks = 0;

    // Fetch current orderbook from venue
    int rc = stream->get_depth_snapshot(
        stream, symbol,
        venue_bids, &n_bids,
        venue_asks, &n_asks,
        max_levels
    );

    if (rc != 0 || n_bids == 0 || n_asks == 0) {
        // No depth available (orderbook not ready or symbol not subscribed)
        delete[] venue_bids;
        delete[] venue_asks;
        depth_snapshot_free(snap);
        return nullptr;
    }

    // Convert venue_depth_level_t to depth_level_t
    for (size_t i = 0; i < n_bids && i < max_levels; ++i) {
        snap->bids[i].price = venue_bids[i].price;
        snap->bids[i].quantity = venue_bids[i].size;
    }
    snap->n_bids = n_bids;

    for (size_t i = 0; i < n_asks && i < max_levels; ++i) {
        snap->asks[i].price = venue_asks[i].price;
        snap->asks[i].quantity = venue_asks[i].size;
    }
    snap->n_asks = n_asks;

    delete[] venue_bids;
    delete[] venue_asks;

    // Fill metadata
    snap->ready = 1;
    snap->venue_id = stream->venue_id;
    strncpy(snap->pair, symbol, sizeof(snap->pair) - 1);
    snap->pair[sizeof(snap->pair) - 1] = '\0';
    snap->ts_ns = timer::mono_ns();
    snap->sequence = 0;  // Not used for sizing

    return snap;
}

// =============================================================================
// Depth-Aware Sizing
// =============================================================================

double compute_depth_optimal_qty(
    const result_t* r,
    runtime_ctx* rt,
    venue_stream_t* stream,
    double tri_fee_bps,
    double min_notional_usd,
    size_t max_levels
) {
    if (!r || !rt || !stream) return 0.0;

    // Extract currency indices from result_t
    int start_i = runtime_start_index(rt);
    int mid_i = r->mid_i - 1;  // Convert to 0-based
    int end_i = r->end_i - 1;
    int leg1_inv = result_leg1_inverted(r);
    int leg2_inv = result_leg2_inverted(r);
    int leg3_inv = result_leg3_inverted(r);

    // Get currency names
    const char* start_ccy = runtime_ccy_at(rt, start_i);
    const char* mid_ccy = runtime_ccy_at(rt, mid_i);
    const char* end_ccy = runtime_ccy_at(rt, end_i);
    if (!start_ccy || !mid_ccy || !end_ccy) return 0.0;

    // Build venue symbols for all 3 legs (same logic as triangle_seq_coordinator)
    char leg1_symbol[32], leg2_symbol[32], leg3_symbol[32];
    to_venue_symbol(r->leg1_venue_id, mid_ccy, start_ccy, leg1_symbol, sizeof(leg1_symbol));
    to_venue_symbol(r->leg2_venue_id, end_ccy, mid_ccy, leg2_symbol, sizeof(leg2_symbol));
    to_venue_symbol(r->leg3_venue_id, start_ccy, end_ccy, leg3_symbol, sizeof(leg3_symbol));

    // Build depth snapshots for all 3 legs
    depth_snapshot_t* snap1 = build_snapshot_for_leg(stream, leg1_symbol, max_levels);
    depth_snapshot_t* snap2 = build_snapshot_for_leg(stream, leg2_symbol, max_levels);
    depth_snapshot_t* snap3 = build_snapshot_for_leg(stream, leg3_symbol, max_levels);

    // Check depth availability
    if (!snap1 || !snap2 || !snap3) {
        if (snap1) depth_snapshot_free(snap1);
        if (snap2) depth_snapshot_free(snap2);
        if (snap3) depth_snapshot_free(snap3);
        return 0.0;  // Fall back to fixed notional
    }

    // Check depth staleness (reject if >50ms old)
    uint64_t now = timer::mono_ns();
    if ((now - snap1->ts_ns) > params::timing::DEPTH_MAX_AGE_NS ||
        (now - snap2->ts_ns) > params::timing::DEPTH_MAX_AGE_NS ||
        (now - snap3->ts_ns) > params::timing::DEPTH_MAX_AGE_NS) {
        depth_snapshot_free(snap1);
        depth_snapshot_free(snap2);
        depth_snapshot_free(snap3);
        return 0.0;  // Stale depth
    }

    // Call depth optimizer to find max cumulative PnL quantity
    // NOTE: step_legX = 0.0 means no quantization during simulation.
    // Actual LOT_SIZE rounding happens automatically at order submission
    // (binance_ws_api.cpp:405, format_quantity()).
    depth_result_t depth_res{};
    double optimal_qty = depth_find_max_pnl_incremental(
        snap1, snap2, snap3,
        leg1_inv, leg2_inv, leg3_inv,
        tri_fee_bps, tri_fee_bps, tri_fee_bps,
        min_notional_usd,
        0.0, 0.0, 0.0,  // No pre-quantization (handled at order send)
        &depth_res
    );

    // Cleanup snapshots
    depth_snapshot_free(snap1);
    depth_snapshot_free(snap2);
    depth_snapshot_free(snap3);

    return optimal_qty;
}

} // namespace depth_helpers
