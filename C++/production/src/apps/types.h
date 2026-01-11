// apps/types.h - Shared types for app modules
#pragma once

#include <string>
#include <vector>
#include <atomic>
#include <memory>
#include "venue/venue_stream.h"
#include "config/config.h"  // VenueFees
#include "adapters/common/base_adapter.h"  // adapter::OrderEventType
#include "core/config/params.h"

// =============================================================================
// Constants (sourced from params.h)
// =============================================================================

static constexpr int MAX_VENUE_STATS = params::apps::MAX_VENUE_STATS;
static constexpr size_t MAX_ROUTE_STATS = params::apps::MAX_ROUTE_STATS;
static constexpr int EDGE_BUCKETS = params::apps::EDGE_BUCKETS;

// =============================================================================
// Venue Context
// =============================================================================

struct VenueCtx {
    int id;
    std::string name;
    std::string start_ccy;
    venue_stream_t *stream;
    std::vector<std::string> instruments;
    VenueFees fee_config;  // Per-venue fee config (0 = auto-fetch from API)
    uint64_t connect_ns{0};
    uint8_t no_quote_logged{0};
    uint8_t md_support_checked{0};
};

// =============================================================================
// Statistics Types
// =============================================================================

struct RouteStats {
    std::atomic<uint64_t> evals{0};           // Times this route returned a result
    std::atomic<uint64_t> positive{0};        // Times edge > 0
    std::atomic<int64_t> best_edge_x1e8{0};   // Best edge * 1e8 (for sub-bps precision)
    std::atomic<int64_t> last_pnl_x100{0};    // Last PnL * 100 (cents precision)
};

struct VenueRouteStats {
    int venue_id{0};
    std::string venue_name;
    std::string start_ccy;
    int total_routes{0};
    size_t stats_len{0};
    std::unique_ptr<RouteStats[]> stats;
    std::vector<std::string> names;
    std::vector<int> route_mid_end; // [mid_i0, end_i0] per route (size = total_routes * 2)
};

struct StageSnapshot {
    uint64_t ts_ns{0};
    uint64_t quotes_total{0};
    uint64_t opps_raw{0};
    uint64_t opps_filtered{0};
    uint64_t opps_dropped{0};
    uint64_t drop_stale{0};
    uint64_t drop_edge{0};
    uint64_t drop_nan{0};
    uint64_t quotes_per_venue[MAX_VENUE_STATS]{};
    uint64_t stale_per_venue[MAX_VENUE_STATS]{};
    uint64_t edge_buckets[EDGE_BUCKETS]{};
};

// =============================================================================
// Order State Types
// =============================================================================

struct OrderState {
    int venue_id{0};
    std::string client_order_id;
    std::string venue_order_id;
    adapter::OrderEventType last_event{adapter::OrderEventType::ACKED};
    double filled_qty{0.0};
    double avg_price{0.0};
    double last_fill_qty{0.0};
    double last_fill_price{0.0};
    int64_t ts_ns_local{0};
    int64_t venue_seq{0};
    int error_code{0};
};

struct OrderStreamState {
    int64_t last_disconnect_ns{0};
    int64_t last_reconnect_ns{0};
    int64_t last_resync_begin_ns{0};
    int64_t last_resync_done_ns{0};
};
