// apps/events/hft_eval.h - Hot-path event callbacks for HFT
#pragma once

#include "venue/venue_stream.h"
#include "runtime/runtime.h"
#include <cstdint>

// Forward declarations
namespace health { class HealthChecker; }
namespace health { class MetricsExporter; }
namespace strategies::pair_arb { struct PairArbCache; }

namespace hft_eval {

// =============================================================================
// Configuration Variables (extern - defined in hft_eval.cpp)
// =============================================================================

// Runtime evaluation mode (sync for lowest latency, async for multi-venue throughput)
extern bool g_use_sync_eval;
extern double g_max_edge_bps;
extern uint64_t g_max_route_age_ns;

// HOT PATH LOGGING: Set to false for production (fprintf is a latency bomb)
static constexpr bool HOT_PATH_LOGGING = false;

// =============================================================================
// Health Infrastructure (set by Run.cpp, used by callbacks)
// =============================================================================

extern health::HealthChecker* g_health_checker;
extern health::MetricsExporter* g_metrics_exporter;

// =============================================================================
// Runtime Context (set by Run.cpp before connecting venues)
// =============================================================================

// Set the runtime context for callbacks
void set_runtime_ctx(runtime_ctx* ctx);

// Get the runtime context
runtime_ctx* get_runtime_ctx();

// =============================================================================
// Pair Arb T3 Fast Path (set by Run.cpp before connecting venues)
// =============================================================================

// Enable/disable pair arb in hot path
extern bool g_pair_arb_enabled;

// Set the pair arb cache for T3 fast path
void set_pair_arb_cache(strategies::pair_arb::PairArbCache* cache);

// Get the pair arb cache
strategies::pair_arb::PairArbCache* get_pair_arb_cache();

// =============================================================================
// Event Callbacks (attached to venue streams)
// =============================================================================

// Quote callback - hot path (~23ns tick-to-decision)
void on_quote(const venue_quote_t* quote, void* user);

// Balance callback - updates balance cache
void on_balance(const venue_balance_t* bal, void* user);

// Error callback - logs venue errors
void on_error(int venue_id, const char* msg, void* user);

// Status callback - updates venue connection status
void on_status(int venue_id, venue_conn_status_t status, void* user);

}  // namespace hft_eval
