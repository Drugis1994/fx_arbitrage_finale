#pragma once
/**
 * triangle_signal_bridge.h - Bridge from Triangle Signals to Burst Executor
 *
 * Connects the triangle arb signal pipeline to the burst execution engine:
 *   result_rb (TriangleArbData) -> burst_submit() (triangle_burst_executor)
 *
 * Architecture:
 *   Hot path (~22ns):  tick -> eval_all() -> result_rb.push()
 *   Bridge (~50ns):    result_rb.pop() -> resolve symbols -> burst_submit()
 *   Execution (~500ns): sender thread -> 3x IOC orders
 *
 * HFT Optimizations:
 *   - Cache-line aligned structs
 *   - Pre-allocated burst_request_t (no heap allocation)
 *   - SPSC ring buffer draining
 *   - Branch prediction hints
 */

#include "strategies/triangle_arb/triangle_data.h"
#include "trading/execution/triangle_burst_executor.h"
#include "trading/risk/risk_controller.h"
#include "core/runtime/runtime.h"
#include "core/engine/engine.h"
#include "core/utils/cache_line_atomic.h"
#include "core/config/params.h"
#include <cstdint>

// =============================================================================
// CONFIGURATION
// =============================================================================

// HFT: Cache-line aligned config (read-only after init)
// Note: Keep at 64-byte alignment for fixed 64-byte size
struct alignas(64) TriangleSignalBridgeConfig {
    double min_edge_bps = params::risk::TRI_MIN_EDGE_BPS;     // Skip if edge < this
    uint64_t max_staleness_ns = params::timing::SIGNAL_MAX_STALENESS_NS;
    double min_fill_ratio = params::risk::MIN_FILL_RATIO;    // For burst executor
    bool verify_depth = false;           // Enable SIMD depth check (future)
    double target_notional_usd = params::risk::TRI_TARGET_NOTIONAL_USD;
    uint8_t _pad[24];                    // Pad to 64 bytes
};

static_assert(sizeof(TriangleSignalBridgeConfig) == 64, "Config must be 64 bytes");

// =============================================================================
// BRIDGE STATE
// =============================================================================

// HFT: Separate hot and cold data across cache lines
// Note: 128-byte alignment on Apple Silicon (128-byte cache lines)
struct alignas(params::tuning::CACHE_LINE * 2) TriangleSignalBridge {
    // =========================================================================
    // HOT DATA (cache line 1) - accessed every step
    // =========================================================================
    strategies::triangle::TriangleArbData* tri;  // Signal source (result_rb)
    runtime_ctx* rt;                              // Symbol/price lookups
    engine_t* engine;                             // Price matrix access
    risk_ctx* risk;                               // Risk controller context
    uint64_t last_drain_ns;                       // Timing for staleness check

    // =========================================================================
    // HOT DATA (cache lines 2-5) - pre-allocated burst request
    // =========================================================================
    // Reused each step to avoid heap allocation
    burst_request_t pending_req;                  // 256 bytes

    // =========================================================================
    // COLD DATA - config (cache line 6)
    // =========================================================================
    TriangleSignalBridgeConfig cfg;

    // =========================================================================
    // COLD DATA - symbol lookup cache (cache lines 7+)
    // =========================================================================
    // Pre-computed venue-format symbols for each (mid, end) combo
    // Populated during init, indexed by (mid_i * MAX_CCY + end_i)
    static constexpr int MAX_CCY = params::buffers::SIGNAL_BRIDGE_MAX_CCY;
    char symbol_cache[MAX_CCY * MAX_CCY][BURST_MAX_SYMBOL_LEN];

    // =========================================================================
    // STATS (CacheLineAtomic already handles cache line alignment)
    // =========================================================================
    CacheLineAtomic<uint64_t> bursts_submitted{0};
    CacheLineAtomic<uint64_t> signals_drained{0};
    CacheLineAtomic<uint64_t> signals_skipped_stale{0};
    CacheLineAtomic<uint64_t> signals_skipped_edge{0};
    CacheLineAtomic<uint64_t> signals_skipped_risk{0};
};

// =============================================================================
// API
// =============================================================================

/**
 * Initialize the triangle signal bridge.
 *
 * @param b      Bridge state to initialize
 * @param tri    TriangleArbData with result_rb
 * @param rt     Runtime context for symbol resolution
 * @param engine Engine for price matrix access
 * @param risk   Risk controller context (for pre-execute validation)
 * @param cfg    Configuration (copied)
 */
void triangle_bridge_init(TriangleSignalBridge* b,
                           strategies::triangle::TriangleArbData* tri,
                           runtime_ctx* rt,
                           engine_t* engine,
                           risk_ctx* risk,
                           const TriangleSignalBridgeConfig& cfg);

/**
 * Pre-compute venue-format symbols for all pairs.
 * Call during initialization after runtime is set up.
 *
 * @param b        Bridge state
 * @param venue_id Target venue for symbol format
 * @return Number of symbols cached
 */
int triangle_bridge_cache_symbols(TriangleSignalBridge* b, int venue_id);

/**
 * Process pending signals from result_rb.
 *
 * For each signal:
 *   1. Pop from result_rb
 *   2. Skip if too stale or insufficient edge
 *   3. Resolve symbols and prices for 3 legs
 *   4. Populate burst_request_t
 *   5. Call burst_submit()
 *
 * Called from main loop. Non-blocking.
 *
 * @param b Bridge state
 * @return Number of bursts successfully submitted
 */
[[gnu::hot]]
size_t triangle_bridge_step(TriangleSignalBridge* b);

/**
 * Get bridge statistics.
 */
struct TriangleBridgeStats {
    uint64_t bursts_submitted;
    uint64_t signals_drained;
    uint64_t signals_skipped_stale;
    uint64_t signals_skipped_edge;
    uint64_t signals_skipped_risk;
};

TriangleBridgeStats triangle_bridge_get_stats(const TriangleSignalBridge* b);

/**
 * Reset statistics counters.
 */
void triangle_bridge_reset_stats(TriangleSignalBridge* b);
