#pragma once
/**
 * triangle_data.h - Triangle Arbitrage Data Structures
 *
 * Separated from engine_t for clean strategy isolation.
 * Engine provides price matrix, this provides triangle-specific config/output.
 *
 * Architecture:
 *   engine_t (price source)     TriangleArbData (strategy)
 *   ├── price matrix      -->   ├── routes
 *   ├── venue_ids               ├── result_rb
 *   └── cells                   ├── fee config
 *                               └── stats
 */

#include "config/params.h"
#include "engine/routes.h"
#include "engine/results.h"
#include "utils/ringbuffer.h"
#include "utils/cache_line_atomic.h"

#include <atomic>
#include <vector>

namespace strategies::triangle {

// =============================================================================
// CONSTANTS
// =============================================================================

constexpr size_t RESULT_RB_CAP = params::buffers::RESULT_RING_CAPACITY;
constexpr int MAX_VENUES = params::buffers::MAX_VENUES;
constexpr size_t MAX_BITMAP_ROUTES = params::buffers::MAX_ROUTES;

using result_rb_t = spsc_ring<result_t, RESULT_RB_CAP>;

// =============================================================================
// TRIANGLE ARB DATA - Strategy-specific state
// =============================================================================

struct TriangleArbData {
    // =========================================================================
    // ROUTES - Triangle route definitions
    // =========================================================================
    routes_t routes;

    // =========================================================================
    // OUTPUT - Result ring buffer
    // =========================================================================
    result_rb_t result_rb;

    // =========================================================================
    // FEES - Per-venue fee configuration
    // =========================================================================
    double fee_mult{1.0};                               // Global fee multiplier (1-fee)^3
    alignas(params::tuning::CACHE_LINE) double fee_mult_by_venue[MAX_VENUES];   // Per-venue (1-fee)
    alignas(params::tuning::CACHE_LINE) double fee_mult_cubed[MAX_VENUES];      // Per-venue (1-fee)^3
    bool use_per_venue_fees{false};

    // =========================================================================
    // SINGLE VENUE MODE - Optimization for intra-venue triangles
    // =========================================================================
    bool single_venue_mode{false};
    int single_venue_id{-1};
    double single_venue_fee_cubed{1.0};  // Pre-computed fee for fast hot-path

    // =========================================================================
    // AFFECTED ROUTES INDEX - For incremental evaluation
    // =========================================================================
    std::vector<int> pair_to_routes_flat;
    std::vector<int> pair_to_routes_offset;
    bool use_affected_routes{false};
    bool eval_all_next{true};
    std::vector<int> scratch_route_ids;

    // =========================================================================
    // STATISTICS
    // =========================================================================
    CacheLineAtomic<uint64_t> results_emitted{0};
    CacheLineAtomic<uint64_t> results_dropped{0};
    CacheLineAtomic<uint64_t> result_rb_highwater{0};

    // =========================================================================
    // CONSTRUCTOR - Initialize defaults
    // =========================================================================
    TriangleArbData() {
        for (int i = 0; i < MAX_VENUES; ++i) {
            fee_mult_by_venue[i] = 1.0;
            fee_mult_cubed[i] = 1.0;
        }
        // Pre-allocate scratch vectors to avoid hot path allocations
        scratch_route_ids.reserve(params::buffers::RESERVE_ROUTE_IDS);
        pair_to_routes_flat.reserve(params::buffers::RESERVE_PAIR_ROUTES_FLAT);
        pair_to_routes_offset.reserve(params::buffers::RESERVE_PAIR_ROUTES);
    }
};

// =============================================================================
// FEE COMPUTATION - Hot path helper
// =============================================================================

/**
 * Compute fee multiplier for intra-venue triangle.
 * Hot path optimization: single_venue_mode uses pre-computed fee.
 */
[[gnu::always_inline]]
inline double compute_tri_fee_mult(const TriangleArbData* tri, int v1) {
    // Fast path: single-venue mode has pre-computed fee
    if (tri->single_venue_mode) [[likely]] {
        return tri->single_venue_fee_cubed;
    }
    if (!tri->use_per_venue_fees) {
        return tri->fee_mult;
    }
    if (v1 < 0 || v1 >= MAX_VENUES) [[unlikely]] {
        return tri->fee_mult;
    }
    return tri->fee_mult_cubed[v1];
}

// =============================================================================
// RESULT EMISSION - Push to ring buffer
// =============================================================================

[[gnu::always_inline]]
inline bool emit_result(TriangleArbData* tri, const result_t& r) {
    if (tri->result_rb.push(r)) {
        // Update highwater mark (batched - every 64 results)
        uint64_t count = tri->results_emitted.fetch_add(1, std::memory_order_relaxed) + 1;
        if ((count & params::tuning::HW_RESULT_UPDATE_MASK) == 0) [[unlikely]] {
            size_t occ = (tri->result_rb.head() - tri->result_rb.tail()) & (RESULT_RB_CAP - 1);
            uint64_t old_hw = tri->result_rb_highwater.load(std::memory_order_relaxed);
            if (occ > old_hw) {
                tri->result_rb_highwater.store(occ, std::memory_order_relaxed);
            }
        }
        return true;
    }
    tri->results_dropped.fetch_add(1, std::memory_order_relaxed);
    return false;
}

}  // namespace strategies::triangle
