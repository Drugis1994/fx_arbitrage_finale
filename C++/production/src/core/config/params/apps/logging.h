#pragma once

#include <cstddef>

namespace params {

// =============================================================================
// APPS - Logging and statistics
// =============================================================================

namespace apps {
    constexpr int    MAX_VENUE_STATS         = params::buffers::MAX_VENUES;
    constexpr size_t MAX_ROUTE_STATS         = 64;
    constexpr int    EDGE_BUCKETS            = 9;
    constexpr int    NUM_VENUE_SHARDS        = 16;     // LEGACY / UNUSED

    // Pair arb logging
    constexpr int    PAIR_ARB_LOG_ALL_ORDERS  = 0;     // Log all pair arb orders when true
    constexpr int    PAIR_ARB_PRINT_DECISIONS = 1;     // Log pair arb decisions when true

    // Triangle logging
    constexpr int    TRI_PRINT_LEG_DETAILS   = 0;     // Log triangle leg pricing/fees when true
    constexpr int    TRI_SEQ_PRINT_DECISIONS  = 0;     // Log triangle seq decisions when true
    constexpr int    TRI_DEBUG_MISSING_LEGS   = 1;     // Log missing-leg summary per triangle route
    constexpr size_t TRI_DEBUG_SAMPLE_LIMIT  = 5;     // Max missing-leg samples per venue per stats interval
    constexpr size_t WS_SYM_MISS_SAMPLE_LIMIT = 8;    // Max WS sym_cache miss samples per venue per run
    constexpr uint64_t NO_QUOTE_LOG_DELAY_NS = 15ULL * params::timing::NS_PER_SEC; // Log no-quote-yet after 15s
    constexpr size_t NO_QUOTE_SAMPLE_LIMIT   = 20;    // Max missing symbols listed per venue
    constexpr size_t NO_QUOTE_DETAIL_LIMIT   = 20;    // Max missing symbols with diagnostics per venue
    constexpr size_t SUB_PAYLOAD_SAMPLE_LIMIT = 10;   // Max product_ids logged from WS subscribe payload
    constexpr int    PRUNE_MISSING_PAIRS      = 1;    // Prune non-existent products and rebuild routes
    constexpr size_t PRUNE_SAMPLE_LIMIT       = 10;   // Max pruned symbols listed per venue
    constexpr uint64_t SEQ_GAP_LOG_INTERVAL_NS = 10ULL * params::timing::NS_PER_SEC; // Rate-limit seq_gap logs
    constexpr int    TRI_AUDIT_STALE_HASH_THRESHOLD = 10; // Consecutive identical quote hashes before stale flag
    constexpr uint64_t TRI_AUDIT_FREEZE_NS   = 10ULL * params::timing::NS_PER_SEC; // 10s ingest freeze
    constexpr double TRI_AUDIT_FEE_BPS_0     = 0.0;
    constexpr double TRI_AUDIT_FEE_BPS_1     = 40.0;
    constexpr double TRI_AUDIT_FEE_BPS_2     = 80.0;

    // HFT logging dedupe
    constexpr double TRI_PRINT_EDGE_DELTA_BPS = 5.0;   // Edge delta required to reprint

    // Edge bucket thresholds (bps) for statistics histograms
    // Bucket i covers [EDGE_BUCKET_THRESHOLDS[i], EDGE_BUCKET_THRESHOLDS[i+1])
    // Index 0: edge < 0, 1: 0-1, 2: 1-5, 3: 5-10, 4: 10-25, 5: 25-50, 6: 50-100, 7: 100-500, 8: >= 500
    constexpr double EDGE_BUCKET_THRESHOLDS[] = {0.0, 1.0, 5.0, 10.0, 25.0, 50.0, 100.0, 500.0};
}

} // namespace params
