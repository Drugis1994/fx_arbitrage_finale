// Runtime state formerly in core_runtime.R, now in C
#pragma once

#include <stdint.h>
#include <stddef.h>
#include "engine/engine.h"
#include "engine/matrix.h"
#include "engine/results.h"
#include "risk/risk_controller.h"
#include "venue/venue_types.h"

#ifdef __cplusplus
extern "C"
{
#endif

    typedef struct runtime_ctx runtime_ctx;

    // Create runtime from a list of instruments in "AAA_BBB" or "AAA/BBB" form.
    // Builds currency universe, pair index mapping, triangle routes, and engine instance.
    // Returns NULL on failure.
    runtime_ctx *runtime_create(const char **instruments, int n_instruments, const char *start_ccy);

    // Destroy runtime (stops engine, frees memory).
    void runtime_destroy(runtime_ctx *ctx);

    // Start/stop the underlying engine thread. Returns 1 on success, 0 on failure.
    int runtime_start(runtime_ctx *ctx);
    void runtime_stop(runtime_ctx *ctx);

    // ============================================================
    // ZERO-STRING HOT PATH API - Production-grade tick ingest
    // ============================================================
    // Pre-resolve pair symbol to matrix indices during initialization (cold path).
    // Then use runtime_push_tick_by_indices() in hot path with no string operations.
    //
    // Performance: Eliminates ~8% CPU spent on strcmp/unordered_map lookups.
    // Safety: Bounds-checked, fail-closed on invalid indices.
    // ============================================================

    /**
     * Resolved pair indices for zero-string hot path.
     * Obtained from runtime_resolve_pair() during initialization.
     */
    typedef struct {
        int i0;         // Currency index for base (0-based, row in matrix)
        int j0;         // Currency index for quote (0-based, column in matrix)
        int pair_idx;   // Index in pairs[] array (for debugging)
        int valid;      // 1 if resolved successfully, 0 otherwise
    } resolved_pair_t;

    /**
     * Resolve pair symbol to matrix indices (cold path, call during init).
     *
     * @param ctx Runtime context
     * @param sym Pair symbol ("BTC/USDT", "BTC_USDT", "BTCUSDT")
     * @param out Output resolved pair struct
     * @return 1 on success, 0 on failure (unknown pair)
     *
     * Thread safety: NOT thread-safe. Call during single-threaded initialization.
     */
    int runtime_resolve_pair(runtime_ctx *ctx, const char *sym, resolved_pair_t *out);

    /**
     * Push tick using pre-resolved indices (hot path, zero string operations).
     *
     * @param ctx Runtime context
     * @param i0 Base currency index (0-based)
     * @param j0 Quote currency index (0-based)
     * @param venue_id Venue identifier for provenance
     * @param bid Bid price (quote per base)
     * @param ask Ask price (quote per base)
     * @param ts_cycles Timestamp in cycles (local monotonic; 0 = reject)
     * @return 1 on success, 0 on failure (invalid indices, NaN/INF, etc.)
     *
     * Fail-closed behavior:
     * - Returns 0 if i0 or j0 out of bounds
     * - Returns 0 if i0 == j0 (diagonal)
     * - Returns 0 if bid or ask is NaN/INF
     * - Returns 0 if bid <= 0 or ask <= 0
     * - Returns 0 if bid > ask
     *
     * Thread safety: Thread-safe for concurrent calls (uses seqlock internally).
     */
    int runtime_push_tick_by_indices(runtime_ctx *ctx,
                                      int i0, int j0,
                                      int venue_id,
                                      double bid, double ask,
                                      tick_time_t ts_cycles);

    // Push full BID/ASK matrices (row-major, size n_ccy*n_ccy) using the same convention:
    // ask[row][col] = cost in "row" to buy 1 "col", bid[row][col] = units of "col" for selling 1 "row".
    // Only finite, positive quotes are pushed.
    int runtime_push_full(runtime_ctx *ctx, const double *BID, const double *ASK, tick_time_t ts_cycles);

    // Poll results into caller buffer; returns 1 on success, 0 on invalid args. out_n set to number written.
    int runtime_poll(runtime_ctx *ctx, result_t *out, size_t cap, size_t *out_n);

    // Accessors
    int runtime_ccy_count(const runtime_ctx *ctx);
    const char *runtime_ccy_at(const runtime_ctx *ctx, int idx0); // 0-based
    int runtime_get_ccy_index(const runtime_ctx *ctx, const char *ccy); // O(1) currency name → index lookup
    engine_t *runtime_engine(const runtime_ctx *ctx);
    int runtime_start_index(const runtime_ctx *ctx);
    int runtime_uses_global_engine(const runtime_ctx *ctx);  // 1 if global engine, 0 if per-venue engines
    // Per-venue book access (for cross-venue planning).
    // Returns number of per-venue books currently tracked.
    int runtime_venue_book_count(const runtime_ctx *ctx);
    // Get best bid/ask and timestamp (cycles) for a pair on a specific venue. Returns 1 if present, else 0.
    int runtime_venue_best(const runtime_ctx *ctx, int venue_id, int from_idx, int to_idx,
                           double *bid, double *ask, tick_time_t *ts_cycles);

    typedef struct {
        double bid;
        double ask;
        tick_time_t ts_local_cycles;    // local monotonic timestamp (cycles)
        tick_time_t ts_exchange_cycles; // exchange timestamp (cycles, normalized)
        uint8_t source;
    } runtime_audit_quote_t;

    void runtime_audit_update_quote(runtime_ctx *ctx, const venue_quote_t *quote);
    int runtime_audit_get(const runtime_ctx *ctx, int venue_id, int base_idx, int quote_idx,
                          runtime_audit_quote_t *out);
    // Find a streamed instrument connecting from_idx->to_idx. Returns 1 on success, fills out buffer with
    // "BASE_QUOTE" (underscore) and sets *out_inverted to 0 if BASE==from_idx, 1 if BASE==to_idx.
    int runtime_find_streamed_pair(const runtime_ctx *ctx, int from_idx, int to_idx, char *out_instr, size_t out_sz, int *out_inverted);
    // Pass-through engine stats
    void runtime_engine_stats(const runtime_ctx *ctx, engine_stats_t *out);
    // Set per-venue fee on all engines (global + per-venue)
    void runtime_set_fee_bps_for_venue(runtime_ctx *ctx, int venue_id, double fee_bps);
    // Ingest stats
    uint64_t runtime_ingest_dropped(const runtime_ctx *ctx);
    void runtime_ingest_reset(runtime_ctx *ctx);
    int runtime_has_pair(const runtime_ctx *ctx, const char *pair_slash);

    // ============================================================
    // ROUTE INTROSPECTION API - For diagnostics and monitoring
    // ============================================================
    // Get number of triangular routes
    int runtime_route_count(const runtime_ctx *ctx);

    // Get route info by index (0-based route_id)
    // Returns 1 on success, fills mid_i0 and end_i0 with 0-based currency indices
    int runtime_route_at(const runtime_ctx *ctx, int route_id, int *mid_i0, int *end_i0);

    // ============================================================
    // SEAL-PATTERN API - Venue pre-registration
    // ============================================================
    // Pre-register venues during init phase (before seal).
    // After seal (via runtime_start or explicit call), venue_books is immutable.
    // This eliminates unordered_map races in the tick hot path.
    // ============================================================

    /**
     * Pre-register a venue during init phase (before seal).
     * Call for all known venues BEFORE runtime_start().
     * Returns 1 on success, 0 on failure.
     *
     * Note: venue_id=0 is auto-registered by runtime_create().
     */
    int runtime_register_venue(runtime_ctx *ctx, int venue_id);
    int runtime_register_venue_with_start(runtime_ctx *ctx, int venue_id,
                                          const char *start_ccy,
                                          const char **instruments, int n_instruments);

    /**
     * Seal venues - prevents new venues from being added.
     * Called automatically by runtime_start() as safety net.
     * Returns 1 on success, 0 if already sealed.
     */
    int runtime_seal_venues(runtime_ctx *ctx);

    /**
     * Get count of unknown venue drops (diagnostic).
     * Ticks from unregistered venues are still processed for ctx->mat,
     * but their per-venue book is not maintained.
     */
    uint64_t runtime_unknown_venue_drops(const runtime_ctx *ctx);

    // ============================================================
    // SYNCHRONOUS (INLINE) EVALUATION API - Sub-microsecond latency
    // ============================================================
    // Pushes tick AND evaluates affected routes in a SINGLE call.
    // Returns results directly to caller, bypassing all queues.
    //
    // Use case: When sub-1μs tick-to-decision latency is critical.
    // Trade-off: Single-threaded only, no parallelism with other work.
    // ============================================================

    /**
     * Push tick AND evaluate using pre-resolved indices (zero-string hot path).
     * Combines runtime_push_tick_by_indices() with sync evaluation.
     *
     * @param ctx Runtime context
     * @param i0 Base currency index (0-based)
     * @param j0 Quote currency index (0-based)
     * @param venue_id Venue identifier for provenance
     * @param bid Bid price (quote per base)
     * @param ask Ask price (quote per base)
     * @param ts_cycles Timestamp in cycles (local monotonic; 0 = reject)
     * @param out Pre-allocated result buffer
     * @param cap Capacity of result buffer
     * @param out_n Number of results written (opportunities with edge > 0)
     * @return 1 on success, 0 on failure
     *
     * Performance: Eliminates all string operations from hot path.
     */
    int runtime_push_tick_sync_by_indices(runtime_ctx *ctx,
                                           int i0, int j0,
                                           int venue_id,
                                           double bid, double ask,
                                           tick_time_t ts_cycles,
                                           result_t *out, size_t cap,
                                           size_t *out_n);

    // Queue sync results for trading_bot_step() to pick up via runtime_poll()
    // Use this after runtime_push_tick_sync() to integrate with arb_coordinator
    // Returns: number of results successfully queued
    size_t runtime_queue_results(runtime_ctx *ctx, const result_t *results, size_t n);

#ifdef __cplusplus
}

// ============================================================
// C++ API: Cross-venue pair arbitrage polling
// ============================================================
// Forward declarations (defined in trading/pair_arb_planner.h)
struct pair_arb_cfg;
struct pair_arb_result;

// NOTE: runtime_poll_pair_arb was removed (replaced by pair_arb_verify_step).
// Production uses event-driven T3 fast path with integrated depth verification.

#endif  // __cplusplus
