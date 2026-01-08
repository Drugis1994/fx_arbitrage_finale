#pragma once
/**
 * pair_arb_inline.h - Zero-Switch Architecture: Inline Execution Path
 *
 * Eliminates the SPSC queue between SYNC and ASYNC paths by inlining:
 *   T2: FlatOrderbook read (~10ns)
 *   T3: SIMD depth verification (~16ns)
 *   T4: Balance check (~5ns)
 *   T5: Sizing calculation (~5ns)
 *
 * Total inline latency: ~36ns (vs ~800-1000ns thread switch)
 *
 * Note: Order assembly and HMAC signing are NOT inlined here because
 * WebSocket send must happen on the IO thread. We emit a pre-verified
 * signal that skips the queue-drain verification step.
 *
 * Performance target: tick-to-verified-signal in ~50ns
 */

// NOTE: This header is included FROM pair_eval.h AFTER PairArbCache/PairArbSignal are defined.
// All includes are done in pair_eval.h BEFORE namespace to avoid std:: lookup issues.
// Do NOT add includes here - they must be outside the namespace.
// Do NOT add namespace declaration - we're already inside strategies::pair_arb.

#include <cstring>

// Already inside namespace strategies::pair_arb (from pair_eval.h)

// =============================================================================
// INLINE VERIFICATION CONFIG
// =============================================================================

struct InlineVerifyConfig {
    double min_spread_bps{params::risk::MIN_SPREAD_BPS};            // Minimum net spread after depth
    double min_qty{params::risk::PAIR_MIN_QTY};                     // Minimum tradeable quantity
    double balance_buffer{params::risk::PAIR_DEPTH_BALANCE_BUFFER}; // 2% extra buffer for slippage
    bool check_balance{true};        // Verify balance before signaling
};

// =============================================================================
// VERIFIED PAIR ARB RESULT
// =============================================================================

struct VerifiedPairArbSignal {
    // From original signal
    int pair_id;
    int16_t i0, j0;
    int buy_venue_id;
    int sell_venue_id;
    int32_t buy_instrument_id;
    int32_t sell_instrument_id;
    char pair_str[params::buffers::PAIR_STR_SIZE];

    // Depth-verified values
    double buy_vwap;
    double sell_vwap;
    double optimal_qty;
    double net_spread_bps;
    double pnl;
    double lot_size;

    // Fees
    double buy_fee_bps;
    double sell_fee_bps;

    // Timestamps for latency tracking
    uint64_t tick_ts_cycles;    // cycles
    uint64_t verify_ts_cycles;  // cycles

    // Ready for execution
    bool verified;
};

// =============================================================================
// VENUE STREAM CACHE (set during initialization)
// =============================================================================

struct InlineVenueContext {
    venue_stream_t* streams[PAIR_ARB_MAX_VENUES]{};
    double fee_bps[PAIR_ARB_MAX_VENUES]{};
    const runtime_ctx* rt{nullptr};

    void set_stream(int venue_id, venue_stream_t* stream) {
        if (venue_id >= 0 && venue_id < PAIR_ARB_MAX_VENUES) {
            streams[venue_id] = stream;
        }
    }

    void set_fee(int venue_id, double fee) {
        if (venue_id >= 0 && venue_id < PAIR_ARB_MAX_VENUES) {
            fee_bps[venue_id] = fee;
        }
    }
};

// Global inline venue context (set once at startup)
inline InlineVenueContext g_inline_venue_ctx;

// =============================================================================
// INLINE VERIFICATION FUNCTION
// =============================================================================

/**
 * Verify pair arb opportunity inline (no queue, no thread switch).
 *
 * Called from pair_arb_cache_on_tick() when inline execution is enabled.
 * Does full depth verification and balance check in ~50ns.
 *
 * @param cache      The pair arb cache
 * @param sig        Signal detected by hot path
 * @param cfg        Verification config
 * @param out        Output verified signal
 * @return 1 if verified profitable, 0 if rejected
 */
[[gnu::hot, gnu::always_inline]]
inline int pair_arb_verify_inline(
    const PairArbCache* __restrict cache,
    const PairArbSignal& sig,
    const InlineVerifyConfig& cfg,
    VerifiedPairArbSignal* out) noexcept
{
    // Validate venue context
    venue_stream_t* buy_stream = g_inline_venue_ctx.streams[sig.buy_venue_id];
    venue_stream_t* sell_stream = g_inline_venue_ctx.streams[sig.sell_venue_id];

    if (!buy_stream || !sell_stream) [[unlikely]]
        return 0;

    // Validate instrument_ids
    if (sig.buy_instrument_id < 0 || sig.sell_instrument_id < 0) [[unlikely]]
        return 0;

    // =========================================================================
    // T2: Read pre-computed FlatOrderbooks (~10ns each via seqlock)
    // =========================================================================

    if (!buy_stream->get_adapter_state || !sell_stream->get_adapter_state) [[unlikely]]
        return 0;

    auto* buy_state = static_cast<adapter::CommonState*>(
        buy_stream->get_adapter_state(buy_stream));
    auto* sell_state = static_cast<adapter::CommonState*>(
        sell_stream->get_adapter_state(sell_stream));

    if (!buy_state || !sell_state) [[unlikely]]
        return 0;

    flat_ob::FlatOrderbook buy_asks;
    if (!buy_state->get_flat_asks_fast(sig.buy_instrument_id, buy_asks, buy_stream)) [[unlikely]]
        return 0;

    flat_ob::FlatOrderbook sell_bids;
    if (!sell_state->get_flat_bids_fast(sig.sell_instrument_id, sell_bids, sell_stream)) [[unlikely]]
        return 0;

    // =========================================================================
    // T3: SIMD Depth Verification (~16ns)
    // =========================================================================

    flat_ob::FastPairArbConfig fast_cfg;
    fast_cfg.min_spread_bps = cfg.min_spread_bps;
    fast_cfg.buy_fee_bps = g_inline_venue_ctx.fee_bps[sig.buy_venue_id];
    fast_cfg.sell_fee_bps = g_inline_venue_ctx.fee_bps[sig.sell_venue_id];
    fast_cfg.min_qty = cfg.min_qty;
    fast_cfg.init();  // Pre-compute fee multipliers

    // We buy at asks, sell at bids
    flat_ob::FastPairArbResult fast_result = flat_ob::verify_pair_arb_simd(
        &buy_asks, &sell_bids, fast_cfg);

    if (!fast_result.profitable) [[likely]]
        return 0;

    // =========================================================================
    // LOT SIZE ROUNDING
    // =========================================================================

    const char* pair_str = cache->pairs[sig.pair_id].pair_str;
    tick_table::TickEntry tick_info = tick_table::get_info(
        static_cast<uint8_t>(sig.buy_venue_id), pair_str);

    double lot_size = tick_info.lot_size;
    double qty = fast_result.optimal_qty;

    if (lot_size > 0.0 && tick_info.supported) {
        qty = round_qty_down(qty, lot_size);
        if (qty <= 0.0) [[unlikely]]
            return 0;
    }

    // =========================================================================
    // T4: Balance Check (~5ns per seqlock read)
    // =========================================================================

    if (cfg.check_balance && g_inline_venue_ctx.rt) {
        const char* base_ccy = runtime_ccy_at(g_inline_venue_ctx.rt, sig.i0);
        const char* quote_ccy = runtime_ccy_at(g_inline_venue_ctx.rt, sig.j0);

        double buffer = 1.0 + cfg.balance_buffer;

        // Check QUOTE balance on buy venue (need quote to buy base)
        if (quote_ccy) {
            double quote_needed = qty * fast_result.buy_vwap * buffer;
            double quote_free = 0.0;
            if (balance_cache_get(sig.buy_venue_id, quote_ccy, &quote_free, nullptr)) {
                if (quote_free < quote_needed) {
                    // Try to constrain quantity
                    double max_buy = quote_free / (fast_result.buy_vwap * buffer);
                    if (lot_size > 0.0) max_buy = round_qty_down(max_buy, lot_size);
                    if (max_buy < qty * params::risk::BALANCE_CONSTRAINT_MIN_RATIO
                        || max_buy < cfg.min_qty) [[unlikely]]
                        return 0;  // Too little balance
                    qty = max_buy;
                }
            }
        }

        // Check BASE balance on sell venue (need base to sell)
        if (base_ccy) {
            double base_needed = qty * buffer;
            double base_free = 0.0;
            if (balance_cache_get(sig.sell_venue_id, base_ccy, &base_free, nullptr)) {
                if (base_free < base_needed) {
                    double max_sell = base_free / buffer;
                    if (lot_size > 0.0) max_sell = round_qty_down(max_sell, lot_size);
                    if (max_sell < qty * params::risk::BALANCE_CONSTRAINT_MIN_RATIO
                        || max_sell < cfg.min_qty) [[unlikely]]
                        return 0;
                    qty = max_sell;
                }
            }
        }
    }

    // =========================================================================
    // T5: Recalculate PnL with final quantity
    // =========================================================================

    // Use pre-computed fee multipliers from config
    double sell_qty = qty * fast_cfg.buy_fee_mult;
    double buy_cost = qty * fast_result.buy_vwap;
    double sell_proceeds = sell_qty * fast_result.sell_vwap * fast_cfg.sell_fee_mult;
    double pnl = sell_proceeds - buy_cost;

    // =========================================================================
    // BUILD VERIFIED SIGNAL
    // =========================================================================

    out->pair_id = sig.pair_id;
    out->i0 = sig.i0;
    out->j0 = sig.j0;
    out->buy_venue_id = sig.buy_venue_id;
    out->sell_venue_id = sig.sell_venue_id;
    out->buy_instrument_id = sig.buy_instrument_id;
    out->sell_instrument_id = sig.sell_instrument_id;
    std::strncpy(out->pair_str, pair_str, sizeof(out->pair_str) - 1);
    out->pair_str[sizeof(out->pair_str) - 1] = '\0';

    out->buy_vwap = fast_result.buy_vwap;
    out->sell_vwap = fast_result.sell_vwap;
    out->optimal_qty = qty;
    out->net_spread_bps = fast_result.net_spread_bps;
    out->pnl = pnl;
    out->lot_size = lot_size;

    out->buy_fee_bps = fast_cfg.buy_fee_bps;
    out->sell_fee_bps = fast_cfg.sell_fee_bps;

    out->tick_ts_cycles = sig.queued_ts_cycles;
    out->verify_ts_cycles = 0;  // Set by caller if needed (cycles)

    out->verified = true;

    return 1;
}

// =============================================================================
// VERIFIED SIGNAL QUEUE (for inline execution path)
// =============================================================================
// Pre-verified signals bypass the regular queue drain verification.
// Main loop polls this queue and sends directly to order execution.

struct alignas(params::tuning::CACHE_LINE) VerifiedSignalQueue {
    static constexpr int QUEUE_SIZE = params::buffers::PAIR_ARB_SIGNAL_QUEUE;

    alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> head{0};
    alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> tail{0};
    VerifiedPairArbSignal slots[QUEUE_SIZE];

    std::atomic<uint64_t> queued{0};
    std::atomic<uint64_t> dropped{0};

    [[gnu::always_inline]]
    bool push(const VerifiedPairArbSignal& sig) noexcept {
        uint64_t t = tail.load(std::memory_order_relaxed);
        uint64_t h = head.load(std::memory_order_acquire);
        if (t - h >= QUEUE_SIZE) [[unlikely]] {
            dropped.fetch_add(1, std::memory_order_relaxed);
            return false;
        }
        slots[t & (QUEUE_SIZE - 1)] = sig;
        tail.store(t + 1, std::memory_order_release);
        queued.fetch_add(1, std::memory_order_relaxed);
        return true;
    }

    [[gnu::always_inline]]
    bool pop(VerifiedPairArbSignal* out) noexcept {
        uint64_t h = head.load(std::memory_order_relaxed);
        uint64_t t = tail.load(std::memory_order_acquire);
        if (h >= t) return false;
        *out = slots[h & (QUEUE_SIZE - 1)];
        head.store(h + 1, std::memory_order_release);
        return true;
    }

    [[gnu::always_inline]]
    size_t size() const noexcept {
        uint64_t t = tail.load(std::memory_order_acquire);
        uint64_t h = head.load(std::memory_order_relaxed);
        return static_cast<size_t>(t - h);
    }
};

// Global verified signal queue (for inline path)
inline VerifiedSignalQueue g_verified_signal_queue;

// =============================================================================
// INLINE STATISTICS
// =============================================================================

struct InlineStats {
    std::atomic<uint64_t> verified{0};
    std::atomic<uint64_t> rejected{0};
    std::atomic<uint64_t> latency_sum_cycles{0};  // cycles
    std::atomic<uint64_t> latency_count{0};
};

inline InlineStats g_inline_stats;

// NOTE: No closing brace - we're included inside namespace strategies::pair_arb
