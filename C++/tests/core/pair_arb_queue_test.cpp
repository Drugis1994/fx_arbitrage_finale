// pair_arb_queue_test.cpp - Verify the signal queue works correctly
//
// Tests:
// 1. Signal detection and queuing
// 2. Signal draining
// 3. Queue overflow handling

#include "pair_arb/pair_strategy.h"
#include <cstdio>
#include <cstdlib>
#include <cassert>

static PairArbCache g_cache;
static int g_callback_count = 0;

void signal_callback(const PairArbSignal* sig, void* /*user*/) {
    g_callback_count++;
    // pair_str removed from signal - lookup from cache via pair_id
    const char* pair_str = g_cache.pairs[sig->pair_id].pair_str;
    fprintf(stderr, "  Callback: %s buy@v%d sell@v%d net=%.2f bps\n",
            pair_str, sig->buy_venue_id, sig->sell_venue_id, sig->net_bps);
}

int main() {
    fprintf(stderr, "=== PAIR ARB QUEUE TEST ===\n\n");

    // Initialize cache
    pair_arb_cache_init(&g_cache);
    pair_arb_cache_configure(&g_cache, 5.0, 100.0, 200.0);  // 5 bps min, 100ms max age

    // Register pairs
    int btc_usdt = pair_arb_cache_add_pair(&g_cache, 0, 1, "BTC/USDT");
    int eth_usdt = pair_arb_cache_add_pair(&g_cache, 2, 1, "ETH/USDT");
    fprintf(stderr, "Registered pairs: BTC/USDT=%d, ETH/USDT=%d\n", btc_usdt, eth_usdt);

    // Register venues with fees
    pair_arb_cache_add_venue(&g_cache, 0, 10.0);  // Venue 0: 10 bps fee
    pair_arb_cache_add_venue(&g_cache, 1, 10.0);  // Venue 1: 10 bps fee
    fprintf(stderr, "Registered 2 venues with 10 bps fee each\n");

    // Set callback
    pair_arb_cache_set_callback(&g_cache, signal_callback, nullptr);

    // Seal cache
    pair_arb_cache_seal(&g_cache);
    fprintf(stderr, "Cache sealed\n\n");

    // =========================================================================
    // TEST 1: Verify signals are queued when opportunity exists
    // =========================================================================
    fprintf(stderr, "--- TEST 1: Signal Detection and Queuing ---\n");

    uint64_t now = 1000000000ULL;  // 1 second

    // Push quotes that DON'T create an opportunity (same venue)
    pair_arb_cache_on_tick(&g_cache, 0, 1, 0, 50000.0, 50010.0, now);
    pair_arb_cache_on_tick(&g_cache, 0, 1, 0, 50005.0, 50015.0, now + 1000);

    fprintf(stderr, "After same-venue ticks: queued=%llu, dropped=%llu, callbacks=%d\n",
            pair_arb_cache_signals_queued(&g_cache),
            pair_arb_cache_signals_dropped(&g_cache),
            g_callback_count);
    assert(pair_arb_cache_signals_queued(&g_cache) == 0);
    fprintf(stderr, "  PASS: No signals for same-venue quotes\n\n");

    // Push quotes that CREATE an opportunity (cross-venue spread)
    // Venue 0: bid=50100, ask=50110 (we sell here at 50100)
    // Venue 1: bid=50000, ask=50010 (we buy here at 50010)
    // Gross spread: 50100/50010 - 1 = 0.18% = 18 bps (before fees)
    // Net after 2x10bps fees: ~-2 bps (not profitable)
    pair_arb_cache_on_tick(&g_cache, 0, 1, 0, 50100.0, 50110.0, now + 2000);
    pair_arb_cache_on_tick(&g_cache, 0, 1, 1, 50000.0, 50010.0, now + 3000);

    fprintf(stderr, "After cross-venue ticks (small spread): queued=%llu, callbacks=%d\n",
            pair_arb_cache_signals_queued(&g_cache), g_callback_count);

    // Now push quotes with LARGE spread that's profitable after fees
    // Venue 0: bid=50500, ask=50510 (we sell here at 50500)
    // Venue 1: bid=50000, ask=50010 (we buy here at 50010)
    // Gross spread: 50500/50010 - 1 = 0.98% = 98 bps
    // Net after 2x10bps fees: ~78 bps (profitable!)
    pair_arb_cache_on_tick(&g_cache, 0, 1, 0, 50500.0, 50510.0, now + 4000);

    fprintf(stderr, "After large spread tick: queued=%llu, callbacks=%d\n",
            pair_arb_cache_signals_queued(&g_cache), g_callback_count);

    size_t queue_size = pair_arb_cache_queue_size(&g_cache);
    fprintf(stderr, "  Queue size: %zu\n", queue_size);
    assert(queue_size > 0);
    fprintf(stderr, "  PASS: Signal queued for profitable opportunity\n\n");

    // =========================================================================
    // TEST 2: Verify signals can be drained
    // =========================================================================
    fprintf(stderr, "--- TEST 2: Signal Draining ---\n");

    PairArbSignal signals[64];
    size_t n_drained = pair_arb_cache_drain_signals(&g_cache, signals, 64);

    fprintf(stderr, "Drained %zu signals:\n", n_drained);
    for (size_t i = 0; i < n_drained; ++i) {
        const char* pair_str = g_cache.pairs[signals[i].pair_id].pair_str;
        fprintf(stderr, "  [%zu] %s: buy@v%d (%.2f) sell@v%d (%.2f) net=%.2f bps\n",
                i, pair_str,
                signals[i].buy_venue_id, signals[i].buy_price,
                signals[i].sell_venue_id, signals[i].sell_price,
                signals[i].net_bps);
    }

    assert(n_drained > 0);
    assert(pair_arb_cache_queue_size(&g_cache) == 0);  // Queue should be empty now
    fprintf(stderr, "  PASS: Signals drained successfully\n\n");

    // =========================================================================
    // TEST 3: Verify queue overflow handling
    // =========================================================================
    fprintf(stderr, "--- TEST 3: Queue Overflow ---\n");

    // Fill the queue
    for (int i = 0; i < 100; ++i) {
        // Create profitable spread on each tick
        double bid = 50500.0 + i;
        pair_arb_cache_on_tick(&g_cache, 0, 1, 0, bid, bid + 10.0, now + 5000 + i * 1000);
    }

    uint64_t queued = pair_arb_cache_signals_queued(&g_cache);
    uint64_t dropped = pair_arb_cache_signals_dropped(&g_cache);

    fprintf(stderr, "After 100 profitable ticks: queued=%llu, dropped=%llu\n", queued, dropped);
    fprintf(stderr, "  Queue capacity: %d\n", PairArbCache::SIGNAL_QUEUE_SIZE);

    // Some should be queued, some dropped
    assert(pair_arb_cache_queue_size(&g_cache) <= PairArbCache::SIGNAL_QUEUE_SIZE);
    fprintf(stderr, "  PASS: Queue overflow handled correctly\n\n");

    // =========================================================================
    // SUMMARY
    // =========================================================================
    fprintf(stderr, "=== ALL TESTS PASSED ===\n\n");

    fprintf(stderr, "Statistics:\n");
    fprintf(stderr, "  Ticks processed: %llu\n", pair_arb_cache_ticks_processed(&g_cache));
    fprintf(stderr, "  Ticks tracked: %llu\n", pair_arb_cache_ticks_tracked(&g_cache));
    fprintf(stderr, "  Signals emitted: %llu\n", pair_arb_cache_signals_emitted(&g_cache));
    fprintf(stderr, "  Signals queued: %llu\n", pair_arb_cache_signals_queued(&g_cache));
    fprintf(stderr, "  Signals dropped: %llu\n", pair_arb_cache_signals_dropped(&g_cache));
    fprintf(stderr, "  Same venue skipped: %llu\n", g_cache.same_venue_skipped.load());
    fprintf(stderr, "  Callback invocations: %d\n", g_callback_count);

    return 0;
}
