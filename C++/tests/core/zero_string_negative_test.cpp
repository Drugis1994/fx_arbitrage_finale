// Negative tests: Verify fail-closed behavior for invalid inputs
// Tests: NaN, INF, OOB indices, diagonal, bid>ask, negative prices

#include "runtime/runtime.h"
#include "utils/ticks.h"
#include <cstdio>
#include <cmath>
#include <limits>

static int g_tests_passed = 0;
static int g_tests_failed = 0;

#define EXPECT_REJECT(result, msg) do { \
    if ((result) == 0) { \
        printf("  ✓ %s: correctly rejected\n", msg); \
        g_tests_passed++; \
    } else { \
        fprintf(stderr, "  ✗ %s: should have been rejected but was accepted\n", msg); \
        g_tests_failed++; \
    } \
} while(0)

#define EXPECT_ACCEPT(result, msg) do { \
    if ((result) == 1) { \
        printf("  ✓ %s: correctly accepted\n", msg); \
        g_tests_passed++; \
    } else { \
        fprintf(stderr, "  ✗ %s: should have been accepted but was rejected\n", msg); \
        g_tests_failed++; \
    } \
} while(0)

int main() {
    printf("=== Zero-String Path Negative Tests ===\n\n");

    // Setup
    const char* instruments[] = {
        "BTC/USDT", "ETH/USDT", "ETH/BTC", "SOL/USDT"
    };

    runtime_ctx* ctx = runtime_create(instruments, 4, "USDT");
    if (!ctx) {
        fprintf(stderr, "FAIL: runtime_create failed\n");
        return 1;
    }
    if (!runtime_register_venue(ctx, 1)) {
        fprintf(stderr, "FAIL: runtime_register_venue failed\n");
        runtime_destroy(ctx);
        return 1;
    }
    runtime_set_fee_bps_for_venue(ctx, 1, 10.0);
    runtime_seal_venues(ctx);

    int n_ccy = runtime_ccy_count(ctx);
    printf("Currency count: %d\n\n", n_ccy);

    // Resolve a valid pair for baseline
    resolved_pair_t rp_btc;
    runtime_resolve_pair(ctx, "BTC/USDT", &rp_btc);
    printf("Valid pair BTC/USDT: i0=%d, j0=%d\n\n", rp_btc.i0, rp_btc.j0);

    result_t results[64];
    size_t n_results;
    int rc;
    const uint64_t now = ticks_now_cycles();

    // =========================================================================
    // Test 1: Out-of-bounds indices
    // =========================================================================
    printf("--- Test 1: Out-of-bounds indices ---\n");

    rc = runtime_push_tick_by_indices(ctx, 999, 0, 1, 50000.0, 50001.0, now);
    EXPECT_REJECT(rc, "i0=999 (way out of bounds)");

    rc = runtime_push_tick_by_indices(ctx, 0, 999, 1, 50000.0, 50001.0, now);
    EXPECT_REJECT(rc, "j0=999 (way out of bounds)");

    rc = runtime_push_tick_by_indices(ctx, -1, 0, 1, 50000.0, 50001.0, now);
    EXPECT_REJECT(rc, "i0=-1 (negative)");

    rc = runtime_push_tick_by_indices(ctx, 0, -1, 1, 50000.0, 50001.0, now);
    EXPECT_REJECT(rc, "j0=-1 (negative)");

    rc = runtime_push_tick_by_indices(ctx, n_ccy, 0, 1, 50000.0, 50001.0, now);
    EXPECT_REJECT(rc, "i0=n_ccy (boundary)");

    rc = runtime_push_tick_by_indices(ctx, 0, n_ccy, 1, 50000.0, 50001.0, now);
    EXPECT_REJECT(rc, "j0=n_ccy (boundary)");

    // =========================================================================
    // Test 2: Diagonal (i0 == j0)
    // =========================================================================
    printf("\n--- Test 2: Diagonal (i0 == j0) ---\n");

    rc = runtime_push_tick_by_indices(ctx, 0, 0, 1, 50000.0, 50001.0, now);
    EXPECT_REJECT(rc, "i0=j0=0 (diagonal)");

    rc = runtime_push_tick_by_indices(ctx, 1, 1, 1, 50000.0, 50001.0, now);
    EXPECT_REJECT(rc, "i0=j0=1 (diagonal)");

    // =========================================================================
    // Test 3: NaN values
    // =========================================================================
    printf("\n--- Test 3: NaN values ---\n");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1,
                                       std::numeric_limits<double>::quiet_NaN(), 50001.0, now);
    EXPECT_REJECT(rc, "bid=NaN");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1,
                                       50000.0, std::numeric_limits<double>::quiet_NaN(), now);
    EXPECT_REJECT(rc, "ask=NaN");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1,
                                       std::numeric_limits<double>::quiet_NaN(),
                                       std::numeric_limits<double>::quiet_NaN(), now);
    EXPECT_REJECT(rc, "bid=NaN, ask=NaN");

    // =========================================================================
    // Test 4: Infinity values
    // =========================================================================
    printf("\n--- Test 4: Infinity values ---\n");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1,
                                       std::numeric_limits<double>::infinity(), 50001.0, now);
    EXPECT_REJECT(rc, "bid=+INF");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1,
                                       50000.0, std::numeric_limits<double>::infinity(), now);
    EXPECT_REJECT(rc, "ask=+INF");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1,
                                       -std::numeric_limits<double>::infinity(), 50001.0, now);
    EXPECT_REJECT(rc, "bid=-INF");

    // =========================================================================
    // Test 5: Non-positive prices
    // =========================================================================
    printf("\n--- Test 5: Non-positive prices ---\n");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1, 0.0, 50001.0, now);
    EXPECT_REJECT(rc, "bid=0");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1, 50000.0, 0.0, now);
    EXPECT_REJECT(rc, "ask=0");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1, -50000.0, 50001.0, now);
    EXPECT_REJECT(rc, "bid<0");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1, 50000.0, -50001.0, now);
    EXPECT_REJECT(rc, "ask<0");

    // =========================================================================
    // Test 6: Crossed spread (bid > ask)
    // =========================================================================
    printf("\n--- Test 6: Crossed spread (bid > ask) ---\n");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1, 50002.0, 50001.0, now);
    EXPECT_REJECT(rc, "bid > ask (crossed)");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1, 50001.0, 50001.0, now);
    // bid == ask is typically valid (zero spread)
    // Behavior depends on implementation - document actual behavior
    printf("  Note: bid == ask result: %d (implementation-dependent)\n", rc);

    // =========================================================================
    // Test 7: Valid tick (sanity check)
    // =========================================================================
    printf("\n--- Test 7: Valid tick (sanity check) ---\n");

    rc = runtime_push_tick_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1, 50000.0, 50001.0, now);
    EXPECT_ACCEPT(rc, "Valid tick (bid=50000, ask=50001)");

    // Also test sync variant
    rc = runtime_push_tick_sync_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1,
                                            50000.0, 50001.0, now, results, 64, &n_results);
    EXPECT_ACCEPT(rc, "Valid tick via sync path");

    // =========================================================================
    // Test 8: Sync path with invalid inputs
    // =========================================================================
    printf("\n--- Test 8: Sync path with invalid inputs ---\n");

    rc = runtime_push_tick_sync_by_indices(ctx, 999, 0, 1,
                                            50000.0, 50001.0, now, results, 64, &n_results);
    EXPECT_REJECT(rc, "Sync: i0=999 (out of bounds)");

    rc = runtime_push_tick_sync_by_indices(ctx, rp_btc.i0, rp_btc.j0, 1,
                                            std::numeric_limits<double>::quiet_NaN(), 50001.0, now,
                                            results, 64, &n_results);
    EXPECT_REJECT(rc, "Sync: bid=NaN");

    // Cleanup
    runtime_stop(ctx);
    runtime_destroy(ctx);

    // Summary
    printf("\n╔════════════════════════════════════════╗\n");
    printf("║      NEGATIVE TEST RESULTS             ║\n");
    printf("╠════════════════════════════════════════╣\n");
    printf("║ Passed: %-30d ║\n", g_tests_passed);
    printf("║ Failed: %-30d ║\n", g_tests_failed);
    printf("╚════════════════════════════════════════╝\n");

    if (g_tests_failed == 0) {
        printf("\n✅ All negative tests PASSED\n");
        return 0;
    } else {
        printf("\n❌ Some tests FAILED\n");
        return 1;
    }
}
