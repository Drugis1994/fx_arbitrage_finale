#include "runtime/runtime.h"
#include "engine/engine.h"
#include <stdio.h>
#include <chrono>
#include <thread>

using namespace std::chrono_literals;

int main() {
    printf("Testing seqlock integration with engine...\n");

    // Same setup as happy path test
    const char *pairs[] = {"AAA/BBB", "BBB/CCC", "CCC/AAA"};
    runtime_ctx *ctx = runtime_create(pairs, 3, "AAA");
    if (!ctx) {
        printf("FAIL: runtime_create failed\n");
        return 1;
    }
    if (!runtime_register_venue(ctx, 1)) {
        printf("FAIL: runtime_register_venue failed\n");
        runtime_destroy(ctx);
        return 1;
    }
    if (!runtime_start(ctx)) {
        printf("FAIL: runtime_start failed\n");
        return 1;
    }

    // Pre-resolve pairs for zero-string hot path
    resolved_pair_t rp_ab, rp_bc, rp_ca;
    runtime_resolve_pair(ctx, "AAA/BBB", &rp_ab);
    runtime_resolve_pair(ctx, "BBB/CCC", &rp_bc);
    runtime_resolve_pair(ctx, "CCC/AAA", &rp_ca);

    uint64_t now = ticks_now_ns();
    printf("Pushing ticks...\n");
    runtime_push_tick_by_indices(ctx, rp_ab.i0, rp_ab.j0, 1, 2.0, 2.0, now);
    runtime_push_tick_by_indices(ctx, rp_bc.i0, rp_bc.j0, 1, 3.0, 3.0, now+1);
    runtime_push_tick_by_indices(ctx, rp_ca.i0, rp_ca.j0, 1, 2.0, 2.0, now+2);

    // Wait for engine to process
    std::this_thread::sleep_for(50ms);

    // Poll results
    result_t out[8];
    size_t n = 0;
    runtime_poll(ctx, out, 8, &n);

    printf("Results: %zu\n", n);
    for (size_t i = 0; i < n; i++) {
        printf("  [%zu] edge=%.2f bps, executable=%d, final_base=%.2f\n",
               i, out[i].edge * 10000.0, out[i].executable, out[i].final_base);
    }

    // Get engine stats
    engine_stats_t stats;
    runtime_engine_stats(ctx, &stats);
    printf("\nEngine stats:\n");
    printf("  ticks_received: %llu\n", stats.ticks_received);
    printf("  ticks_dropped: %llu\n", stats.ticks_dropped);
    printf("  results_emitted: %llu\n", stats.results_emitted);
    printf("  results_dropped: %llu\n", stats.results_dropped);

    runtime_stop(ctx);
    runtime_destroy(ctx);

    if (n > 0) {
        printf("\nPASS: Engine produced %zu results\n", n);
        return 0;
    } else {
        printf("\nFAIL: Engine produced 0 results (expected > 0)\n");
        return 1;
    }
}
