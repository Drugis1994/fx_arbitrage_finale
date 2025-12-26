/**
 * recovery_manager.cpp - Startup Reconciliation Implementation
 */

#include "recovery_manager.h"
#include "utils/timer.h"

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <algorithm>

// =============================================================================
// INTERNAL STRUCTURES
// =============================================================================

struct venue_adapter {
    int venue_id;
    char venue_name[32];
    fetch_open_orders_fn fetch_fn;
    cancel_order_fn cancel_fn;
    void* ctx;
    bool registered;
};

struct recovery_manager {
    recovery_config_t cfg;
    venue_adapter venues[RECOVERY_MAX_VENUES];
    size_t n_registered_venues;
};

// =============================================================================
// LIFECYCLE
// =============================================================================

recovery_manager_t* recovery_manager_create(const recovery_config_t* cfg) {
    auto* mgr = new recovery_manager();
    memset(mgr, 0, sizeof(*mgr));

    if (cfg) {
        mgr->cfg = *cfg;
    } else {
        mgr->cfg = recovery_config_default();
    }

    mgr->n_registered_venues = 0;

    fprintf(stderr, "[recovery] Created manager (dry_run=%s, auto_cancel=%s)\n",
            mgr->cfg.dry_run ? "true" : "false",
            mgr->cfg.auto_cancel_orphans ? "true" : "false");

    return mgr;
}

void recovery_manager_destroy(recovery_manager_t* mgr) {
    if (mgr) {
        delete mgr;
    }
}

void recovery_manager_register_venue(
    recovery_manager_t* mgr,
    int venue_id,
    const char* venue_name,
    fetch_open_orders_fn fetch_fn,
    cancel_order_fn cancel_fn,
    void* ctx
) {
    if (!mgr || venue_id < 0 || venue_id >= RECOVERY_MAX_VENUES) return;
    if (!fetch_fn) return;

    venue_adapter& v = mgr->venues[venue_id];
    v.venue_id = venue_id;
    strncpy(v.venue_name, venue_name ? venue_name : "unknown",
            sizeof(v.venue_name) - 1);
    v.venue_name[sizeof(v.venue_name) - 1] = '\0';
    v.fetch_fn = fetch_fn;
    v.cancel_fn = cancel_fn;
    v.ctx = ctx;
    v.registered = true;

    mgr->n_registered_venues++;

    fprintf(stderr, "[recovery] Registered venue %d: %s\n", venue_id, v.venue_name);
}

// =============================================================================
// ORDER MATCHING
// =============================================================================

static bool order_matches(const orphan_order_t* exchange_order,
                          const persistent_order_t* local_order) {
    // Match by client order ID first (most reliable)
    if (exchange_order->client_order_id[0] != '\0' &&
        local_order->client_order_id[0] != '\0') {
        if (strcmp(exchange_order->client_order_id, local_order->client_order_id) == 0) {
            return true;
        }
    }

    // Match by venue order ID
    if (exchange_order->order_id[0] != '\0' &&
        local_order->venue_order_id[0] != '\0') {
        if (strcmp(exchange_order->order_id, local_order->venue_order_id) == 0) {
            return true;
        }
    }

    return false;
}

static bool is_order_active(const persistent_order_t* order) {
    // Check if order is in an active state (not filled, cancelled, or rejected)
    // Status mirrors order_bus::EventType
    // Assume: 0=unknown, 1=pending, 2=acked, 3=partial, 4=filled, 5=cancelled, 6=rejected
    return order->status <= 3;  // pending, acked, or partial
}

// =============================================================================
// RECOVERY EXECUTION
// =============================================================================

int recovery_manager_run(
    recovery_manager_t* mgr,
    const recovered_state_t* recovered_state,
    recovery_result_t* result
) {
    if (!mgr || !result) return 0;

    memset(result, 0, sizeof(*result));
    result->start_ns = timer::mono_ns();

    // Copy recovery info
    if (recovered_state) {
        result->n_orders_recovered = recovered_state->n_orders;
        result->n_triangles_recovered = recovered_state->n_triangles;
        result->recovered_pnl = recovered_state->realized_pnl;
    }

    fprintf(stderr, "\n");
    fprintf(stderr, "╔════════════════════════════════════════════════════════════════╗\n");
    fprintf(stderr, "║                    RECOVERY MANAGER                            ║\n");
    fprintf(stderr, "╚════════════════════════════════════════════════════════════════╝\n");
    fprintf(stderr, "\n");

    if (recovered_state) {
        fprintf(stderr, "[recovery] Recovered state: %zu orders, %zu triangles, PnL=%.2f\n",
                recovered_state->n_orders, recovered_state->n_triangles,
                recovered_state->realized_pnl);
    } else {
        fprintf(stderr, "[recovery] No recovered state (clean start)\n");
    }

    // Process each registered venue
    size_t total_orphans = 0;

    for (int venue_id = 0; venue_id < RECOVERY_MAX_VENUES; venue_id++) {
        venue_adapter& v = mgr->venues[venue_id];
        if (!v.registered) continue;

        // Initialize venue result
        auto& vr = result->venue_results[result->n_venue_results];
        vr.venue_id = venue_id;
        strncpy(vr.venue_name, v.venue_name, sizeof(vr.venue_name) - 1);
        vr.connected = false;
        vr.open_orders_found = 0;
        vr.orders_matched = 0;
        vr.orphans_found = 0;
        vr.error[0] = '\0';

        fprintf(stderr, "[recovery] Checking venue %d (%s)...\n", venue_id, v.venue_name);

        // Fetch open orders from exchange
        orphan_order_t exchange_orders[256];
        const void* venue_config = nullptr;
        if ((size_t)venue_id < mgr->cfg.n_venues) {
            venue_config = mgr->cfg.venue_configs[venue_id];
        }

        int n_orders = v.fetch_fn(venue_id, venue_config, exchange_orders, 256, v.ctx);

        if (n_orders < 0) {
            vr.connected = false;
            snprintf(vr.error, sizeof(vr.error), "Failed to fetch orders");
            fprintf(stderr, "[recovery]   ERROR: Failed to fetch orders from %s\n", v.venue_name);
            result->n_venue_results++;
            continue;
        }

        vr.connected = true;
        vr.open_orders_found = (size_t)n_orders;
        fprintf(stderr, "[recovery]   Found %d open orders on %s\n", n_orders, v.venue_name);

        // Match against recovered state
        for (int i = 0; i < n_orders; i++) {
            orphan_order_t& exch_order = exchange_orders[i];
            bool matched = false;

            // Search recovered orders
            if (recovered_state) {
                for (size_t j = 0; j < recovered_state->n_orders; j++) {
                    const persistent_order_t& local = recovered_state->orders[j];
                    if (local.venue_id != (uint8_t)venue_id) continue;
                    if (!is_order_active(&local)) continue;

                    if (order_matches(&exch_order, &local)) {
                        matched = true;
                        vr.orders_matched++;
                        break;
                    }
                }
            }

            // If not matched, it's an orphan
            if (!matched) {
                // Apply filters
                if (mgr->cfg.max_orphan_age_ns > 0) {
                    uint64_t now = timer::mono_ns();
                    if (now - exch_order.created_ns > mgr->cfg.max_orphan_age_ns) {
                        continue;  // Too old, skip
                    }
                }

                // Add to orphan list
                if (total_orphans < RECOVERY_MAX_ORPHAN_ORDERS) {
                    exch_order.venue_id = venue_id;
                    strncpy(exch_order.venue_name, v.venue_name,
                            sizeof(exch_order.venue_name) - 1);
                    exch_order.detected_ns = timer::mono_ns();
                    result->orphan_orders[total_orphans++] = exch_order;
                    vr.orphans_found++;
                }
            }
        }

        result->n_venue_results++;
    }

    result->n_orphan_orders = total_orphans;

    // Handle orphans
    if (total_orphans > 0) {
        fprintf(stderr, "\n");
        fprintf(stderr, "╔════════════════════════════════════════════════════════════════╗\n");
        fprintf(stderr, "║  ⚠️  ORPHAN ORDERS DETECTED - MANUAL ACTION REQUIRED          ║\n");
        fprintf(stderr, "╚════════════════════════════════════════════════════════════════╝\n");
        fprintf(stderr, "\n");

        for (size_t i = 0; i < total_orphans; i++) {
            const orphan_order_t& o = result->orphan_orders[i];
            fprintf(stderr, "  [%zu] %s: %s %s %.8f @ %.8f (ID: %s)\n",
                    i + 1,
                    o.venue_name,
                    o.side > 0 ? "BUY" : "SELL",
                    o.symbol,
                    o.qty - o.filled_qty,
                    o.price,
                    o.order_id);
        }
        fprintf(stderr, "\n");

        // Auto-cancel if configured
        if (mgr->cfg.auto_cancel_orphans && !mgr->cfg.dry_run) {
            fprintf(stderr, "[recovery] Auto-canceling %zu orphan orders...\n", total_orphans);

            for (size_t i = 0; i < total_orphans; i++) {
                const orphan_order_t& o = result->orphan_orders[i];
                venue_adapter& v = mgr->venues[o.venue_id];

                if (v.cancel_fn) {
                    const void* venue_config = nullptr;
                    if ((size_t)o.venue_id < mgr->cfg.n_venues) {
                        venue_config = mgr->cfg.venue_configs[o.venue_id];
                    }

                    if (v.cancel_fn(o.venue_id, venue_config, &o, v.ctx)) {
                        result->orphans_canceled++;
                        fprintf(stderr, "  ✓ Canceled order %s on %s\n",
                                o.order_id, o.venue_name);
                    } else {
                        fprintf(stderr, "  ✗ Failed to cancel order %s on %s\n",
                                o.order_id, o.venue_name);
                    }
                }
            }
        } else if (mgr->cfg.auto_cancel_orphans && mgr->cfg.dry_run) {
            fprintf(stderr, "[recovery] DRY RUN: Would cancel %zu orphan orders\n", total_orphans);
        } else {
            fprintf(stderr, "[recovery] Manual intervention required for %zu orphan orders\n",
                    total_orphans);
            fprintf(stderr, "[recovery] Use exchange UI or set auto_cancel_orphans=true\n");
        }
    } else {
        fprintf(stderr, "[recovery] No orphan orders detected\n");
    }

    // Handle incomplete triangles
    if (recovered_state && recovered_state->n_triangles > 0) {
        fprintf(stderr, "\n[recovery] Found %zu incomplete triangles in state\n",
                recovered_state->n_triangles);

        if (mgr->cfg.auto_resume_triangles && !mgr->cfg.dry_run) {
            fprintf(stderr, "[recovery] Auto-resume not implemented - manual review required\n");
            // TODO: Implement triangle resume logic
        } else {
            fprintf(stderr, "[recovery] Manual review required for incomplete triangles\n");
        }
    }

    result->end_ns = timer::mono_ns();
    result->success = true;

    fprintf(stderr, "\n");
    fprintf(stderr, "╔════════════════════════════════════════════════════════════════╗\n");
    fprintf(stderr, "║                    RECOVERY COMPLETE                           ║\n");
    fprintf(stderr, "╠════════════════════════════════════════════════════════════════╣\n");
    fprintf(stderr, "║  Duration: %.2f ms                                             \n",
            (result->end_ns - result->start_ns) / 1000000.0);
    fprintf(stderr, "║  Orders recovered: %zu                                          \n",
            result->n_orders_recovered);
    fprintf(stderr, "║  Triangles recovered: %zu                                       \n",
            result->n_triangles_recovered);
    fprintf(stderr, "║  Orphan orders: %zu                                             \n",
            result->n_orphan_orders);
    fprintf(stderr, "╚════════════════════════════════════════════════════════════════╝\n");
    fprintf(stderr, "\n");

    return 1;
}

// =============================================================================
// REPORTING
// =============================================================================

void recovery_result_print(const recovery_result_t* result) {
    if (!result) return;

    fprintf(stderr, "\n=== RECOVERY RESULT ===\n");
    fprintf(stderr, "Success: %s\n", result->success ? "yes" : "no");

    if (!result->success && result->error_msg[0] != '\0') {
        fprintf(stderr, "Error: %s\n", result->error_msg);
    }

    fprintf(stderr, "Duration: %.2f ms\n",
            (result->end_ns - result->start_ns) / 1000000.0);
    fprintf(stderr, "Recovered: %zu orders, %zu triangles, PnL=%.2f\n",
            result->n_orders_recovered, result->n_triangles_recovered,
            result->recovered_pnl);

    fprintf(stderr, "\n--- Venue Results ---\n");
    for (size_t i = 0; i < result->n_venue_results; i++) {
        const auto& vr = result->venue_results[i];
        fprintf(stderr, "%s (venue %d): %s\n",
                vr.venue_name, vr.venue_id,
                vr.connected ? "connected" : "disconnected");
        fprintf(stderr, "  Open orders: %zu\n", vr.open_orders_found);
        fprintf(stderr, "  Matched: %zu\n", vr.orders_matched);
        fprintf(stderr, "  Orphans: %zu\n", vr.orphans_found);
        if (vr.error[0] != '\0') {
            fprintf(stderr, "  Error: %s\n", vr.error);
        }
    }

    if (result->n_orphan_orders > 0) {
        fprintf(stderr, "\n--- Orphan Orders (%zu) ---\n", result->n_orphan_orders);
        for (size_t i = 0; i < result->n_orphan_orders; i++) {
            const auto& o = result->orphan_orders[i];
            fprintf(stderr, "[%zu] %s %s %.8f %s @ %.8f (ID: %s)\n",
                    i + 1, o.venue_name,
                    o.side > 0 ? "BUY" : "SELL",
                    o.qty, o.symbol, o.price, o.order_id);
        }
    }

    if (result->orphans_canceled > 0) {
        fprintf(stderr, "\nOrphans canceled: %zu\n", result->orphans_canceled);
    }
    if (result->triangles_resumed > 0) {
        fprintf(stderr, "Triangles resumed: %zu\n", result->triangles_resumed);
    }
}

size_t recovery_result_to_json(
    const recovery_result_t* result,
    char* out,
    size_t capacity
) {
    if (!result || !out || capacity == 0) return 0;

    size_t pos = 0;

    #define APPEND(...) do { \
        int n = snprintf(out + pos, capacity - pos, __VA_ARGS__); \
        if (n > 0 && (size_t)n < capacity - pos) pos += n; \
    } while(0)

    APPEND("{\"success\":%s,", result->success ? "true" : "false");
    APPEND("\"duration_ms\":%.2f,", (result->end_ns - result->start_ns) / 1000000.0);
    APPEND("\"orders_recovered\":%zu,", result->n_orders_recovered);
    APPEND("\"triangles_recovered\":%zu,", result->n_triangles_recovered);
    APPEND("\"recovered_pnl\":%.2f,", result->recovered_pnl);
    APPEND("\"n_orphan_orders\":%zu,", result->n_orphan_orders);
    APPEND("\"orphans_canceled\":%zu,", result->orphans_canceled);
    APPEND("\"triangles_resumed\":%zu,", result->triangles_resumed);

    // Venue results
    APPEND("\"venues\":[");
    for (size_t i = 0; i < result->n_venue_results; i++) {
        if (i > 0) APPEND(",");
        const auto& vr = result->venue_results[i];
        APPEND("{\"id\":%d,\"name\":\"%s\",\"connected\":%s,",
               vr.venue_id, vr.venue_name, vr.connected ? "true" : "false");
        APPEND("\"open_orders\":%zu,\"matched\":%zu,\"orphans\":%zu}",
               vr.open_orders_found, vr.orders_matched, vr.orphans_found);
    }
    APPEND("],");

    // Orphan orders
    APPEND("\"orphan_orders\":[");
    for (size_t i = 0; i < result->n_orphan_orders; i++) {
        if (i > 0) APPEND(",");
        const auto& o = result->orphan_orders[i];
        APPEND("{\"venue\":\"%s\",\"order_id\":\"%s\",",
               o.venue_name, o.order_id);
        APPEND("\"symbol\":\"%s\",\"side\":\"%s\",",
               o.symbol, o.side > 0 ? "buy" : "sell");
        APPEND("\"qty\":%.8f,\"filled\":%.8f,\"price\":%.8f}",
               o.qty, o.filled_qty, o.price);
    }
    APPEND("]}");

    #undef APPEND
    return pos;
}
