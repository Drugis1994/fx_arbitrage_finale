#pragma once
/**
 * recovery_manager.h - Startup Reconciliation and Orphan Order Detection
 *
 * Purpose: On startup, reconcile local persisted state with actual exchange state.
 * Detect orphan orders (orders on exchange not in local state) and report them
 * for manual intervention.
 *
 * Recovery Flow:
 *   1. Load checkpoint + replay WAL (via state_store_recover)
 *   2. For each venue: fetch open orders via REST API
 *   3. Match exchange orders against recovered local state
 *   4. Identify orphans (on exchange but not in state)
 *   5. Report orphans to console (user handles manually)
 *   6. Optionally resume incomplete triangles
 *
 * Usage:
 *   // After state store recovery, before main loop
 *   recovery_manager_t* recovery = recovery_manager_create(&cfg);
 *   recovery_result_t result = recovery_manager_run(recovery, &recovered_state);
 *
 *   if (result.n_orphan_orders > 0) {
 *       // Orphan orders printed to console - user decides what to do
 *   }
 *
 * Thread Safety:
 *   Recovery runs synchronously during startup, before trading begins.
 *   Not thread-safe - must be called from single thread.
 */

#include "state_store.h"
#include <stdint.h>
#include <stddef.h>

#ifdef __cplusplus
#include "core/config/params.h"
extern "C" {
#endif

// =============================================================================
// CONSTANTS
// NOTE: Must match params::health:: values (C API cannot use constexpr)
// =============================================================================

#define RECOVERY_MAX_ORPHAN_ORDERS params::health::MAX_ORPHAN_ORDERS
#define RECOVERY_MAX_VENUES params::health::RECOVERY_MAX_VENUES

// =============================================================================
// ORPHAN ORDER
// =============================================================================

typedef struct orphan_order {
    int venue_id;
    char venue_name[params::health::RECOVERY_VENUE_NAME_SIZE];
    char order_id[params::buffers::ORDER_ID_MAX_LENGTH];         // Exchange order ID
    char client_order_id[params::buffers::ORDER_ID_MAX_LENGTH];  // Client order ID if available
    char symbol[params::buffers::PAIR_STR_SIZE];
    int side;                  // 1=buy, -1=sell
    double qty;
    double filled_qty;
    double price;
    uint64_t created_ns;       // When order was placed (exchange time)
    uint64_t detected_ns;      // When we detected it
    char status[params::buffers::VENUE_ORDER_STATUS_SIZE];  // Exchange status string
} orphan_order_t;

// =============================================================================
// CONFIGURATION
// =============================================================================

typedef struct recovery_config {
    // Behavior
    bool dry_run;                     // Log only, don't take action (default: false)
    bool auto_cancel_orphans;         // Cancel orphans automatically (default: false)
    bool auto_resume_triangles;       // Resume incomplete triangles (default: false)

    // Filtering
    uint64_t max_orphan_age_ns;       // Only consider orphans newer than this (0=all)
    double min_orphan_value_usd;      // Only report orphans worth more than this (0=all)

    // Timeouts
    uint64_t rest_timeout_ms;         // REST API timeout for fetching orders (default: params::health::RECOVERY_REST_TIMEOUT_MS)

    // Venue credentials (pointers to venue config structures)
    // These should be set by the caller from their config
    const void* venue_configs[RECOVERY_MAX_VENUES];
    size_t n_venues;
} recovery_config_t;

static inline recovery_config_t recovery_config_default(void) {
    recovery_config_t cfg = {};
    cfg.dry_run = false;
    cfg.auto_cancel_orphans = false;   // Conservative default
    cfg.auto_resume_triangles = false; // Conservative default
    cfg.max_orphan_age_ns = params::health::RECOVERY_MAX_ORPHAN_AGE_DEFAULT_NS;
    cfg.min_orphan_value_usd = params::health::RECOVERY_MIN_ORPHAN_VALUE_DEFAULT_USD;
    cfg.rest_timeout_ms = params::health::RECOVERY_REST_TIMEOUT_MS;
    cfg.n_venues = 0;
    return cfg;
}

// =============================================================================
// RECOVERY RESULT
// =============================================================================

typedef struct recovery_result {
    // Success flag
    bool success;
    char error_msg[params::buffers::ERROR_BUFFER_SIZE];

    // Recovered state summary
    size_t n_orders_recovered;        // Orders recovered from WAL
    size_t n_triangles_recovered;     // Triangles recovered from WAL
    double recovered_pnl;             // P&L recovered from checkpoint

    // Orphan orders found
    orphan_order_t orphan_orders[RECOVERY_MAX_ORPHAN_ORDERS];
    size_t n_orphan_orders;

    // Per-venue results
    struct {
        int venue_id;
        char venue_name[params::health::RECOVERY_VENUE_NAME_SIZE];
        bool connected;
        size_t open_orders_found;     // Orders found on exchange
        size_t orders_matched;        // Matched to local state
        size_t orphans_found;         // Not in local state
        char error[params::health::RECOVERY_ERROR_SIZE];  // Venue-specific error if any
    } venue_results[RECOVERY_MAX_VENUES];
    size_t n_venue_results;

    // Actions taken
    size_t orphans_canceled;          // If auto_cancel_orphans
    size_t triangles_resumed;         // If auto_resume_triangles

    // Timing
    uint64_t start_ns;
    uint64_t end_ns;
} recovery_result_t;

// =============================================================================
// RECOVERY MANAGER HANDLE
// =============================================================================

typedef struct recovery_manager recovery_manager_t;

// =============================================================================
// LIFECYCLE API
// =============================================================================

/**
 * Create recovery manager.
 * @param cfg Configuration (NULL for defaults)
 * @return Handle or NULL on error
 */
recovery_manager_t* recovery_manager_create(const recovery_config_t* cfg);

/**
 * Destroy recovery manager.
 */
void recovery_manager_destroy(recovery_manager_t* mgr);

// =============================================================================
// RECOVERY API
// =============================================================================

/**
 * Run recovery process.
 * This should be called after state_store_recover() returns.
 *
 * @param mgr Recovery manager handle
 * @param recovered_state State recovered from WAL (from state_store_recover)
 * @param result Output result structure
 * @return 1 on success, 0 on error (check result.error_msg)
 */
int recovery_manager_run(
    recovery_manager_t* mgr,
    const recovered_state_t* recovered_state,
    recovery_result_t* result
);

// =============================================================================
// VENUE ADAPTER CALLBACKS
// =============================================================================

/**
 * Callback to fetch open orders from a venue.
 * Recovery manager calls this for each configured venue.
 *
 * @param venue_id Venue ID (0-15)
 * @param venue_config Venue-specific configuration (from recovery_config)
 * @param orders Output array for orders
 * @param max_orders Maximum orders to return
 * @param ctx User context
 * @return Number of orders found, or -1 on error
 */
typedef int (*fetch_open_orders_fn)(
    int venue_id,
    const void* venue_config,
    orphan_order_t* orders,
    size_t max_orders,
    void* ctx
);

/**
 * Callback to cancel an order.
 * Only called if auto_cancel_orphans is true.
 *
 * @param venue_id Venue ID
 * @param venue_config Venue configuration
 * @param order Order to cancel
 * @param ctx User context
 * @return 1 on success, 0 on failure
 */
typedef int (*cancel_order_fn)(
    int venue_id,
    const void* venue_config,
    const orphan_order_t* order,
    void* ctx
);

/**
 * Register venue callbacks.
 * Must be called before recovery_manager_run().
 *
 * @param mgr Recovery manager handle
 * @param venue_id Venue ID (0-15)
 * @param venue_name Human-readable venue name
 * @param fetch_fn Callback to fetch open orders
 * @param cancel_fn Callback to cancel orders (optional, required if auto_cancel)
 * @param ctx User context passed to callbacks
 */
void recovery_manager_register_venue(
    recovery_manager_t* mgr,
    int venue_id,
    const char* venue_name,
    fetch_open_orders_fn fetch_fn,
    cancel_order_fn cancel_fn,
    void* ctx
);

// =============================================================================
// REPORTING
// =============================================================================

/**
 * Print recovery result to stderr.
 * Shows summary, orphan orders, and any errors.
 */
void recovery_result_print(const recovery_result_t* result);

/**
 * Format recovery result as JSON.
 * @param result Result to format
 * @param out Output buffer
 * @param capacity Buffer capacity
 * @return Number of bytes written
 */
size_t recovery_result_to_json(
    const recovery_result_t* result,
    char* out,
    size_t capacity
);

#ifdef __cplusplus
}
#endif

// =============================================================================
// C++ CONVENIENCE
// =============================================================================

#ifdef __cplusplus
#include <functional>
#include <string>
#include <vector>

namespace health {

class RecoveryManager {
public:
    using FetchOrdersFn = std::function<int(int, const void*, orphan_order_t*, size_t)>;
    using CancelOrderFn = std::function<int(int, const void*, const orphan_order_t*)>;

    explicit RecoveryManager(const recovery_config_t* cfg = nullptr)
        : mgr_(recovery_manager_create(cfg)) {}

    ~RecoveryManager() {
        if (mgr_) recovery_manager_destroy(mgr_);
    }

    // Non-copyable
    RecoveryManager(const RecoveryManager&) = delete;
    RecoveryManager& operator=(const RecoveryManager&) = delete;

    // Movable
    RecoveryManager(RecoveryManager&& other) noexcept : mgr_(other.mgr_) {
        other.mgr_ = nullptr;
    }
    RecoveryManager& operator=(RecoveryManager&& other) noexcept {
        if (this != &other) {
            if (mgr_) recovery_manager_destroy(mgr_);
            mgr_ = other.mgr_;
            other.mgr_ = nullptr;
        }
        return *this;
    }

    void register_venue(int venue_id, const char* name,
                        fetch_open_orders_fn fetch_fn,
                        cancel_order_fn cancel_fn = nullptr,
                        void* ctx = nullptr) {
        recovery_manager_register_venue(mgr_, venue_id, name, fetch_fn, cancel_fn, ctx);
    }

    bool run(const recovered_state_t* recovered, recovery_result_t& result) {
        return recovery_manager_run(mgr_, recovered, &result) != 0;
    }

    recovery_manager_t* handle() { return mgr_; }
    const recovery_manager_t* handle() const { return mgr_; }
    explicit operator bool() const { return mgr_ != nullptr; }

private:
    recovery_manager_t* mgr_;
};

} // namespace health
#endif
