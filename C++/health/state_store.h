#pragma once
/**
 * state_store.h - Write-Ahead Log (WAL) Persistence for Crash Recovery
 *
 * Purpose: Persist active orders and triangle execution state to survive crashes.
 * Uses a lock-free SPSC queue on the hot path with background disk writes.
 *
 * Architecture:
 *   Hot Path (IO Thread)     Background Thread      Disk
 *        |                        |                  |
 *        |--[SPSC Ring]---------->|--[WAL Write]--->|
 *        |   (~5ns push)          |                  |
 *
 * Recovery Flow:
 *   1. Load latest checkpoint
 *   2. Replay WAL entries after checkpoint sequence
 *   3. Return recovered state (orders, triangles, P&L)
 *
 * Thread Safety:
 *   - state_store_log_*() functions are lock-free, safe from any thread
 *   - Recovery functions must be called before starting IO thread
 */

#include "utils/ringbuffer.h"
#include "utils/timer.h"

#include <stdint.h>
#include <stddef.h>

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// WAL ENTRY TYPES
// =============================================================================

typedef enum wal_entry_type {
    WAL_ENTRY_NONE = 0,

    // Order lifecycle (100-199)
    WAL_ENTRY_ORDER_PLACED     = 100,
    WAL_ENTRY_ORDER_ACKED      = 101,
    WAL_ENTRY_ORDER_FILLED     = 102,
    WAL_ENTRY_ORDER_PARTIAL    = 103,
    WAL_ENTRY_ORDER_CANCELED   = 104,
    WAL_ENTRY_ORDER_REJECTED   = 105,
    WAL_ENTRY_ORDER_TIMEOUT    = 106,

    // Triangle lifecycle (200-299)
    WAL_ENTRY_TRIANGLE_STARTED  = 200,
    WAL_ENTRY_TRIANGLE_L1_DONE  = 201,
    WAL_ENTRY_TRIANGLE_L2_DONE  = 202,
    WAL_ENTRY_TRIANGLE_L3_DONE  = 203,
    WAL_ENTRY_TRIANGLE_COMPLETE = 204,
    WAL_ENTRY_TRIANGLE_FAILED   = 205,
    WAL_ENTRY_TRIANGLE_UNWOUND  = 206,

    // System events (300-399)
    WAL_ENTRY_STARTUP           = 300,
    WAL_ENTRY_SHUTDOWN          = 301,
    WAL_ENTRY_CHECKPOINT        = 302,

} wal_entry_type_t;

// =============================================================================
// PERSISTENT DATA STRUCTURES
// =============================================================================

// Maximum string lengths (fixed for cache-line alignment)
#define STATE_STORE_MAX_SYMBOL_LEN      24
#define STATE_STORE_MAX_ORDER_ID_LEN    48
#define STATE_STORE_MAX_CLIENT_ID_LEN   40

// Order state for persistence
typedef struct persistent_order {
    char client_order_id[STATE_STORE_MAX_CLIENT_ID_LEN];
    char venue_order_id[STATE_STORE_MAX_ORDER_ID_LEN];
    char symbol[STATE_STORE_MAX_SYMBOL_LEN];
    uint8_t venue_id;
    int8_t side;                 // 1=buy, -1=sell
    uint8_t status;              // Mirrors order_bus::EventType
    uint8_t _pad;
    double qty;
    double filled_qty;
    double avg_price;
    double commission;
    uint64_t submit_ns;
    uint64_t last_update_ns;
} persistent_order_t;

// Triangle execution state for persistence
typedef struct persistent_triangle {
    uint32_t triangle_id;
    uint8_t state;               // Mirrors tri_state_t
    uint8_t current_leg;         // 0, 1, or 2
    uint16_t route_id;
    double start_amount;
    double current_amount;
    persistent_order_t legs[3];
    uint64_t start_ns;
    uint64_t last_update_ns;
} persistent_triangle_t;

// =============================================================================
// WAL ENTRY (64 bytes, cache-line aligned)
// =============================================================================

// WAL entry data payload (40 bytes max)
typedef union wal_entry_data {
    // For order events
    struct {
        char client_order_id[STATE_STORE_MAX_CLIENT_ID_LEN];
    } order_ref;

    // For triangle events
    struct {
        uint32_t triangle_id;
        uint8_t leg_idx;
        uint8_t new_state;
        uint16_t _pad;
        double filled_qty;
        double filled_price;
        double commission;
    } triangle_leg;

    // For checkpoint reference
    struct {
        uint64_t checkpoint_sequence;
        uint32_t n_orders;
        uint32_t n_triangles;
        double realized_pnl;
    } checkpoint;

    // Raw bytes
    char raw[40];
} wal_entry_data_t;

// Fixed-size WAL entry (64 bytes = 1 cache line on x86)
typedef struct alignas(64) wal_entry {
    uint64_t sequence;           // Monotonic sequence number
    uint64_t timestamp_ns;       // Nanosecond timestamp
    wal_entry_type_t type;       // Entry type (4 bytes)
    uint8_t venue_id;            // Venue ID (0-255)
    uint8_t flags;               // Entry-specific flags
    uint16_t _reserved;          // Padding
    wal_entry_data_t data;       // Type-specific payload (40 bytes)
} wal_entry_t;

// Verify size (critical for mmap efficiency)
#ifdef __cplusplus
static_assert(sizeof(wal_entry_t) == 64, "WAL entry must be 64 bytes");
#endif

// =============================================================================
// CONFIGURATION
// =============================================================================

typedef struct state_store_config {
    const char* wal_dir;              // Directory for WAL files (default: "./data/wal")
    const char* checkpoint_dir;       // Directory for checkpoints (default: "./data/checkpoints")
    uint64_t checkpoint_interval_ns;  // How often to checkpoint (default: 60s)
    size_t max_wal_entries;           // Max entries before rotation (default: 1M)
    size_t ring_capacity;             // SPSC ring capacity (default: 4096, must be power of 2)
    int sync_on_write;                // fsync after each write (default: 0 for speed)
    int create_dirs;                  // Create directories if missing (default: 1)
} state_store_config_t;

// Default configuration
static inline state_store_config_t state_store_config_default(void) {
#ifdef __cplusplus
    state_store_config_t cfg = {};
#else
    state_store_config_t cfg = {0};
#endif
    cfg.wal_dir = "./data/wal";
    cfg.checkpoint_dir = "./data/checkpoints";
    cfg.checkpoint_interval_ns = 60000000000ULL;  // 60 seconds
    cfg.max_wal_entries = 1000000;                // 1M entries (~64MB per WAL file)
    cfg.ring_capacity = 4096;                     // Power of 2
    cfg.sync_on_write = 0;                        // No fsync by default (faster)
    cfg.create_dirs = 1;                          // Create dirs if missing
    return cfg;
}

// =============================================================================
// RECOVERED STATE
// =============================================================================

typedef struct recovered_state {
    // Active orders at time of crash/shutdown
    persistent_order_t* orders;
    size_t n_orders;
    size_t orders_capacity;

    // Active triangles at time of crash/shutdown
    persistent_triangle_t* triangles;
    size_t n_triangles;
    size_t triangles_capacity;

    // Cumulative P&L
    double realized_pnl;

    // Recovery metadata
    uint64_t last_sequence;           // Last WAL sequence processed
    uint64_t checkpoint_sequence;     // Checkpoint we recovered from
    uint64_t recovery_time_ns;        // Time taken to recover
    int recovery_success;             // 1 if successful, 0 if errors

    // Error info (if recovery_success == 0)
    char error_msg[256];
} recovered_state_t;

// =============================================================================
// STATE STORE HANDLE
// =============================================================================

typedef struct state_store state_store_t;

// =============================================================================
// LIFECYCLE API
// =============================================================================

/**
 * Create a new state store.
 * @param cfg Configuration (NULL for defaults)
 * @return Handle or NULL on error
 */
state_store_t* state_store_create(const state_store_config_t* cfg);

/**
 * Start the background writer thread.
 * Call after create, before logging events.
 */
int state_store_start(state_store_t* store);

/**
 * Stop the background writer thread.
 * Flushes pending entries before stopping.
 */
void state_store_stop(state_store_t* store);

/**
 * Destroy the state store and free resources.
 */
void state_store_destroy(state_store_t* store);

// =============================================================================
// HOT PATH API (Lock-Free)
// =============================================================================

/**
 * Log an order event. Lock-free, ~5ns.
 * @param store State store handle
 * @param order Order state to log
 * @param type Event type (WAL_ENTRY_ORDER_*)
 * @return 1 on success, 0 if ring full (event dropped)
 */
int state_store_log_order(state_store_t* store,
                          const persistent_order_t* order,
                          wal_entry_type_t type);

/**
 * Log a triangle event. Lock-free, ~5ns.
 * @param store State store handle
 * @param tri Triangle state to log
 * @param type Event type (WAL_ENTRY_TRIANGLE_*)
 * @return 1 on success, 0 if ring full (event dropped)
 */
int state_store_log_triangle(state_store_t* store,
                             const persistent_triangle_t* tri,
                             wal_entry_type_t type);

/**
 * Log a triangle leg completion. Lock-free, ~5ns.
 * Convenience function for the common case.
 */
int state_store_log_leg_done(state_store_t* store,
                             uint32_t triangle_id,
                             uint8_t leg_idx,
                             uint8_t new_state,
                             double filled_qty,
                             double filled_price,
                             double commission);

// =============================================================================
// RECOVERY API (Call Before Start)
// =============================================================================

/**
 * Recover state from WAL and checkpoints.
 * Must be called before state_store_start().
 *
 * @param store State store handle
 * @param out Output structure for recovered state
 * @return 1 on success, 0 on error (check out->error_msg)
 */
int state_store_recover(state_store_t* store, recovered_state_t* out);

/**
 * Free memory allocated in recovered_state_t.
 */
void state_store_free_recovered(recovered_state_t* state);

// =============================================================================
// CONTROL API
// =============================================================================

/**
 * Force a checkpoint now (blocking).
 * Normally checkpoints happen automatically based on checkpoint_interval_ns.
 */
void state_store_checkpoint(state_store_t* store);

/**
 * Flush all pending WAL entries to disk (blocking).
 * Call before graceful shutdown.
 */
void state_store_flush(state_store_t* store);

/**
 * Get statistics.
 */
typedef struct state_store_stats {
    uint64_t entries_logged;      // Total entries pushed to ring
    uint64_t entries_written;     // Total entries written to disk
    uint64_t entries_dropped;     // Entries dropped (ring full)
    uint64_t checkpoints_written; // Number of checkpoints
    uint64_t last_checkpoint_ns;  // Timestamp of last checkpoint
    uint64_t last_write_ns;       // Timestamp of last WAL write
    size_t ring_pending;          // Entries currently in ring
    size_t wal_file_size;         // Current WAL file size
} state_store_stats_t;

void state_store_get_stats(state_store_t* store, state_store_stats_t* out);

// =============================================================================
// HELPER FUNCTIONS
// =============================================================================

/**
 * Get human-readable name for WAL entry type.
 */
const char* wal_entry_type_name(wal_entry_type_t type);

/**
 * Check if entry type is an order event.
 */
static inline int wal_entry_is_order(wal_entry_type_t type) {
    return type >= 100 && type < 200;
}

/**
 * Check if entry type is a triangle event.
 */
static inline int wal_entry_is_triangle(wal_entry_type_t type) {
    return type >= 200 && type < 300;
}

#ifdef __cplusplus
}
#endif

// =============================================================================
// C++ CONVENIENCE (Optional)
// =============================================================================

#ifdef __cplusplus
#include <string>
#include <vector>

namespace health {

// RAII wrapper for state_store_t
class StateStore {
public:
    explicit StateStore(const state_store_config_t* cfg = nullptr)
        : store_(state_store_create(cfg)) {}

    ~StateStore() {
        if (store_) {
            state_store_stop(store_);
            state_store_destroy(store_);
        }
    }

    // Non-copyable
    StateStore(const StateStore&) = delete;
    StateStore& operator=(const StateStore&) = delete;

    // Movable
    StateStore(StateStore&& other) noexcept : store_(other.store_) {
        other.store_ = nullptr;
    }
    StateStore& operator=(StateStore&& other) noexcept {
        if (this != &other) {
            if (store_) {
                state_store_stop(store_);
                state_store_destroy(store_);
            }
            store_ = other.store_;
            other.store_ = nullptr;
        }
        return *this;
    }

    bool start() { return state_store_start(store_) != 0; }
    void stop() { state_store_stop(store_); }

    bool log_order(const persistent_order_t& order, wal_entry_type_t type) {
        return state_store_log_order(store_, &order, type) != 0;
    }

    bool log_triangle(const persistent_triangle_t& tri, wal_entry_type_t type) {
        return state_store_log_triangle(store_, &tri, type) != 0;
    }

    bool recover(recovered_state_t& out) {
        return state_store_recover(store_, &out) != 0;
    }

    void checkpoint() { state_store_checkpoint(store_); }
    void flush() { state_store_flush(store_); }

    state_store_stats_t stats() const {
        state_store_stats_t s;
        state_store_get_stats(store_, &s);
        return s;
    }

    state_store_t* handle() { return store_; }
    const state_store_t* handle() const { return store_; }
    explicit operator bool() const { return store_ != nullptr; }

private:
    state_store_t* store_;
};

} // namespace health
#endif // __cplusplus
