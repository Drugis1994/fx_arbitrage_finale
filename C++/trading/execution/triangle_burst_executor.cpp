/**
 * Triangle Burst Executor - Implementation
 *
 * Thread architecture:
 * - Burst Sender: Pops requests from queue, sends 3 IOC orders immediately
 * - Reconciler: Monitors order events, detects imbalances, triggers unwind
 *
 * Lock-free design:
 * - SPSC queues between threads
 * - Atomic bitset for active burst slots
 * - No mutex in hot path
 */

#include "triangle_burst_executor.h"
#include "burst_unwind_executor.h"
#include "core/utils/ringbuffer.h"
#include "infra/tsc_timer.h"
#include "adapters/order_event_bus/order_event_types.h"
#include "adapters/order_event_bus/order_state_store.h"

#include <thread>
#include <atomic>
#include <cstring>
#include <cmath>
#include <algorithm>

#ifdef __linux__
#include <pthread.h>
#include <sched.h>
#endif

#ifdef __APPLE__
#include <pthread.h>
#include <mach/thread_policy.h>
#include <mach/thread_act.h>
#endif

// =============================================================================
// Platform-specific thread utilities
// =============================================================================

namespace {

#ifdef __linux__
void pin_thread_to_core(int core) {
    if (core < 0) return;
    cpu_set_t cpuset;
    CPU_ZERO(&cpuset);
    CPU_SET(core, &cpuset);
    pthread_setaffinity_np(pthread_self(), sizeof(cpu_set_t), &cpuset);
}

void set_realtime_priority() {
    struct sched_param param;
    param.sched_priority = sched_get_priority_max(SCHED_FIFO);
    pthread_setschedparam(pthread_self(), SCHED_FIFO, &param);
}
#elif defined(__APPLE__)
void pin_thread_to_core(int core) {
    if (core < 0) return;
    // macOS doesn't support direct CPU pinning, but we can set affinity hints
    thread_affinity_policy_data_t policy = { core };
    thread_policy_set(pthread_mach_thread_np(pthread_self()),
                      THREAD_AFFINITY_POLICY,
                      (thread_policy_t)&policy, 1);
}

void set_realtime_priority() {
    // Set QoS to user-interactive for lowest latency
    pthread_set_qos_class_self_np(QOS_CLASS_USER_INTERACTIVE, 0);
}
#else
void pin_thread_to_core(int) {}
void set_realtime_priority() {}
#endif

// Spin-pause for busy-wait loops
inline void cpu_relax() {
#if defined(__x86_64__) || defined(_M_X64)
    _mm_pause();
#elif defined(__aarch64__)
    asm volatile("yield" ::: "memory");
#else
    std::this_thread::yield();
#endif
}

}  // namespace

// =============================================================================
// Global State
// =============================================================================

namespace {

// Configuration
static burst_config_t g_config;

// Lifecycle
static std::atomic<bool> g_initialized{false};
static std::atomic<bool> g_running{false};

// Threads
static std::thread g_sender_thread;
static std::thread g_reconciler_thread;

// Request queue: Engine → Sender (SPSC)
static spsc_ring<burst_request_t, BURST_REQUEST_QUEUE_SIZE> g_request_queue;

// Completed queue: Reconciler → Main thread (SPSC)
static spsc_ring<burst_state_t, BURST_COMPLETED_QUEUE_SIZE> g_completed_queue;

// Active burst tracking (fixed pool with atomic bitset)
static std::array<burst_state_t, BURST_MAX_ACTIVE> g_active_bursts;
static std::atomic<uint64_t> g_active_mask{0};  // Bit i = 1 means slot i is in use

// Burst ID generator
static std::atomic<uint64_t> g_next_burst_id{1};

// Statistics (lock-free updates)
// Split into cache-line-aligned groups to prevent false sharing
// Group by access pattern: sender-hot, reconciler-hot, read-mostly

// Sender thread hot stats (updated frequently by sender)
struct alignas(CACHE_LINE_SIZE) SenderStats {
    std::atomic<uint64_t> bursts_submitted{0};
    std::atomic<uint64_t> bursts_accepted{0};
    std::atomic<uint64_t> bursts_rejected{0};
    std::atomic<uint64_t> bursts_sent{0};
    std::atomic<uint64_t> orders_sent{0};
    std::atomic<uint64_t> request_queue_drops{0};
    std::atomic<uint64_t> request_queue_highwater{0};
};

// Reconciler thread hot stats (updated frequently by reconciler)
struct alignas(CACHE_LINE_SIZE) ReconcilerStats {
    std::atomic<uint64_t> bursts_succeeded{0};
    std::atomic<uint64_t> bursts_partial{0};
    std::atomic<uint64_t> bursts_unwound{0};
    std::atomic<uint64_t> bursts_failed{0};
    std::atomic<uint64_t> bursts_timeout{0};
    std::atomic<uint64_t> orders_filled{0};
    std::atomic<uint64_t> orders_partial{0};
    std::atomic<uint64_t> orders_rejected{0};
    std::atomic<uint64_t> orders_expired{0};
    std::atomic<uint64_t> completed_queue_drops{0};
};

// Unwind stats (less frequently updated)
struct alignas(CACHE_LINE_SIZE) UnwindStats {
    std::atomic<uint64_t> unwind_orders_sent{0};
    std::atomic<uint64_t> unwind_orders_filled{0};
    std::atomic<uint64_t> unwind_orders_failed{0};
};

// Latency accumulators (updated per burst, separate cache line)
struct alignas(CACHE_LINE_SIZE) LatencyStats {
    std::atomic<uint64_t> total_signal_to_send_ns{0};
    std::atomic<uint64_t> total_send_to_fill_ns{0};
    std::atomic<uint64_t> total_burst_ns{0};
    std::atomic<uint64_t> latency_sample_count{0};
    std::atomic<uint64_t> max_signal_to_send_ns{0};
    std::atomic<uint64_t> min_signal_to_send_ns{UINT64_MAX};
};

// P&L tracking (separate cache line)
struct alignas(CACHE_LINE_SIZE) PnLStats {
    std::atomic<int64_t> total_pnl_micros{0};
    std::atomic<int64_t> total_unwind_cost_micros{0};
    std::atomic<int64_t> total_commission_micros{0};
    std::atomic<int64_t> best_pnl_micros{INT64_MIN};
    std::atomic<int64_t> worst_pnl_micros{INT64_MAX};
};

// Fill quality (separate cache line)
struct alignas(CACHE_LINE_SIZE) FillStats {
    std::atomic<uint64_t> total_fill_ratio_x1000{0};
    std::atomic<int64_t> total_slippage_bps_x100{0};
    std::atomic<uint64_t> fill_sample_count{0};
};

static SenderStats g_sender_stats;
static ReconcilerStats g_reconciler_stats;
static UnwindStats g_unwind_stats;
static LatencyStats g_latency_stats;
static PnLStats g_pnl_stats;
static FillStats g_fill_stats;

// Callbacks
static burst_complete_cb g_complete_cb = nullptr;
static void* g_complete_cb_user = nullptr;
static burst_unwind_cb g_unwind_cb = nullptr;
static void* g_unwind_cb_user = nullptr;

// Venue order functions (set by adapter layer)
static burst_send_order_fn g_send_order_fn = nullptr;
static burst_send_exit_fn g_send_exit_fn = nullptr;

}  // namespace

// =============================================================================
// Active Burst Pool Management (lock-free)
// =============================================================================

namespace {

/**
 * Allocate a slot from the active burst pool.
 * Returns slot index (0-7), or -1 if pool is full.
 */
int allocate_burst_slot() {
    uint64_t mask = g_active_mask.load(std::memory_order_acquire);

    for (int attempts = 0; attempts < 16; ++attempts) {
        // Find first free slot (bit = 0)
        uint64_t free = ~mask & ((1ULL << BURST_MAX_ACTIVE) - 1);
        if (free == 0) return -1;  // All slots in use

        int slot = __builtin_ctzll(free);  // Count trailing zeros
        uint64_t new_mask = mask | (1ULL << slot);

        if (g_active_mask.compare_exchange_weak(mask, new_mask,
                                                 std::memory_order_acq_rel,
                                                 std::memory_order_acquire)) {
            // Successfully acquired slot
            g_active_bursts[slot] = burst_state_t{};  // Clear state
            return slot;
        }
        // CAS failed, mask was updated, retry
    }
    return -1;  // Too much contention
}

/**
 * Release a slot back to the pool.
 * Uses CAS loop to avoid race condition with concurrent allocate.
 */
void release_burst_slot(int slot) {
    if (slot < 0 || slot >= BURST_MAX_ACTIVE) return;

    uint64_t mask = g_active_mask.load(std::memory_order_acquire);
    uint64_t clear_bit = ~(1ULL << slot);

    while (!g_active_mask.compare_exchange_weak(
        mask, mask & clear_bit,
        std::memory_order_acq_rel,
        std::memory_order_acquire)) {
        // CAS failed, mask was updated by another thread, retry
    }
}

/**
 * Find active burst by burst_id.
 * Returns slot index, or -1 if not found.
 */
int find_burst_slot(uint64_t burst_id) {
    uint64_t mask = g_active_mask.load(std::memory_order_acquire);

    for (int i = 0; i < BURST_MAX_ACTIVE; ++i) {
        if ((mask & (1ULL << i)) && g_active_bursts[i].burst_id == burst_id) {
            return i;
        }
    }
    return -1;
}

/**
 * Find active burst by client_order_id (for reconciler).
 * Returns slot index and leg index, or -1 if not found.
 * Uses O(1) OrderIdKey comparison instead of strncmp.
 */
int find_burst_by_order_id(const char* client_order_id, int* out_leg_idx) {
    uint64_t mask = g_active_mask.load(std::memory_order_acquire);
    const order_bus::OrderIdKey needle(client_order_id);

    for (int i = 0; i < BURST_MAX_ACTIVE; ++i) {
        if (!(mask & (1ULL << i))) continue;

        for (int leg = 0; leg < 3; ++leg) {
            if (order_bus::OrderIdKey(g_active_bursts[i].legs[leg].client_order_id) == needle) {
                if (out_leg_idx) *out_leg_idx = leg;
                return i;
            }
        }

        // Check exit order too
        if (order_bus::OrderIdKey(g_active_bursts[i].exit_order_id) == needle) {
            if (out_leg_idx) *out_leg_idx = -1;  // Exit order
            return i;
        }
    }
    return -1;
}

}  // namespace

// =============================================================================
// Order ID Generation (Zero-allocation, no snprintf)
// =============================================================================

namespace {

static std::atomic<uint32_t> g_order_seq{0};

// Pre-computed hex lookup table for fast conversion
static constexpr char HEX_CHARS[16] = {
    '0', '1', '2', '3', '4', '5', '6', '7',
    '8', '9', 'A', 'B', 'C', 'D', 'E', 'F'
};

/**
 * Fast uint32 to hex conversion (no snprintf).
 * Writes exactly 8 hex characters.
 * ~10ns vs ~200ns for snprintf.
 */
[[gnu::always_inline]]
inline void uint32_to_hex(uint32_t val, char* out) {
    out[0] = HEX_CHARS[(val >> 28) & 0xF];
    out[1] = HEX_CHARS[(val >> 24) & 0xF];
    out[2] = HEX_CHARS[(val >> 20) & 0xF];
    out[3] = HEX_CHARS[(val >> 16) & 0xF];
    out[4] = HEX_CHARS[(val >> 12) & 0xF];
    out[5] = HEX_CHARS[(val >> 8) & 0xF];
    out[6] = HEX_CHARS[(val >> 4) & 0xF];
    out[7] = HEX_CHARS[val & 0xF];
}

/**
 * Generate unique client_order_id.
 * Format: "TB_BBBBBBBB_SSSSSSSS" (TB = Triangle Burst, B = burst_id hex, S = seq hex)
 * Total: 21 chars + null = 22 bytes (fits in 24)
 *
 * Performance: ~20ns (vs ~300ns with snprintf)
 */
[[gnu::always_inline]]
inline void generate_order_id(uint64_t burst_id, char* out) {
    uint32_t seq = g_order_seq.fetch_add(1, std::memory_order_relaxed);

    // "TB_" prefix
    out[0] = 'T';
    out[1] = 'B';
    out[2] = '_';

    // Burst ID (8 hex chars)
    uint32_to_hex(static_cast<uint32_t>(burst_id & 0xFFFFFFFF), out + 3);

    // Separator
    out[11] = '_';

    // Sequence (8 hex chars)
    uint32_to_hex(seq, out + 12);

    // Null terminator
    out[20] = '\0';
}

}  // namespace

// =============================================================================
// Burst Sender Thread
// =============================================================================

namespace {

void burst_sender_thread_fn() {
    // Thread setup
    pin_thread_to_core(g_config.sender_core);
    set_realtime_priority();

    // Warm up cache
    for (int i = 0; i < 1000; ++i) {
        volatile uint64_t ts = mono_ns_fast();
        (void)ts;
    }

    while (g_running.load(std::memory_order_acquire)) {
        burst_request_t req;

        if (g_request_queue.pop(req)) {
            // Allocate tracking slot
            int slot = allocate_burst_slot();
            if (slot < 0) {
                g_sender_stats.request_queue_drops.fetch_add(1, std::memory_order_relaxed);
                continue;
            }

            burst_state_t& state = g_active_bursts[slot];
            state.burst_id = req.burst_id;
            state.venue_id = req.venue_id;
            state.route_id = req.route_id;
            state.signal_ts_ns = req.signal_ts_ns;
            state.expected_edge_bps = req.expected_edge_bps;
            state.min_fill_ratio = req.min_fill_ratio;
            state.notional_usd = req.notional_usd;
            state.start_ccy_idx = req.start_ccy_idx;
            state.mid_ccy_idx = req.mid_ccy_idx;
            state.end_ccy_idx = req.end_ccy_idx;
            state.status = BURST_STATUS_PENDING;

            // Record send timestamp
            state.sent_ts_ns = mono_ns_fast();

            // BURST SEND: All 3 legs without waiting
            bool all_sent = true;
            for (int leg = 0; leg < 3; ++leg) {
                state.legs[leg].requested_qty = req.legs[leg].qty;

                // Generate order ID
                generate_order_id(req.burst_id, state.legs[leg].client_order_id);

                // Send IOC order
                if (g_send_order_fn) {
                    int rc = g_send_order_fn(
                        req.venue_id,
                        req.legs[leg].symbol,
                        req.legs[leg].side,
                        req.legs[leg].qty,
                        req.legs[leg].price,
                        state.legs[leg].client_order_id
                    );

                    if (rc == 1) {
                        g_sender_stats.orders_sent.fetch_add(1, std::memory_order_relaxed);
                    } else {
                        all_sent = false;
                        state.legs[leg].resolved = 1;
                        state.legs[leg].status = static_cast<uint8_t>(order_bus::OrderStatus::REJECTED);
                    }
                } else {
                    // No send function registered - mark as failed
                    all_sent = false;
                    state.legs[leg].resolved = 1;
                }
            }

            // Update stats
            g_sender_stats.bursts_sent.fetch_add(1, std::memory_order_relaxed);

            uint64_t signal_to_send = state.sent_ts_ns - state.signal_ts_ns;
            g_latency_stats.total_signal_to_send_ns.fetch_add(signal_to_send, std::memory_order_relaxed);
            g_latency_stats.latency_sample_count.fetch_add(1, std::memory_order_relaxed);

            // Update max/min
            uint64_t prev_max = g_latency_stats.max_signal_to_send_ns.load(std::memory_order_relaxed);
            while (signal_to_send > prev_max &&
                   !g_latency_stats.max_signal_to_send_ns.compare_exchange_weak(prev_max, signal_to_send));

            uint64_t prev_min = g_latency_stats.min_signal_to_send_ns.load(std::memory_order_relaxed);
            while (signal_to_send < prev_min &&
                   !g_latency_stats.min_signal_to_send_ns.compare_exchange_weak(prev_min, signal_to_send));

            if (!all_sent) {
                // At least one order failed to send - mark burst as failed
                state.status = BURST_STATUS_FAILED;
                state.complete_ts_ns = mono_ns_fast();
                g_reconciler_stats.bursts_failed.fetch_add(1, std::memory_order_relaxed);

                // Move to completed queue
                if (!g_completed_queue.push(state)) {
                    g_reconciler_stats.completed_queue_drops.fetch_add(1, std::memory_order_relaxed);
                }
                release_burst_slot(slot);
            }
        } else {
            // No request - brief pause to avoid burning CPU
            cpu_relax();
        }
    }
}

}  // namespace

// =============================================================================
// Reconciler Thread
// =============================================================================

namespace {

/**
 * Check if all legs are resolved (terminal state reached).
 */
bool all_legs_resolved(const burst_state_t& state) {
    return state.legs[0].resolved &&
           state.legs[1].resolved &&
           state.legs[2].resolved;
}

/**
 * Calculate fill ratios and determine burst outcome.
 */
void evaluate_burst(int slot) {
    burst_state_t& state = g_active_bursts[slot];

    double fill_ratios[3];
    double total_fill_ratio = 0;

    for (int i = 0; i < 3; ++i) {
        if (state.legs[i].requested_qty > 0) {
            fill_ratios[i] = state.legs[i].filled_qty / state.legs[i].requested_qty;
        } else {
            fill_ratios[i] = 0;
        }
        total_fill_ratio += fill_ratios[i];
    }

    // Use explicit comparisons instead of std::min/max with initializer_list
    // (avoids heap allocation and function call overhead)
    double min_fill = fill_ratios[0];
    if (fill_ratios[1] < min_fill) min_fill = fill_ratios[1];
    if (fill_ratios[2] < min_fill) min_fill = fill_ratios[2];

    double max_fill = fill_ratios[0];
    if (fill_ratios[1] > max_fill) max_fill = fill_ratios[1];
    if (fill_ratios[2] > max_fill) max_fill = fill_ratios[2];
    double imbalance = max_fill - min_fill;

    // Update fill quality stats
    uint64_t avg_fill_x1000 = static_cast<uint64_t>((total_fill_ratio / 3.0) * 1000);
    g_fill_stats.total_fill_ratio_x1000.fetch_add(avg_fill_x1000, std::memory_order_relaxed);
    g_fill_stats.fill_sample_count.fetch_add(1, std::memory_order_relaxed);

    // Determine outcome
    if (min_fill >= 0.95 && imbalance < 0.1) {
        // SUCCESS: All legs filled proportionally
        state.status = BURST_STATUS_SUCCESS;
        g_reconciler_stats.bursts_succeeded.fetch_add(1, std::memory_order_relaxed);

        // Calculate realized P&L
        // For triangular arb: profit = (product of fill ratios) * expected_edge
        // Simplified: if all filled at expected prices, P&L = notional * edge_bps / 10000
        double effective_edge = state.expected_edge_bps * min_fill;
        state.realized_pnl_usd = state.notional_usd * effective_edge / 10000.0;

        // Track commission
        double total_commission = 0;
        for (int i = 0; i < 3; ++i) {
            total_commission += state.legs[i].commission;
        }
        state.realized_pnl_usd -= total_commission;

        // Update P&L stats
        int64_t pnl_micros = static_cast<int64_t>(state.realized_pnl_usd * 1000000);
        g_pnl_stats.total_pnl_micros.fetch_add(pnl_micros, std::memory_order_relaxed);
        g_pnl_stats.total_commission_micros.fetch_add(
            static_cast<int64_t>(total_commission * 1000000), std::memory_order_relaxed);

        // Best/worst tracking
        int64_t prev_best = g_pnl_stats.best_pnl_micros.load(std::memory_order_relaxed);
        while (pnl_micros > prev_best &&
               !g_pnl_stats.best_pnl_micros.compare_exchange_weak(prev_best, pnl_micros));

        int64_t prev_worst = g_pnl_stats.worst_pnl_micros.load(std::memory_order_relaxed);
        while (pnl_micros < prev_worst &&
               !g_pnl_stats.worst_pnl_micros.compare_exchange_weak(prev_worst, pnl_micros));
    }
    else if (min_fill < state.min_fill_ratio && max_fill > 0.1) {
        // IMBALANCE: Need to unwind
        // Callback check
        if (g_unwind_cb) {
            int proceed = g_unwind_cb(&state, g_unwind_cb_user);
            if (proceed == 0) {
                // Caller handles unwind
                state.status = BURST_STATUS_COMPLETED;
                goto complete;
            }
        }

        state.status = BURST_STATUS_UNWINDING;
        g_reconciler_stats.bursts_unwound.fetch_add(1, std::memory_order_relaxed);

        // Determine what to unwind and submit to unwind executor
        // Strategy: Convert back to start currency
        unwind_request_t unwind_req{};
        unwind_req.burst_id = state.burst_id;
        unwind_req.venue_id = state.venue_id;
        unwind_req.target_ccy_idx = state.start_ccy_idx;  // Always unwind to start currency
        unwind_req.imbalance_ts_ns = mono_ns_fast();
        unwind_req.max_slippage_bps = 50.0;  // Default tolerance
        unwind_req.urgency = UNWIND_URGENCY_NORMAL;

        // Set original path info for COMPLETE_CYCLE and REVERSE_PATH modes
        unwind_req.original_path[0] = state.start_ccy_idx;
        unwind_req.original_path[1] = state.mid_ccy_idx;
        unwind_req.original_path[2] = state.end_ccy_idx;
        unwind_req.original_path[3] = state.start_ccy_idx;

        if (fill_ratios[0] > 0.1 && fill_ratios[1] < 0.1) {
            // Only Leg 1 filled: have mid currency, need to sell back
            unwind_req.stuck_ccy_idx = state.mid_ccy_idx;
            unwind_req.holding_qty = state.legs[0].filled_qty;
            unwind_req.legs_filled = 0x01;  // Bit 0 = L1
            unwind_req.leg_fill_prices[0] = state.legs[0].avg_price;
            unwind_req.leg_fill_qtys[0] = state.legs[0].filled_qty;
            unwind_req.preferred_mode = UNWIND_MODE_REVERSE_PATH;
        }
        else if (fill_ratios[0] > 0.1 && fill_ratios[1] > 0.1 && fill_ratios[2] < 0.1) {
            // Leg 1+2 filled: have end currency, need to complete cycle or unwind
            unwind_req.stuck_ccy_idx = state.end_ccy_idx;
            unwind_req.holding_qty = state.legs[1].filled_qty;
            unwind_req.legs_filled = 0x03;  // Bits 0,1 = L1,L2
            unwind_req.leg_fill_prices[0] = state.legs[0].avg_price;
            unwind_req.leg_fill_prices[1] = state.legs[1].avg_price;
            unwind_req.leg_fill_qtys[0] = state.legs[0].filled_qty;
            unwind_req.leg_fill_qtys[1] = state.legs[1].filled_qty;
            // Try to complete the triangle first, it may preserve some profit
            unwind_req.preferred_mode = UNWIND_MODE_COMPLETE_CYCLE;
        }
        else {
            // Other imbalance pattern - use aggressive IOC for direct exit
            unwind_req.stuck_ccy_idx = state.mid_ccy_idx;  // Best guess
            unwind_req.holding_qty = state.legs[0].filled_qty;
            unwind_req.preferred_mode = UNWIND_MODE_AGGRESSIVE_IOC;
        }

        // Submit unwind request asynchronously
        uint64_t unwind_id = unwind_submit_async(&unwind_req);
        if (unwind_id > 0) {
            // Unwind submitted successfully - stay in UNWINDING state
            // The unwind executor will handle completion
            g_unwind_stats.unwind_orders_sent.fetch_add(1, std::memory_order_relaxed);
        } else {
            // Unwind submission failed - mark as failed
            state.status = BURST_STATUS_FAILED;
            g_reconciler_stats.bursts_failed.fetch_add(1, std::memory_order_relaxed);
            goto complete;
        }

        state.status = BURST_STATUS_UNWIND_DONE;
    }
    else if (total_fill_ratio < 0.3) {
        // FAILED: Very low fills, likely all rejected/expired
        state.status = BURST_STATUS_FAILED;
        g_reconciler_stats.bursts_failed.fetch_add(1, std::memory_order_relaxed);
    }
    else {
        // PARTIAL: Acceptable partial fills without major imbalance
        state.status = BURST_STATUS_PARTIAL;
        g_reconciler_stats.bursts_partial.fetch_add(1, std::memory_order_relaxed);

        // Calculate partial P&L
        double effective_edge = state.expected_edge_bps * min_fill;
        state.realized_pnl_usd = state.notional_usd * min_fill * effective_edge / 10000.0;
    }

complete:
    // Record completion time
    state.complete_ts_ns = mono_ns_fast();

    // Update burst timing stats
    if (state.first_fill_ts_ns > 0) {
        uint64_t send_to_fill = state.first_fill_ts_ns - state.sent_ts_ns;
        g_latency_stats.total_send_to_fill_ns.fetch_add(send_to_fill, std::memory_order_relaxed);
    }

    uint64_t total_time = state.complete_ts_ns - state.signal_ts_ns;
    g_latency_stats.total_burst_ns.fetch_add(total_time, std::memory_order_relaxed);

    // Invoke completion callback
    if (g_complete_cb) {
        g_complete_cb(&state, g_complete_cb_user);
    }

    // Move to completed queue
    if (!g_completed_queue.push(state)) {
        g_reconciler_stats.completed_queue_drops.fetch_add(1, std::memory_order_relaxed);
    }

    // Release slot
    release_burst_slot(slot);
}

/**
 * Check for timed-out bursts.
 */
void check_burst_timeouts() {
    uint64_t now = mono_ns_fast();
    uint64_t mask = g_active_mask.load(std::memory_order_acquire);

    for (int i = 0; i < BURST_MAX_ACTIVE; ++i) {
        if (!(mask & (1ULL << i))) continue;

        burst_state_t& state = g_active_bursts[i];

        if (state.status == BURST_STATUS_PENDING || state.status == BURST_STATUS_PARTIAL) {
            uint64_t elapsed = now - state.sent_ts_ns;

            if (elapsed > g_config.burst_timeout_ns) {
                // Timeout - force resolution
                for (int leg = 0; leg < 3; ++leg) {
                    if (!state.legs[leg].resolved) {
                        state.legs[leg].resolved = 1;
                        state.legs[leg].status = static_cast<uint8_t>(order_bus::OrderStatus::TIMEOUT);
                    }
                }

                g_reconciler_stats.bursts_timeout.fetch_add(1, std::memory_order_relaxed);
                evaluate_burst(i);
            }
        }
        else if (state.status == BURST_STATUS_UNWINDING) {
            uint64_t elapsed = now - state.sent_ts_ns;

            if (elapsed > g_config.burst_timeout_ns + g_config.unwind_timeout_ns) {
                // Unwind timeout
                state.status = BURST_STATUS_FAILED;
                state.complete_ts_ns = now;

                if (!g_completed_queue.push(state)) {
                    g_reconciler_stats.completed_queue_drops.fetch_add(1, std::memory_order_relaxed);
                }
                release_burst_slot(i);
            }
        }
    }
}

/**
 * Process order event from venue.
 */
void process_order_event(const order_bus::OrderEvent& ev) {
    int leg_idx = -1;
    int slot = find_burst_by_order_id(ev.client_order_id, &leg_idx);

    if (slot < 0) return;  // Not a burst order

    burst_state_t& state = g_active_bursts[slot];

    if (leg_idx >= 0 && leg_idx < 3) {
        // Regular leg order
        burst_leg_state_t& leg = state.legs[leg_idx];

        leg.filled_qty = ev.filled_qty;
        leg.avg_price = ev.avg_price;
        leg.commission += ev.commission;

        // Track first fill time
        if (ev.filled_qty > 0 && state.first_fill_ts_ns == 0) {
            state.first_fill_ts_ns = mono_ns_fast();
        }

        // Check terminal state
        switch (ev.type) {
            case order_bus::EventType::FILLED:
                leg.resolved = 1;
                leg.status = static_cast<uint8_t>(order_bus::OrderStatus::FILLED);
                leg.fill_ts_ns = mono_ns_fast();
                g_reconciler_stats.orders_filled.fetch_add(1, std::memory_order_relaxed);
                break;

            case order_bus::EventType::PARTIAL_CANCELED:
            case order_bus::EventType::CANCELED:
                leg.resolved = 1;
                leg.status = static_cast<uint8_t>(order_bus::OrderStatus::CANCELED);
                if (ev.filled_qty > 0) {
                    g_reconciler_stats.orders_partial.fetch_add(1, std::memory_order_relaxed);
                }
                break;

            case order_bus::EventType::REJECTED:
                leg.resolved = 1;
                leg.status = static_cast<uint8_t>(order_bus::OrderStatus::REJECTED);
                g_reconciler_stats.orders_rejected.fetch_add(1, std::memory_order_relaxed);
                break;

            case order_bus::EventType::EXPIRED:
            case order_bus::EventType::EXPIRED_STP:
                leg.resolved = 1;
                leg.status = static_cast<uint8_t>(order_bus::OrderStatus::EXPIRED);
                g_reconciler_stats.orders_expired.fetch_add(1, std::memory_order_relaxed);
                break;

            case order_bus::EventType::ACKED:
                leg.ack_ts_ns = mono_ns_fast();
                break;

            case order_bus::EventType::PARTIAL:
                state.status = BURST_STATUS_PARTIAL;
                break;

            default:
                break;
        }

        // Check if all legs resolved
        if (all_legs_resolved(state)) {
            evaluate_burst(slot);
        }
    }
    else if (leg_idx == -1) {
        // Exit order
        state.exit_filled_qty = ev.filled_qty;
        state.exit_avg_price = ev.avg_price;

        if (order_bus::is_terminal(static_cast<order_bus::OrderStatus>(ev.type))) {
            if (ev.filled_qty > 0) {
                g_unwind_stats.unwind_orders_filled.fetch_add(1, std::memory_order_relaxed);

                // Calculate unwind cost
                // This is simplified - actual cost depends on direction
                state.unwind_cost_usd = state.exit_filled_qty * state.exit_avg_price * 0.001;  // Rough estimate
                g_pnl_stats.total_unwind_cost_micros.fetch_add(
                    static_cast<int64_t>(state.unwind_cost_usd * 1000000), std::memory_order_relaxed);
            } else {
                g_unwind_stats.unwind_orders_failed.fetch_add(1, std::memory_order_relaxed);
            }

            state.status = BURST_STATUS_UNWIND_DONE;
            state.complete_ts_ns = mono_ns_fast();

            if (!g_completed_queue.push(state)) {
                g_reconciler_stats.completed_queue_drops.fetch_add(1, std::memory_order_relaxed);
            }
            release_burst_slot(slot);
        }
    }
}

void reconciler_thread_fn() {
    // Thread setup
    pin_thread_to_core(g_config.reconciler_core);

    // Exponential backoff for busy-wait (spin → pause → yield)
    constexpr int MAX_SPIN_ITERS = 64;
    constexpr int MAX_PAUSE_ITERS = 128;
    int idle_count = 0;

    while (g_running.load(std::memory_order_acquire)) {
        // Check if there are active bursts
        uint64_t active = g_active_mask.load(std::memory_order_acquire);
        bool has_work = (active != 0);

        if (has_work) {
            // Reset backoff when we have work
            idle_count = 0;

            // Drain order events from the order bus
            // This integrates with the existing order_event_bus system
            order_bus::get_order_store().gc_all();  // Periodic cleanup

            // Check timeouts
            check_burst_timeouts();
        } else {
            // No active bursts - exponential backoff to save CPU
            ++idle_count;

            if (idle_count < MAX_SPIN_ITERS) {
                // Phase 1: Spin with pause instruction (lowest latency)
                cpu_relax();
            } else if (idle_count < MAX_SPIN_ITERS + MAX_PAUSE_ITERS) {
                // Phase 2: Multiple pause instructions
                for (int i = 0; i < 8; ++i) {
                    cpu_relax();
                }
            } else {
                // Phase 3: Yield to OS scheduler (saves power, higher latency)
                std::this_thread::yield();
                // Reset to avoid staying in yield too long
                if (idle_count > MAX_SPIN_ITERS + MAX_PAUSE_ITERS + 1000) {
                    idle_count = MAX_SPIN_ITERS + MAX_PAUSE_ITERS;
                }
            }
        }
    }
}

}  // namespace

// =============================================================================
// Public API Implementation
// =============================================================================

burst_config_t burst_default_config(void) {
    burst_config_t cfg;
    cfg.sender_core = -1;  // No pinning by default
    cfg.reconciler_core = -1;
    cfg.leg_timeout_ns = 500'000'000;      // 500ms
    cfg.burst_timeout_ns = 2'000'000'000;  // 2s
    cfg.unwind_timeout_ns = 1'000'000'000; // 1s
    cfg.min_fill_ratio = 0.5;
    cfg.max_imbalance_ratio = 0.3;
    cfg.max_exit_slippage_bps = 50.0;
    cfg.use_market_exit = 1;
    cfg.enable_partial_unwind = 1;
    cfg.log_all_bursts = 0;
    return cfg;
}

void burst_set_config(const burst_config_t* cfg) {
    if (cfg) {
        g_config = *cfg;
    }
}

burst_config_t burst_get_config(void) {
    return g_config;
}

int burst_init(void) {
    if (g_initialized.exchange(true)) {
        return 0;  // Already initialized
    }

    g_config = burst_default_config();
    g_running.store(false);
    g_active_mask.store(0);
    g_next_burst_id.store(1);

    // Reset stats
    burst_reset_stats();

    return 1;
}

int burst_start(void) {
    if (!g_initialized.load()) {
        return 0;
    }

    if (g_running.exchange(true)) {
        return 0;  // Already running
    }

    // Start threads
    g_sender_thread = std::thread(burst_sender_thread_fn);
    g_reconciler_thread = std::thread(reconciler_thread_fn);

    return 1;
}

void burst_stop(void) {
    if (!g_running.exchange(false)) {
        return;  // Not running
    }

    // Wait for threads to finish
    if (g_sender_thread.joinable()) {
        g_sender_thread.join();
    }
    if (g_reconciler_thread.joinable()) {
        g_reconciler_thread.join();
    }
}

void burst_destroy(void) {
    burst_stop();
    g_initialized.store(false);
}

int burst_is_running(void) {
    return g_running.load() ? 1 : 0;
}

uint64_t burst_submit(const burst_request_t* req) {
    if (!req || !g_running.load(std::memory_order_acquire)) {
        return 0;
    }

    g_sender_stats.bursts_submitted.fetch_add(1, std::memory_order_relaxed);

    // Push to request queue (lock-free)
    if (!g_request_queue.push(*req)) {
        g_sender_stats.bursts_rejected.fetch_add(1, std::memory_order_relaxed);
        g_sender_stats.request_queue_drops.fetch_add(1, std::memory_order_relaxed);
        return 0;
    }

    g_sender_stats.bursts_accepted.fetch_add(1, std::memory_order_relaxed);

    // Update highwater
    size_t depth = g_request_queue.head() - g_request_queue.tail();
    uint64_t prev_hw = g_sender_stats.request_queue_highwater.load(std::memory_order_relaxed);
    while (depth > prev_hw &&
           !g_sender_stats.request_queue_highwater.compare_exchange_weak(prev_hw, depth));

    return req->burst_id;
}

uint64_t burst_next_id(void) {
    return g_next_burst_id.fetch_add(1, std::memory_order_relaxed);
}

size_t burst_poll_completed(burst_state_t* out, size_t cap) {
    if (!out || cap == 0) return 0;

    size_t count = 0;
    while (count < cap && g_completed_queue.pop(out[count])) {
        ++count;
    }
    return count;
}

size_t burst_active_count(void) {
    uint64_t mask = g_active_mask.load(std::memory_order_acquire);
    return __builtin_popcountll(mask);
}

burst_stats_t burst_get_stats(void) {
    burst_stats_t stats;

    // Copy atomic values from sender stats
    stats.bursts_submitted = g_sender_stats.bursts_submitted.load(std::memory_order_relaxed);
    stats.bursts_accepted = g_sender_stats.bursts_accepted.load(std::memory_order_relaxed);
    stats.bursts_rejected = g_sender_stats.bursts_rejected.load(std::memory_order_relaxed);
    stats.bursts_sent = g_sender_stats.bursts_sent.load(std::memory_order_relaxed);
    stats.orders_sent = g_sender_stats.orders_sent.load(std::memory_order_relaxed);
    stats.request_queue_drops = g_sender_stats.request_queue_drops.load(std::memory_order_relaxed);
    stats.request_queue_highwater = g_sender_stats.request_queue_highwater.load(std::memory_order_relaxed);

    // Copy atomic values from reconciler stats
    stats.bursts_succeeded = g_reconciler_stats.bursts_succeeded.load(std::memory_order_relaxed);
    stats.bursts_partial = g_reconciler_stats.bursts_partial.load(std::memory_order_relaxed);
    stats.bursts_unwound = g_reconciler_stats.bursts_unwound.load(std::memory_order_relaxed);
    stats.bursts_failed = g_reconciler_stats.bursts_failed.load(std::memory_order_relaxed);
    stats.bursts_timeout = g_reconciler_stats.bursts_timeout.load(std::memory_order_relaxed);
    stats.orders_filled = g_reconciler_stats.orders_filled.load(std::memory_order_relaxed);
    stats.orders_partial = g_reconciler_stats.orders_partial.load(std::memory_order_relaxed);
    stats.orders_rejected = g_reconciler_stats.orders_rejected.load(std::memory_order_relaxed);
    stats.orders_expired = g_reconciler_stats.orders_expired.load(std::memory_order_relaxed);
    stats.completed_queue_drops = g_reconciler_stats.completed_queue_drops.load(std::memory_order_relaxed);

    // Copy unwind stats
    stats.unwind_orders_sent = g_unwind_stats.unwind_orders_sent.load(std::memory_order_relaxed);
    stats.unwind_orders_filled = g_unwind_stats.unwind_orders_filled.load(std::memory_order_relaxed);
    stats.unwind_orders_failed = g_unwind_stats.unwind_orders_failed.load(std::memory_order_relaxed);

    // Calculate averages from latency stats
    uint64_t samples = g_latency_stats.latency_sample_count.load(std::memory_order_relaxed);
    if (samples > 0) {
        stats.avg_signal_to_send_ns = g_latency_stats.total_signal_to_send_ns.load(std::memory_order_relaxed) / samples;
        stats.avg_send_to_first_fill_ns = g_latency_stats.total_send_to_fill_ns.load(std::memory_order_relaxed) / samples;
        stats.avg_total_burst_ns = g_latency_stats.total_burst_ns.load(std::memory_order_relaxed) / samples;
    } else {
        stats.avg_signal_to_send_ns = 0;
        stats.avg_send_to_first_fill_ns = 0;
        stats.avg_total_burst_ns = 0;
    }

    stats.max_signal_to_send_ns = g_latency_stats.max_signal_to_send_ns.load(std::memory_order_relaxed);
    stats.min_signal_to_send_ns = g_latency_stats.min_signal_to_send_ns.load(std::memory_order_relaxed);
    if (stats.min_signal_to_send_ns == UINT64_MAX) stats.min_signal_to_send_ns = 0;

    // P&L stats
    stats.total_realized_pnl = g_pnl_stats.total_pnl_micros.load(std::memory_order_relaxed) / 1000000.0;
    stats.total_unwind_cost = g_pnl_stats.total_unwind_cost_micros.load(std::memory_order_relaxed) / 1000000.0;
    stats.total_commission = g_pnl_stats.total_commission_micros.load(std::memory_order_relaxed) / 1000000.0;

    int64_t best = g_pnl_stats.best_pnl_micros.load(std::memory_order_relaxed);
    int64_t worst = g_pnl_stats.worst_pnl_micros.load(std::memory_order_relaxed);
    stats.best_burst_pnl = (best == INT64_MIN) ? 0.0 : best / 1000000.0;
    stats.worst_burst_pnl = (worst == INT64_MAX) ? 0.0 : worst / 1000000.0;

    // Fill quality stats
    uint64_t fill_samples = g_fill_stats.fill_sample_count.load(std::memory_order_relaxed);
    if (fill_samples > 0) {
        stats.avg_fill_ratio = g_fill_stats.total_fill_ratio_x1000.load(std::memory_order_relaxed) / (fill_samples * 1000.0);
        stats.avg_slippage_bps = g_fill_stats.total_slippage_bps_x100.load(std::memory_order_relaxed) / (fill_samples * 100.0);
    } else {
        stats.avg_fill_ratio = 0;
        stats.avg_slippage_bps = 0;
    }

    return stats;
}

void burst_reset_stats(void) {
    // Reset sender stats
    g_sender_stats.bursts_submitted.store(0, std::memory_order_relaxed);
    g_sender_stats.bursts_accepted.store(0, std::memory_order_relaxed);
    g_sender_stats.bursts_rejected.store(0, std::memory_order_relaxed);
    g_sender_stats.bursts_sent.store(0, std::memory_order_relaxed);
    g_sender_stats.orders_sent.store(0, std::memory_order_relaxed);
    g_sender_stats.request_queue_drops.store(0, std::memory_order_relaxed);
    g_sender_stats.request_queue_highwater.store(0, std::memory_order_relaxed);

    // Reset reconciler stats
    g_reconciler_stats.bursts_succeeded.store(0, std::memory_order_relaxed);
    g_reconciler_stats.bursts_partial.store(0, std::memory_order_relaxed);
    g_reconciler_stats.bursts_unwound.store(0, std::memory_order_relaxed);
    g_reconciler_stats.bursts_failed.store(0, std::memory_order_relaxed);
    g_reconciler_stats.bursts_timeout.store(0, std::memory_order_relaxed);
    g_reconciler_stats.orders_filled.store(0, std::memory_order_relaxed);
    g_reconciler_stats.orders_partial.store(0, std::memory_order_relaxed);
    g_reconciler_stats.orders_rejected.store(0, std::memory_order_relaxed);
    g_reconciler_stats.orders_expired.store(0, std::memory_order_relaxed);
    g_reconciler_stats.completed_queue_drops.store(0, std::memory_order_relaxed);

    // Reset unwind stats
    g_unwind_stats.unwind_orders_sent.store(0, std::memory_order_relaxed);
    g_unwind_stats.unwind_orders_filled.store(0, std::memory_order_relaxed);
    g_unwind_stats.unwind_orders_failed.store(0, std::memory_order_relaxed);

    // Reset latency stats
    g_latency_stats.total_signal_to_send_ns.store(0, std::memory_order_relaxed);
    g_latency_stats.total_send_to_fill_ns.store(0, std::memory_order_relaxed);
    g_latency_stats.total_burst_ns.store(0, std::memory_order_relaxed);
    g_latency_stats.latency_sample_count.store(0, std::memory_order_relaxed);
    g_latency_stats.max_signal_to_send_ns.store(0, std::memory_order_relaxed);
    g_latency_stats.min_signal_to_send_ns.store(UINT64_MAX, std::memory_order_relaxed);

    // Reset P&L stats
    g_pnl_stats.total_pnl_micros.store(0, std::memory_order_relaxed);
    g_pnl_stats.total_unwind_cost_micros.store(0, std::memory_order_relaxed);
    g_pnl_stats.total_commission_micros.store(0, std::memory_order_relaxed);
    g_pnl_stats.best_pnl_micros.store(INT64_MIN, std::memory_order_relaxed);
    g_pnl_stats.worst_pnl_micros.store(INT64_MAX, std::memory_order_relaxed);

    // Reset fill stats
    g_fill_stats.total_fill_ratio_x1000.store(0, std::memory_order_relaxed);
    g_fill_stats.total_slippage_bps_x100.store(0, std::memory_order_relaxed);
    g_fill_stats.fill_sample_count.store(0, std::memory_order_relaxed);
}

void burst_set_complete_callback(burst_complete_cb cb, void* user) {
    g_complete_cb = cb;
    g_complete_cb_user = user;
}

void burst_set_unwind_callback(burst_unwind_cb cb, void* user) {
    g_unwind_cb = cb;
    g_unwind_cb_user = user;
}

void burst_set_order_functions(burst_send_order_fn send_order, burst_send_exit_fn send_exit) {
    g_send_order_fn = send_order;
    g_send_exit_fn = send_exit;
}

// =============================================================================
// Order Event Integration
// =============================================================================

/**
 * Hook for order event bus to notify burst executor.
 * Call this from the order event drain callback.
 */
extern "C" void burst_on_order_event(const order_bus::OrderEvent* ev) {
    if (ev && g_running.load(std::memory_order_acquire)) {
        process_order_event(*ev);
    }
}