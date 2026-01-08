// pair_arb_executor.cpp - Implementation of 2-leg Cross-Venue Pair Arb Executor
//
// HFT Design:
// - Lock-free SPSC queue for order submission
// - Cache-line aligned global state
// - CPU pinning for sender thread
// - Parallel execution of both legs

#include "pair_arb_executor.h"
#include "core/utils/ringbuffer.h"
#include "core/utils/timer.h"
#include "core/utils/ticks.h"
#include "core/utils/cache_line_atomic.h"
#include "core/config/params.h"
#include "utils/logger.h"
#include "infra/cpu_affinity.h"
#include "core/utils/thread_utils.h"
#include <thread>
#include <atomic>
#include <cstring>

// =============================================================================
// GLOBAL STATE (cache-line separated to prevent false sharing)
// =============================================================================

namespace {

// Configuration (read-only after init)
alignas(params::tuning::CACHE_LINE) pair_arb_exec_config_t g_config;

// Order queue (SPSC - producer: verifier, consumer: sender)
alignas(params::tuning::CACHE_LINE) spsc_ring<pair_arb_order_t, PAIR_ARB_QUEUE_SIZE> g_order_queue;

// Completed queue (SPSC - producer: sender/reconciler, consumer: main loop)
alignas(params::tuning::CACHE_LINE) spsc_ring<pair_arb_exec_state_t, PAIR_ARB_COMPLETED_QUEUE_SIZE> g_completed_queue;

// Runtime state
alignas(params::tuning::CACHE_LINE) struct {
    std::atomic<bool> initialized{false};
    std::atomic<bool> running{false};
    std::thread sender_thread;
    std::thread reconciler_thread;
} g_runtime;

// Order functions (set during init)
alignas(params::tuning::CACHE_LINE) struct {
    pair_arb_send_order_fn send_order;
    pair_arb_send_exit_fn send_exit;
} g_order_funcs;

// ID generator
alignas(params::tuning::CACHE_LINE) std::atomic<uint64_t> g_next_order_id{1};

// Statistics (CacheLineAtomic already 128-byte aligned on Apple Silicon)
CacheLineAtomic<uint64_t> g_orders_submitted{0};
CacheLineAtomic<uint64_t> g_orders_accepted{0};
CacheLineAtomic<uint64_t> g_orders_rejected{0};
CacheLineAtomic<uint64_t> g_orders_sent{0};
CacheLineAtomic<uint64_t> g_orders_succeeded{0};
CacheLineAtomic<uint64_t> g_orders_failed{0};

// Active orders tracking (simple array, reconciler updates)
alignas(params::tuning::CACHE_LINE * 2) struct {
    pair_arb_exec_state_t states[PAIR_ARB_MAX_ACTIVE];
    std::atomic<int> count{0};
} g_active;

// Sender thread function
void sender_loop();

}  // namespace

// =============================================================================
// CONFIGURATION
// =============================================================================

pair_arb_exec_config_t pair_arb_exec_default_config(void) {
    pair_arb_exec_config_t cfg{};
    cfg.sender_core = params::apps::PAIR_ARB_SENDER_CORE_DEFAULT;          // No pinning by default
    cfg.reconciler_core = params::apps::PAIR_ARB_RECONCILER_CORE_DEFAULT;
    cfg.leg_timeout_ns = params::timing::LEG_ORDER_TIMEOUT_NS;
    cfg.total_timeout_ns = params::timing::BURST_TOTAL_TIMEOUT_NS;
    cfg.max_imbalance_ratio = params::risk::PAIR_ARB_MAX_IMBALANCE_RATIO;
    cfg.use_market_exit = params::apps::PAIR_ARB_USE_MARKET_EXIT;
    cfg.log_all_orders = params::apps::PAIR_ARB_LOG_ALL_ORDERS;
    return cfg;
}

void pair_arb_exec_set_config(const pair_arb_exec_config_t* cfg) {
    if (cfg) {
        g_config = *cfg;
    }
}

// =============================================================================
// LIFECYCLE
// =============================================================================

int pair_arb_exec_init(void) {
    if (g_runtime.initialized.exchange(true)) {
        return 1;  // Already initialized
    }

    g_config = pair_arb_exec_default_config();
    g_next_order_id.store(1, std::memory_order_relaxed);

    // Reset stats
    g_orders_submitted.store(0, std::memory_order_relaxed);
    g_orders_accepted.store(0, std::memory_order_relaxed);
    g_orders_rejected.store(0, std::memory_order_relaxed);
    g_orders_sent.store(0, std::memory_order_relaxed);
    g_orders_succeeded.store(0, std::memory_order_relaxed);
    g_orders_failed.store(0, std::memory_order_relaxed);

    // Clear active orders
    g_active.count.store(0, std::memory_order_relaxed);
    std::memset(g_active.states, 0, sizeof(g_active.states));

    return 1;
}

// RUNTIME-DEAD under current config (sync-only, async/burst disabled)
int pair_arb_exec_start(void) {
    if (!g_runtime.initialized.load(std::memory_order_relaxed)) {
        return 0;
    }

    if (g_runtime.running.exchange(true)) {
        return 1;  // Already running
    }

    // Start sender thread
    g_runtime.sender_thread = std::thread(sender_loop);

    return 1;
}

void pair_arb_exec_stop(void) {
    if (!g_runtime.running.exchange(false)) {
        return;  // Already stopped
    }

    // Wait for threads to finish
    if (g_runtime.sender_thread.joinable()) {
        g_runtime.sender_thread.join();
    }
}

void pair_arb_exec_destroy(void) {
    pair_arb_exec_stop();
    g_runtime.initialized.store(false, std::memory_order_relaxed);
}

int pair_arb_exec_is_running(void) {
    return g_runtime.running.load(std::memory_order_relaxed) ? 1 : 0;
}

// =============================================================================
// SUBMISSION API
// =============================================================================

[[gnu::hot]]
uint64_t pair_arb_exec_submit(const pair_arb_order_t* order) {
    g_orders_submitted.fetch_add(1, std::memory_order_relaxed);

    if (!g_runtime.running.load(std::memory_order_relaxed)) [[unlikely]] {
        g_orders_rejected.fetch_add(1, std::memory_order_relaxed);
        return 0;
    }

    if (!order) [[unlikely]] {
        g_orders_rejected.fetch_add(1, std::memory_order_relaxed);
        return 0;
    }

    if (!g_order_queue.push(*order)) [[unlikely]] {
        g_orders_rejected.fetch_add(1, std::memory_order_relaxed);
        return 0;
    }

    g_orders_accepted.fetch_add(1, std::memory_order_relaxed);
    return order->order_id;
}

uint64_t pair_arb_exec_next_id(void) {
    return g_next_order_id.fetch_add(1, std::memory_order_relaxed);
}

// =============================================================================
// POLLING API
// =============================================================================

size_t pair_arb_exec_poll_completed(pair_arb_exec_state_t* out, size_t cap) {
    if (!out || cap == 0) return 0;

    size_t n = 0;
    pair_arb_exec_state_t state;

    while (n < cap && g_completed_queue.pop(state)) {
        out[n++] = state;
    }

    return n;
}

size_t pair_arb_exec_active_count(void) {
    return static_cast<size_t>(g_active.count.load(std::memory_order_relaxed));
}

// =============================================================================
// STATISTICS
// =============================================================================

pair_arb_exec_stats_t pair_arb_exec_get_stats(void) {
    pair_arb_exec_stats_t stats{};

    stats.orders_submitted = g_orders_submitted.load(std::memory_order_relaxed);
    stats.orders_accepted = g_orders_accepted.load(std::memory_order_relaxed);
    stats.orders_rejected = g_orders_rejected.load(std::memory_order_relaxed);
    stats.orders_sent = g_orders_sent.load(std::memory_order_relaxed);
    stats.orders_succeeded = g_orders_succeeded.load(std::memory_order_relaxed);
    stats.orders_failed = g_orders_failed.load(std::memory_order_relaxed);

    return stats;
}

void pair_arb_exec_reset_stats(void) {
    g_orders_submitted.store(0, std::memory_order_relaxed);
    g_orders_accepted.store(0, std::memory_order_relaxed);
    g_orders_rejected.store(0, std::memory_order_relaxed);
    g_orders_sent.store(0, std::memory_order_relaxed);
    g_orders_succeeded.store(0, std::memory_order_relaxed);
    g_orders_failed.store(0, std::memory_order_relaxed);
}

// =============================================================================
// VENUE INTEGRATION
// =============================================================================

void pair_arb_exec_set_order_functions(pair_arb_send_order_fn send_order,
                                        pair_arb_send_exit_fn send_exit) {
    g_order_funcs.send_order = send_order;
    g_order_funcs.send_exit = send_exit;
}

// =============================================================================
// SENDER THREAD
// =============================================================================

namespace {

void sender_loop() {
    thread_utils::set_thread_name("pair_send");
    // CPU pinning for deterministic latency
    if (g_config.sender_core >= 0) {
        cpu_pin_thread(g_config.sender_core);
    } else {
        cpu_pin_latency_critical(params::infra::THREAD_ROLE_EXECUTION);
    }

    // Request high-performance QoS on Apple Silicon
    cpu_set_qos_hint(true);

    pair_arb_order_t order;

    while (g_runtime.running.load(std::memory_order_relaxed)) {
        if (!g_order_queue.pop(order)) {
            // No orders - brief pause to avoid busy-spin
            // Use a very short sleep to maintain low latency
            std::this_thread::yield();
            continue;
        }

        uint64_t send_ts_cycles = ticks_now_cycles();

        // Initialize execution state
        pair_arb_exec_state_t state{};
        state.order_id = order.order_id;
        state.buy_venue_id = order.buy_venue_id;
        state.sell_venue_id = order.sell_venue_id;
        state.signal_ts_cycles = order.signal_ts_cycles;
        state.sent_ts_cycles = send_ts_cycles;
        state.expected_edge_bps = order.expected_edge_bps;
        state.notional_usd = order.notional_usd;
        state.status = PAIR_ARB_STATUS_PENDING;

        // Copy leg request info
        state.buy_leg.requested_qty = order.buy_qty;
        state.sell_leg.requested_qty = order.sell_qty;

        // =====================================================================
        // SEND BOTH LEGS (can be parallel since different venues)
        // =====================================================================

        bool buy_ok = false;
        bool sell_ok = false;

        if (g_order_funcs.send_order) {
            // Send buy leg
            buy_ok = g_order_funcs.send_order(
                order.buy_venue_id,
                order.buy_symbol,
                order.buy_side,
                order.buy_qty,
                order.buy_price,
                state.buy_leg.client_order_id
            ) == 1;

            // Send sell leg
            sell_ok = g_order_funcs.send_order(
                order.sell_venue_id,
                order.sell_symbol,
                order.sell_side,
                order.sell_qty,
                order.sell_price,
                state.sell_leg.client_order_id
            ) == 1;
        }

        g_orders_sent.fetch_add(1, std::memory_order_relaxed);

        // Track result
        if (buy_ok && sell_ok) {
            // Both orders sent - wait for fills (reconciler will update)
            // For now, mark as pending and push to completed queue
            // In production, would track in g_active.states and wait for fills
            state.status = PAIR_ARB_STATUS_PENDING;
        } else if (!buy_ok && !sell_ok) {
            state.status = PAIR_ARB_STATUS_FAILED;
            g_orders_failed.fetch_add(1, std::memory_order_relaxed);
        } else {
            // One leg failed - needs unwind
            state.status = PAIR_ARB_STATUS_PARTIAL;
            // In production, would trigger unwind logic
        }

        state.complete_ts_cycles = ticks_now_cycles();

        // Push to completed queue for main loop to process
        g_completed_queue.push(state);

        // Update success counter if both legs sent
        if (buy_ok && sell_ok) {
            g_orders_succeeded.fetch_add(1, std::memory_order_relaxed);
        }
    }
}

}  // namespace
