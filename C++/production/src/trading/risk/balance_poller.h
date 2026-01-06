#pragma once
/**
 * Event-Driven Balance Poller with Tiered Intervals
 *
 * Replaces fixed sleep_for with adaptive polling:
 * - After order fills: Fast polling (50ms) for quick balance updates
 * - During idle: Slow polling (200ms) to reduce API load
 *
 * Benefits:
 * - Balances update within ~50ms after fills (vs 200ms fixed)
 * - Reduces unnecessary API calls during idle periods
 * - Thread-safe signal from any thread
 *
 * Tiered Interval Strategy:
 * - Tier 1 (FAST): 50ms - 3 iterations after fill signal
 * - Tier 2 (NORMAL): 200ms - default interval
 */

#include <atomic>
#include <chrono>
#include <condition_variable>
#include <mutex>
#include "core/config/params.h"

class BalancePoller {
public:
    // Configurable intervals (sourced from params.h)
    static constexpr int FAST_POLL_COUNT = params::timing::BALANCE_POLLER_FAST_COUNT;

    explicit BalancePoller(
        std::chrono::milliseconds normal_timeout = std::chrono::milliseconds(params::timing::BALANCE_POLLER_INTERVAL_MS),
        std::chrono::milliseconds fast_timeout = std::chrono::milliseconds(params::timing::BALANCE_POLLER_FAST_MS))
        : normal_timeout_(normal_timeout)
        , fast_timeout_(fast_timeout)
        , shutdown_(false)
        , signal_pending_(false)
        , fast_polls_remaining_(0) {}

    /**
     * Signal wakeup (call from any thread)
     * Wakes up the balance thread immediately and triggers fast polling.
     * Thread-safe: can be called from multiple threads concurrently.
     */
    void signal_wakeup() {
        {
            std::lock_guard<std::mutex> lock(mtx_);
            signal_pending_ = true;
            fast_polls_remaining_ = FAST_POLL_COUNT;  // Enter fast polling mode
        }
        cv_.notify_one();
    }

    /**
     * Wait for signal or timeout (call from balance thread only)
     * Uses adaptive timeout based on recent activity.
     * Returns true if woken by signal, false if timeout.
     */
    bool wait_for_event_or_timeout() {
        std::unique_lock<std::mutex> lock(mtx_);

        // Choose timeout based on mode
        auto timeout = (fast_polls_remaining_ > 0) ? fast_timeout_ : normal_timeout_;

        bool signaled = cv_.wait_for(lock, timeout, [this]() {
            return signal_pending_ || shutdown_;
        });

        // Clear the signal
        signal_pending_ = false;

        // Decrement fast poll counter
        if (fast_polls_remaining_ > 0) {
            --fast_polls_remaining_;
        }

        return signaled && !shutdown_;
    }

    /**
     * Get current polling mode (for diagnostics)
     */
    bool is_fast_polling() const {
        return fast_polls_remaining_.load(std::memory_order_relaxed) > 0;
    }

    /**
     * Signal shutdown (wakes up thread for clean exit)
     */
    void shutdown() {
        {
            std::lock_guard<std::mutex> lock(mtx_);
            shutdown_ = true;
        }
        cv_.notify_one();
    }

    /**
     * Check if shutdown was signaled
     */
    bool is_shutdown() const {
        return shutdown_.load(std::memory_order_relaxed);
    }

private:
    std::chrono::milliseconds normal_timeout_;
    std::chrono::milliseconds fast_timeout_;
    std::atomic<bool> shutdown_;
    bool signal_pending_;
    std::atomic<int> fast_polls_remaining_;  // Countdown for fast polling
    std::mutex mtx_;
    std::condition_variable cv_;
};

// Global instance (created by Run.cpp, used by order handlers)
extern BalancePoller* g_balance_poller;
