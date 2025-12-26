#pragma once
/**
 * Unified Timer API for HFT Timestamp System
 *
 * Purpose: Single source of truth for all timing operations.
 *
 * Key Functions:
 *   mono_ns()  - Monotonic nanoseconds (TSC-based, ~10ns latency)
 *   mono_ms()  - Monotonic milliseconds
 *   wall_ms()  - Wall clock milliseconds (for exchange API timestamps)
 *   ns_to_ms() - Convert nanoseconds to milliseconds
 *
 * Note: Use monotonic time for latency measurement, wall clock for exchange sync.
 */

#include <stdint.h>
#include <chrono>

// TSC timer functions (from infra/tsc_timer.h)
extern "C" {
    int tsc_init(void);
    uint64_t tsc_now(void);
    uint64_t tsc_to_ns(uint64_t cycles);
    bool tsc_available(void);
}

namespace timer {

// ============================================================================
// CONVERSION CONSTANTS
// ============================================================================

constexpr uint64_t NS_PER_MS  = 1'000'000ULL;

// ============================================================================
// MONOTONIC TIME (for latency measurement)
// ============================================================================

/**
 * Get monotonic time in nanoseconds (TSC-based).
 *
 * Performance: ~10ns (5x faster than steady_clock)
 * Use for: ts_local, latency deltas, timeouts
 *
 * Note: Requires tsc_init() called at startup.
 * Falls back to steady_clock if TSC unavailable.
 */
inline uint64_t mono_ns() {
    // TSC path (~10ns)
    if (tsc_available()) {
        return tsc_to_ns(tsc_now());
    }
    // Fallback path (~50ns)
    return static_cast<uint64_t>(
        std::chrono::duration_cast<std::chrono::nanoseconds>(
            std::chrono::steady_clock::now().time_since_epoch()
        ).count());
}

// ============================================================================
// CONVERSION HELPERS
// ============================================================================

/** Convert nanoseconds to milliseconds */
constexpr uint64_t ns_to_ms(uint64_t ns) {
    return ns / NS_PER_MS;
}

// ============================================================================
// CONVENIENCE FUNCTIONS
// ============================================================================

/**
 * Get wall clock time in milliseconds.
 *
 * Use for: Exchange API timestamps, rate limiting, signing requests
 * NOTE: Wall clock can jump on NTP adjustment
 */
inline uint64_t wall_ms() {
    return static_cast<uint64_t>(
        std::chrono::duration_cast<std::chrono::milliseconds>(
            std::chrono::system_clock::now().time_since_epoch()
        ).count());
}

/**
 * Get monotonic time in milliseconds.
 *
 * Use for: Timeouts, ping RTT, intervals (anything that needs stable timing)
 * NOTE: This never jumps - safe for measuring durations
 */
inline uint64_t mono_ms() {
    return ns_to_ms(mono_ns());
}

} // namespace timer
