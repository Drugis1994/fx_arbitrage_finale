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

// Include TSC timer - single source of truth for tsc_cycles()
#include "infra/tsc_timer.h"
#include "config/params.h"

namespace timer {

// ============================================================================
// CONVERSION CONSTANTS (from params.h)
// ============================================================================

constexpr uint64_t NS_PER_MS  = params::timing::NS_PER_MS;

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

/**
 * Get monotonic time in cycles (TSC/CNTVCT).
 *
 * Performance: ~2-3ns (no conversion)
 * Use for: hot-path timestamps and cycle-based deltas
 */
[[gnu::always_inline]] inline uint64_t mono_cycles() {
    return tsc_cycles();
}

/**
 * Ultra-fast monotonic nanoseconds (~4-5ns).
 *
 * Performance: ~4-5ns (2x faster than mono_ns)
 * - Inline TSC read (no function call)
 * - Fixed-point conversion (integer shift, no float)
 *
 * IMPORTANT: Only use after tsc_init() has been called.
 * Does NOT check tsc_available() - assumes TSC is ready.
 * Use mono_ns() if you need the safety check.
 */
[[gnu::always_inline]] inline uint64_t mono_ns_fast() {
    return ::mono_ns_fast();  // Delegate to tsc_timer.h implementation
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
