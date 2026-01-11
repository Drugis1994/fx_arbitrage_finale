#pragma once
/**
 * time_utils.h - Lightweight time utilities for adapters
 *
 * Provides chrono-based time functions without heavy dependencies.
 * Use these for non-hot-path timing (API timestamps, latency tracking).
 * For hot path, use TSC-based timing from infra/tsc_timer.h.
 */

#include <chrono>
#include <cstdint>

namespace adapter {

/**
 * Get current time in microseconds (monotonic).
 * Use for latency measurements.
 */
[[nodiscard]] inline uint64_t now_us() {
    return static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::microseconds>(
        std::chrono::steady_clock::now().time_since_epoch()).count());
}

/**
 * Get current time in milliseconds (wall clock).
 * Use for exchange API timestamps that need real time.
 */
[[nodiscard]] inline uint64_t now_ms() {
    return static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::milliseconds>(
        std::chrono::system_clock::now().time_since_epoch()).count());
}

}  // namespace adapter