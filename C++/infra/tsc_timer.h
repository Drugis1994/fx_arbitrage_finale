#pragma once

#include <stdint.h>
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

/**
 * TSC (Time Stamp Counter) Based Timing
 *
 * Purpose: Ultra-low overhead timestamp using CPU cycle counters
 *
 * Performance Comparison:
 * - RDTSC/CNTVCT:    ~5-10ns   (this implementation)
 * - clock_gettime(): ~20-50ns  (4x slower)
 * - gettimeofday():  ~50-200ns (10x slower)
 *
 * Platform Support:
 * - x86/x64: RDTSC instruction (serializing version: RDTSCP)
 * - ARM64:   CNTVCT_EL0 register (Apple Silicon, ARMv8)
 * - macOS:   mach_absolute_time() as fallback
 *
 * Critical Rules:
 * 1. Call tsc_init() once at startup (calibrates frequency)
 * 2. TSC frequency is constant on modern CPUs (invariant TSC)
 * 3. DO NOT use across sleep/hibernate (TSC may reset)
 * 4. Suitable for relative timing (deltas), not wall clock
 *
 * Example Usage:
 *   tsc_init();  // Calibrate once
 *
 *   uint64_t start = tsc_now();
 *   // ... operation ...
 *   uint64_t end = tsc_now();
 *   uint64_t elapsed_ns = tsc_to_ns(end - start);
 */

/**
 * Initialize TSC timer (calibrate frequency against wall clock).
 *
 * Must be called once at startup before using other functions.
 * Calibration takes ~100ms to ensure accuracy.
 *
 * Returns:
 * - 0 on success
 * - -1 on failure (TSC not available or calibration failed)
 */
int tsc_init(void);

/**
 * Get current TSC value (CPU cycles).
 *
 * Returns:
 * - Current cycle count (monotonically increasing)
 * - Platform-specific implementation:
 *   - x86: RDTSCP (serializing, prevents reordering)
 *   - ARM: CNTVCT_EL0 or mach_absolute_time()
 *
 * Typical latency: 5-10ns (200x faster than clock_gettime)
 */
uint64_t tsc_now(void);

/**
 * Convert TSC cycles to nanoseconds.
 *
 * Uses calibrated frequency from tsc_init().
 *
 * Example:
 *   uint64_t delta_cycles = end - start;
 *   uint64_t delta_ns = tsc_to_ns(delta_cycles);
 */
uint64_t tsc_to_ns(uint64_t cycles);

/**
 * Convert nanoseconds to TSC cycles.
 *
 * Useful for timeouts or delay calculations.
 *
 * Example:
 *   uint64_t timeout_cycles = ns_to_tsc(1000000);  // 1ms
 *   uint64_t deadline = tsc_now() + timeout_cycles;
 */
uint64_t ns_to_tsc(uint64_t ns);

/**
 * Get TSC frequency in Hz.
 *
 * Returns:
 * - Calibrated frequency (e.g., 3000000000 for 3GHz)
 * - 0 if tsc_init() not called yet
 */
uint64_t tsc_frequency_hz(void);

/**
 * Check if TSC is available and calibrated.
 *
 * Returns:
 * - true if tsc_init() succeeded and TSC is usable
 * - false otherwise
 */
bool tsc_available(void);

/**
 * Get overhead of tsc_now() call itself (in cycles).
 *
 * Useful for compensating measurement overhead in tight loops.
 *
 * Returns:
 * - Typical overhead in cycles (usually 15-30 cycles)
 */
uint64_t tsc_overhead_cycles(void);

#ifdef __cplusplus
}
#endif
