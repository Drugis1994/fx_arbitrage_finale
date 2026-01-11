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
 * Calibration takes ~250ms to ensure accuracy.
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

/**
 * Get nanoseconds per cycle (float, for deferred conversion).
 */
double tsc_ns_per_cycle(void);

/**
 * Get fixed-point Q32.32 nanoseconds per cycle.
 * Use: ns = (cycles * tsc_ns_per_cycle_q32_get()) >> 32
 */
uint64_t tsc_ns_per_cycle_q32_get(void);

#ifdef __cplusplus
}

// =============================================================================
// INLINE TSC FOR HOT PATH (C++ only)
// =============================================================================
// These inline functions bypass function call overhead for maximum performance.
// Requires tsc_init() called at startup.

// Exported fixed-point conversion factor (set by tsc_init)
extern uint64_t g_tsc_ns_per_cycle_q32;

/**
 * Inline TSC read (~2-3ns vs ~5ns for tsc_now())
 * Serialized read to prevent reordering around timestamp capture.
 */
[[gnu::always_inline]] inline uint64_t tsc_cycles() {
#if defined(__x86_64__) || defined(_M_X64)
    uint32_t lo, hi;
    __asm__ __volatile__ (
        "lfence\n\t"
        "rdtscp\n\t"
        "lfence\n\t"
        : "=a"(lo), "=d"(hi)
        :
        : "rcx", "memory");
    return ((uint64_t)hi << 32) | lo;
#elif defined(__aarch64__) || defined(_M_ARM64)
    uint64_t val;
    __asm__ __volatile__ ("isb\n\tmrs %0, cntvct_el0" : "=r"(val) :: "memory");
    return val;
#endif
}

/**
 * Inline TSC to nanoseconds conversion using fixed-point math.
 * ~2ns (integer shift) vs ~5ns (float multiply in tsc_to_ns)
 */
[[gnu::always_inline]] inline uint64_t tsc_to_ns_fast(uint64_t cycles) {
    // Q32.32 fixed-point: 128-bit multiply then shift right 32 bits.
    // Avoids overflow for long-running uptime.
    __uint128_t prod = static_cast<__uint128_t>(cycles) *
                       static_cast<__uint128_t>(g_tsc_ns_per_cycle_q32);
    return static_cast<uint64_t>(prod >> 32);
}

/**
 * Ultra-fast monotonic nanoseconds (~4-5ns total).
 * Combines inline TSC read + fixed-point conversion.
 *
 * IMPORTANT: Only use after tsc_init() has been called.
 * Does NOT check tsc_available() for speed - caller must ensure init.
 */
[[gnu::always_inline]] inline uint64_t mono_ns_fast() {
    return tsc_to_ns_fast(tsc_cycles());
}

#endif
