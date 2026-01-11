#include "tsc_timer.h"
#include "core/config/params.h"
#include <time.h>
#include <stdio.h>
#include <stdint.h>
#include <stdbool.h>

// Platform-specific includes
#ifdef __APPLE__
#include <mach/mach_time.h>
#endif

// ============================================================================
// PLATFORM-SPECIFIC TSC READING
// ============================================================================

#if defined(__x86_64__) || defined(_M_X64)
// x86-64: Use RDTSCP (serializing version of RDTSC)

static inline uint64_t read_tsc(void) {
    uint32_t lo, hi;
    // RDTSCP: Read TSC and processor ID (serializing) with fences to prevent reordering
    __asm__ __volatile__ (
        "lfence\n\t"
        "rdtscp\n\t"
        "lfence\n\t"
        : "=a"(lo), "=d"(hi)
        :
        : "rcx", "memory"  // RDTSCP also writes to ECX (processor ID)
    );
    return ((uint64_t)hi << 32) | lo;
}

#elif defined(__aarch64__) || defined(_M_ARM64)
// ARM64: Use CNTVCT_EL0 (virtual counter)

static inline uint64_t read_tsc(void) {
    uint64_t val;
    __asm__ __volatile__ ("isb\n\tmrs %0, cntvct_el0" : "=r"(val) :: "memory");
    return val;
}

#else
#error "TSC not supported on this architecture"
#endif

// ============================================================================
// CALIBRATION & STATE
// ============================================================================

static struct {
    bool initialized;
    uint64_t frequency_hz;     // TSC frequency in Hz
    double cycles_per_ns;      // Conversion factor
    double ns_per_cycle;       // Inverse conversion
    uint64_t overhead_cycles;  // tsc_now() call overhead
    uint64_t ns_per_cycle_q32; // Fixed-point Q32.32 for fast inline conversion
} g_tsc = {};

// Exported for inline access from hot path (set during tsc_init)
// Usage: ns = (cycles * g_tsc_ns_per_cycle_q32) >> 32
uint64_t g_tsc_ns_per_cycle_q32 = 0;

// Get wall clock time in nanoseconds
static uint64_t wallclock_ns(void) {
#ifdef __APPLE__
    // macOS: Use mach_absolute_time() for high-res clock
    static mach_timebase_info_data_t timebase = {};
    if (timebase.denom == 0) {
        mach_timebase_info(&timebase);
    }
    uint64_t abs_time = mach_absolute_time();
    return abs_time * timebase.numer / timebase.denom;
#else
    // Linux/POSIX: Use CLOCK_MONOTONIC
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * params::timing::NS_PER_SEC + (uint64_t)ts.tv_nsec;
#endif
}

// Calibrate TSC frequency against wall clock
static int calibrate_tsc_frequency(void) {
    // Calibrate over >=200ms for accuracy
    const uint64_t calibration_ns = params::timing::TSC_CALIBRATION_NS;

    uint64_t wall_start = wallclock_ns();
    uint64_t tsc_start = read_tsc();

    // Busy-wait for calibration period
    uint64_t wall_now;
    do {
        wall_now = wallclock_ns();
    } while ((wall_now - wall_start) < calibration_ns);

    uint64_t tsc_end = read_tsc();
    uint64_t wall_end = wall_now;

    uint64_t tsc_delta = tsc_end - tsc_start;
    uint64_t wall_delta = wall_end - wall_start;

    if (tsc_delta == 0 || wall_delta == 0) {
        return -1;  // Calibration failed
    }

    // Calculate frequency: cycles / seconds
    g_tsc.frequency_hz = (tsc_delta * params::timing::NS_PER_SEC) / wall_delta;
    g_tsc.cycles_per_ns = (double)tsc_delta / (double)wall_delta;
    g_tsc.ns_per_cycle = (double)wall_delta / (double)tsc_delta;

    // Fixed-point Q32.32: multiply by 2^32 for integer-only conversion
    // Hot path: ns = (cycles * ns_per_cycle_q32) >> 32
    g_tsc.ns_per_cycle_q32 = (uint64_t)(g_tsc.ns_per_cycle * params::tuning::Q32_SCALE);
    g_tsc_ns_per_cycle_q32 = g_tsc.ns_per_cycle_q32;  // Export for inline access

    return 0;
}

// Measure tsc_now() overhead
static void measure_overhead(void) {
    const int iterations = params::tuning::TSC_OVERHEAD_ITERATIONS;
    const int trials = 8;
    uint64_t best = UINT64_MAX;

    for (int t = 0; t < trials; ++t) {
        uint64_t start = read_tsc();
        for (int i = 0; i < iterations; i++) {
            __asm__ __volatile__ ("" ::: "memory");  // Prevent optimization
            (void)read_tsc();
        }
        uint64_t end = read_tsc();
        uint64_t avg = (end - start) / iterations;
        if (avg < best) {
            best = avg;
        }
    }

    g_tsc.overhead_cycles = (best == UINT64_MAX) ? 0 : best;
}

// ============================================================================
// PUBLIC API
// ============================================================================

int tsc_init(void) {
    if (g_tsc.initialized) {
        return 0;  // Already initialized
    }

    // Calibrate frequency
    if (calibrate_tsc_frequency() != 0) {
        fprintf(stderr, "TSC calibration failed\n");
        return -1;
    }

    // Measure overhead
    measure_overhead();

    g_tsc.initialized = true;

    // Print calibration results
    printf("TSC initialized:\n");
    printf("  Frequency: %.2f GHz\n",
           g_tsc.frequency_hz / static_cast<double>(params::timing::NS_PER_SEC));
    if (g_tsc.overhead_cycles == 0) {
        printf("  Overhead: INVALID (0 cycles)\n");
    } else {
        printf("  Overhead: %llu cycles (~%.1f ns)\n",
               g_tsc.overhead_cycles,
               g_tsc.overhead_cycles * g_tsc.ns_per_cycle);
    }

    return 0;
}

uint64_t tsc_now(void) {
    return read_tsc();
}

uint64_t tsc_to_ns(uint64_t cycles) {
    if (!g_tsc.initialized) {
        return 0;
    }
    return (uint64_t)((double)cycles * g_tsc.ns_per_cycle);
}

uint64_t ns_to_tsc(uint64_t ns) {
    if (!g_tsc.initialized) {
        return 0;
    }
    return (uint64_t)((double)ns * g_tsc.cycles_per_ns);
}

uint64_t tsc_frequency_hz(void) {
    return g_tsc.frequency_hz;
}

bool tsc_available(void) {
    return g_tsc.initialized;
}

uint64_t tsc_overhead_cycles(void) {
    return g_tsc.overhead_cycles;
}

double tsc_ns_per_cycle(void) {
    return g_tsc.ns_per_cycle;
}

uint64_t tsc_ns_per_cycle_q32_get(void) {
    return g_tsc.ns_per_cycle_q32;
}
