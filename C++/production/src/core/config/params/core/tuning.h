#pragma once

#include <cstddef>
#include <cstdint>

namespace params {

// =============================================================================
// TUNING - Performance tuning (avansert)
// =============================================================================

namespace tuning {
    // Spinlock/polling - reduced from 10000 to avoid CPU burn (2024-12-31)
    constexpr int    PRODUCER_SPIN_LIMIT     = 4096;
    constexpr int    VERSION_SPIN_LIMIT      = 4000;    // Venue book consistency (was 10000)
    constexpr int    SEQLOCK_MAX_SPINS       = 4000;    // ~8us at 2ns per pause (was 10000)
    constexpr int    SEQLOCK_READ_RETRY_LIMIT = 10;     // Max seqlock read retries for matrix snapshot
    constexpr int    ATOMIC_BACKOFF_SPINS    = 16;
    constexpr int    BALANCE_READ_SPINS      = 100;     // Max read spins for balance cache

    // Order executor spin phases (multi-phase busy-wait for fill events)
    constexpr int    ORDER_EXECUTOR_TIGHT_SPINS   = 50;      // Phase 1: tight spin iterations
    constexpr int    ORDER_EXECUTOR_PHASE2A_LIMIT = 100;     // Phase 2a: single PAUSE iterations
    constexpr int    ORDER_EXECUTOR_PHASE2B_LIMIT = 2000;    // Phase 2b: multiple PAUSE iterations
    constexpr int    ORDER_EXECUTOR_PHASE2B_PAUSES= 10;      // Phase 2b: PAUSE instruction count
    constexpr int    ORDER_EXECUTOR_PHASE3_PAUSES = 50;      // Phase 3: deep sleep PAUSE count

    // Unwind executor spinning limits (seqlock-style waiting)
    constexpr int    UNWIND_MAX_SPIN              = 64;      // Max spin iterations before pause; LEGACY / UNUSED (async/burst only)
    constexpr int    UNWIND_MAX_PAUSE             = 128;     // Max pause iterations before yield; LEGACY / UNUSED (async/burst only)
    constexpr int    CPU_PAUSE_INSTRUCTION_COUNT  = 8;       // Number of CPU pause instructions per backoff iteration
    constexpr int    IDLE_COUNT_OVERFLOW_ADD      = 1000;    // Overflow protection threshold for idle counters; LEGACY / UNUSED (async/burst only)

    // Adaptive CPU Backoff (Main Event Loop)
    // Multi-tier backoff for CPU efficiency during idle periods
    constexpr uint32_t ADAPTIVE_BACKOFF_TIER1    = 1024;   // 0-1023: aggressive spin with pause
    constexpr uint32_t ADAPTIVE_BACKOFF_TIER2    = 4096;   // 1024-4095: sched_yield()
    constexpr uint32_t ADAPTIVE_BACKOFF_MAX      = 4096;   // Cap counter (no sleep in HFT mode)

    // Batch processing
    constexpr int    POLL_CHUNK_SIZE         = 512;
    constexpr size_t POLL_MAX_BATCHES_SYNC   = 4;       // Bound runtime_poll batches per loop
    // Backlog coalescing (capacity / divisor)
    constexpr size_t TICK_COALESCE_DIVISOR   = 4;
    constexpr size_t RESULT_COALESCE_DIVISOR = 2;
    // Depth resubscribe health (adapter_state)
    constexpr uint32_t DEPTH_MISS_RESUBSCRIBE_AFTER = 3;   // Consecutive misses before resubscribe
    constexpr uint32_t DEPTH_MISS_RESUBSCRIBE_STRIDE = 5;  // Resubscribe every N misses after threshold
    constexpr uint32_t DEPTH_RESUBSCRIBE_MAX_ATTEMPTS = 3; // Max resubscribe attempts per instrument
    constexpr uint32_t DEPTH_MISS_PRUNE_AFTER = 50;        // Total misses before pruning depth
    // SIMD batch size: 8 for AVX2/AVX-512/NEON (2024-12-31)
#if defined(__AVX512F__)
    constexpr int    SIMD_BATCH_SIZE         = 8;       // AVX-512: 8 doubles
#elif defined(__AVX2__) || defined(__ARM_NEON) || defined(__aarch64__)
    constexpr int    SIMD_BATCH_SIZE         = 8;       // AVX2/NEON: 4 doubles x 2 regs
#else
    constexpr int    SIMD_BATCH_SIZE         = 4;       // SSE: 2 doubles x 2 regs
#endif
    constexpr int    STATS_BATCH_SIZE        = 64;      // Stats update batch
    constexpr int    STATS_SAMPLE_RATE       = 64;      // Update detailed stats 1/N times; LEGACY / UNUSED
    constexpr int    ORDER_STATS_BATCH_SIZE  = 32;      // Order send stats flush interval

    // Highwater update frequency (bitmask, power of 2 - 1)
    constexpr int    HW_TICK_UPDATE_MASK     = 127;     // Every 128 ticks; LEGACY / UNUSED
    constexpr int    HW_RESULT_UPDATE_MASK   = 63;      // Every 64 results
    constexpr int    CONNECTION_CHECK_MASK   = 1023;    // Every ~1000 messages; LEGACY / UNUSED
    constexpr uint64_t STATS_SAMPLE_MASK     = 63;      // Update every 64 ticks
    constexpr int    RESULT_HIGHWATER_MASK   = 31;      // Result highwater sampling every 32 results

    // Logging thresholds
    constexpr int    WS_MESSAGE_LOG_THRESHOLD= 10000;   // Log every N messages
    constexpr int    WS_MESSAGE_LOG_FIRST_N  = 5;       // Always log first N messages
    constexpr int    WS_SUB_PROGRESS_LOG_EVERY = 5;     // Log subscription progress every N messages
    constexpr int    ATOMIC_BATCH_SIZE       = 256;     // Batch atomic operations every N messages

    // Bitmap operations (for 64-bit word-based bitmaps)
    constexpr int      BITMAP_WORD_SHIFT     = 6;       // log2(64) for word index calculation
    constexpr uint64_t BITMAP_WORD_MASK      = 63;      // 64-1 for bit position within word

    // SIMD validity masks (returned from simd_tri_simulate_*x functions)
    constexpr uint32_t SIMD_4X_ALL_VALID     = 0xF;     // All 4 lanes valid (0b1111)
    constexpr uint32_t SIMD_8X_ALL_VALID     = 0xFF;    // All 8 lanes valid (0b11111111)

    // Prefetch thresholds
    constexpr int    PREFETCH_L1_THRESHOLD   = 50;      // n_ccy < 50
    constexpr int    PREFETCH_L2_THRESHOLD   = 100;     // n_ccy < 100
    constexpr int    PREFETCH_DEPTH_1        = 11;      // 4x batch prefetch depth
    constexpr int    PREFETCH_DEPTH_2        = 15;      // Deep prefetch depth
    constexpr int    PREFETCH_DEPTH_3        = 12;      // Index prefetch depth; LEGACY / UNUSED
    constexpr int    PREFETCH_ROUTE_OFFSET_NEAR = 8;    // Route prefetch distance (near)
    constexpr int    PREFETCH_ROUTE_OFFSET_FAR  = 12;   // Route prefetch distance (far)
    constexpr int    PREFETCH_DEPTH_8X       = 23;      // 8x batch prefetch depth
    constexpr int    PREFETCH_8X_DISTANCE    = 16;      // k+16 ahead for 8x batches (2 * SIMD_BATCH_SIZE)

    // Idle backoff
    constexpr int    IDLE_BACKOFF_SLEEP_NS   = 0;       // Disable nanosleep in hot loop

    // Thread warmup iterations
    constexpr int    CACHE_WARMUP_ITERATIONS = 1000;    // Iterations to warm CPU caches at thread start; LEGACY / UNUSED (async/burst only)

    // Memory pool pressure threshold
    constexpr int    POOL_LOW_WATER_DIVISOR = 10;       // Pool low if available < capacity/divisor

    // Thread role numbering
    constexpr int    ENGINE_THREAD_ROLE     = 1;       // cpu_affinity engine role
    constexpr int    IO_THREAD_ROLE_BASE     = 3;       // 0=ingestion, 1=engine, 2=execution, 3+=IO

    constexpr int    TSC_OVERHEAD_ITERATIONS = 1000;    // Samples to measure tsc_now() overhead

    // Epsilon values
    constexpr double PRICE_CHANGE_EPSILON    = 1e-6;    // Skip eval if change < this
    constexpr double FLOAT_COMPARE_EPSILON   = 1e-12;   // Floating point comparison
    constexpr double ZERO_TOLERANCE          = 1e-9;    // Effectively zero
    constexpr double MIN_EDGE_THRESHOLD      = 1e-9;    // Minimum edge threshold
    constexpr double MIN_PRICE_THRESHOLD     = 1e-8;    // Minimum price threshold
    constexpr double TICK_EPSILON            = 0.5;     // Tick size epsilon
    constexpr double FP_EPSILON              = 1e-9;    // Floating point epsilon
    constexpr double INVALID_COST            = -1e308;  // Invalid cost sentinel (fast-math safe)

    // Binary search (depth simulation)
    constexpr int    MAX_SEARCH_ITERATIONS   = 20;      // LEGACY / UNUSED
    constexpr double SEARCH_TOLERANCE        = 0.01;    // 1% convergence; LEGACY / UNUSED

    // Step size rounding tolerance
    constexpr double STEP_SIZE_ROUNDING_TOL  = 0.001;   // 0.1% tolerance for step size rounding

    // Cache line sizes
    constexpr size_t ORDER_EVENT_ALIGNMENT    = 64;     // Keep OrderEvent size at 192 bytes
    constexpr size_t RESULT_ALIGNMENT         = 64;     // Keep result_t size at 64 bytes
#if defined(__APPLE__) && defined(__aarch64__)
    constexpr size_t CACHE_LINE              = 128;     // Apple Silicon
#else
    constexpr size_t CACHE_LINE              = 64;      // x86_64 / ARM
#endif

    // Compression (WebSocket)
    constexpr int    ZLIB_LEVEL              = 1;       // Fastest
    constexpr int    ZLIB_MEM_LEVEL          = 4;       // Low memory

    // Memory allocation
    constexpr size_t HUGE_PAGE_SIZE          = 2 * 1024 * 1024;    // 2MB
    constexpr size_t HUGE_PAGE_THRESHOLD     = 2 * 1024 * 1024;    // Use huge pages for >= 2MB
    constexpr size_t THP_THRESHOLD           = 512 * 1024;         // Use THP advice for >= 512KB
    constexpr size_t MLOCK_THRESHOLD         = 128 * 1024;         // Use mlock for >= 128KB on macOS

    // Hash constants (FNV-1a)
    constexpr uint64_t FNV_OFFSET            = 14695981039346656037ULL;
    constexpr uint64_t FNV_PRIME             = 1099511628211ULL;

    // BPS scale
    constexpr double BPS_SCALE               = 10000.0;
    constexpr double PERCENT_TO_BPS          = 100.0;   // Fee percent to BPS (0.26% -> 26 bps)

    // RTT histogram bucket thresholds (milliseconds)
    // Buckets: <1ms, <2ms, <5ms, <10ms, <25ms, <50ms, <100ms, <500ms, >=500ms
    constexpr double RTT_BUCKET_THRESHOLDS_MS[] = {1.0, 2.0, 5.0, 10.0, 25.0, 50.0, 100.0, 500.0, 1e9};

    // HFT latency histogram bucket thresholds (nanoseconds)
    // Buckets: <50ns, <100ns, <250ns, <500ns, <1µs, <5µs, <1ms, >=1ms
    constexpr uint64_t LATENCY_BUCKET_THRESHOLDS_NS[] = {50, 100, 250, 500, 1000, 5000, 1000000};
    constexpr int LATENCY_BUCKET_COUNT = 8;

    // Tick latency histogram buckets (nanoseconds) for metrics_exporter
    // Buckets: <50ns, <100ns, <200ns, <500ns, <1µs, <2µs, <5µs, <10µs, >=10µs
    constexpr uint64_t TICK_LATENCY_BUCKET_NS[] = {50, 100, 200, 500, 1000, 2000, 5000, 10000};
    constexpr int TICK_LATENCY_BUCKET_COUNT = 8;

    // Order latency histogram buckets (nanoseconds) for metrics_exporter
    // Buckets: <1ms, <5ms, <10ms, <50ms, <100ms, <500ms, <1s, <5s, >=5s
    constexpr uint64_t ORDER_LATENCY_BUCKET_NS[] = {1000000, 5000000, 10000000, 50000000, 100000000, 500000000, 1000000000, 5000000000ULL};
    constexpr int ORDER_LATENCY_BUCKET_COUNT = 8;

    // Percentile calculation targets
    constexpr int PERCENTILE_P50             = 50;
    constexpr int PERCENTILE_P90             = 90;
    constexpr int PERCENTILE_P99             = 99;
    constexpr int PERCENTILE_P100            = 100;

    // Storage scale factors for internal representations
    constexpr double   MICROS_SCALE          = 1000000.0;    // USD to micros (PnL tracking); LEGACY / UNUSED (async/burst only)
    constexpr int64_t  MICROS_SCALE_INT      = 1000000;      // Integer version; LEGACY / UNUSED (async/burst only)
    constexpr double   X100_SCALE            = 100.0;        // Slippage/PnL x100 storage
    constexpr int64_t  X100_SCALE_INT        = 100;          // Integer version for x100 storage; LEGACY / UNUSED (async/burst only)
    constexpr double   X1000_SCALE           = 1000.0;       // Fill ratio x1000 storage; LEGACY / UNUSED (async/burst only)
    constexpr int64_t  X1000_SCALE_INT       = 1000;         // Integer version for x1000 storage; LEGACY / UNUSED
    constexpr double   X1E8_SCALE            = 1e8;          // Edge precision (sub-bps accuracy)
    constexpr int64_t  X1E8_SCALE_INT        = 100000000;    // Integer version for x1e8 storage; LEGACY / UNUSED
    constexpr double   PERCENTAGE_SCALE      = 100.0;        // Fraction to percentage conversion

    // Fee validation thresholds
    constexpr double   FEE_MULT_CONFIGURED_THRESHOLD = 0.999999;  // Fee multiplier "configured" detection

    // Depth simulation tolerances (stricter than general ZERO_TOLERANCE)
    constexpr double   DEPTH_ZERO_TOLERANCE  = 1e-12;        // Minimum qty threshold in depth simulation

    // Memory size conversions
    constexpr size_t   BYTES_PER_KB          = 1024;
    constexpr size_t   BYTES_PER_MB          = 1024 * 1024;
    constexpr size_t   BYTES_PER_GB          = 1024 * 1024 * 1024; // LEGACY / UNUSED

    // Fixed-point arithmetic scales
    constexpr double   Q32_SCALE             = 4294967296.0;  // 2^32 for Q32.32 fixed-point
    constexpr uint64_t Q32_SCALE_INT         = 4294967296ULL; // Integer version; LEGACY / UNUSED
}

} // namespace params
