# Kraken Adapter Baseline

**Date:** 2026-01-10
**Commit:** `411420154cdf3a49054cfb1cc49a6c67cd1df8a2`

## Build Configuration

```bash
cmake -B build-production \
  -DBUILD_PROFILE=PRODUCTION \
  -DBUILD_BENCHMARKS=ON \
  -DBUILD_TESTS=OFF

cmake --build build-production --target kraken_ws_replay_bench -j8
```

Build Profile: **PRODUCTION** (LTO enabled, NDEBUG, -O3, -ffast-math)
Platform: **ARM64 (Apple Silicon)**

## Benchmark Command

```bash
./build-production/kraken_ws_replay_bench 1000000 50000
```

- **Iterations:** 1,000,000 messages
- **Warmup:** 50,000 messages
- **Message corpus:** 8 sample messages (v1 spread, v1 trade, v2 ticker, v2 trade, v2 book snapshot, v2 book update)

## Baseline Results

| Metric | Value |
|--------|-------|
| **Throughput** | 3,565,905 msgs/s |
| **CPU** | 98.9% |

### Latency (from raw TSC samples, no histogram buckets)

| Percentile | Latency (ns) |
|------------|--------------|
| p50 | 250 |
| p90 | 334 |
| p99 | 417 |
| p99.9 | 750 |

### Allocations

| Metric | Value |
|--------|-------|
| allocs/msg | 0.0000 |
| bytes/msg | 0.00 |

### Callbacks Fired (per 1M messages)

| Callback | Count |
|----------|-------|
| quotes | 500,000 |
| trades | 250,000 |
| depth | 250,000 |

## Notes

1. **Zero allocations** per message on the hot path - excellent baseline!
2. The p99.9 tail latency (~750ns) may be from:
   - simdjson DOM parsing overhead
   - ISO8601 timestamp parsing
   - Symbol cache lookups
3. This benchmark measures `handle_ws_message()` only (parsing + callbacks), not network I/O.

## Target Improvements

After implementing fixes 1-6:

| Metric | Baseline | Target | Improvement |
|--------|----------|--------|-------------|
| p50 | 250ns | ~150ns | ~40% |
| p99 | 417ns | ~250ns | ~40% |
| p99.9 | 750ns | ~400ns | ~45% |
| msgs/s | 3.5M | ~5M | ~40% |

Key changes expected:
- Fix 1 (quadruple re-parsing): N/A for public WS, but critical for private WS
- Fix 2 (DOM → ondemand): Major improvement
- Fix 3 (fast ISO8601): Moderate improvement
- Fix 5 (lazy checksum): Minor improvement on non-checksum messages
