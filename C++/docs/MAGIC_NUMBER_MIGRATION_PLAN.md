# Magic Number Migration Plan

**Objective**: Move all hardcoded magic numbers from Run.cpp and execution modules into `config/params.h` without breaking the build.

**Strategy**: Incremental migration with build verification after each step.

---

## Phase 1: Add Missing Constants to params.h (NO CODE CHANGES)

### Step 1.1: Add Execution Timing Constants

**Location**: `params.h` - Add to `namespace timing {}`

```cpp
namespace timing {
    // ... existing constants ...

    // Triangle/Burst Execution Timeouts
    constexpr uint64_t LEG_ORDER_TIMEOUT_NS      = 500'000'000ULL;     // 500ms per leg
    constexpr uint64_t BURST_TOTAL_TIMEOUT_NS    = 2'000'000'000ULL;   // 2s total burst timeout
    constexpr uint64_t UNWIND_URGENT_AFTER_NS    = 500'000'000ULL;     // 500ms → HIGH urgency
    constexpr uint64_t UNWIND_CRITICAL_AFTER_NS  = 2'000'000'000ULL;   // 2s → CRITICAL urgency
    constexpr uint64_t UNWIND_ORDER_TIMEOUT_NS   = 5'000'000'000ULL;   // 5s per unwind order

    // Logging & Statistics Intervals
    constexpr uint64_t STATS_PRINT_INTERVAL_NS   = 5'000'000'000ULL;   // 5s stats printing
    constexpr uint64_t BALANCE_LOG_INTERVAL_NS   = 60'000'000'000ULL;  // 60s balance logging
    constexpr uint64_t PAIR_ARB_LOG_COOLDOWN_NS  = 1'000'000'000ULL;   // 1s pair arb log cooldown

    // Balance Cache Intervals
    constexpr uint64_t BALANCE_MIN_FETCH_NS      = 1'000'000'000ULL;   // 1s min between fetches
    constexpr uint64_t BALANCE_RATE_LIMIT_NS     = 5'000'000'000ULL;   // 5s rate limit backoff
    constexpr uint64_t BALANCE_STALE_THRESHOLD_NS = 10'000'000'000ULL; // 10s stale threshold

    // Depth Staleness
    constexpr uint64_t DEPTH_MAX_AGE_NS          = 50'000'000ULL;      // 50ms depth staleness
    constexpr uint64_t DEPTH_STALE_WARN_NS       = 100'000'000ULL;     // 100ms warning threshold
}
```

**Verification**: Build should succeed with no changes to behavior.

```bash
ninja -C build-production run_bot
# Expected: Success, no errors
```

---

### Step 1.2: Add Adaptive Backoff Constants

**Location**: `params.h` - Add to `namespace tuning {}`

```cpp
namespace tuning {
    // ... existing constants ...

    // Adaptive CPU Backoff (Main Event Loop)
    // Multi-tier backoff for CPU efficiency during idle periods
    constexpr uint32_t ADAPTIVE_BACKOFF_TIER1    = 64;     // 0-63: aggressive spin with pause
    constexpr uint32_t ADAPTIVE_BACKOFF_TIER2    = 256;    // 64-255: sched_yield()
    constexpr uint32_t ADAPTIVE_BACKOFF_MAX      = 1024;   // 256+: nanosleep (cap counter)
}
```

**Verification**: Build only, no runtime changes yet.

```bash
ninja -C build-production run_bot
# Expected: Success
```

---

### Step 1.3: Add Triangle/Pair Arb Execution Config Defaults

**Location**: `params.h` - Add to `namespace risk {}`

```cpp
namespace risk {
    // ... existing constants ...

    // Triangle Sequential Execution Defaults
    constexpr double TRI_MIN_EDGE_BPS            = 5.0;    // Minimum edge for triangle
    constexpr double TRI_TARGET_NOTIONAL_USD     = 1000.0; // Target triangle size
    constexpr double TRI_MIN_NOTIONAL_USD        = 10.0;   // Minimum viable triangle
    constexpr double TRI_MAX_EDGE_BPS            = 500.0;  // Sanity check threshold

    // Pair Arb Execution Defaults
    constexpr double PAIR_MIN_EDGE_BPS           = 3.0;    // Minimum edge for pair arb
    constexpr double PAIR_MAX_SLIP_BPS           = 50.0;   // Max slippage for pair arb
    constexpr double PAIR_MAX_NOTIONAL_USD       = 1000.0; // Max per-leg pair arb size
}
```

**Verification**: Build only.

```bash
ninja -C build-production run_bot
# Expected: Success
```

---

## Phase 2: Replace Usage in Run.cpp (INCREMENTAL, WITH VERIFICATION)

### Step 2.1: Replace Timing Constants in Run.cpp

**File**: `apps/Run.cpp`

**Changes**:

#### Line 452-453 (Burst Config)
```cpp
// BEFORE:
burst_cfg.leg_timeout_ns = 500000000ULL;   // 500ms per leg
burst_cfg.burst_timeout_ns = 2000000000ULL; // 2s total timeout

// AFTER:
burst_cfg.leg_timeout_ns = params::timing::LEG_ORDER_TIMEOUT_NS;
burst_cfg.burst_timeout_ns = params::timing::BURST_TOTAL_TIMEOUT_NS;
```

#### Line 467-469 (Unwind Config)
```cpp
// BEFORE:
unwind_cfg.urgent_after_ns = 500000000ULL;    // 500ms → HIGH urgency
unwind_cfg.critical_after_ns = 2000000000ULL; // 2s → CRITICAL urgency
unwind_cfg.order_timeout_ns = 5000000000ULL;  // 5s per order

// AFTER:
unwind_cfg.urgent_after_ns = params::timing::UNWIND_URGENT_AFTER_NS;
unwind_cfg.critical_after_ns = params::timing::UNWIND_CRITICAL_AFTER_NS;
unwind_cfg.order_timeout_ns = params::timing::UNWIND_ORDER_TIMEOUT_NS;
```

#### Line 680 (Stats Interval)
```cpp
// BEFORE:
const uint64_t stats_interval_ns = 5000000000ULL;  // 5 seconds

// AFTER:
const uint64_t stats_interval_ns = params::timing::STATS_PRINT_INTERVAL_NS;
```

#### Line 827 (Balance Log Interval)
```cpp
// BEFORE:
const uint64_t log_interval_ns = 60000000000ULL;  // 60s

// AFTER:
const uint64_t log_interval_ns = params::timing::BALANCE_LOG_INTERVAL_NS;
```

#### Line 873 (Pair Arb Cooldown)
```cpp
// BEFORE:
const uint64_t pair_arb_print_cooldown_ns = 1000000000ULL;  // 1 second cooldown

// AFTER:
const uint64_t pair_arb_print_cooldown_ns = params::timing::PAIR_ARB_LOG_COOLDOWN_NS;
```

**Verification**:
```bash
ninja -C build-production run_bot
./build-production/run_bot --help  # Smoke test
# Expected: Success, identical behavior
```

---

### Step 2.2: Replace Backoff Constants in Run.cpp

**File**: `apps/Run.cpp`, lines 685-687

```cpp
// BEFORE:
const uint32_t BACKOFF_TIER1 = 64;          // 0-63: aggressive spin with pause
const uint32_t BACKOFF_TIER2 = 256;         // 64-255: sched_yield()
const uint32_t BACKOFF_MAX = 1024;          // 256+: nanosleep (cap counter)

// AFTER:
const uint32_t BACKOFF_TIER1 = params::tuning::ADAPTIVE_BACKOFF_TIER1;
const uint32_t BACKOFF_TIER2 = params::tuning::ADAPTIVE_BACKOFF_TIER2;
const uint32_t BACKOFF_MAX = params::tuning::ADAPTIVE_BACKOFF_MAX;
```

**Verification**:
```bash
ninja -C build-production run_bot
# Expected: Success
```

---

### Step 2.3: Replace Triangle Signal Bridge Config (Run.cpp:600-602)

**File**: `apps/Run.cpp`

```cpp
// BEFORE (lines 600-602):
bridge_cfg.min_edge_bps = 5.0;
bridge_cfg.target_notional_usd = 1000.0;

// AFTER:
bridge_cfg.min_edge_bps = params::risk::TRI_MIN_EDGE_BPS;
bridge_cfg.target_notional_usd = params::risk::TRI_TARGET_NOTIONAL_USD;
```

**Verification**:
```bash
ninja -C build-production run_bot
# Expected: Success
```

---

## Phase 3: Replace Balance Cache Constants

### Step 3.1: Update balance_cache.cpp Initialization

**File**: `trading/risk/balance_cache.cpp`

**Expected location**: Look for initialization of config defaults (likely in `balance_cache_init()`)

**Changes**:
```cpp
// BEFORE (hypothetical - need to verify actual code):
config.min_fetch_interval_ns = 1000000000ULL;   // 1s
config.rate_limit_backoff_ns = 5000000000ULL;   // 5s
config.stale_threshold_ns = 10000000000ULL;     // 10s

// AFTER:
config.min_fetch_interval_ns = params::timing::BALANCE_MIN_FETCH_NS;
config.rate_limit_backoff_ns = params::timing::BALANCE_RATE_LIMIT_NS;
config.stale_threshold_ns = params::timing::BALANCE_STALE_THRESHOLD_NS;
```

**Verification**:
```bash
ninja -C build-production run_bot
# Run balance cache test if exists
./build-production/balance_cache_test || echo "No test found"
```

---

## Phase 4: Replace Depth Helpers Constants

### Step 4.1: Update depth_helpers.cpp Staleness Check

**File**: `trading/execution/depth_helpers.cpp`, line 161-164

```cpp
// BEFORE:
constexpr uint64_t MAX_DEPTH_AGE_NS = 50'000'000;  // 50ms
if ((now - snap1->ts_ns) > MAX_DEPTH_AGE_NS ||
    (now - snap2->ts_ns) > MAX_DEPTH_AGE_NS ||
    (now - snap3->ts_ns) > MAX_DEPTH_AGE_NS) {

// AFTER:
if ((now - snap1->ts_ns) > params::timing::DEPTH_MAX_AGE_NS ||
    (now - snap2->ts_ns) > params::timing::DEPTH_MAX_AGE_NS ||
    (now - snap3->ts_ns) > params::timing::DEPTH_MAX_AGE_NS) {
```

**Verification**:
```bash
ninja -C build-production run_bot
# If depth tests exist:
./build-production/depth_simulation_test || echo "No test"
```

---

## Phase 5: Verification & Commit

### Step 5.1: Full System Build Test

```bash
# Clean build from scratch
rm -rf build-production
cmake -B build-production -G Ninja -DCMAKE_BUILD_TYPE=Release -DBUILD_RUN_BOT=ON
ninja -C build-production run_bot

# Expected: Success
```

### Step 5.2: Run Available Tests

```bash
# Run all available tests
for test in build-production/*_test; do
    if [ -x "$test" ]; then
        echo "Running: $test"
        $test || echo "FAILED: $test"
    fi
done
```

### Step 5.3: Smoke Test Production Binary

```bash
# Verify binary starts and shows help
./build-production/run_bot --help

# Check binary size (should be similar to before)
ls -lh build-production/run_bot
```

### Step 5.4: Commit Changes

```bash
git add core/config/params.h apps/Run.cpp trading/risk/balance_cache.cpp trading/execution/depth_helpers.cpp
git commit -m "$(cat <<'EOF'
refactor: consolidate magic numbers into params.h

Moved all hardcoded timing, backoff, and execution constants from
Run.cpp and execution modules into centralized config/params.h.

Changes:
- Add execution timing constants (leg timeout, burst timeout, unwind urgency)
- Add logging interval constants (stats, balance, pair arb cooldown)
- Add adaptive backoff tier constants (TIER1=64, TIER2=256, MAX=1024)
- Add balance cache interval constants (fetch, rate limit, staleness)
- Add depth staleness threshold constant (50ms)
- Add triangle/pair arb execution defaults (edge thresholds, notional sizes)

Impact:
- All timing values now tunable from single location
- No functional changes (constants preserve existing behavior)
- Improved maintainability and discoverability

Build verified: Full clean build + smoke test passed

🤖 Generated with [Claude Code](https://claude.com/claude-code)

Co-Authored-By: Claude Sonnet 4.5 <noreply@anthropic.com>
EOF
)"
```

---

## Safety Checklist

Before proceeding with each phase:

- [ ] **Phase 1.1**: Add timing constants to params.h → Build succeeds
- [ ] **Phase 1.2**: Add backoff constants to params.h → Build succeeds
- [ ] **Phase 1.3**: Add risk constants to params.h → Build succeeds
- [ ] **Phase 2.1**: Replace Run.cpp timing values → Build succeeds
- [ ] **Phase 2.2**: Replace Run.cpp backoff values → Build succeeds
- [ ] **Phase 2.3**: Replace Run.cpp triangle config → Build succeeds
- [ ] **Phase 3.1**: Replace balance_cache.cpp values → Build succeeds
- [ ] **Phase 4.1**: Replace depth_helpers.cpp values → Build succeeds
- [ ] **Phase 5**: Full clean build + tests pass → Commit

**Rollback Plan**: If any step fails:
```bash
git stash  # Save work
# or
git reset --hard HEAD  # Discard changes
```

---

## Post-Migration Benefits

1. **Single Source of Truth**: All timing constants in `params.h`
2. **Easy Tuning**: Change one value, rebuild, done
3. **Documentation**: Constants grouped by purpose with comments
4. **Type Safety**: `constexpr` prevents accidental modification
5. **Searchability**: `grep "BACKOFF_TIER1" reveals all uses`
6. **Testing**: Can create test configs with different values

---

## Future Enhancements (Optional)

After successful migration, consider:

1. **Runtime Configuration**: Allow params override via config.json
2. **Environment Variables**: `CRYPTO_ARB_LEG_TIMEOUT_MS=1000`
3. **A/B Testing**: Toggle between parameter sets for benchmarking
4. **Validation**: Add static_assert() for sanity checks
5. **Documentation**: Generate markdown table from params.h

---

## Estimated Time

- Phase 1 (add constants): 15 minutes
- Phase 2 (Run.cpp replacement): 20 minutes
- Phase 3 (balance_cache): 10 minutes
- Phase 4 (depth_helpers): 5 minutes
- Phase 5 (verification): 15 minutes

**Total**: ~65 minutes for safe, incremental migration

---

## Notes

- All constants preserve existing behavior (no semantic changes)
- Each step is independently verifiable
- No runtime configuration changes (still compile-time constants)
- Can be extended to config.json in future if needed
