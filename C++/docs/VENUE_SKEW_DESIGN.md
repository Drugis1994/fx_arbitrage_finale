# VENUE SKEW CHECKING: Design & Implementation Guide

## What is Venue Skew?

**Venue Skew** = Time difference between the newest and oldest venue data used in a decision.

### Example Problem (Ghost Arbitrage):

```
Current time: 12:00:00.500

Binance quote:  BTC/USD = $50,000  (timestamp: 12:00:00.500 - FRESH)
Kraken quote:   BTC/USD = $49,900  (timestamp: 12:00:00.000 - 500ms OLD)

Apparent arbitrage: Buy Kraken @ $49,900, sell Binance @ $50,000
Reality: Kraken price is stale! Real price is probably ~$50,000 now.
```

**Skew = 500ms** (difference between newest 12:00:00.500 and oldest 12:00:00.000)

---

## Current State: What You Have

### ✅ Already Implemented: Absolute Staleness Checking

**Location:** [trading/trading_bot.cpp:765-772](trading/trading_bot.cpp#L765-772)

```cpp
// Check if ANY venue data is too old (absolute staleness)
if (bot->cfg.max_data_gap_ms > 0.0)
{
    double l1_age_ms = age_ms(tmp[k].leg1_ts_ns, now_ns);
    double l2_age_ms = age_ms(tmp[k].leg2_ts_ns, now_ns);
    double l3_age_ms = age_ms(tmp[k].leg3_ts_ns, now_ns);

    // Reject if ANY leg is too old
    if (l1_age_ms > bot->cfg.max_data_gap_ms ||
        l2_age_ms > bot->cfg.max_data_gap_ms ||
        l3_age_ms > bot->cfg.max_data_gap_ms)
        continue;  // ← Absolute staleness gate
}
```

**What this checks:** "Is any venue's data older than 5 seconds?"

**What this DOESN'T check:** "What's the time difference BETWEEN venues?"

---

### ❌ Missing: Relative Skew Checking

**The Problem:**
```
Scenario 1 (Current code ALLOWS):
  Leg1 (Binance):  timestamp = now - 100ms  (age: 100ms) ✅ Pass
  Leg2 (Kraken):   timestamp = now - 500ms  (age: 500ms) ✅ Pass
  Leg3 (Coinbase): timestamp = now - 50ms   (age: 50ms)  ✅ Pass

  All pass absolute staleness (< 5000ms)
  But SKEW = 500ms - 50ms = 450ms! ← HIGH SKEW (ghost arb risk)

Scenario 2 (SAFER):
  Leg1: timestamp = now - 100ms  (age: 100ms)
  Leg2: timestamp = now - 120ms  (age: 120ms)
  Leg3: timestamp = now - 110ms  (age: 110ms)

  SKEW = 120ms - 100ms = 20ms ← LOW SKEW (all venues in sync)
```

**Relative skew matters** because you're comparing prices that were observed at different times.

---

## Where Should Venue Skew Checking Go?

### Architecture Decision: Two Placement Options

#### Option 1: ✅ **In trading_bot_step() - RECOMMENDED**

**Where:** After absolute staleness check, before execution

**Pros:**
- ✅ Sees the actual leg timestamps that will be used
- ✅ Can reject specific triangles with high skew
- ✅ Already has timestamp data in result_t
- ✅ Close to decision point (fail-fast)
- ✅ Per-route granularity (some routes may be safe even if others aren't)

**Cons:**
- ❌ Checked per triangle (slight CPU cost)

**Code Location:** [trading/trading_bot.cpp:773](trading/trading_bot.cpp#L773) (right after current staleness check)

---

#### Option 2: In runtime_check_depth_skew() - NOT RECOMMENDED

**Where:** [core/runtime.cpp:1084](core/runtime.cpp#L1084)

**Pros:**
- ✅ Centralized skew logic
- ✅ Could gate all decisions globally

**Cons:**
- ❌ Runtime doesn't track per-leg timestamps (would need refactor)
- ❌ Too coarse-grained (rejects ALL routes if any venue is skewed)
- ❌ Requires exposing venue timestamps to runtime layer
- ❌ Less flexible (can't tune per-route)

**Verdict:** This function name is misleading - it's for **depth** skew (order book snapshots), not general venue skew. Better to leave it as a stub or remove it.

---

## Recommended Implementation

### Step 1: Add Skew Config to TradingConfig

**Edit:** [trading/trading_bot.h:40](trading/trading_bot.h#L40)

```cpp
typedef struct
{
    double min_edge_bps;
    bool require_positive_pnl;
    double max_notional_start;
    double max_slip_bps;
    double max_snap_age_ms;
    double max_ingest_to_decision_ms;
    double min_confidence;
    double max_order_latency_ms;
    double max_data_gap_ms;
    double max_venue_skew_ms;          // ← NEW: max timestamp difference between venues
    uint64_t decision_min_interval_ns;
    bool print_decisions;
} TradingConfig;
```

**Add to defaults:** [trading/trading_bot.cpp:67](trading/trading_bot.cpp#L67)

```cpp
TradingConfig trading_config_default(void)
{
    TradingConfig c = {
        .min_edge_bps = 5.0,
        .require_positive_pnl = true,
        .max_notional_start = 5000.0,
        .max_slip_bps = 10.0,
        .max_snap_age_ms = 75.0,
        .max_ingest_to_decision_ms = 50.0,
        .min_confidence = 0.5,
        .max_order_latency_ms = 300.0,
        .max_data_gap_ms = 5000.0,
        .max_venue_skew_ms = 200.0,    // ← NEW: 200ms max skew
        .decision_min_interval_ns = 50ULL * 1000000ULL,
        .print_decisions = true
    };
    return c;
}
```

---

### Step 2: Add Skew Check in trading_bot_step()

**Location:** [trading/trading_bot.cpp:773](trading/trading_bot.cpp#L773) (after existing staleness check)

```cpp
// Existing absolute staleness check (KEEP THIS)
if (bot->cfg.max_data_gap_ms > 0.0)
{
    double l1_age_ms = age_ms(tmp[k].leg1_ts_ns, now_ns);
    double l2_age_ms = age_ms(tmp[k].leg2_ts_ns, now_ns);
    double l3_age_ms = age_ms(tmp[k].leg3_ts_ns, now_ns);
    if (l1_age_ms > bot->cfg.max_data_gap_ms ||
        l2_age_ms > bot->cfg.max_data_gap_ms ||
        l3_age_ms > bot->cfg.max_data_gap_ms)
        continue;
}

// NEW: Relative venue skew check
if (bot->cfg.max_venue_skew_ms > 0.0)
{
    // Find oldest and newest timestamps
    uint64_t min_ts = tmp[k].leg1_ts_ns;
    uint64_t max_ts = tmp[k].leg1_ts_ns;

    if (tmp[k].leg2_ts_ns < min_ts) min_ts = tmp[k].leg2_ts_ns;
    if (tmp[k].leg2_ts_ns > max_ts) max_ts = tmp[k].leg2_ts_ns;

    if (tmp[k].leg3_ts_ns < min_ts) min_ts = tmp[k].leg3_ts_ns;
    if (tmp[k].leg3_ts_ns > max_ts) max_ts = tmp[k].leg3_ts_ns;

    // Compute skew
    double skew_ms = (double)(max_ts - min_ts) / 1e6;

    if (skew_ms > bot->cfg.max_venue_skew_ms)
        continue;  // Reject triangle due to high venue skew
}
```

---

## Implementation Variants

### Variant A: Simple (Above) ✅ RECOMMENDED

**Pros:**
- Simple to understand
- Fast (6 comparisons)
- Works for single-venue and multi-venue

**Cons:**
- None

---

### Variant B: Skip Check for Single-Venue Triangles

If all 3 legs use the same venue, skew is meaningless (always 0).

```cpp
// NEW: Relative venue skew check
if (bot->cfg.max_venue_skew_ms > 0.0)
{
    // Skip skew check if all legs are from same venue
    bool same_venue = (tmp[k].leg1_venue_id == tmp[k].leg2_venue_id &&
                       tmp[k].leg2_venue_id == tmp[k].leg3_venue_id);

    if (!same_venue)
    {
        uint64_t min_ts = tmp[k].leg1_ts_ns;
        uint64_t max_ts = tmp[k].leg1_ts_ns;

        if (tmp[k].leg2_ts_ns < min_ts) min_ts = tmp[k].leg2_ts_ns;
        if (tmp[k].leg2_ts_ns > max_ts) max_ts = tmp[k].leg2_ts_ns;

        if (tmp[k].leg3_ts_ns < min_ts) min_ts = tmp[k].leg3_ts_ns;
        if (tmp[k].leg3_ts_ns > max_ts) max_ts = tmp[k].leg3_ts_ns;

        double skew_ms = (double)(max_ts - min_ts) / 1e6;

        if (skew_ms > bot->cfg.max_venue_skew_ms)
            continue;
    }
}
```

**Pros:**
- Avoids unnecessary check for intra-venue triangles
- Slightly more efficient

**Cons:**
- More complex
- Intra-venue can still have skew if different instruments update at different times

**Recommendation:** Use Variant A (simple) unless profiling shows this is a bottleneck.

---

### Variant C: Extract Helper Function

```cpp
// At top of trading_bot.cpp
static inline double compute_skew_ms(uint64_t ts1, uint64_t ts2, uint64_t ts3)
{
    uint64_t min_ts = ts1;
    uint64_t max_ts = ts1;

    if (ts2 < min_ts) min_ts = ts2;
    if (ts2 > max_ts) max_ts = ts2;

    if (ts3 < min_ts) min_ts = ts3;
    if (ts3 > max_ts) max_ts = ts3;

    return (double)(max_ts - min_ts) / 1e6;
}

// In trading_bot_step:
if (bot->cfg.max_venue_skew_ms > 0.0)
{
    double skew_ms = compute_skew_ms(tmp[k].leg1_ts_ns,
                                      tmp[k].leg2_ts_ns,
                                      tmp[k].leg3_ts_ns);
    if (skew_ms > bot->cfg.max_venue_skew_ms)
        continue;
}
```

**Pros:**
- Cleaner, more testable
- Reusable if needed elsewhere

**Cons:**
- Slightly more code

**Recommendation:** Good for readability if you plan to test this separately.

---

## What About runtime_check_depth_skew()?

### Option 1: Remove It ✅ RECOMMENDED

**Rationale:**
- The name is misleading (it's for depth snapshots, not general venue skew)
- Venue skew is better handled in trading layer (closer to decision)
- No callers currently use it effectively

**Action:**
1. Remove function from [core/runtime.cpp:1084-1100](core/runtime.cpp#L1084-1100)
2. Remove declaration from `core/runtime.h`
3. Remove any calls from trading layer (if any)

---

### Option 2: Implement for Depth Validation (Advanced)

If you want **depth-specific skew checking** (separate from leg timestamps):

```cpp
int runtime_check_depth_skew(const runtime_ctx *ctx,
                              const int *venue_ids, int n_venues,
                              uint64_t max_skew_ns)
{
    if (!ctx || !venue_ids || n_venues <= 1)
        return 1; // Single venue = no skew

    // Would require:
    // - Per-venue depth snapshot timestamp tracking in runtime
    // - Exposing depth timestamps via runtime API
    // - Additional complexity in runtime layer

    // Not recommended unless you're doing cross-venue depth arbitrage
    return 1;
}
```

**Recommendation:** Only implement if you're actually using multi-venue depth arbitrage. For now, **remove this function**.

---

## Testing Recommendations

### Unit Test: Skew Calculation

```cpp
// tests/venue_skew_test.cpp
static bool test_skew_rejection()
{
    // Create bot with max_venue_skew_ms = 200.0
    TradingBot bot;
    bot.cfg.max_venue_skew_ms = 200.0;

    // Create result with high skew
    result_t r;
    r.leg1_ts_ns = 1000000000000ULL;      // T+0ms
    r.leg2_ts_ns = 1000000000000ULL;      // T+0ms
    r.leg3_ts_ns = 1000300000000ULL;      // T+300ms (HIGH SKEW!)

    // Skew = 300ms - 0ms = 300ms
    // Should reject (300ms > 200ms threshold)

    // Test: verify triangle is rejected
    // ...

    return true;
}

static bool test_skew_acceptance()
{
    TradingBot bot;
    bot.cfg.max_venue_skew_ms = 200.0;

    result_t r;
    r.leg1_ts_ns = 1000000000000ULL;      // T+0ms
    r.leg2_ts_ns = 1000050000000ULL;      // T+50ms
    r.leg3_ts_ns = 1000100000000ULL;      // T+100ms

    // Skew = 100ms - 0ms = 100ms (LOW SKEW)
    // Should accept (100ms < 200ms threshold)

    // Test: verify triangle is accepted
    // ...

    return true;
}
```

---

### Integration Test: Multi-Venue Scenario

```cpp
// In offline_arb_system_test.cpp
static bool test_venue_skew_gate()
{
    // Setup: Create fake venues with different latencies
    FakeVenueState binance = {...};
    FakeVenueState kraken = {...};

    // Inject quotes with skewed timestamps
    // Binance: fresh (now - 50ms)
    // Kraken:  stale (now - 500ms)

    // Run engine & trading bot
    // Verify: skewed triangles are rejected

    return true;
}
```

---

## Recommended Configuration Values

| Environment | max_venue_skew_ms | Reasoning |
|-------------|-------------------|-----------|
| **Testing** | 0.0 (disabled) | Accept all routes for testing |
| **Simulation** | 100.0 | Conservative (100ms max skew) |
| **Live (conservative)** | 200.0 | Default - catches major skew |
| **Live (aggressive)** | 500.0 | More permissive (more opportunities, higher risk) |
| **High-frequency** | 50.0 | Strict (low latency required) |

**Rule of thumb:** Set `max_venue_skew_ms` to **~2x your expected venue latency variance**.

---

## Summary: Action Plan

### Phase 1: Implement Basic Skew Check (15 minutes)

1. ✅ Add `max_venue_skew_ms` to TradingConfig struct
2. ✅ Add default value (200.0) to trading_config_default()
3. ✅ Add skew check in trading_bot_step() after line 772
4. ✅ Build and test

### Phase 2: Cleanup (5 minutes)

1. ✅ Remove `runtime_check_depth_skew()` from runtime.cpp
2. ✅ Remove declaration from runtime.h
3. ✅ Build and verify

### Phase 3: Testing (20 minutes)

1. ✅ Add unit tests for skew calculation
2. ✅ Add integration test with fake venues
3. ✅ Verify existing tests still pass

---

## Final Note: Why This Matters

**Ghost Arbitrage** is a major risk in multi-venue arbitrage:
- Stale data from one venue makes fake opportunities
- Can lead to consistent losses (buy high, sell low)
- Skew checking is your defense against this

**Your current absolute staleness check (max_data_gap_ms)** catches extreme staleness (5+ seconds), but **venue skew check** catches subtle timing issues (200-500ms differences) that absolute staleness misses.

**Both checks are needed:**
- Absolute staleness: "Is this data too old to use?"
- Venue skew: "Are these venues synchronized enough to compare?"

**Recommendation:** Implement skew checking in trading_bot_step() (Variant A - simple). This adds ~10 lines and significantly reduces ghost arbitrage risk.
