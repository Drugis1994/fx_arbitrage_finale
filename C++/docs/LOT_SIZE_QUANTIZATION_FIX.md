# LOT_SIZE QUANTIZATION GAP - NO-GUESSES ANALYSIS

**Date:** 2025-12-23
**Status:** ANALYSIS COMPLETE - READY FOR IMPLEMENTATION

---

## 1. FAKTA: QTY-FLYT (med bevis)

### A. Hvor optimal_size finnes (kontinuerlig)

**Fil:** [trading/risk_controller.cpp:1246-1317](trading/risk_controller.cpp#L1246-L1317)

```cpp
// Find maximum trade size that maintains edge above threshold
// Uses binary search - O(log n) iterations
double depth_find_max_size(
    const depth_snapshot_t *snap_leg1,
    const depth_snapshot_t *snap_leg2,
    const depth_snapshot_t *snap_leg3,
    int leg1_inverted, int leg2_inverted, int leg3_inverted,
    double fee_bps,
    double min_edge_bps,
    double max_start_qty,
    double min_start_qty,
    depth_result_t *out_result)
{
    // ... binary search ...

    for (int i = 0; i < MAX_ITERATIONS && (hi - lo) / lo > TOLERANCE; ++i)
    {
        double mid = (lo + hi) / 2.0;  // ← CONTINUOUS

        depth_result_t mid_result = {0};
        int ok = depth_simulate_route(0, 0, 0, mid, ...);

        if (ok && mid_result.realized_edge_bps >= min_edge_bps)
        {
            best_qty = mid;  // ← CONTINUOUS
            lo = mid;
        }
        else
        {
            hi = mid;
        }
    }

    return best_qty;  // ← RETURNS CONTINUOUS (e.g., 100.573)
}
```

**Fil:** [trading/trading_bot.cpp:752-758](trading_bot.cpp#L752-L758)

```cpp
double optimal_size = find_optimal_size(bot,
                                         l1.instrument, l2.instrument, l3.instrument,
                                         leg1_inv, leg2_inv, leg3_inv,
                                         start_amt,                  // max_qty
                                         1.0,                        // min_qty
                                         bot->cfg.min_edge_bps,      // min edge threshold
                                         &depth_result);
// optimal_size is CONTINUOUS (e.g., 100.573)
```

### B. Hvor LOT_SIZE rounding skjer (ETTER sim)

**Fil:** [trading/trading_bot.cpp:191](trading_bot.cpp#L191) - Comment acknowledging raw qty

```cpp
out->units = amount_from;  // Keep raw fractional - round in place_leg()
```

**Fil:** [trading/trading_bot.cpp:379-381](trading_bot.cpp#L379-L381) - Passes raw qty to executor

```cpp
req.qty = leg->units;           // ← RAW FRACTIONAL
req.type = ORDER_TYPE_MARKET;
req.step_size = leg->step_size; // ← ROUNDING DEFERRED
```

**Fil:** [trading/order_executor.cpp:104-111](order_executor.cpp#L104-L111) - **ROUNDING HAPPENS HERE**

```cpp
// 2. LOT_SIZE rounding (if step_size provided)
double valid_qty = round_qty_down(req->qty, req->step_size);  // ← 100.573 → 100.0
if (req->step_size > 0.0 && !(valid_qty > 0.0)) {
    result.rc = ORDER_ERR_QTY_ZERO;
    result.error_msg = "Quantity rounds to zero";
    return result;
}
result.valid_qty = valid_qty;  // ← ROUNDED VALUE
```

**Fil:** [core/math_utils.h:225-227](core/math_utils.h#L225-L227) - Rounding implementation

```cpp
static inline double round_qty_down(double qty, double step) {
    return (step > 0.0) ? std::floor(qty / step) * step : qty;
}
```

### C. Hvor min_notional sjekkes

**Fil:** [trading/order_executor.cpp:113-123](order_executor.cpp#L113-L123)

```cpp
// 3. MIN_NOTIONAL check
double check_price = (req->type == ORDER_TYPE_MARKET) ? req->plan_price : req->price;
if (req->min_notional > 0.0 && check_price > 0.0) {
    double notional = valid_qty * check_price;  // ← USES ROUNDED valid_qty
    if (notional < req->min_notional) {
        result.rc = ORDER_ERR_MIN_NOTIONAL;
        result.error_msg = "Below minimum notional";
        return result;
    }
}
```

**Konklusjon:** min_notional sjekkes MED rounded qty, så den er FAIL-CLOSED for notional.

---

## 2. FAKTA: GATES SOM AVHENGER AV QTY

| Gate | Fil:linje | Sjekkes med | Problem? |
|------|-----------|-------------|----------|
| **min_edge_bps** | risk_controller.cpp:1299 | Continuous qty (i sim) | **JA - IKKE RE-SJEKKET** |
| **max_slip_bps** | order_executor.cpp:225 | ETTER fill (for sent) | **JA - SLIPPAGE KAN ØKES** |
| **min_notional** | order_executor.cpp:117 | Rounded qty | NEI - OK |
| **max_notional_per_leg** | trading_bot.cpp:720 | Pre-rounding (start_amt) | NEI - OK |
| **balance check** | implicit i fill | Rounded qty | NEI - OK |

### Gate-detaljer:

**min_edge_bps** - [risk_controller.cpp:1299](risk_controller.cpp#L1299)
```cpp
if (ok && mid_result.realized_edge_bps >= min_edge_bps)  // ← Checked with CONTINUOUS qty
```

**max_slip_bps** - [order_executor.cpp:225-227](order_executor.cpp#L225-L227)
```cpp
// 9. Check slippage against max allowed (if specified)
// IMPORTANT: Order is already placed at this point!
if (req->max_slip_bps > 0.0 && result.slip_bps > req->max_slip_bps) {
```

---

## 3. ROOT CAUSE (1 setning + bevis)

**Root cause:** Vi simulerer og velger optimal qty i kontinuerlig domene via `depth_find_max_size()`, men faktisk trade qty kvantiseres via `round_qty_down()` i `order_executor.cpp:105` uten at vi re-verifiserer at kvantisert qty fortsatt oppfyller `min_edge_bps` og at slippage ikke har økt utover `max_slip_bps`.

**Bevis 1:** [risk_controller.cpp:1302](risk_controller.cpp#L1302)
```cpp
best_qty = mid;  // ← Continuous (e.g., 100.573)
```

**Bevis 2:** [order_executor.cpp:105](order_executor.cpp#L105)
```cpp
double valid_qty = round_qty_down(req->qty, req->step_size);  // ← 100.573 → 100.0
```

**Gap:** Ingen kode mellom disse to punktene som re-simulerer med rounded qty.

---

## 4. LØSNINGSDESIGN (3 alternativer)

### ALT A: "Quantize-in-the-loop" (ANBEFALT)

**Ide:** Under binary search i `depth_find_max_size()`, kvantiser `mid` FØR simulering.

```cpp
// I depth_find_max_size():
for (int i = 0; i < MAX_ITERATIONS && (hi - lo) / lo > TOLERANCE; ++i)
{
    double mid = (lo + hi) / 2.0;

    // NEW: Quantize before simulation
    double quantized_mid = round_qty_down(mid, step_size);  // ← QUANTIZE
    if (quantized_mid <= 0.0) {
        hi = mid;
        continue;
    }

    depth_result_t mid_result = {0};
    int ok = depth_simulate_route(0, 0, 0, quantized_mid, ...);  // ← USE QUANTIZED

    if (ok && mid_result.realized_edge_bps >= min_edge_bps)
    {
        best_qty = quantized_mid;  // ← STORE QUANTIZED
        lo = mid;
    }
    // ...
}
```

**Fordeler:**
- Sim matcher execution 1:1
- Alle gates (edge, slip) evalueres på riktig qty
- Enkel å forstå og vedlikeholde

**Ulemper:**
- Må legge til `step_size` parameter til `depth_find_max_size()`
- Binary search må håndtere plateauer (flere continuous qty → samme quantized)

**Plateau-håndtering:**
```cpp
// Detect plateau: if quantized didn't change, force move
if (quantized_mid == last_quantized) {
    lo = mid;  // Skip this plateau
    continue;
}
last_quantized = quantized_mid;
```

---

### ALT B: "Post-sim re-verify" (ENKLERE MEN MINDRE OPTIMAL)

**Ide:** Etter binary search returnerer, kvantiser og re-sim én gang.

```cpp
// I find_optimal_size() eller før execute:
double optimal_qty = depth_find_max_size(...);
double quantized_qty = round_qty_down(optimal_qty, step_size);

// Re-simulate with quantized qty
depth_result_t verify_result = {0};
if (!depth_simulate_route(0, 0, 0, quantized_qty, ..., &verify_result) ||
    verify_result.realized_edge_bps < min_edge_bps) {
    // Quantized qty fails - fall back to smaller step
    quantized_qty = round_qty_down(optimal_qty - step_size, step_size);
    // Re-verify again...
}
```

**Fordeler:**
- Minimal change til `depth_find_max_size()`
- Kan implementeres i `find_optimal_size()` alene

**Ulemper:**
- Kan returnere sub-optimal size (overshoots, then backs off)
- Krever potensielt flere re-sims ved edge-cases

---

### ALT C: "Fail-closed gate i executor" (SISTE SJANSE)

**Ide:** I `order_executor`, etter rounding, kjør en quick edge-estimate.

```cpp
// I order_execute(), etter round_qty_down:
if (req->estimated_edge_bps > 0.0 && req->step_size > 0.0) {
    // Rough edge decay estimate: rounding reduces edge proportionally
    double qty_ratio = valid_qty / req->qty;
    double estimated_new_edge = req->estimated_edge_bps * qty_ratio;

    if (estimated_new_edge < req->min_edge_bps) {
        result.rc = ORDER_ERR_EDGE_TOO_LOW;
        result.error_msg = "Edge would fall below threshold after LOT_SIZE rounding";
        return result;
    }
}
```

**Fordeler:**
- Fail-closed - aldri trader på for lav edge
- Minimal refactoring

**Ulemper:**
- Estimat (ikke nøyaktig re-sim)
- Blokkerer trades som kanskje ville vært OK (false positives)
- Legger til flere parametere i order_request_t

---

## 5. ANBEFALING: ALT A (Quantize-in-the-loop)

**Begrunnelse:**
1. **Correctness first:** Sim og execution matcher 100%
2. **No surprises:** Alle gates evalueres på faktisk executert qty
3. **Maintainable:** Logikken er samlet på ett sted
4. **No false positives:** Finner faktisk optimal quantized size

---

## 6. NØYAKTIG PATCH-PLAN

### Fil 1: [trading/risk_controller.h](trading/risk_controller.h)

**Endre signatur:**
```cpp
// BEFORE:
double depth_find_max_size(
    const depth_snapshot_t *snap_leg1, ...
    double min_edge_bps,
    double max_start_qty,
    double min_start_qty,
    depth_result_t *out_result);

// AFTER:
double depth_find_max_size(
    const depth_snapshot_t *snap_leg1, ...
    double min_edge_bps,
    double max_start_qty,
    double min_start_qty,
    double step_size,          // ← NEW: LOT_SIZE step (0 = no quantization)
    depth_result_t *out_result);
```

### Fil 2: [trading/risk_controller.cpp:1246-1317](trading/risk_controller.cpp#L1246-L1317)

**Endre implementasjon:**
```cpp
double depth_find_max_size(
    const depth_snapshot_t *snap_leg1,
    const depth_snapshot_t *snap_leg2,
    const depth_snapshot_t *snap_leg3,
    int leg1_inverted, int leg2_inverted, int leg3_inverted,
    double fee_bps,
    double min_edge_bps,
    double max_start_qty,
    double min_start_qty,
    double step_size,          // ← NEW
    depth_result_t *out_result)
{
    if (!snap_leg1 || !snap_leg2 || !snap_leg3)
        return 0.0;
    if (max_start_qty <= min_start_qty || min_start_qty <= 0.0)
        return 0.0;

    // NEW: Quantize min_start_qty up to nearest step
    double quantized_min = (step_size > 0.0)
        ? std::ceil(min_start_qty / step_size) * step_size
        : min_start_qty;
    if (quantized_min > max_start_qty)
        return 0.0;  // Can't even fit one step

    // First check if even minimum size is profitable
    depth_result_t test_result = {0};
    if (!depth_simulate_route(0, 0, 0, quantized_min, ...))
        return 0.0;

    if (test_result.realized_edge_bps < min_edge_bps)
        return 0.0;

    // Binary search for maximum profitable size
    double lo = quantized_min;
    double hi = max_start_qty;
    double best_qty = quantized_min;
    depth_result_t best_result = test_result;
    double last_quantized = quantized_min;

    const int MAX_ITERATIONS = 20;
    const double TOLERANCE = 0.01;

    for (int i = 0; i < MAX_ITERATIONS && (hi - lo) / lo > TOLERANCE; ++i)
    {
        double mid = (lo + hi) / 2.0;

        // NEW: Quantize before simulation
        double quantized_mid = (step_size > 0.0)
            ? round_qty_down(mid, step_size)
            : mid;

        // NEW: Plateau detection - skip if same quantized value
        if (step_size > 0.0 && quantized_mid == last_quantized) {
            lo = mid;  // Force progress past plateau
            continue;
        }
        last_quantized = quantized_mid;

        if (quantized_mid <= 0.0) {
            hi = mid;
            continue;
        }

        depth_result_t mid_result = {0};
        int ok = depth_simulate_route(0, 0, 0, quantized_mid, ...);

        if (ok && mid_result.realized_edge_bps >= min_edge_bps)
        {
            best_qty = quantized_mid;  // ← STORE QUANTIZED
            best_result = mid_result;
            lo = mid;
        }
        else
        {
            hi = mid;
        }
    }

    if (out_result)
        *out_result = best_result;

    return best_qty;  // ← RETURNS QUANTIZED
}
```

### Fil 3: [trading/trading_bot.cpp:297-353](trading/trading_bot.cpp#L297-L353)

**Endre kall til depth_find_max_size:**
```cpp
static double find_optimal_size(TradingBot *bot,
                                 const char *instr1, const char *instr2, const char *instr3,
                                 int leg1_inv, int leg2_inv, int leg3_inv,
                                 double max_qty, double min_qty, double min_edge_bps,
                                 depth_result_t *out_result)
{
    // ... existing code ...

    // Get step_size for leg1 (determines start qty granularity)
    symbol_limits_t lim1 = risk_ctx_get_symbol_limits(bot->risk_context, instr1);
    double step_size = lim1.step_size > 0.0 ? lim1.step_size : 0.0;

    // Find maximum size that maintains edge above threshold
    optimal_qty = depth_find_max_size(
        &snap1, &snap2, &snap3,
        leg1_inv, leg2_inv, leg3_inv,
        fee_bps,
        min_edge_bps,
        max_qty,
        min_qty,
        step_size,          // ← NEW: Pass step_size
        out_result);

    // ... rest unchanged ...
}
```

### Fil 4: Oppdater alle andre call-sites

**Søk:** `grep -n "depth_find_max_size(" tests/`

Oppdater alle test-filer til å inkludere `step_size` parameter (bruk 0.0 for backward compatibility i tester som ikke tester quantization).

---

## 7. TESTPLAN

### Unit Test: `tests/depth_quantization_test.cpp` (NY FIL)

```cpp
#include <cstdio>
#include <cassert>
#include <cmath>
#include "../trading/risk_controller.h"
#include "../core/math_utils.h"

// Helper to create simple depth snapshots
static depth_snapshot_t make_snap(double price, double qty) {
    depth_snapshot_t snap = {0};
    snap.ready = 1;
    snap.n_bids = 1;
    snap.n_asks = 1;
    snap.bids[0] = {price, qty};
    snap.asks[0] = {price * 1.001, qty};  // 10 bps spread
    return snap;
}

// TEST 1: Quantized qty should be exact multiple of step_size
static bool test_quantization_exact() {
    printf("TEST 1: Quantization produces exact step multiple...\n");

    depth_snapshot_t s1 = make_snap(100.0, 1000.0);
    depth_snapshot_t s2 = make_snap(1.0, 100000.0);
    depth_snapshot_t s3 = make_snap(100.0, 1000.0);

    depth_result_t result = {0};
    double step = 0.1;  // 0.1 step size

    double qty = depth_find_max_size(
        &s1, &s2, &s3,
        0, 0, 0,
        10.0,   // 10 bps fee
        1.0,    // 1 bps min edge
        100.0,  // max
        1.0,    // min
        step,   // step_size
        &result
    );

    // Verify qty is exact multiple of step
    double remainder = fmod(qty, step);
    bool exact = (remainder < 1e-12 || fabs(remainder - step) < 1e-12);

    printf("  qty=%.6f, step=%.6f, remainder=%.12f\n", qty, step, remainder);
    printf("  %s\n", exact ? "PASS" : "FAIL");
    return exact;
}

// TEST 2: Edge must pass at returned qty (not just continuous optimal)
static bool test_edge_passes_at_returned_qty() {
    printf("TEST 2: Edge passes at returned (quantized) qty...\n");

    depth_snapshot_t s1 = make_snap(100.0, 1000.0);
    depth_snapshot_t s2 = make_snap(1.0, 100000.0);
    depth_snapshot_t s3 = make_snap(100.0, 1000.0);

    depth_result_t result = {0};
    double min_edge = 5.0;  // 5 bps min
    double step = 1.0;      // 1.0 step (forces rounding)

    double qty = depth_find_max_size(
        &s1, &s2, &s3,
        0, 0, 0,
        10.0,
        min_edge,
        100.0,
        1.0,
        step,
        &result
    );

    if (qty <= 0.0) {
        printf("  No profitable size found (expected for tight params)\n");
        return true;  // OK - no trade is better than bad trade
    }

    // Re-simulate at returned qty (should still pass)
    depth_result_t verify = {0};
    int ok = depth_simulate_route(0, 0, 0, qty, &s1, &s2, &s3, 0, 0, 0, 10.0, 10.0, 10.0, &verify);

    bool pass = ok && verify.realized_edge_bps >= min_edge;
    printf("  qty=%.2f, edge=%.2fbps, min=%.2fbps\n", qty, verify.realized_edge_bps, min_edge);
    printf("  %s\n", pass ? "PASS" : "FAIL");
    return pass;
}

// TEST 3: Fail-closed - if no quantized qty works, return 0
static bool test_fail_closed() {
    printf("TEST 3: Returns 0 if no quantized qty achieves min_edge...\n");

    // Thin book that only works at small sizes
    depth_snapshot_t s1 = make_snap(100.0, 10.0);  // Only 10 qty available
    depth_snapshot_t s2 = make_snap(1.0, 1000.0);
    depth_snapshot_t s3 = make_snap(100.0, 10.0);

    depth_result_t result = {0};
    double step = 100.0;  // Step so large no qty works

    double qty = depth_find_max_size(
        &s1, &s2, &s3,
        0, 0, 0,
        10.0,
        1.0,    // 1 bps min edge
        1000.0, // max (but step is 100, so first try is 100)
        1.0,    // min
        step,
        &result
    );

    bool pass = (qty == 0.0);  // Should be 0 since 100 qty > available depth
    printf("  qty=%.2f (expected 0.0)\n", qty);
    printf("  %s\n", pass ? "PASS" : "FAIL");
    return pass;
}

// TEST 4: Plateau handling - binary search should not infinite loop
static bool test_plateau_handling() {
    printf("TEST 4: Binary search handles plateaus correctly...\n");

    depth_snapshot_t s1 = make_snap(100.0, 10000.0);
    depth_snapshot_t s2 = make_snap(1.0, 1000000.0);
    depth_snapshot_t s3 = make_snap(100.0, 10000.0);

    depth_result_t result = {0};
    double step = 10.0;  // 10 unit step

    // Should complete without hanging
    double qty = depth_find_max_size(
        &s1, &s2, &s3,
        0, 0, 0,
        10.0,
        1.0,
        1000.0,  // max
        1.0,     // min
        step,
        &result
    );

    printf("  qty=%.2f (should be multiple of %.2f)\n", qty, step);
    bool is_multiple = (fmod(qty, step) < 1e-9);
    printf("  %s\n", is_multiple ? "PASS" : "FAIL");
    return is_multiple;
}

int main() {
    printf("=== DEPTH QUANTIZATION TESTS ===\n\n");

    int passed = 0, total = 0;

    total++; if (test_quantization_exact()) passed++;
    total++; if (test_edge_passes_at_returned_qty()) passed++;
    total++; if (test_fail_closed()) passed++;
    total++; if (test_plateau_handling()) passed++;

    printf("\n=== SUMMARY: %d/%d tests passed ===\n", passed, total);
    return (passed == total) ? 0 : 1;
}
```

### Integration Test: Add to `tests/integration_dataflow_test.cpp`

```cpp
// SCENARIO N: Quantized size execution matches simulation
static bool test_quantized_execution_match() {
    printf("SCENARIO N: Quantized execution matches simulation\n");

    // Setup: optimal continuous size is 100.573, step=1.0
    // Expected: should trade 100.0, NOT 100.573

    // ... full integration test with mock venue ...
}
```

### Grep Assertions

After implementation, verify:

```bash
# 1. depth_find_max_size should have step_size param
grep -n "depth_find_max_size.*step_size" trading/risk_controller.cpp trading/risk_controller.h

# 2. No direct use of continuous qty in place_leg
grep -n "round_qty_down" trading/order_executor.cpp  # Should still exist

# 3. New tests exist
ls -la tests/depth_quantization_test.cpp
```

---

## 8. RISIKO OG EDGE CASES

| Edge Case | Håndtering |
|-----------|------------|
| `step_size = 0` | Bypass quantization (backward compatible) |
| `min_qty < step_size` | Ceil up to first step |
| `max_qty < step_size` | Return 0 (no valid size) |
| Plateau (same quantized for multiple continuous) | Force progress in binary search |
| Very large step (e.g., 100 when book is thin) | May return 0 (fail-closed) |

---

## KONKLUSJON

**Bug bekreftet med bevis:**
- `depth_find_max_size` returnerer continuous qty ([risk_controller.cpp:1316](risk_controller.cpp#L1316))
- `order_executor` runder ned ([order_executor.cpp:105](order_executor.cpp#L105))
- Ingen re-verifikasjon av edge mellom disse punktene

**Anbefalt fix:** ALT A (Quantize-in-the-loop)
- Enkel parametertillegg til `depth_find_max_size()`
- Sim og execution matcher 1:1
- Fail-closed: hvis quantized qty ikke passer, returnerer 0

**Estimert innsats:** 2-4 timer inkludert tester

---

*Generert av Claude Code - NO-GUESSES ANALYSIS*
*Sist oppdatert: 2025-12-23*
