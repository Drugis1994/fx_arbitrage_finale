# FULLSTENDIG MATH INVENTORY MED KILDEKODE
## C++ Crypto Arbitrage System - Komplett Dokumentasjon

---

## PIPELINE DIAGRAM

```
(1) INGEST/QUOTES
    |  fast_recip() -> lagrer 1/ask i matrix
    |  isfinite() -> validerer for lagring
    v
(2) RUNTIME/MATRIX
    |  bid_direct[], ask_recip[] -> pre-computed priser
    |  ts_ns lagring per celle
    v
(3) ENGINE EVAL (HOT PATH)
    |  simd_tri_simulate_4x() -> 4 triangler parallelt
    |  edge = pnl * start_qty_recip (multiplikasjon)
    |  fee_mult_cubed[] -> pre-computed fee^3
    |  route_valid() -> threshold + isfinite gate
    v
(4) PLANNER (DEPTH SIM)
    |  depth_simulate_route() -> walk orderbook
    |  walk_book_by_qty() / walk_book_by_cost()
    |  depth_find_max_size() -> binary search for optimal size
    |  fee_multiplier() per leg
    v
(5) EXECUTION
    |  round_qty_down() -> exchange LOT_SIZE compliance
    |  round_price_nearest() -> TICK_SIZE compliance
    |  slippage_bps() -> actual vs expected tracking
    v
(6) RISK/EXIT/BFS
    |  risk_find_all_exit_paths() -> BFS up to 4 hops
    |  simulate_n_leg_exit() -> depth walk per leg
    |  calc_exit_cost_single() -> spread/2 + fee
    v
(7) REPORTING/METRICS
    calc_edge_bps(), calc_realized_pnl()
    staleness tracking via is_quote_stale()
```

---

## KATEGORIER

| # | Kategori | Filer |
|---|----------|-------|
| A | Pris/quote-konvensjoner | core/fast_math.h, core/engine.cpp |
| B | Fees | core/math_utils.h, core/engine.h |
| C | Edge/PNL | core/math_utils.h, core/simd_engine.h |
| D | Slippage/depth-walk/VWAP | trading/risk_controller.cpp |
| E | Rounding | core/math_utils.h |
| F | Staleness/time | core/timer.h, trading/trading_bot.cpp |
| G | Finite/NaN/Inf | core/simd_engine.h, core/fast_math.h |
| H | Risk/limits | trading/risk_controller.cpp |
| I | SIMD/vectorized | core/simd_engine.h |

---

# A) PRIS/QUOTE-KONVENSJONER

---

## A.1 fast_recip (ARM NEON)

**Fil:** `core/fast_math.h:12-19`

```cpp
// Fast reciprocal for single double - Newton-Raphson refinement
// Uses frecpe (estimate) + frecps (step) for ~1 ULP accuracy
// Latency: ~6-8 cycles vs 15-20 for fdiv
static inline double fast_recip(double x) {
    float64x1_t v = vdup_n_f64(x);
    float64x1_t est = vrecpe_f64(v);           // Initial estimate (~8-bit accuracy)
    est = vmul_f64(est, vrecps_f64(v, est));   // Newton-Raphson step 1 (~16-bit)
    est = vmul_f64(est, vrecps_f64(v, est));   // Newton-Raphson step 2 (~32-bit)
    est = vmul_f64(est, vrecps_f64(v, est));   // Newton-Raphson step 3 (~full double)
    return vget_lane_f64(est, 0);
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `est = vrecpe(x); est = est * vrecps(x, est) x 3` (Newton-Raphson) |
| **Input** | `x` (double) - en prisverdi (bid eller ask) |
| **Output** | `1/x` (double) - reciprocal med <1 ULP feil |
| **Pipeline-steg** | (1) Ingest/quotes |
| **Problem lost** | Eliminerer fdiv (15-20 cycles) til fordel for fast reciprocal (~6-8 cycles) |
| **Invariants** | `x > 0`, `x` er finite |
| **Failure mode** | Hvis `x=0` -> Inf, propagerer til ghost-arb |
| **Status** | BRUKT - HOT PATH |

---

## A.2 fast_recip (x86 AVX2)

**Fil:** `core/fast_math.h:85-89`

```cpp
// x86: Use hardware rcpsd + Newton-Raphson (or just fdiv since it's fast on modern Intel)
static inline double fast_recip(double x) {
    // On modern x86 (Skylake+), fdiv is actually quite fast (~4-6 cycles)
    return 1.0 / x;  // Let compiler optimize
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `return 1.0 / x` |
| **Status** | BRUKT - HOT PATH |

---

## A.3 update_matrix_cell (ask_recip / bid_direct lagring)

**Fil:** `core/engine.cpp:297-326`

```cpp
// Update matrix cell with tick data - consolidates duplicate pattern from 3 locations
// Uses fast_recip for ask/bid reciprocals (~6 cycles vs 15-20 for division)
static inline void update_matrix_cell(engine_t *e, int i0, int j0, int venue_id,
                                      double bid, double ask, uint64_t ts_ns) {
    const int n = e->n_ccy;
    size_t idx = (size_t)i0 * n + j0;
    size_t idx_inv = (size_t)j0 * n + i0;

    e->mat.BID[idx] = bid;
    e->mat.ASK[idx] = ask;

    auto& cell = e->cells[idx];
    cell.venue_id = venue_id;
    cell.ts_ns = ts_ns;
    cell.inverted = 0;

    // Copy full provenance to inverted cell for safety
    auto& cell_inv = e->cells[idx_inv];
    cell_inv.venue_id = venue_id;
    cell_inv.ts_ns = ts_ns;
    cell_inv.inverted = 1;

    if (ask > 0.0) {
        e->ask_recip[idx] = fast_recip(ask);
        e->ask_recip[idx_inv] = ask;
    }
    if (bid > 0.0) {
        e->bid_direct[idx] = bid;
        e->bid_direct[idx_inv] = fast_recip(bid);
    }
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `ask_recip[idx] = fast_recip(ask); bid_direct[idx] = bid` |
| **Semantikk** | Lagrer 1/ask slik at triangle eval kan bruke multiplikasjon |
| **Problem lost** | Eliminerer 2x fdiv per route i hot path |
| **Failure mode** | ask=0 -> Inf i matrix -> ghost-arb |
| **Status** | BRUKT - HOT PATH |

---

## A.4 compute_filled_recv (Inverted pair handling)

**Fil:** `core/math_utils.h:131-135`

```cpp
/**
 * Compute received amount from a fill, handling inverted pairs.
 *
 * For normal pairs (inverted=0): buying BASE/QUOTE, you receive (size * price) in QUOTE
 * For inverted pairs (inverted=1): the matrix is inverted, you receive size directly
 */
static inline double compute_filled_recv(int inverted, double fill_size, double fill_price) {
    if (!(fill_size > 0.0))
        return 0.0;
    return inverted == 0 ? fill_size * fill_price : fill_size;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `inverted=0 -> size*price; inverted=1 -> size` |
| **Problem lost** | Handterer at noen pairs er invertert i matrix |
| **Failure mode** | Feil inverted-flag -> feil qty beregning -> stuck leg |
| **Status** | BRUKT - WARM |

---

## A.5 get_trade_params

**Fil:** `core/math_utils.h:148-161`

```cpp
/**
 * Determine trade side and quantity for an inverted pair.
 */
static inline void get_trade_params(int inverted, double bid, double ask, double amount,
                                    int *out_is_buy, double *out_qty, double *out_price) {
    if (inverted == 0) {
        // Normal pair: sell base, receive quote
        *out_is_buy = 0;
        *out_qty = amount;
        *out_price = bid;
    } else {
        // Inverted pair: buy base (which is really selling in exchange terms)
        *out_is_buy = 1;
        *out_qty = amount / ask;
        *out_price = ask;
    }
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `inverted=0 -> SELL at bid; inverted=1 -> BUY at ask, qty=amount/ask` |
| **Status** | BRUKT - WARM |

---

# B) FEES

---

## B.1 fee_multiplier

**Fil:** `core/math_utils.h:53-55`

```cpp
/**
 * Compute fee multiplier from fee in basis points.
 * Used for multiplicative fee model: amount_after_fee = amount * fee_multiplier(fee_bps)
 *
 * Example: fee_multiplier(10.0) = 0.999 (10 bps fee means you keep 99.9%)
 */
static inline double fee_multiplier(double fee_bps) {
    return 1.0 - (fee_bps / BPS_SCALE);
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `fee_mult = 1.0 - (fee_bps / 10000.0)` |
| **Input** | `fee_bps` (double) - fee i basis points (10 = 0.1%) |
| **Output** | Multiplikativ faktor (0.999 for 10 bps) |
| **Failure mode** | fee_bps > 10000 -> negativ mult -> ghost-arb |
| **Status** | BRUKT - HOT PATH |

---

## B.2 fee_multiplier_3x

**Fil:** `core/math_utils.h:61-64`

```cpp
/**
 * Compute combined fee multiplier for multiple legs.
 */
[[maybe_unused]]
static inline double fee_multiplier_3x(double fee_bps_1, double fee_bps_2, double fee_bps_3) {
    return fee_multiplier(fee_bps_1) * fee_multiplier(fee_bps_2) * fee_multiplier(fee_bps_3);
}
```

| Felt | Verdi |
|------|-------|
| **Status** | UBRUKT - kun tester |

---

## B.3 compute_tri_fee_mult (pre-computed fee^3)

**Fil:** `core/engine.cpp:267-278`

```cpp
// Compute fee multiplier for intra-venue triangle (v1 == v2 == v3 already verified)
// Uses pre-computed fee^3 - single array lookup instead of 3 lookups + 2 multiplies
static inline double compute_tri_fee_mult(const engine_t *e, int v1, int /*v2*/, int /*v3*/) {
    if (!e->use_per_venue_fees) {
        return e->fee_mult;  // Fallback: use global fee
    }
    // Bounds check (should never trigger with valid venue_ids)
    if (v1 < 0 || v1 >= ENGINE_MAX_VENUES) [[unlikely]] {
        return e->fee_mult;  // Fallback to global
    }
    return e->fee_mult_cubed[v1];  // Pre-computed fee^3
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `fee_mult_cubed = leg_mult * leg_mult * leg_mult` |
| **Problem lost** | Eliminerer 2 multiplikasjoner i hot path |
| **Status** | BRUKT - HOT PATH |

---

# C) EDGE/PNL

---

## C.1 calc_edge_bps

**Fil:** `core/math_utils.h:76-78`

```cpp
/**
 * Calculate edge in basis points given final and initial quantities.
 * Positive = profit, negative = loss.
 *
 * Example: calc_edge_bps(100.5, 100.0) = 50.0 (50 bps profit)
 */
static inline double calc_edge_bps(double final_qty, double initial_qty) {
    return ((final_qty / initial_qty) - 1.0) * BPS_SCALE;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `edge_bps = ((final_qty / initial_qty) - 1.0) * 10000` |
| **Invariants** | initial_qty > 0 |
| **Failure mode** | initial_qty=0 -> Inf/NaN -> crash eller ghost-arb |
| **Status** | BRUKT - WARM |

---

## C.2 calc_realized_pnl

**Fil:** `core/math_utils.h:84-86`

```cpp
/**
 * Calculate realized PnL (absolute, not percentage).
 * Positive = profit, negative = loss.
 */
static inline double calc_realized_pnl(double final_qty, double start_qty) {
    return final_qty - start_qty;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `pnl = final_qty - start_qty` |
| **Status** | BRUKT - WARM |

---

## C.3 MIN_EDGE_THRESHOLD

**Fil:** `core/math_utils.h:18`

```cpp
#ifdef __cplusplus
static constexpr double MIN_EDGE_THRESHOLD = 1e-9;
#else
#define MIN_EDGE_THRESHOLD 1e-9
#endif
```

| Felt | Verdi |
|------|-------|
| **Verdi** | `1e-9` (0.000000001) |
| **KRITISK** | FOR LAVT - burde vaere ~20 bps (se Funn 8) |
| **Status** | BRUKT - HOT PATH |

---

## C.4 route_valid

**Fil:** `core/math_utils.h:186-188`

```cpp
/**
 * Check if route results are valid for trading.
 * Returns false if edge is below threshold or pnl is NaN/Inf.
 * Used in hot path - threshold check first (more likely to fail).
 */
[[nodiscard]] static inline bool route_valid(double pnl, double edge) {
    return (edge > MIN_EDGE_THRESHOLD) && std::isfinite(pnl);
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `(edge > MIN_EDGE_THRESHOLD) && std::isfinite(pnl)` |
| **Status** | BRUKT - HOT PATH |

---

## C.5 prices_valid_3x

**Fil:** `core/math_utils.h:170-172`

```cpp
/**
 * Check if all three prices in a triangle are valid (positive).
 */
static inline bool prices_valid_3x(double p1, double p2, double p3) {
    return p1 > 0.0 && p2 > 0.0 && p3 > 0.0;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `p1 > 0.0 && p2 > 0.0 && p3 > 0.0` |
| **Status** | BRUKT - HOT PATH |

---

# D) SLIPPAGE/DEPTH-WALK/VWAP

---

## D.1 walk_book_by_qty

**Fil:** `trading/risk_controller.cpp:1053-1084`

```cpp
// Walk order book filling by QUANTITY (for SELL: we have X base, sell it)
// Returns: filled = base sold, vwap = quote per base
static int walk_book_by_qty(const depth_level_t *levels, size_t n_levels,
                            double target_base_qty,
                            double *out_vwap, double *out_base_filled, double *out_quote_received)
{
    if (!levels || n_levels == 0 || target_base_qty <= 0.0)
        return 0;

    double base_filled = 0.0;
    double quote_total = 0.0;

    for (size_t i = 0; i < n_levels && base_filled < target_base_qty; ++i)
    {
        double price = levels[i].price;
        double avail = levels[i].quantity;

        if (price <= 0.0 || !isfinite(price) || avail <= 0.0 || !isfinite(avail))
            continue;

        double take = fmin(avail, target_base_qty - base_filled);
        base_filled += take;
        quote_total += take * price;
    }

    if (base_filled == 0.0)
        return 0;

    *out_vwap = quote_total / base_filled;
    *out_base_filled = base_filled;
    if (out_quote_received)
        *out_quote_received = quote_total;
    return 1;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `take = min(avail, target - filled); quote_total += take * price; vwap = quote_total / base_filled` |
| **Semantikk** | SELL side - walk BIDS |
| **Status** | BRUKT - WARM |

---

## D.2 walk_book_by_cost

**Fil:** `trading/risk_controller.cpp:1088-1122`

```cpp
// Walk order book filling by COST (for BUY: we have X quote, buy base with it)
// Returns: filled = base bought, vwap = quote per base
static int walk_book_by_cost(const depth_level_t *levels, size_t n_levels,
                             double target_quote_cost,
                             double *out_vwap, double *out_base_filled, double *out_quote_spent)
{
    if (!levels || n_levels == 0 || target_quote_cost <= 0.0)
        return 0;

    double base_filled = 0.0;
    double quote_spent = 0.0;

    for (size_t i = 0; i < n_levels && quote_spent < target_quote_cost; ++i)
    {
        double price = levels[i].price;
        double avail = levels[i].quantity;

        if (price <= 0.0 || !isfinite(price) || avail <= 0.0 || !isfinite(avail))
            continue;

        double remaining_budget = target_quote_cost - quote_spent;
        double can_buy = remaining_budget / price;  // How much base we can afford
        double take = fmin(avail, can_buy);

        base_filled += take;
        quote_spent += take * price;
    }

    if (base_filled == 0.0)
        return 0;

    *out_vwap = quote_spent / base_filled;
    *out_base_filled = base_filled;
    if (out_quote_spent)
        *out_quote_spent = quote_spent;
    return 1;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `can_buy = remaining_budget / price; take = min(avail, can_buy)` |
| **Semantikk** | BUY side - walk ASKS |
| **Status** | BRUKT - WARM |

---

## D.3 depth_simulate_route (core fragment)

**Fil:** `trading/risk_controller.cpp:1124-1242`

```cpp
int depth_simulate_route(
    int start_idx, int mid_idx, int end_idx,
    double start_qty,
    const depth_snapshot_t *snap_leg1,
    const depth_snapshot_t *snap_leg2,
    const depth_snapshot_t *snap_leg3,
    int leg1_inverted, int leg2_inverted, int leg3_inverted,
    double fee_bps_leg1, double fee_bps_leg2, double fee_bps_leg3,
    depth_result_t *out)
{
    // ... validation ...

    // Pre-compute fee multipliers once
    const double fee_mult1 = fee_multiplier(fee_bps_leg1);
    const double fee_mult2 = fee_multiplier(fee_bps_leg2);
    const double fee_mult3 = fee_multiplier(fee_bps_leg3);

    // Leg 1: start_qty -> qty_mid
    double vwap1 = 0.0, filled1 = 0.0, qty_mid = 0.0;
    if (leg1_inverted == 0) {
        // SELL: we have start_qty BASE, sell for QUOTE
        if (!walk_book_by_qty(snap_leg1->bids, snap_leg1->n_bids,
                              start_qty, &vwap1, &filled1, &qty_mid))
            return 0;
    } else {
        // BUY: we have start_qty QUOTE, buy BASE
        if (!walk_book_by_cost(snap_leg1->asks, snap_leg1->n_asks,
                               start_qty, &vwap1, &filled1, NULL))
            return 0;
        qty_mid = filled1;
    }
    qty_mid *= fee_mult1;  // CRITICAL: Apply fee AFTER each leg

    // Leg 2: qty_mid -> qty_end
    // ... similar pattern ...
    qty_end *= fee_mult2;

    // Leg 3: qty_end -> final_qty
    // ... similar pattern ...
    final_qty *= fee_mult3;

    out->final_qty = final_qty;
    out->realized_pnl = calc_realized_pnl(final_qty, start_qty);
    out->realized_edge_bps = calc_edge_bps(final_qty, start_qty);

    return 1;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `qty_mid = leg1_output * fee_mult1; qty_end = leg2_output * fee_mult2; final = leg3_output * fee_mult3` |
| **Status** | BRUKT - WARM |

---

## D.4 slippage_bps

**Fil:** `core/math_utils.h:112-114`

```cpp
/**
 * Calculate slippage in basis points: how much actual deviates from expected.
 * Positive = worse than expected, negative = better than expected.
 */
static inline double slippage_bps(double expected_price, double actual_price) {
    return ((actual_price / expected_price) - 1.0) * BPS_SCALE;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `slip_bps = ((actual / expected) - 1.0) * 10000` |
| **Status** | BRUKT - WARM |

---

## D.5 spread_bps

**Fil:** `core/math_utils.h:96-98`

```cpp
/**
 * Calculate spread in basis points between bid and ask.
 * Always positive for valid quotes (ask > bid).
 */
static inline double spread_bps(double bid, double ask) {
    return ((ask / bid) - 1.0) * BPS_SCALE;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `spread = ((ask / bid) - 1.0) * 10000` |
| **Status** | BRUKT - WARM |

---

# E) ROUNDING

---

## E.1 round_qty_down

**Fil:** `core/math_utils.h:225-227`

```cpp
/**
 * Round quantity DOWN to lot step (exchange requirement).
 * All exchanges require qty to be floor-rounded to step size.
 */
static inline double round_qty_down(double qty, double step) {
    return (step > 0.0) ? std::floor(qty / step) * step : qty;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `floor(qty / step) * step` |
| **Status** | BRUKT - WARM |

---

## E.2 round_price_nearest

**Fil:** `core/math_utils.h:237-239`

```cpp
/**
 * Round price to NEAREST tick (exchange requirement).
 */
static inline double round_price_nearest(double price, double tick) {
    return (tick > 0.0) ? std::round(price / tick) * tick : price;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `round(price / tick) * tick` |
| **KRITISK** | Ikke side-aware - se Funn 6 |
| **Status** | BRUKT - WARM |

---

# F) STALENESS/TIME

---

## F.1 timer::mono_ns

**Fil:** `core/timer.h:48-58`

```cpp
/**
 * Get monotonic time in nanoseconds (TSC-based).
 *
 * Performance: ~10ns (5x faster than steady_clock)
 * Use for: ts_local, latency deltas, timeouts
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
```

| Felt | Verdi |
|------|-------|
| **Output** | Monotone nanosekunder (uint64_t) |
| **Status** | BRUKT - HOT PATH |

---

## F.2 is_quote_stale

**Fil:** `trading/trading_bot.cpp:38-49`

```cpp
// Consolidated helper: Check if a quote timestamp is stale
// Returns calculated age_ms via output param to avoid recalculation
static inline bool is_quote_stale(uint64_t ts, uint64_t now_ns, double max_age_ms, double *out_age_ms)
{
    if (max_age_ms <= 0.0 || ts == 0) {
        if (out_age_ms) *out_age_ms = 0.0;
        return false;
    }
    double age_ms = (double)(now_ns - ts) / 1e6;
    if (out_age_ms) *out_age_ms = age_ms;
    return age_ms > max_age_ms;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `age_ms = (now_ns - ts) / 1e6; return age_ms > max_age_ms` |
| **KRITISK** | Krever samme clock-domain - se Funn 10 |
| **Status** | BRUKT - WARM |

---

# G) FINITE/NAN/INF CHECKS

---

## G.1 SIMD isfinite (i simd_tri_simulate_4x)

**Fil:** `core/simd_engine.h:75-107`

```cpp
// Branchless SIMD isfinite check - no loop, no branches
// Check for NaN/Inf by testing if exponent == 0x7FF
uint64x2_t exp_mask = vdupq_n_u64(0x7FF0000000000000ULL);

uint64x2_t fin0_bits = vreinterpretq_u64_f64(v_final_0);
uint64x2_t fin1_bits = vreinterpretq_u64_f64(v_final_1);

// Extract and compare exponents
uint64x2_t fin0_exp = vandq_u64(fin0_bits, exp_mask);
uint64x2_t fin1_exp = vandq_u64(fin1_bits, exp_mask);

// Finite if exponent != 0x7FF (all 1s)
uint64x2_t fin0_ok = vceqq_u64(fin0_exp, exp_mask);
uint64x2_t fin1_ok = vceqq_u64(fin1_exp, exp_mask);

// Combine: valid = fin_ok AND pnl_ok (inverted, so use NOR)
uint64x2_t bad0 = vorrq_u64(fin0_ok, pnl0_ok);
uint64x2_t bad1 = vorrq_u64(fin1_ok, pnl1_ok);

// Extract bitmask (true = valid)
int valid_mask = 0;
if (!vgetq_lane_u64(bad0, 0)) valid_mask |= 1;
if (!vgetq_lane_u64(bad0, 1)) valid_mask |= 2;
if (!vgetq_lane_u64(bad1, 0)) valid_mask |= 4;
if (!vgetq_lane_u64(bad1, 1)) valid_mask |= 8;
```

| Felt | Verdi |
|------|-------|
| **Formel** | `exp_mask = 0x7FF0000000000000; is_bad = (bits & exp_mask) == exp_mask` |
| **Semantikk** | NaN/Inf har alle exponent-bits satt (0x7FF i bits 52-62) |
| **Status** | BRUKT - HOT PATH |

---

## G.2 INVALID_COST sentinel

**Fil:** `core/units.h:33`

```cpp
#ifdef __cplusplus
static constexpr double INVALID_COST = NAN;
#else
#define INVALID_COST NAN
#endif
```

| Felt | Verdi |
|------|-------|
| **Semantikk** | Bruker NaN som sentinel i stedet for magic numbers |
| **Status** | BRUKT - WARM |

---

# H) RISK/LIMITS

---

## H.1 calc_exit_cost_single

**Fil:** `trading/risk_controller.cpp:1375-1389`

```cpp
// Helper: calculate total exit cost (spread + fee) for a single trade
static double calc_exit_cost_single(int from_ccy, int to_ccy, double fee_bps)
{
    double spread = calc_spread_bps(from_ccy, to_ccy);
    // Half spread (we only cross one side) + fee
    return (spread / 2.0) + fee_bps;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `exit_cost = (spread_bps / 2) + fee_bps` |
| **Status** | BRUKT - WARM |

---

## H.2 risk_should_abort

**Fil:** `trading/risk_controller.cpp:1475-1479`

```cpp
bool risk_should_abort(const triangle_exits_t *plan, int leg_completed)
{
    if (!plan || !plan->valid)
        return true;
    double max_cost = g_config.max_exit_cost_bps > 0.0 ? g_config.max_exit_cost_bps : 50.0;
    return risk_exit_cost(plan, leg_completed) > max_cost;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `exit_cost > max_exit_cost_bps` |
| **Default** | `max_exit_cost_bps = 50.0` (0.5%) |
| **Status** | BRUKT - WARM |

---

# I) SIMD / VECTORIZED MATH

---

## I.1 simd_tri_simulate_4x (NEON)

**Fil:** `core/simd_engine.h:27-108`

```cpp
// ARM NEON SIMD-optimized triangle simulation
// Processes 4 triangles using 2x NEON operations (2 doubles per vector)
// OPTIMIZATION: prices1 and prices2 are RECIPROCALS (1/ask), so we multiply
// instead of divide. This saves ~15-20 cycles per route.
static inline int simd_tri_simulate_4x(
    double start_qty,
    double start_qty_recip,
    const double *fees,     // per-lane fee multipliers [4]
    const double *prices1,  // leg1 RECIPROCAL (1/ask) [4]
    const double *prices2,  // leg2 RECIPROCAL (1/ask) [4]
    const double *prices3,  // leg3 prices (bid) [4]
    double *out_fin,
    double *out_edge,
    double *out_pnl)
{
    float64x2_t v_start = vdupq_n_f64(start_qty);
    float64x2_t v_start_recip = vdupq_n_f64(start_qty_recip);

    // Process first 2 triangles
    float64x2_t v_fee_0 = vld1q_f64(&fees[0]);
    float64x2_t v_p1_0 = vld1q_f64(&prices1[0]);
    float64x2_t v_p2_0 = vld1q_f64(&prices2[0]);
    float64x2_t v_p3_0 = vld1q_f64(&prices3[0]);

    float64x2_t v_qty_mid_0 = vmulq_f64(v_start, v_p1_0);
    float64x2_t v_qty_end_0 = vmulq_f64(v_qty_mid_0, v_p2_0);
    float64x2_t v_final_gross_0 = vmulq_f64(v_qty_end_0, v_p3_0);
    float64x2_t v_final_0 = vmulq_f64(v_final_gross_0, v_fee_0);
    float64x2_t v_pnl_0 = vsubq_f64(v_final_0, v_start);
    float64x2_t v_edge_0 = vmulq_f64(v_pnl_0, v_start_recip);

    // ... similar for second 2 triangles ...

    // Branchless isfinite check (see G.1)
    // ...

    return valid_mask;
}
```

| Felt | Verdi |
|------|-------|
| **Formel** | `qty_mid = start * p1; qty_end = qty_mid * p2; final = qty_end * p3 * fee; pnl = final - start; edge = pnl * recip` |
| **KRITISK** | prices1, prices2 er RECIPROCALS (1/ask), prices3 er direkter bid |
| **Status** | BRUKT - HOT PATH |

---

## I.2 simd_tri_simulate_4x (AVX2)

**Fil:** `core/simd_engine.h:115-165`

```cpp
// x86 AVX2 SIMD-optimized triangle simulation
// Processes 4 triangles using AVX2 (4 doubles per vector)
static inline int simd_tri_simulate_4x(
    double start_qty,
    double start_qty_recip,
    const double *fees,
    const double *prices1,
    const double *prices2,
    const double *prices3,
    double *out_fin,
    double *out_edge,
    double *out_pnl)
{
    __m256d v_start = _mm256_set1_pd(start_qty);
    __m256d v_start_recip = _mm256_set1_pd(start_qty_recip);
    __m256d v_fee = _mm256_loadu_pd(fees);
    __m256d v_p1 = _mm256_loadu_pd(prices1);
    __m256d v_p2 = _mm256_loadu_pd(prices2);
    __m256d v_p3 = _mm256_loadu_pd(prices3);

    __m256d v_qty_mid = _mm256_mul_pd(v_start, v_p1);
    __m256d v_qty_end = _mm256_mul_pd(v_qty_mid, v_p2);
    __m256d v_final_gross = _mm256_mul_pd(v_qty_end, v_p3);
    __m256d v_final = _mm256_mul_pd(v_final_gross, v_fee);
    __m256d v_pnl = _mm256_sub_pd(v_final, v_start);
    __m256d v_edge = _mm256_mul_pd(v_pnl, v_start_recip);

    _mm256_storeu_pd(out_fin, v_final);
    _mm256_storeu_pd(out_edge, v_edge);
    _mm256_storeu_pd(out_pnl, v_pnl);

    // Correct isfinite check: reject both NaN AND Infinity
    __m256i exp_mask = _mm256_set1_epi64x(0x7FF0000000000000LL);
    __m256i fin_bits = _mm256_castpd_si256(v_final);
    __m256i fin_exp = _mm256_and_si256(fin_bits, exp_mask);
    __m256i fin_bad = _mm256_cmpeq_epi64(fin_exp, exp_mask);

    __m256i pnl_bits = _mm256_castpd_si256(v_pnl);
    __m256i pnl_exp = _mm256_and_si256(pnl_bits, exp_mask);
    __m256i pnl_bad = _mm256_cmpeq_epi64(pnl_exp, exp_mask);

    __m256i any_bad = _mm256_or_si256(fin_bad, pnl_bad);
    int bad_mask = _mm256_movemask_pd(_mm256_castsi256_pd(any_bad));
    int valid_mask = (~bad_mask) & 0xF;

    return valid_mask;
}
```

| Felt | Verdi |
|------|-------|
| **Status** | BRUKT - HOT PATH |

---

# KRITISKE FUNN (AUDIT)

---

## FUNN 0: Fee i Execution vs Simulation (GHOST-ARB RISIKO)

| Aspekt | Simulation | Execution |
|--------|------------|-----------|
| **Fil** | risk_controller.cpp:1179 | trading_bot.cpp:414-418, 793-794 |
| **Formel** | `qty_mid *= fee_mult1` (NETTO) | `filled_recv_amount(&e1)` -> `fill.size * fill.price` (BRUTTO) |
| **Mismatch?** | **JA - KRITISK** |

**Bevis:**
```cpp
// Simulation (korrekt fee-modell):
qty_mid *= fee_mult1;  // Appliserer fee FOR neste leg input

// Execution (brutto):
double mid_amt = filled_recv_amount(&e1);  // Returnerer BRUTTO fill, INGEN fee!
plan_leg(bot, mid_idx, end_idx, mid_amt, &l2);  // Planlegger leg2 med BRUTTO
```

**Konsekvens:**
1. Leg 2/3 kan fa "insufficient balance" fordi fee er trukket fra wallet
2. PnL-tracking er optimistisk
3. Edge-estimat er for hoyt - kan trigge trade som er netto ulonnsom

**Risiko**: HOY - klassisk ghost-arb trigger

---

## FUNN 6: round_price_nearest() er farlig som default

**Fil:** `core/math_utils.h:237-239`

**Problem:** Nearest rounding er IKKE fail-closed

- BUY limit: rounding opp -> betaler mer enn planlagt
- SELL limit: rounding ned -> far darligere pris enn planlagt

**Best practice:**
```cpp
BUY:  round_down (floor) -> aldri betal mer enn planlagt
SELL: round_up (ceil)   -> aldri motta mindre enn planlagt
```

**Risiko**: MEDIUM

---

## FUNN 7: Floating-point rounding kan miste ett steg

**Fil:** `core/math_utils.h:225-227`

**Eksempel:**
```cpp
qty = 1.0, step = 0.1
qty / step = 9.999999999997 (floating-point error)
floor(...) = 9
result = 0.9 (NOT 1.0!)
```

**Fix:** Epsilon-guard: `floor((qty + eps) / step) * step`

**Risiko**: MEDIUM

---

## FUNN 8: MIN_EDGE_THRESHOLD = 1e-9 er for lavt

**Fil:** `core/math_utils.h:18`

**Analyse:**
- 1e-9 = 0.00000001 bps
- Med dobbelpresisjon multiplikasjoner -> numerisk stoy i samme storrelsesorden
- `route_valid()` blir primaert et isfinite-filter, ikke profit-filter

**Burde vaere:**
```cpp
MIN_EDGE_THRESHOLD = min_fee_bps + min_slippage_bps + buffer
// F.eks. (10 + 5 + 5) bps = 20 bps = 0.002 = 2e-3
```

**Risiko**: HOY - boten trigges pa numerisk stoy -> ghost-arb

---

## FUNN 9: Binary search sizing mangler step-size awareness

**Fil:** `risk_controller.cpp:1246-1317`

**Problem:** Soker i kontinuerlig space, men constraints er diskrete

**Best practice:**
```cpp
optimal_qty = depth_find_max_size(...);
quantized = round_qty_down(optimal_qty, lot_step);
// RE-SIM med quantized qty for a bekrefte at edge fortsatt holder
final_result = depth_simulate_route(..., quantized, ...);
if (final_result.edge < min_edge) -> reduser qty ytterligere
```

**Risiko**: MEDIUM

---

## FUNN 10: Staleness clock-domain mismatch

**Filer:** `trading_bot.cpp:38-49`, `results.h:31-33`

**Problem:** venue ts vs local mono_ns vs wall clock blanding

**Konsekvens:**
- Hvis venue sender server-tid og du sammenligner med local mono_ns:
  - `age_ms = (local_now - venue_ts) / 1e6` -> meningslos (kan vaere negativ!)
- Klassisk ghost-arb trigger

**Fix:**
- Konsistent bruk av samme clock source
- Eller: konverter venue-tid til lokal tid ved ingest

**Risiko**: HOY

---

# SAMLET TABELL

| # | Navn | Fil | Status | Hot Path | Kategori |
|---|------|-----|--------|----------|----------|
| 1 | `fast_recip` (NEON) | fast_math.h:12-19 | BRUKT | HOT | A |
| 2 | `fast_recip` (AVX2) | fast_math.h:85-89 | BRUKT | HOT | A |
| 3 | `update_matrix_cell` | engine.cpp:297-326 | BRUKT | HOT | A |
| 4 | `compute_filled_recv` | math_utils.h:131-135 | BRUKT | WARM | A |
| 5 | `get_trade_params` | math_utils.h:148-161 | BRUKT | WARM | A |
| 6 | `fee_multiplier` | math_utils.h:53-55 | BRUKT | HOT | B |
| 7 | `compute_tri_fee_mult` | engine.cpp:267-278 | BRUKT | HOT | B |
| 8 | `calc_edge_bps` | math_utils.h:76-78 | BRUKT | WARM | C |
| 9 | `calc_realized_pnl` | math_utils.h:84-86 | BRUKT | WARM | C |
| 10 | `MIN_EDGE_THRESHOLD` | math_utils.h:18 | BRUKT | HOT | C |
| 11 | `route_valid` | math_utils.h:186-188 | BRUKT | HOT | C |
| 12 | `prices_valid_3x` | math_utils.h:170-172 | BRUKT | HOT | C |
| 13 | `walk_book_by_qty` | risk_controller.cpp:1053-1084 | BRUKT | WARM | D |
| 14 | `walk_book_by_cost` | risk_controller.cpp:1088-1122 | BRUKT | WARM | D |
| 15 | `depth_simulate_route` | risk_controller.cpp:1124-1242 | BRUKT | WARM | D |
| 16 | `slippage_bps` | math_utils.h:112-114 | BRUKT | WARM | D |
| 17 | `spread_bps` | math_utils.h:96-98 | BRUKT | WARM | D |
| 18 | `round_qty_down` | math_utils.h:225-227 | BRUKT | WARM | E |
| 19 | `round_price_nearest` | math_utils.h:237-239 | BRUKT | WARM | E |
| 20 | `timer::mono_ns` | timer.h:48-58 | BRUKT | HOT | F |
| 21 | `is_quote_stale` | trading_bot.cpp:38-49 | BRUKT | WARM | F |
| 22 | SIMD isfinite (NEON) | simd_engine.h:75-107 | BRUKT | HOT | G |
| 23 | SIMD isfinite (AVX2) | simd_engine.h:144-162 | BRUKT | HOT | G |
| 24 | `INVALID_COST` | units.h:33 | BRUKT | WARM | G |
| 25 | `calc_exit_cost_single` | risk_controller.cpp:1375-1389 | BRUKT | WARM | H |
| 26 | `risk_should_abort` | risk_controller.cpp:1475-1479 | BRUKT | WARM | H |
| 27 | `simd_tri_simulate_4x` (NEON) | simd_engine.h:27-108 | BRUKT | HOT | I |
| 28 | `simd_tri_simulate_4x` (AVX2) | simd_engine.h:115-165 | BRUKT | HOT | I |

---

## STATISTIKK

| Kategori | HOT | WARM |
|----------|-----|------|
| A) Pris/quote | 3 | 2 |
| B) Fees | 2 | 0 |
| C) Edge/PNL | 3 | 2 |
| D) Slippage/depth | 0 | 5 |
| E) Rounding | 0 | 2 |
| F) Time/staleness | 1 | 1 |
| G) Finite/NaN | 2 | 1 |
| H) Risk/limits | 0 | 2 |
| I) SIMD | 2 | 0 |
| **TOTALT** | **13** | **15** |

---

## NOKKELOBSERVASJONER

1. **Reciprocal-optimering**: Konsekvent bruk av `1/ask` i matrix + multiplikasjon i stedet for divisjon
2. **Pre-computed fees**: `fee_mult_cubed[]` eliminerer 2 multiplikasjoner per route
3. **Branchless SIMD**: Exponent-masking for NaN/Inf uten branches
4. **Konsistent fee-modell i SIM**: Alle steder bruker `fee_multiplier()` -> `1 - bps/10000`
5. **KRITISK BUG**: Execution bruker BRUTTO fills mens simulering bruker NETTO

---

*Generert av Claude Code - Fullstendig Math Inventory*
