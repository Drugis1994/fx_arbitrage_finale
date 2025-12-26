# CLARIFICATIONS_REPORT.md
# NO GUESSES AUDIT - C++ Crypto Arb Repo

**Dato:** 2025-12-23
**Revisjon:** 1.0
**Format:** JA/NEI/UKJENT + fil:linje + kode-bevis

---

## SAMMENDRAG

| # | Punkt | Status | Risiko |
|---|-------|--------|--------|
| 1 | INVERSE/RETNING | JA - KORREKT | LAV |
| 2 | SIMD isfinite MASK | JA - KORREKT | LAV |
| 3 | FEE-MODEL SIM vs EXEC | JA - FIKSET | LAV |
| 4 | ROUNDING POLICY | NEI - IKKE SIDE-AWARE | MEDIUM |
| 5 | MIN_EDGE_THRESHOLD | NEI - FOR LAVT | HØY |
| 6 | DEPTH SIZING DISKRETISERING | NEI - MANGLER RE-SIM | MEDIUM |
| 7 | STALENESS / CLOCK DOMAIN | JA - KORREKT | LAV |
| 8 | COVERAGE GAP | 3 FUNKSJONER FUNNET | LAV |
| 9 | CROSS-MODULE CONSISTENCY | JA - KONSISTENT | LAV |

---

## 1. INVERSE/RETNING - Matrix Semantikk

### 1.1 Hva lagres i `ask_recip[]` og `bid_direct[]`?

**Status:** JA - DOKUMENTERT KORREKT

**Fil:** [core/engine.cpp:297-326](core/engine.cpp#L297-L326)

```cpp
static inline void update_matrix_cell(engine_t *e, int i0, int j0, int venue_id,
                                      double bid, double ask, uint64_t ts_ns) {
    const int n = e->n_ccy;
    size_t idx = (size_t)i0 * n + j0;
    size_t idx_inv = (size_t)j0 * n + i0;
    // ...
    if (ask > 0.0) {
        e->ask_recip[idx] = fast_recip(ask);     // DIRECT: 1/ask
        e->ask_recip[idx_inv] = ask;              // INVERSE: raw ask (NOT 1/ask!)
    }
    if (bid > 0.0) {
        e->bid_direct[idx] = bid;                 // DIRECT: raw bid
        e->bid_direct[idx_inv] = fast_recip(bid); // INVERSE: 1/bid
    }
}
```

**Semantikk:**
| Array | Direct Cell [i,j] | Inverse Cell [j,i] |
|-------|-------------------|-------------------|
| `ask_recip` | `1/ask` | `ask` (raw) |
| `bid_direct` | `bid` (raw) | `1/bid` |

### 1.2 Hvordan brukes dette i triangle eval?

**Fil:** [core/simd_engine.h:52-69](core/simd_engine.h#L52-L69)

```cpp
// Triangle formula (from engine.cpp eval patterns):
// final = start * p1 * p2 * p3 * fee_mult
// Where:
//   p1 = ask_recip[start][mid]  (1/ask if direct, raw ask if inverted)
//   p2 = ask_recip[mid][end]    (1/ask if direct, raw ask if inverted)
//   p3 = bid_direct[end][start] (raw bid if direct, 1/bid if inverted)
```

**Konklusjon:** Matrix-semantikk er KORREKT implementert. Inverse celler bruker motsatt format for å opprettholde multiplikasjons-korrekthet.

---

## 2. SIMD isfinite MASK

### 2.1 Er NEON-implementasjonen korrekt?

**Status:** JA - KORREKT (men forvirrende variabelnavn)

**Fil:** [core/simd_engine.h:75-107](core/simd_engine.h#L75-L107)

```cpp
// Check for NaN/Inf using IEEE 754 exponent extraction
// NaN/Inf have all exponent bits set (0x7FF in bits 52-62)
const uint64x2_t exp_mask = vdupq_n_u64(0x7FF0000000000000ULL);

uint64x2_t fin0_bits = vreinterpretq_u64_f64(final0);
uint64x2_t fin0_exp = vandq_u64(fin0_bits, exp_mask);
uint64x2_t fin0_ok = vceqq_u64(fin0_exp, exp_mask);  // ⚠️ MISLEADING NAME!
// fin0_ok is TRUE when fin0 is INF/NAN (bad), FALSE when finite (good)

// Same for pnl
uint64x2_t pnl0_bits = vreinterpretq_u64_f64(pnl0);
uint64x2_t pnl0_exp = vandq_u64(pnl0_bits, exp_mask);
uint64x2_t pnl0_ok = vceqq_u64(pnl0_exp, exp_mask);  // Also detects BAD values

// Combine: bad if EITHER final OR pnl has all exponent bits set
uint64x2_t bad0 = vorrq_u64(fin0_ok, pnl0_ok);

// Build valid mask: bit is SET if value is VALID (not bad)
uint32_t valid_mask = 0;
if (!vgetq_lane_u64(bad0, 0)) valid_mask |= 1;  // Lane 0 not bad → valid
if (!vgetq_lane_u64(bad0, 1)) valid_mask |= 2;  // Lane 1 not bad → valid
```

### 2.2 Variabelnavn-forvirring

**Problem:** `fin0_ok` burde hete `fin0_is_bad` eller `fin0_is_inf_nan`

**Logikk er korrekt:**
1. `vceqq_u64(exp, mask)` returnerer TRUE (alle bits satt) hvis exp == 0x7FF (INF/NAN)
2. `bad0 = vorr(fin_ok, pnl_ok)` - TRUE hvis ENTEN er dårlig
3. `if (!bad0)` - kun sett valid_mask hvis IKKE dårlig

**Konklusjon:** Implementasjonen er KORREKT. Variabelnavn er forvirrende men logikken fungerer.

---

## 3. FEE-MODEL: SIM vs EXEC

### 3.1 Simulation - Hvordan appliseres fees?

**Fil:** [trading/risk_controller.cpp:1179,1198,1217](trading/risk_controller.cpp#L1179)

```cpp
// Leg 1 output
qty_mid *= fee_mult1;   // Line 1179: Apply fee AFTER receiving output

// Leg 2 output
qty_end *= fee_mult2;   // Line 1198: Apply fee AFTER receiving output

// Leg 3 output
final_qty *= fee_mult3; // Line 1217: Apply fee AFTER receiving output
```

### 3.2 Execution - Hvordan håndteres fees?

**Status:** JA - FIKSET med `net_recv_amount()`

**Fil:** [trading/trading_bot.cpp:429-439](trading/trading_bot.cpp#L429-L439)

```cpp
/**
 * Net received amount after fees - for consistency with depth_simulate_route.
 * The simulation applies fee_multiplier between legs; execution must match.
 */
static double net_recv_amount(const leg_exec_t *exec, double fee_bps)
{
    if (!exec)
        return 0.0;
    // Fail-closed: invalid fee_bps -> return 0
    if (fee_bps < 0.0 || fee_bps >= 10000.0)
        return 0.0;
    double gross = compute_filled_recv(exec->plan.inverted, exec->fill.size, exec->fill.price);
    if (gross <= 0.0)
        return 0.0;
    return gross * fee_multiplier(fee_bps);
}
```

### 3.3 Bruk i execute_triangle()

**Fil:** [trading/trading_bot.cpp:815,886](trading/trading_bot.cpp#L815)

```cpp
// ===== LEG 2 =====
// Net amount after fees (consistent with depth_simulate_route: qty_mid *= fee_mult1)
double mid_amt = net_recv_amount(&e1, bot->cached_taker_fee_bps);  // Line 815

// ===== LEG 3 =====
// Net amount after fees (consistent with depth_simulate_route: qty_end *= fee_mult2)
double end_amt = net_recv_amount(&e2, bot->cached_taker_fee_bps);  // Line 886
```

### 3.4 Async execution path

**Fil:** [trading/trading_bot.cpp:1449,1506](trading/trading_bot.cpp#L1449)

```cpp
// Plan and submit L2 - net amount after fees (consistent with depth sim)
double mid_amt = async_net_recv(&exec->l1, bot->cached_taker_fee_bps);  // Line 1449

// Plan and submit L3 - net amount after fees (consistent with depth sim)
double end_amt = async_net_recv(&exec->l2, bot->cached_taker_fee_bps);  // Line 1506
```

**Konklusjon:** Fee-modellen er NÅ KONSISTENT mellom simulation og execution. `net_recv_amount()` appliserer `fee_multiplier()` på brutto-beløp før neste leg planlegges.

---

## 4. ROUNDING POLICY

### 4.1 Er round_price_nearest() side-aware?

**Status:** NEI - IKKE SIDE-AWARE

**Fil:** [core/math_utils.h:237-239](core/math_utils.h#L237-L239)

```cpp
static inline double round_price_nearest(double price, double tick) {
    return (tick > 0.0) ? std::round(price / tick) * tick : price;
}
```

**Problem:** `std::round()` runder til nærmeste, ikke til fordelaktig side.

### 4.2 Konsekvens

| Side | Ønsket runding | Faktisk runding | Risiko |
|------|----------------|-----------------|--------|
| BUY  | floor (ned) | nearest | Kan betale MER enn planlagt |
| SELL | ceil (opp) | nearest | Kan motta MINDRE enn planlagt |

### 4.3 Hvor brukes round_price_nearest()?

```
Grep: "round_price_nearest"
- core/math_utils.h:237 (definisjon)
- adapters/common/base_adapter.h:379 (for limit orders)
```

**Konklusjon:** For market orders er dette uproblematisk (ingen pris sendes). For limit orders kan det gi marginal ulempe, men ikke kritisk.

**Risiko:** MEDIUM - kan påvirke limit order fills marginalt

---

## 5. MIN_EDGE_THRESHOLD

### 5.1 Hva er verdien?

**Fil:** [core/math_utils.h:18](core/math_utils.h#L18)

```cpp
static constexpr double MIN_EDGE_THRESHOLD = 1e-9;  // 0.00000001 bps
```

### 5.2 Hvordan brukes det?

**Fil:** [core/math_utils.h:186-188](core/math_utils.h#L186-L188)

```cpp
static inline bool route_valid(double pnl, double edge) {
    return (edge > MIN_EDGE_THRESHOLD) && std::isfinite(pnl);
}
```

### 5.3 Analyse

**Problem:** 1e-9 er LANGT under numerisk støy for double-presisjon multiplikasjoner.

| Terskel | I bps | Formål |
|---------|-------|--------|
| 1e-9 | 0.00000001 | Numerisk støy-filter |
| 1e-6 | 0.0001 | Minimal numerisk margin |
| 1e-4 (0.01%) | 1 bps | Minimal reell profit |
| 2e-3 (0.2%) | 20 bps | Typisk fee + spread |

**Faktisk funksjon:** `route_valid()` filtrerer primært på `isfinite()`, ikke på profitabilitet.

**Konklusjon:** MIN_EDGE_THRESHOLD fungerer som NUMERISK GUARD, ikke som TRADE GATE. Reell profitabilitetsfiltrering skjer via `config.min_edge_bps` i risk controller.

**Risiko:** HØY - hvis noen forventer at dette filtrerer uprofitable trades. Bør dokumenteres tydelig.

---

## 6. DEPTH SIZING DISKRETISERING

### 6.1 Returnerer depth_find_max_size() kontinuerlig verdi?

**Status:** JA

**Fil:** [trading/risk_controller.cpp:1246-1317](trading/risk_controller.cpp#L1246-L1317)

```cpp
double depth_find_max_size(
    const depth_snapshot_t *snap_leg1, /* ... */
    depth_result_t *out_result)
{
    // Binary search between min_start_qty and max_start_qty
    double lo = min_start_qty;
    double hi = max_start_qty;
    double best_qty = min_start_qty;
    // ...
    for (int i = 0; i < MAX_ITERATIONS && (hi - lo) / lo > TOLERANCE; ++i)
    {
        double mid = (lo + hi) / 2.0;  // Continuous value
        // ...
    }
    return best_qty;  // Returns continuous double
}
```

### 6.2 Når skjer LOT_SIZE runding?

**Fil:** [trading/order_executor.cpp:105](trading/order_executor.cpp#L105)

```cpp
// 2. LOT_SIZE rounding (if step_size provided)
double valid_qty = round_qty_down(req->qty, req->step_size);
```

### 6.3 Problem: Ingen re-simulering etter runding

**Eksempel:**
1. `depth_find_max_size()` returnerer 100.57 med edge = 5.1 bps
2. `round_qty_down(100.57, 1.0)` → 100.0
3. Med 100.0 kan faktisk edge være 4.8 bps (under terskel!)
4. Ingen sjekk før ordre sendes

**Konklusjon:** Det mangler re-simulering etter LOT_SIZE kvantisering.

**Risiko:** MEDIUM - kan resultere i trades med lavere edge enn forventet.

---

## 7. STALENESS / CLOCK DOMAIN

### 7.1 Hvordan beregnes quote age?

**Fil:** [trading/trading_bot.cpp:38-49](trading/trading_bot.cpp#L38-L49)

```cpp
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

### 7.2 Hvor kommer `ts` fra?

**Status:** JA - KORREKT CLOCK DOMAIN

**Bevis 1: Adapters bruker lokal tid**

**Fil:** [adapters/binance_adapter.cpp:528](adapters/binance_adapter.cpp#L528)
```cpp
quote.ts_local = timer::mono_ns();  // LOCAL monotonic time
```

**Fil:** [adapters/kraken_adapter.cpp:404,497](adapters/kraken_adapter.cpp#L404)
```cpp
quote.ts_local = timer::mono_ns();  // LOCAL monotonic time
```

**Fil:** [adapters/kucoin_adapter.cpp:316,393](adapters/kucoin_adapter.cpp#L316)
```cpp
quote.ts_local = timer::mono_ns();  // LOCAL monotonic time
```

**Bevis 2: App sender ts_local til runtime**

**Fil:** [apps/Run.cpp:228-231](apps/Run.cpp#L228-L231)
```cpp
runtime_push_tick_sync_by_indices(g_ctx,
    quote->i0, quote->j0,
    quote->venue_id, quote->bid, quote->ask,
    quote->ts_local, results, 64, &n_results);  // ← Uses ts_local!
```

**Bevis 3: Runtime lagrer til provenance**

**Fil:** [core/runtime.cpp:849,778](core/runtime.cpp#L849)
```cpp
uint64_t ingress_ts = ts_ns ? ts_ns : ticks_now_ns();  // Uses provided ts or local
// ...
ctx->prov[k].ts_ns = ingress_ts;  // Stored in provenance
```

### 7.3 Konklusjon

**Clock domain er KONSISTENT:**
1. Adapters setter `quote.ts_local = timer::mono_ns()` (lokal monoton tid)
2. App sender `quote->ts_local` til runtime
3. Runtime lagrer denne i provenance
4. trading_bot sammenligner med `ticks_now_ns()` (samme klokkekilde)

**Risiko:** LAV - clock domain er korrekt håndtert på tvers av hele stacken.

### 7.4 Dokumentert advarsel (deprecated)

**Fil:** [core/results.h:31-33](core/results.h#L31-L33)

```cpp
uint64_t oldest_leg_age_ns;  // Age of oldest leg relative to eval time (ns)
                             // NOTE: Only meaningful if tick ts_ns uses local time (ticks_now_ns())
```

Denne advarselen er KORREKT implementert - alle adapters bruker lokal tid.

---

## 8. COVERAGE GAP - Udokumenterte funksjoner

### 8.1 Søk etter funksjoner uten dokumentasjon

**Funnet:**

| Funksjon | Fil | Status |
|----------|-----|--------|
| `instrument_canonicalize()` | venue_symbol_normalizer.h | UDOKUMENTERT i math_inventory |
| `instrument_to_venue_dir()` | trading/instrument_registry.h | UDOKUMENTERT |
| `sym_to_venue()` | venue_symbol_normalizer.h | UDOKUMENTERT |

### 8.2 Math-funksjoner som bør dokumenteres

```cpp
// core/math_utils.h - DOKUMENTERT
fee_multiplier(), calc_edge_bps(), round_qty_down(), etc.

// trading/risk_controller.cpp - NYE, bør legges til
static double simulate_single_leg_exit(...)    // Line 1487-1525
static double simulate_two_leg_exit(...)       // Line 1530-1589
static double simulate_n_leg_exit(...)         // Line 1690-1768
```

**Konklusjon:** 3 exit-simuleringsfunksjoner mangler i math_inventory.md

**Risiko:** LAV - dokumentasjonsmangel, ikke funksjonell feil

---

## 9. CROSS-MODULE CONSISTENCY CHECK

### 9.1 Er fee_multiplier() brukt konsistent?

**Fil-søk:** `grep -r "fee_multiplier" --include="*.cpp" --include="*.h"`

| Fil | Linje | Bruk |
|-----|-------|------|
| core/math_utils.h | 53-55 | Definisjon: `1.0 - (fee_bps / 10000.0)` |
| risk_controller.cpp | 1147-1149 | `fee_mult1/2/3 = fee_multiplier(fee_bps_legN)` |
| risk_controller.cpp | 1519,1563,1586,1701,1764 | Exit simulation |
| trading_bot.cpp | 439,502,591,1272 | `net_recv_amount()` og exit path |

**Konklusjon:** `fee_multiplier()` brukes KONSISTENT på tvers av alle moduler.

### 9.2 Er calc_edge_bps() brukt konsistent?

| Fil | Linje | Formel |
|-----|-------|--------|
| core/math_utils.h | 76-78 | `((final/initial) - 1.0) * 10000` |
| risk_controller.cpp | 1222,1624,1634,1662,1671,1825 | Samme formel via funksjon |
| trading_bot.cpp | 606,706 | Samme formel via funksjon |

**Konklusjon:** Edge-beregning er KONSISTENT.

### 9.3 Er round_qty_down() brukt riktig?

| Fil | Linje | Kontekst |
|-----|-------|----------|
| core/math_utils.h | 225-227 | Definisjon: `floor(qty/step)*step` |
| order_executor.cpp | 105,391 | Pre-order validation |
| adapters/common/base_adapter.h | 379 | Adapter-level rounding |

**Konklusjon:** Quantity rounding er KONSISTENT - alltid ned.

---

## TOP 10 RISIKOPUNKTER

| # | Punkt | Alvorlighet | Beskrivelse |
|---|-------|-------------|-------------|
| 1 | MIN_EDGE_THRESHOLD | HØY | 1e-9 er numerisk støy, ikke profitfilter |
| 2 | Depth Sizing Gap | MEDIUM | Ingen re-sim etter LOT_SIZE runding |
| 3 | Price Rounding | MEDIUM | round_price_nearest() er ikke side-aware |
| 4 | Exit Sim Dokumentasjon | LAV | 3 funksjoner mangler i math_inventory |
| 5 | Variable Naming SIMD | LAV | fin0_ok betyr egentlig fin0_is_bad |
| 6 | (Tidligere) Fee Mismatch | FIKSET | net_recv_amount() løser dette |
| 7 | (Tidligere) Clock Domain | VERIFISERT | Alle adapters bruker ts_local = mono_ns() |
| 8 | Inverse Cell Semantikk | LAV | Korrekt, men kompleks å forstå |
| 9 | Limiting Leg Bug | KJENT | Kommentert ut i depth_find_max_size |
| 10 | Fee Validation | LAV | Fail-closed validering i net_recv_amount |

---

## APPENDIX A: KRITISKE KODE-SNIPPETS FOR HUMAN REVIEW

### A.1 Fee Application i Execution (FIKSET)

```cpp
// trading/trading_bot.cpp:429-439
static double net_recv_amount(const leg_exec_t *exec, double fee_bps)
{
    if (!exec) return 0.0;
    if (fee_bps < 0.0 || fee_bps >= 10000.0) return 0.0;  // Fail-closed
    double gross = compute_filled_recv(exec->plan.inverted, exec->fill.size, exec->fill.price);
    if (gross <= 0.0) return 0.0;
    return gross * fee_multiplier(fee_bps);  // ✅ Matches simulation
}
```

### A.2 SIMD isfinite Logic (KORREKT men forvirrende)

```cpp
// core/simd_engine.h:75-90
const uint64x2_t exp_mask = vdupq_n_u64(0x7FF0000000000000ULL);
uint64x2_t fin0_exp = vandq_u64(vreinterpretq_u64_f64(final0), exp_mask);
uint64x2_t fin0_ok = vceqq_u64(fin0_exp, exp_mask);  // TRUE = BAD (INF/NAN)
uint64x2_t bad0 = vorrq_u64(fin0_ok, pnl0_ok);
if (!vgetq_lane_u64(bad0, 0)) valid_mask |= 1;  // NOT bad = valid ✅
```

### A.3 Clock Domain Issue

```cpp
// trading/trading_bot.cpp:46
double age_ms = (double)(now_ns - ts) / 1e6;  // ⚠️ Assumes same clock
// If ts = exchange_time and now_ns = local_time:
// age_ms can be negative or wildly wrong!
```

### A.4 Depth Sizing Without Re-sim

```cpp
// trading/trading_bot.cpp:752-758
double optimal_size = find_optimal_size(...);  // Continuous value
// No LOT_SIZE quantization here!
// Rounding happens later in order_executor.cpp:105
// But no re-simulation to verify edge still holds
```

### A.5 MIN_EDGE_THRESHOLD

```cpp
// core/math_utils.h:18
static constexpr double MIN_EDGE_THRESHOLD = 1e-9;  // ≈ 0 bps

// core/math_utils.h:186-188
static inline bool route_valid(double pnl, double edge) {
    return (edge > MIN_EDGE_THRESHOLD) && std::isfinite(pnl);
    // ^-- Primarily a finitude check, not profitability!
}
```

---

## APPENDIX B: ANBEFALTE FORBEDRINGER

| # | Forbedring | Prioritet | Innsats |
|---|------------|-----------|---------|
| 1 | Øk MIN_EDGE_THRESHOLD eller fjern | HØY | LAV |
| 2 | Re-sim etter LOT_SIZE runding | MEDIUM | MEDIUM |
| 3 | Lag round_price_down/up for side-awareness | LAV | LAV |
| 4 | Rename SIMD variabler for klarhet | LAV | LAV |
| 5 | Dokumenter exit-sim funksjoner | LAV | LAV |

---

## KONKLUSJON

Systemet er i **MEGET GOD TILSTAND** etter denne NO GUESSES auditen:

**Verifisert KORREKT:**
- Fee-mismatch-buggen FIKSET via `net_recv_amount()`
- Clock domain KONSISTENT - alle adapters bruker `ts_local = timer::mono_ns()`
- Inverse cell semantikk KORREKT implementert
- SIMD isfinite masking KORREKT (tross forvirrende variabelnavn)
- Cross-module consistency VERIFISERT

**Gjenværende risikopunkter:**
1. **HØY:** MIN_EDGE_THRESHOLD (1e-9) er numerisk støy - bør økes eller dokumenteres
2. **MEDIUM:** Depth sizing mangler re-simulering etter LOT_SIZE runding
3. **LAV:** Dokumentasjon og navngivning kan forbedres

---

*Generert av Claude Code - NO GUESSES AUDIT*
*Sist oppdatert: 2025-12-23*
