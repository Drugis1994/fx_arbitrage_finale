# Redundancy & Consolidation Analysis

**Generert:** 2025-12-23
**Status:** BLOCKER IDENTIFIED (se A.1)

---

## Sammendrag

| ID | Område | Risiko | Anbefaling |
|----|--------|--------|------------|
| **A.1** | simd_isfinite_4x | **BLOCKER** | Bugfix ASAP |
| B.1 | engine.cpp threshold | Lav | Konsolider |
| C.1 | Quantity rounding | Lav | Canonical helper |
| C.2 | Price rounding | Lav | Canonical helper |
| D.1 | Triangle double-product | Ingen | La stå |
| E.1 | Fee multiplier caching | Medium | Eksperimenter |
| F.1 | EPS vs økonomisk terskel | N/A | Kun dokumenter |

---

## A) BLOCKER: simd_isfinite_4x Inkonsistens

### A.1 Evidens

**NEON-implementasjon (`core/fast_math.h:54-79`):**
```cpp
// Check for NaN/Inf by comparing exponent bits
// Inf/NaN have all exponent bits set (0x7FF)
uint64x2_t exp_mask = vdupq_n_u64(0x7FF0000000000000ULL);
uint64x2_t exp0 = vandq_u64(v0, exp_mask);
uint64x2_t is_bad0 = vceqq_u64(exp0, exp_mask);  // TRUE if exp==0x7FF
```
→ **Korrekt isfinite**: avviser både NaN og ±Inf

**AVX2-implementasjon (`core/fast_math.h:103-107`):**
```cpp
__m256d check = _mm256_cmp_pd(v, v, _CMP_EQ_OQ);  // NaN != NaN
return _mm256_movemask_pd(check);
```
→ **FEIL! Dette er `isnotnan`, ikke `isfinite`**. Aksepterer ±Inf.

**Scalar-implementasjon (`core/fast_math.h:120-126`):**
```cpp
if (std::isfinite(vals[i])) mask |= (1 << i);
```
→ **Korrekt isfinite**: bruker stdlib

### A.2 Reasoning Test

| Input | NEON (exp check) | AVX2 (v==v) | Scalar (std::isfinite) |
|-------|------------------|-------------|------------------------|
| `1.0` | valid (1) | valid (1) | valid (1) |
| `NaN` | invalid (0) | invalid (0) | invalid (0) |
| `+Inf` | invalid (0) | **valid (1)** ❌ | invalid (0) |
| `-Inf` | invalid (0) | **valid (1)** ❌ | invalid (0) |

### A.3 Impact

- **Produksjonsmiljø:** x86-64 servere vil akseptere routes med Inf-verdier
- **Konsekvens:** Potensielt trade på ugyldig pris/quantity (divisjon med 0 gir Inf)
- **Når det skjer:** Hvis `start_qty = 0` eller `p1/p2/p3 = 0` (tom orderbok)

### A.4 Foreslått Bugfix (minimal patch)

```cpp
// Option 1: Correct AVX2 isfinite (check abs(x) <= DBL_MAX)
static inline int simd_isfinite_4x(const double *vals) {
    __m256d v = _mm256_loadu_pd(vals);
    // Extract absolute value (clear sign bit)
    __m256d abs_mask = _mm256_castsi256_pd(_mm256_set1_epi64x(0x7FFFFFFFFFFFFFFFLL));
    __m256d abs_v = _mm256_and_pd(v, abs_mask);
    // Compare with DBL_MAX
    __m256d max_val = _mm256_set1_pd(DBL_MAX);
    __m256d finite = _mm256_cmp_pd(abs_v, max_val, _CMP_LE_OQ);
    return _mm256_movemask_pd(finite);
}

// Option 2: Rename to clarify semantics (breaking change)
// static inline int simd_isnotnan_4x(const double *vals);
```

**Anbefalt:** Option 1 (fix uten API-breaking)

### A.5 Verifikasjon

1. **Unit test:** Legg til i `tests/`:
```cpp
TEST(FastMath, SimdIsfinite4x_RejectsInf) {
    double vals[4] = {1.0, INFINITY, -INFINITY, NAN};
    int mask = simd_isfinite_4x(vals);
    EXPECT_EQ(mask, 0b0001);  // Bare vals[0] er finite
}
```

2. **Microbench:** Sammenlign latency før/etter fix (forvent ~0-2 cycle diff)

3. **Regression:** Kjør eksisterende triangle-tests, bekreft ingen endring i output for normale verdier

---

## B) Duplisert Hot-Path Threshold Check

### B.1 Evidens

Tre steder i `core/engine.cpp`:

| Linje | Kode | Rekkefølge |
|-------|------|------------|
| 468 | `!std::isfinite(pnl_val) \|\| !(edge_val > MIN_EDGE_THRESHOLD)` | isfinite først |
| 649 | `!(edge_val > MIN_EDGE_THRESHOLD) \|\| !std::isfinite(pnl_val)` | threshold først |
| 1146 | `!(edge_val > MIN_EDGE_THRESHOLD) \|\| !std::isfinite(pnl_val)` | threshold først |

### B.2 Semantisk Analyse

- **Logisk ekvivalent:** Ja, `||` er kommutativ for bool
- **Performance:** Rekkefølge påvirker branch prediction. `threshold først` er bedre (threshold fail er vanligere enn isfinite fail)
- **Inkonsistens:** Linje 468 har "feil" rekkefølge

### B.3 Foreslått Konsolidering

Legg til i `core/math_utils.h`:
```cpp
/**
 * Check if route results are valid for trading.
 * Returns false if pnl is NaN/Inf or edge is below threshold.
 */
[[nodiscard]] static inline bool route_valid(double pnl, double edge) {
    // Threshold check first (more likely to fail)
    return (edge > MIN_EDGE_THRESHOLD) && std::isfinite(pnl);
}
```

Erstatt alle tre steder med:
```cpp
if (!route_valid(pnl_val, edge_val)) [[unlikely]] continue;
```

### B.4 Verifikasjon

1. **Grep-diff:** `grep -n "isfinite.*MIN_EDGE\|MIN_EDGE.*isfinite" core/engine.cpp` → 0 matches etter
2. **ASM diff:** Kompiler før/etter, sammenlign generert kode (skal være identisk pga inline)
3. **Perf:** Kjør benchmark, bekreft ingen regression

### B.5 Risiko

**Lav.** Ren refaktor, semantikk uendret.

---

## C) Quantity/Price Rounding

### C.1 Evidens - Quantity Rounding

| Fil | Linje | Formel |
|-----|-------|--------|
| `trading/order_executor.cpp` | 106 | `floor(qty / step_size) * step_size` |
| `adapters/common/base_adapter.h` | 293 | `std::floor(q / m.lot_step) * m.lot_step` |
| `optimizations/binance_ws_api.cpp` | 412 | `std::floor(qty / step) * step` |
| `optimizations/bybit_ws_api.cpp` | 609 | `std::floor(qty / meta.qty_step) * meta.qty_step` |
| `optimizations/okx_ws_api.cpp` | 632 | `std::floor(qty / meta.lot_step) * meta.lot_step` |

**Observasjon:** Alle bruker `floor` (round down) - IDENTISK policy.

### C.2 Evidens - Price Rounding

| Fil | Linje | Formel |
|-----|-------|--------|
| `optimizations/binance_ws_api.cpp` | 435 | `std::round(price / tick) * tick` |
| `optimizations/bybit_ws_api.cpp` | 627 | `std::round(price / tick) * tick` |
| `optimizations/okx_ws_api.cpp` | 651 | `std::round(price / tick) * tick` |

**Observasjon:** Alle bruker `round` (nearest) - IDENTISK policy.

### C.3 Foreslått Canonical API

Legg til i `core/math_utils.h`:
```cpp
/**
 * Round quantity DOWN to lot step (exchange requirement).
 * @param qty Raw quantity
 * @param step Lot size step (must be > 0)
 * @return Rounded quantity, or qty if step <= 0
 */
static inline double round_qty_down(double qty, double step) {
    return (step > 0.0) ? std::floor(qty / step) * step : qty;
}

/**
 * Round price to NEAREST tick (exchange requirement).
 * @param price Raw price
 * @param tick Price tick size (must be > 0)
 * @return Rounded price, or price if tick <= 0
 */
static inline double round_price_nearest(double price, double tick) {
    return (tick > 0.0) ? std::round(price / tick) * tick : price;
}
```

### C.4 Hvorfor IKKE full konsolidering

Venue-klassene har ekstra logikk:
- Min/max clamping
- Metadata lookup (mutex lock)
- Fallback hvis ingen metadata

**Anbefaling:** Bruk canonical helper inne i venue-klassene, men behold klasse-metoden for full logikk:
```cpp
double BinanceWsApi::format_quantity(...) {
    // ... metadata lookup ...
    double rounded = round_qty_down(qty, step);  // <-- bruk helper
    // ... clamping ...
}
```

### C.5 Verifikasjon

1. **Unit test:** `round_qty_down(1.234, 0.01) == 1.23`
2. **Unit test:** `round_price_nearest(1.234, 0.01) == 1.23`
3. **Integration:** Kjør order execution tests

### C.6 Risiko

**Lav.** Matematikken er identisk, bare refaktor.

---

## D) Triangle Math - Dobbelt Produkt

### D.1 Evidens

`core/math_utils.h`:
```cpp
// calc_triangle_final: start_qty * p1 * p2 * p3 * tri_fee_mult
// calc_triangle_edge:  (p1 * p2 * p3 * tri_fee_mult) - 1.0
```

### D.2 Analyse

- `calc_triangle_final` tar `start_qty` som argument
- `calc_triangle_edge` returnerer edge som desimal (ikke bps)
- De brukes IKKE sammen i samme kall-sti
- SIMD-versjonen (`simd_tri_simulate_4x`) beregner allerede alt i én pass

### D.3 Anbefaling

**La stå.** Ingen reell redundans å fikse. Funksjonene har ulik semantikk og bruk.

---

## E) Fee Multiplier Caching

### E.1 Evidens

`core/engine.cpp` kaller `compute_tri_fee_mult(e, v1, v2, v3)` per route:
```cpp
double tri_fee = compute_tri_fee_mult(e, v1, v2, v3);
```

Denne gjør lookup i fee-tabeller per venue.

### E.2 Analyse

- Fees endres sjelden (typisk ved reconnect eller scheduled update)
- Men caching introduserer invalidation-kompleksitet
- Hot path er allerede ~100-200ns, fee lookup er ~5-10ns

### E.3 Anbefaling

**Eksperimenter bak flagg.** Mål faktisk impact før implementering:

1. Legg til `--cache-fee-mult` flagg
2. Precompute `fee_mult[venue][venue][venue]` ved fee-oppdatering
3. Benchmark med/uten

**Risiko:** Medium. Kan introdusere stale fees hvis invalidation feiler.

---

## F) EPS vs Økonomisk Terskel

### F.1 Evidens

```cpp
static constexpr double MIN_EDGE_THRESHOLD = 1e-9;
```

Brukes som gating i hot path:
```cpp
if (!(edge_val > MIN_EDGE_THRESHOLD)) continue;
```

### F.2 Analyse

- `1e-9` er numerisk støy-filter, ikke økonomisk terskel
- Økonomisk terskel (f.eks. "minimum 5 bps profit") bør være konfigurerbar
- Men å endre semantikk vil påvirke trading output

### F.3 Anbefaling

**Kun dokumenter nå.** Splitt IKKE uten eksplisitt brukerforespørsel:

```cpp
// Numerical noise filter (not economic threshold)
// Economic filtering should be done downstream with user-configured thresholds
static constexpr double MIN_EDGE_THRESHOLD = 1e-9;
```

---

## Prioritert Endringsliste

### Umiddelbart (BLOCKER)

| # | Endring | Fil | Risiko | Effort |
|---|---------|-----|--------|--------|
| 1 | Fix AVX2 isfinite | `core/fast_math.h` | **Kritisk** | 1h |

### Kortsiktig (Lav risiko refaktor)

| # | Endring | Fil | Risiko | Effort |
|---|---------|-----|--------|--------|
| 2 | Konsolider route_valid() | `core/engine.cpp`, `core/math_utils.h` | Lav | 30m |
| 3 | Canonical round_qty_down() | `core/math_utils.h` | Lav | 30m |
| 4 | Canonical round_price_nearest() | `core/math_utils.h` | Lav | 15m |

### Eksperimenter (Bak flagg)

| # | Endring | Fil | Risiko | Effort |
|---|---------|-----|--------|--------|
| 5 | Fee multiplier cache | `core/engine.cpp` | Medium | 4h |

### Ikke anbefalt

| # | Endring | Grunn |
|---|---------|-------|
| - | Splitt EPS/økonomisk terskel | Semantikk-endring |
| - | Konsolider triangle math | Ingen reell redundans |

---

## Test/Benchmark Plan

### For bugfix A.1:

```bash
# 1. Unit test
cd tests && ./run_tests --gtest_filter=FastMath.SimdIsfinite*

# 2. Microbench
./benchmarks/fast_math_bench --benchmark_filter=simd_isfinite

# 3. Full regression
./run_all_tests.sh
```

### For refaktorer B-C:

```bash
# 1. Compile check
make clean && make

# 2. ASM diff (før)
objdump -d build/engine.o > before.asm

# 3. Apply changes, recompile

# 4. ASM diff (etter)
objdump -d build/engine.o > after.asm
diff before.asm after.asm  # Skal være minimal diff

# 5. Performance
./benchmarks/engine_bench --benchmark_repetitions=10
```

---

## Coverage Report

```
Analysert:
- core/fast_math.h: 100%
- core/simd_engine.h: 100%
- core/math_utils.h: 100%
- core/engine.cpp (hot paths): 100%
- trading/order_executor.cpp: 100%
- adapters/common/base_adapter.h: 100%
- optimizations/*_ws_api.cpp: 100%
```
