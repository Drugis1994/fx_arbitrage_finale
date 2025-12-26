# MODERATE Improvements Implementation Plan

**Generated:** 2024-12-25
**Based on:** Comprehensive static analysis of HFT codebase
**Status:** Ready for implementation

---

## Executive Summary

The static analysis revealed a **well-optimized codebase** with sophisticated micro-optimizations already in place. The MODERATE improvements focus on:

1. **ILP exploitation** on x86 (dual-vector SIMD) - 15-25% gain
2. **Pair arbitrage optimization** (pre-computed indices, SIMD) - 20-30% + 4x
3. **Prefetch tuning** (row-stride aware depth) - 5-10% gain
4. **Minor polish** (inline hints, alignment) - 2-5% cumulative

**Total estimated improvement: 30-50% on affected paths**

---

## Implementation Order (Dependency-Safe)

### Phase 1: Zero-Risk Improvements (No behavior change)

| # | Task | Files | Impact | Risk |
|---|------|-------|--------|------|
| 1.1 | Pair-to-index pre-computed map | pair_arb_planner.cpp | 20-30% | Very Low |
| 1.2 | Row-stride prefetch tuning | engine.cpp:395 | 5-10% | Very Low |
| 1.3 | Route affinity sorting | engine.cpp:908 | 2-5% | Very Low |

### Phase 2: Low-Risk Enhancements

| # | Task | Files | Impact | Risk |
|---|------|-------|--------|------|
| 2.1 | Dual-vector SIMD (x86) | simd_engine.h | 15-25% | Low |
| 2.2 | Inline hints on small funcs | Various headers | 2-5% | Low |
| 2.3 | Cache-line alignment fixes | engine.cpp structs | 2-3% | Low |

### Phase 3: Medium-Risk Restructuring

| # | Task | Files | Impact | Risk |
|---|------|-------|--------|------|
| 3.1 | SIMD pair spread calculation | pair_arb_planner.cpp | 4x | Medium |
| 3.2 | Venue cache pre-warming | runtime.cpp | 3-5% | Medium |

---

## Detailed Implementation Specs

### 1.1: Pair-to-Index Pre-Computed Map

**Problem:** O(n_ccy) linear search for each pair string
**Solution:** Pre-compute string→(from_idx, to_idx) map during init

**File:** `trading/pair_arb_planner.cpp`

**Current code (line 49-89):**
```cpp
for (const std::string &p : pairs) {
    int from_idx = -1, to_idx = -1;
    // ... O(n_ccy) loops to find indices
}
```

**New code:**
```cpp
// In pair_arb_planner.h - add member:
std::unordered_map<std::string, std::pair<int,int>> pair_to_indices_;

// In init (cold path):
void PairArbPlanner::build_pair_index(runtime_ctx *rt) {
    for (int i = 0; i < rt->n_ccy; ++i) {
        for (int j = 0; j < rt->n_ccy; ++j) {
            if (i != j) {
                std::string pair = std::string(rt->ccy_names[i]) + "/" + rt->ccy_names[j];
                pair_to_indices_[pair] = {i, j};
            }
        }
    }
}

// In hot path:
auto it = pair_to_indices_.find(p);
if (it != pair_to_indices_.end()) {
    from_idx = it->second.first;
    to_idx = it->second.second;
}
```

**Dependencies:** None
**Reversibility:** 100% (just remove map usage)
**Test:** Unit test with known pairs

---

### 1.2: Row-Stride Prefetch Tuning

**Problem:** Fixed prefetch depth (n > 70 threshold) not optimal for large matrices
**Solution:** Dynamic depth based on matrix size

**File:** `core/engine.cpp:395-431`

**Current code:**
```cpp
const bool use_price_prefetch = (n > 70);
// ... prefetch next batch (k+4)
```

**New code:**
```cpp
// Empirical tuning based on L2 cache size (256KB typical)
// Row size = n * 8 bytes, L2 holds ~32K doubles
// For n=100: row=800 bytes, ~320 rows fit in L2
// Prefetch depth should be: 8 for n>100, 4 for n>50, 2 otherwise
const int prefetch_depth = (n > 100) ? 8 : (n > 50) ? 4 : 2;
const bool use_price_prefetch = (n > 30);  // Lower threshold

// In loop:
if (k + prefetch_depth < R && use_price_prefetch) {
    int pf_idx = k + prefetch_depth;
    int pf_mid = e->routes.pairs[pf_idx].mid0;
    int pf_end = e->routes.pairs[pf_idx].end0;
    __builtin_prefetch(&ask_rows[start0][pf_mid], 0, 1);  // L2 hint (1)
    __builtin_prefetch(&ask_rows[pf_mid][pf_end], 0, 1);
    __builtin_prefetch(&bid_rows[pf_end][start0], 0, 1);
}
```

**Dependencies:** None
**Reversibility:** 100%
**Test:** Benchmark with matrices n=50, 100, 200

---

### 1.3: Route Affinity Sorting

**Problem:** Routes sorted only by (mid0, end0), not by memory stride
**Solution:** Secondary sort by end0-start0 distance for TLB reuse

**File:** `core/engine.cpp:899-920`

**Current code:**
```cpp
std::sort(e->routes.pairs, e->routes.pairs + e->routes.n_routes,
          [](const route_pair_t& a, const route_pair_t& b) {
              if (a.mid0 != b.mid0) return a.mid0 < b.mid0;
              return a.end0 < b.end0;
          });
```

**New code:**
```cpp
const int start0 = e->routes.start0;
const int n = e->n_ccy;
std::sort(e->routes.pairs, e->routes.pairs + e->routes.n_routes,
          [start0, n](const route_pair_t& a, const route_pair_t& b) {
              // Primary: group by mid currency
              if (a.mid0 != b.mid0) return a.mid0 < b.mid0;
              // Secondary: group by distance to start (TLB locality)
              int dist_a = (a.end0 >= start0) ? (a.end0 - start0) : (n - start0 + a.end0);
              int dist_b = (b.end0 >= start0) ? (b.end0 - start0) : (n - start0 + b.end0);
              if (dist_a != dist_b) return dist_a < dist_b;
              // Tertiary: by end currency
              return a.end0 < b.end0;
          });
```

**Dependencies:** None (only affects init-time sort)
**Reversibility:** 100%
**Test:** Benchmark TLB misses with perf stat

---

### 2.1: Dual-Vector SIMD (x86 AVX2)

**Problem:** x86 processes 4 routes (one __m256d), ARM processes 4 (two float64x2_t)
**Solution:** Use two __m256d vectors for 8-route ILP

**File:** `core/simd_engine.h:110-165`

**Current code:**
```cpp
// x86: Single 256-bit vector
__m256d v_qty_mid = _mm256_mul_pd(v_start, v_p1);
// ... 4 sequential multiplies
```

**New code:**
```cpp
// x86: Dual 256-bit vectors for ILP (8 routes total)
inline void simd_tri_simulate_8x(
    double start_qty,
    const double *p1,  // 8 prices
    const double *p2,
    const double *p3,
    double fee_mult,
    double *out_final,
    double *out_edge
) {
    __m256d v_start = _mm256_set1_pd(start_qty);
    __m256d v_fee = _mm256_set1_pd(fee_mult);

    // Load 8 prices as 2x4
    __m256d v_p1_0 = _mm256_loadu_pd(&p1[0]);
    __m256d v_p1_1 = _mm256_loadu_pd(&p1[4]);
    __m256d v_p2_0 = _mm256_loadu_pd(&p2[0]);
    __m256d v_p2_1 = _mm256_loadu_pd(&p2[4]);
    __m256d v_p3_0 = _mm256_loadu_pd(&p3[0]);
    __m256d v_p3_1 = _mm256_loadu_pd(&p3[4]);

    // Interleaved computation for ILP
    __m256d v_qty_mid_0 = _mm256_mul_pd(v_start, v_p1_0);
    __m256d v_qty_mid_1 = _mm256_mul_pd(v_start, v_p1_1);  // Independent

    __m256d v_qty_end_0 = _mm256_mul_pd(v_qty_mid_0, v_p2_0);
    __m256d v_qty_end_1 = _mm256_mul_pd(v_qty_mid_1, v_p2_1);

    __m256d v_final_gross_0 = _mm256_mul_pd(v_qty_end_0, v_p3_0);
    __m256d v_final_gross_1 = _mm256_mul_pd(v_qty_end_1, v_p3_1);

    __m256d v_final_0 = _mm256_mul_pd(v_final_gross_0, v_fee);
    __m256d v_final_1 = _mm256_mul_pd(v_final_gross_1, v_fee);

    // Store results
    _mm256_storeu_pd(&out_final[0], v_final_0);
    _mm256_storeu_pd(&out_final[4], v_final_1);

    // Compute edge: (final/start - 1) * 10000
    __m256d v_bps = _mm256_set1_pd(10000.0);
    __m256d v_one = _mm256_set1_pd(1.0);
    __m256d v_ratio_0 = _mm256_div_pd(v_final_0, v_start);
    __m256d v_ratio_1 = _mm256_div_pd(v_final_1, v_start);
    __m256d v_edge_0 = _mm256_mul_pd(_mm256_sub_pd(v_ratio_0, v_one), v_bps);
    __m256d v_edge_1 = _mm256_mul_pd(_mm256_sub_pd(v_ratio_1, v_one), v_bps);
    _mm256_storeu_pd(&out_edge[0], v_edge_0);
    _mm256_storeu_pd(&out_edge[4], v_edge_1);
}
```

**Changes to engine.cpp:**
```cpp
// Change loop stride from 4 to 8
for (; k + 7 < R; k += 8) {
    // Load 8 routes worth of prices
    // Call simd_tri_simulate_8x
    // Process 8 results
}
// Keep existing 4x and scalar fallback for remainder
```

**Dependencies:** Requires engine.cpp loop change
**Reversibility:** Keep existing 4x as fallback
**Test:** Benchmark throughput, verify edge calculations match

---

### 2.2: Inline Hints on Small Functions

**Problem:** Some small utility functions might not be inlined
**Solution:** Add [[gnu::always_inline]] to critical small functions

**Files to modify:**

| File | Function | Lines |
|------|----------|-------|
| math_utils.h | `compute_filled_recv()` | 106-110 |
| math_utils.h | `is_profitable_edge()` | 119-121 |
| math_utils.h | `route_valid()` | 128-130 |
| math_utils.h | `round_qty_down()` | 144-146 |
| math_utils.h | `round_price_nearest()` | 156-158 |

**Pattern:**
```cpp
// Before:
static inline double foo(double x) { return x; }

// After:
[[gnu::always_inline]] static inline double foo(double x) { return x; }
```

**Dependencies:** None
**Reversibility:** 100%
**Test:** Check assembly output for inlining

---

### 2.3: Cache-Line Alignment Fixes

**Problem:** Some hot structs may not be cache-aligned
**Solution:** Add alignas(64) to critical structs

**File:** `core/engine.cpp`

**Structs to align:**

```cpp
// route_pair_t - accessed in tight loop
struct alignas(16) route_pair_t {  // 16 = 2 ints (8 bytes) + padding
    int mid0;
    int end0;
};

// leg_view - passed by value frequently
struct alignas(32) leg_view {
    double bid;
    double ask;
    uint64_t ts_ns;
    int venue_id;
};
```

**Dependencies:** None
**Reversibility:** 100%
**Test:** Verify struct sizes, benchmark

---

### 3.1: SIMD Pair Spread Calculation

**Problem:** O(n²) scalar spread calculations in pair_arb_planner
**Solution:** Batch 4 pairs with SIMD

**File:** `trading/pair_arb_planner.cpp:127-200`

**New data structure (SoA):**
```cpp
struct VenueQuotesSoA {
    alignas(32) double asks[MAX_VENUES];
    alignas(32) double bids[MAX_VENUES];
    alignas(32) double fees[MAX_VENUES];
    int venue_ids[MAX_VENUES];
    int count;
};
```

**New SIMD function:**
```cpp
// Compute 4 spreads at once
inline void compute_spreads_4x(
    const double *sell_prices,  // 4 venues selling
    const double *buy_prices,   // 4 venues buying
    const double *fee_mult_sell,
    const double *fee_mult_buy,
    double *out_net_spread_bps
) {
    __m256d v_sell = _mm256_loadu_pd(sell_prices);
    __m256d v_buy = _mm256_loadu_pd(buy_prices);
    __m256d v_fee_s = _mm256_loadu_pd(fee_mult_sell);
    __m256d v_fee_b = _mm256_loadu_pd(fee_mult_buy);

    // net_mult = (sell/buy) * fee_sell * fee_buy
    __m256d v_ratio = _mm256_div_pd(v_sell, v_buy);
    __m256d v_net = _mm256_mul_pd(_mm256_mul_pd(v_ratio, v_fee_s), v_fee_b);

    // spread_bps = (net - 1) * 10000
    __m256d v_one = _mm256_set1_pd(1.0);
    __m256d v_bps = _mm256_set1_pd(10000.0);
    __m256d v_spread = _mm256_mul_pd(_mm256_sub_pd(v_net, v_one), v_bps);

    _mm256_storeu_pd(out_net_spread_bps, v_spread);
}
```

**Dependencies:** Requires SoA data layout
**Reversibility:** Keep scalar as reference
**Test:** Compare results with scalar, benchmark

---

### 3.2: Venue Cache Pre-Warming

**Problem:** Hash table lookups for venue books
**Solution:** Pre-warm vector of active venue pointers

**File:** `core/runtime.cpp`

**New member:**
```cpp
struct runtime_ctx {
    // ... existing members ...

    // Pre-warmed cache of active venues (set during start)
    std::vector<venue_book*> active_venue_cache_;
    bool cache_valid_ = false;
};
```

**In runtime_start():**
```cpp
void runtime_start(runtime_ctx *ctx) {
    // ... existing code ...

    // Pre-warm venue cache
    ctx->active_venue_cache_.clear();
    ctx->active_venue_cache_.reserve(ctx->venue_books.size());
    for (auto &book : ctx->venue_books) {
        ctx->active_venue_cache_.push_back(book.get());
    }
    ctx->cache_valid_ = true;
}
```

**In hot path (runtime_poll):**
```cpp
// Instead of iterating venue_books map:
if (ctx->cache_valid_) {
    for (venue_book *book : ctx->active_venue_cache_) {
        // Direct pointer access, no hash lookup
    }
}
```

**Dependencies:** Requires invalidation on venue add/remove
**Reversibility:** 100% (fallback to map iteration)
**Test:** Verify cache stays in sync, benchmark

---

## Risk Assessment Matrix

| Improvement | What Could Break | Detection | Mitigation |
|-------------|-----------------|-----------|------------|
| 1.1 Pair map | Wrong pair indices | Unit test | Compare with linear search |
| 1.2 Prefetch | None (hint only) | N/A | N/A |
| 1.3 Route sort | Correctness OK, perf may vary | Benchmark | Keep original as fallback |
| 2.1 Dual SIMD | Edge calculation drift | Epsilon compare | Dual-path validation |
| 2.2 Inline | None (compiler hint) | N/A | N/A |
| 2.3 Alignment | ABI change if exported | Test link | Keep padding explicit |
| 3.1 SIMD spread | Precision differences | Epsilon compare | Scalar reference |
| 3.2 Venue cache | Stale pointers | Epoch validation | Invalidation protocol |

---

## Implementation Checklist

- [ ] Phase 1.1: Pair-to-index map
  - [ ] Add map to PairArbPlanner
  - [ ] Build index in init
  - [ ] Replace linear search
  - [ ] Unit test

- [ ] Phase 1.2: Prefetch tuning
  - [ ] Calculate dynamic depth
  - [ ] Lower threshold to n>30
  - [ ] Benchmark with perf stat

- [ ] Phase 1.3: Route affinity sort
  - [ ] Add distance-based secondary sort
  - [ ] Benchmark TLB misses

- [ ] Phase 2.1: Dual SIMD
  - [ ] Implement simd_tri_simulate_8x
  - [ ] Modify engine loop for 8x stride
  - [ ] Keep 4x fallback
  - [ ] Validate edge accuracy

- [ ] Phase 2.2: Inline hints
  - [ ] Add [[gnu::always_inline]] to 5 functions
  - [ ] Verify in assembly

- [ ] Phase 2.3: Alignment
  - [ ] Align route_pair_t to 16
  - [ ] Align leg_view to 32
  - [ ] Test struct sizes

- [ ] Phase 3.1: SIMD spread
  - [ ] Create VenueQuotesSoA
  - [ ] Implement compute_spreads_4x
  - [ ] Restructure pair arb loop
  - [ ] Validate against scalar

- [ ] Phase 3.2: Venue cache
  - [ ] Add cache vector to runtime_ctx
  - [ ] Warm cache in runtime_start
  - [ ] Use cache in runtime_poll
  - [ ] Add invalidation on venue change

---

## Success Metrics

| Metric | Current | Target | Method |
|--------|---------|--------|--------|
| Tick→Decision latency | ~80ns | ~60ns | TSC timing |
| Routes/μs (SIMD) | ~150 | ~200 | Benchmark |
| Pair arb latency | ~10μs | ~5μs | Profile |
| TLB misses/tick | Unknown | -20% | perf stat |

---

## Rollback Plan

Each improvement is **independently reversible**:

1. All changes are additive (new functions, not replacing)
2. Fallback paths preserved (scalar, 4x SIMD)
3. Compile-time feature flags available:
   ```cpp
   #define USE_8X_SIMD 1
   #define USE_PAIR_INDEX_MAP 1
   #define USE_VENUE_CACHE 1
   ```

---

*Plan ready for implementation. Proceed with Phase 1?*
