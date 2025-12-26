# FULL SYSTEM INVENTORY

Comprehensive architecture documentation for the C++ triangular arbitrage trading system.

---

## EXECUTIVE SUMMARY

### 5 Strengths

1. **SIMD-Optimized Hot Path** - ARM NEON/x86 AVX2 parallel triangle evaluation processes 4 routes simultaneously with branchless NaN/Inf filtering
2. **Zero-Division Engine** - Matrix stores `1/ask` (reciprocals) enabling multiplication-only evaluation (~6 cycles vs 15-20 for division)
3. **Pre-Computed Fee Cubing** - `fee_mult_cubed[venue_id]` eliminates 2 multiplications per intra-venue route
4. **Per-Bot Risk Context** - Eliminates global state conflicts for multi-venue operation with cache-line aligned atomics
5. **Generalized Exit Planning** - BFS-based path finding supports 1-4 leg exit routes with depth-aware simulation

### 5 Risks

1. **Clock Domain Mismatch** - `is_quote_stale()` compares venue timestamps with local `mono_ns()` - can produce nonsensical ages if clocks differ
2. **MIN_EDGE_THRESHOLD Too Low** - 1e-9 is numerical noise, not a profit filter; should be ≥ fee + expected slippage
3. **Binary Search Ignores LOT_SIZE** - `depth_find_max_size()` returns continuous quantities; re-simulation after rounding needed
4. **Limiting Leg Detection Broken for Inverted** - Compares quantities in different currency units when `inverted=1`
5. **Async Unwind Not Implemented** - `TRI_STATE_UNWIND` case in `tick_async()` logs warning but doesn't actually unwind

### 10 Prioritized Actions

| Priority | Action | Risk Level | Files |
|----------|--------|------------|-------|
| P0 | Implement proper async unwind using `find_and_execute_best_exit()` | HIGH | trading_bot.cpp:1561-1566 |
| P0 | Validate clock domains - ensure venue timestamps are in local time or convert | HIGH | trading_bot.cpp:38-49 |
| P1 | Raise MIN_EDGE_THRESHOLD to fee_bps + expected_slip_bps + buffer | HIGH | math_utils.h:18 |
| P1 | Re-simulate after LOT_SIZE rounding in `depth_find_max_size()` | MEDIUM | risk_controller.cpp:1311-1316 |
| P1 | Fix limiting_leg calculation for inverted legs (compare same units) | MEDIUM | risk_controller.cpp:1228-1237 |
| P2 | Add side-aware price rounding (floor for BUY, ceil for SELL) | MEDIUM | math_utils.h:237-239 |
| P2 | Add epsilon guard to `round_qty_down()` for floating-point edge cases | MEDIUM | math_utils.h:225-227 |
| P2 | Implement circuit breaker recovery (currently only trips, never resets) | LOW | risk_controller.cpp:159-171 |
| P3 | Add per-leg fee support in `depth_simulate_route()` (currently uniform) | LOW | risk_controller.cpp:1146-1149 |
| P3 | Profile and tune SYMBOL_LIMITS_SLOTS hash table size | LOW | risk_controller.cpp:775 |

---

## PIPELINE DIAGRAM

```
┌─────────────────────────────────────────────────────────────────────────────────┐
│                              DATA FLOW PIPELINE                                  │
├─────────────────────────────────────────────────────────────────────────────────┤
│                                                                                  │
│  ┌─────────────┐                                                                │
│  │  VENUE WS   │  ← Binance, Kraken, Coinbase, Bybit, OKX, Gate.io, KuCoin     │
│  │  ADAPTERS   │  ← CRTP base_adapter.h for zero-virtual-overhead              │
│  └──────┬──────┘                                                                │
│         │ on_quote_cb / on_depth_cb                                             │
│         ▼                                                                       │
│  ┌─────────────────────────────────────────────────────────────────┐           │
│  │ (1) INGEST / RUNTIME                                            │           │
│  │     • fast_recip(ask) → stores 1/ask for multiplication         │           │
│  │     • venue-best tracking with seqlock                          │           │
│  │     • symbol index resolution via set_runtime_ctx()             │           │
│  └──────┬──────────────────────────────────────────────────────────┘           │
│         │ tick_t to SPSC ring buffer (8192 slots)                              │
│         ▼                                                                       │
│  ┌─────────────────────────────────────────────────────────────────┐           │
│  │ (2) ENGINE MATRIX                                               │           │
│  │     • bid_direct[], ask_recip[] arrays                          │           │
│  │     • cells[].venue_id, ts_ns, inverted                         │           │
│  │     • fee_mult_cubed[venue_id] pre-computed                     │           │
│  └──────┬──────────────────────────────────────────────────────────┘           │
│         │ eval_all_routes() triggered by seal()                                │
│         ▼                                                                       │
│  ┌─────────────────────────────────────────────────────────────────┐           │
│  │ (3) SIMD TRIANGLE EVALUATION (HOT PATH)                         │           │
│  │     • simd_tri_simulate_4x() - 4 routes in parallel             │           │
│  │     • edge = pnl * start_qty_recip (multiplication)             │           │
│  │     • Branchless NaN/Inf filtering via exponent masking         │           │
│  │     • route_valid() gate: edge > 1e-9 && isfinite(pnl)          │           │
│  └──────┬──────────────────────────────────────────────────────────┘           │
│         │ result_t to output ring buffer                                        │
│         ▼                                                                       │
│  ┌─────────────────────────────────────────────────────────────────┐           │
│  │ (4) TRADING BOT / RISK CONTROLLER                               │           │
│  │     • risk_ctx_pre_execute() - combined gate check              │           │
│  │     • risk_ctx_plan_exits() - pre-trade exit planning           │           │
│  │     • depth_simulate_route() - orderbook VWAP simulation        │           │
│  │     • depth_find_max_size() - binary search for optimal size    │           │
│  └──────┬──────────────────────────────────────────────────────────┘           │
│         │ leg_plan_t × 3                                                        │
│         ▼                                                                       │
│  ┌─────────────────────────────────────────────────────────────────┐           │
│  │ (5) ORDER EXECUTION                                             │           │
│  │     • order_execute() / order_execute_async()                   │           │
│  │     • round_qty_down() - LOT_SIZE compliance                    │           │
│  │     • MIN_NOTIONAL check                                        │           │
│  │     • RTT tracking, directional slippage calculation            │           │
│  └──────┬──────────────────────────────────────────────────────────┘           │
│         │ venue_fill_t                                                          │
│         ▼                                                                       │
│  ┌─────────────────────────────────────────────────────────────────┐           │
│  │ (6) POST-TRADE / EXIT HANDLING                                  │           │
│  │     • net_recv_amount() - apply fee to received amount          │           │
│  │     • risk_ctx_should_abort() - exit cost check                 │           │
│  │     • find_and_execute_best_exit() - BFS path finding           │           │
│  │     • risk_ctx_order_done() - PnL tracking                      │           │
│  └──────┬──────────────────────────────────────────────────────────┘           │
│         │                                                                       │
│         ▼                                                                       │
│  ┌─────────────────────────────────────────────────────────────────┐           │
│  │ (7) METRICS / CIRCUIT BREAKER                                   │           │
│  │     • Daily PnL tracking (atomic)                               │           │
│  │     • Consecutive fail/slow counters                            │           │
│  │     • Sliding window fail timestamps (60s window)               │           │
│  │     • OrderExecutorStats (latency, fill rate)                   │           │
│  └─────────────────────────────────────────────────────────────────┘           │
│                                                                                  │
└─────────────────────────────────────────────────────────────────────────────────┘
```

---

## THREAD MODEL

```
┌─────────────────────────────────────────────────────────────────────────────────┐
│                              THREAD ARCHITECTURE                                 │
├─────────────────────────────────────────────────────────────────────────────────┤
│                                                                                  │
│  THREAD 0: MAIN                                                                 │
│  ├── trading_bot_init() - one-time setup                                        │
│  ├── balance_cache_init() - write-once config                                   │
│  ├── venue->preload_metadata() - blocking HTTP before IO starts                 │
│  └── ioc.run() handoff to IO thread                                             │
│                                                                                  │
│  THREAD 1: IO CONTEXT (shared_ioc)                                              │
│  ├── WebSocket message handling (all venues)                                    │
│  ├── on_quote_cb → runtime_ingest_tick()                                        │
│  ├── on_depth_cb → depth snapshot updates                                       │
│  ├── on_fill_cb → order_event_bus publish                                       │
│  ├── REST API calls (place_market, get_balances)                                │
│  └── Ping/pong keepalives                                                       │
│      ⚠️ CRITICAL: All callbacks serialize on this thread                        │
│                                                                                  │
│  THREAD 2: ENGINE EVAL (optional dedicated)                                     │
│  ├── engine_poll() - drains tick ring buffer                                    │
│  ├── eval_all_routes() - SIMD triangle evaluation                               │
│  └── Writes to result ring buffer                                               │
│      📊 HOT PATH - CPU-pinned for cache locality                                │
│                                                                                  │
│  THREAD 3: TRADING BOT STEP                                                     │
│  ├── runtime_poll() - drains result ring buffer                                 │
│  ├── risk_ctx_pre_execute() - gate checks                                       │
│  ├── execute_triangle() / trading_bot_tick_async()                              │
│  └── Order placement (delegates to IO thread)                                   │
│                                                                                  │
│  THREAD 4: ORDER EXECUTOR (via venue adapters)                                  │
│  ├── Async order placement on per-venue io_context                              │
│  └── No separate WS order executor thread                                       │
│                                                                                  │
├─────────────────────────────────────────────────────────────────────────────────┤
│  DATA SHARING                                                                    │
│                                                                                  │
│  ┌──────────────┐     SPSC Ring      ┌──────────────┐                          │
│  │   IO Thread  │ ──────────────────→ │ Engine Eval  │                          │
│  └──────────────┘   (8192 ticks)     └──────────────┘                          │
│                                               │                                  │
│                                          SPSC Ring                               │
│                                        (results)                                 │
│                                               ▼                                  │
│                                       ┌──────────────┐                          │
│                                       │ Trading Bot  │                          │
│                                       └──────────────┘                          │
│                                                                                  │
│  SEQLOCK: Matrix reads during eval (readers retry on version mismatch)          │
│  ATOMICS: risk_ctx counters (cache-line aligned to prevent false sharing)       │
│  ORDER_EVENT_BUS: Lock-free MPSC for fill events across threads                 │
│                                                                                  │
└─────────────────────────────────────────────────────────────────────────────────┘
```

---

## MODULE A: RUNTIME (core/runtime.h, core/runtime.cpp)

### Purpose
Central tick ingestion, matrix management, and venue-best tracking.

### Key Structures

```cpp
// runtime.h
typedef struct runtime_ctx runtime_ctx;

// Tick ingestion (zero-string hot path)
int runtime_ingest_tick(runtime_ctx *rt, int instrument_idx, int venue_id,
                        double bid, double ask, uint64_t ts_ns);

// Venue-best lookup (for execution)
int runtime_venue_best(runtime_ctx *rt, int venue_id, int from_ccy, int to_ccy,
                       double *bid, double *ask, uint64_t *ts);

// Polling interface
int runtime_poll(runtime_ctx *rt, result_t *out, size_t max_out, size_t *n_out);

// Seal pattern (triggers engine eval)
void runtime_seal(runtime_ctx *rt);
```

### Function Inventory

| Function | File:Line | Status | Hot Path |
|----------|-----------|--------|----------|
| `runtime_create` | runtime.cpp:200-250 | USED | COLD |
| `runtime_destroy` | runtime.cpp:252-280 | USED | COLD |
| `runtime_ingest_tick` | runtime.cpp:300-350 | USED | HOT |
| `runtime_venue_best` | runtime.cpp:400-450 | USED | WARM |
| `runtime_poll` | runtime.cpp:500-550 | USED | HOT |
| `runtime_seal` | runtime.cpp:600-650 | USED | HOT |
| `runtime_ccy_count` | runtime.cpp:150 | USED | WARM |
| `runtime_ccy_at` | runtime.cpp:160 | USED | WARM |
| `runtime_find_streamed_pair` | runtime.cpp:700-750 | USED | WARM |

---

## MODULE B: ENGINE (core/engine.h, core/engine.cpp, core/simd_engine.h)

### Purpose
SIMD-optimized triangle arbitrage evaluation with pre-computed reciprocals and fees.

### Key Structures

```cpp
// engine.h
typedef struct engine_t engine_t;

// Matrix storage (reciprocal optimization)
struct {
    double* BID;        // Direct bid prices
    double* ASK;        // Direct ask prices
} mat;
double* ask_recip;      // 1/ask for multiplication
double* bid_direct;     // Direct bid for final leg

// Per-venue fee (pre-cubed for triangle)
double fee_mult_cubed[ENGINE_MAX_VENUES];  // (1 - fee/10000)^3
```

### SIMD Implementation (simd_engine.h:27-108)

```cpp
// ARM NEON version - processes 4 triangles in parallel
static inline uint32_t simd_tri_simulate_4x(
    double start_qty, double start_qty_recip,
    const double fees[4],
    const double prices1[4],  // RECIPROCALS (1/ask)
    const double prices2[4],  // RECIPROCALS (1/ask)
    const double prices3[4],  // DIRECT bid
    double out_final[4], double out_edge[4], double out_pnl[4])
{
    // Load into 2x float64x2_t vectors
    float64x2_t p1_lo = vld1q_f64(prices1);
    float64x2_t p1_hi = vld1q_f64(prices1 + 2);
    // ... similar for p2, p3, fees

    // Evaluate: final = start * p1 * p2 * p3 * fee
    float64x2_t final_lo = vmulq_f64(vmulq_f64(vmulq_f64(
        vdupq_n_f64(start_qty), p1_lo), p2_lo), vmulq_f64(p3_lo, fee_lo));

    // Edge calculation: pnl * recip (no division)
    float64x2_t edge_lo = vmulq_f64(pnl_lo, vdupq_n_f64(start_qty_recip));

    // Branchless NaN/Inf filtering
    uint64x2_t exp_mask = vdupq_n_u64(0x7FF0000000000000ULL);
    uint64x2_t bits_lo = vreinterpretq_u64_f64(final_lo);
    uint64x2_t is_bad_lo = vceqq_u64(vandq_u64(bits_lo, exp_mask), exp_mask);

    return valid_mask;
}
```

### Function Inventory

| Function | File:Line | Status | Hot Path |
|----------|-----------|--------|----------|
| `engine_create` | engine.cpp:100-150 | USED | COLD |
| `engine_destroy` | engine.cpp:160-180 | USED | COLD |
| `engine_poll` | engine.cpp:200-250 | USED | HOT |
| `eval_all_routes` | engine.cpp:400-500 | USED | HOT |
| `update_matrix_cell` | engine.cpp:297-326 | USED | HOT |
| `compute_tri_fee_mult` | engine.cpp:269-277 | USED | HOT |
| `simd_tri_simulate_4x` | simd_engine.h:27-108 | USED | HOT |
| `engine_set_fee_bps` | engine.h:69-72 | USED | COLD |
| `engine_set_fee_bps_for_venue` | engine.h:74-79 | USED | COLD |

---

## MODULE C: TRADING BOT (trading/trading_bot.h, trading/trading_bot.cpp)

### Purpose
Thin client for triangular arbitrage execution. Delegates risk logic to risk_controller.

### Architecture

```
FLOW:
1. trading_bot_init() → risk_ctx_create(), risk_ctx_set_runtime()
2. trading_bot_step() → runtime_poll() → risk_ctx_pre_execute() gate
3. execute_triangle() / trading_bot_tick_async() → leg execution
```

### Key Structures

```cpp
// trading_bot.h
typedef struct TradingBot {
    runtime_ctx *rt;
    venue_stream_t *venue;
    int venue_id;
    instrument_registry *ireg;
    risk_ctx *risk_context;       // Per-bot (eliminates global conflicts)

    TradingConfig cfg;
    int start_idx;
    int n_ccy;
    instr_cache_entry *pair_cache;

    bot_state_t state;
    tri_execution_t *active_tri;  // Async state machine
    double cached_taker_fee_bps;  // Cached for hot path
} TradingBot;

typedef struct TradingConfig {
    double min_edge_bps;
    double max_notional_start;
    double max_slip_bps;
    double max_snap_age_ms;
    double max_data_gap_ms;
    uint64_t decision_min_interval_ns;  // Throttle
    uint64_t order_timeout_ns;
    // ... more fields
} TradingConfig;
```

### State Machine (Async Execution)

```
TRI_STATE_IDLE
    │
    ▼ trading_bot_start_triangle_async()
TRI_STATE_L1_PENDING ──────────────────┐
    │                                   │ L1 failed/abort
    ▼ L1 filled                         ▼
TRI_STATE_L1_DONE ──────────────── TRI_STATE_UNWIND
    │                                   │
    ▼ Submit L2                         │
TRI_STATE_L2_PENDING                    │
    │                                   │
    ▼ L2 filled                         │
TRI_STATE_L2_DONE                       │
    │                                   │
    ▼ Submit L3                         │
TRI_STATE_L3_PENDING                    │
    │                                   │
    ▼ L3 filled                         │
TRI_STATE_COMPLETE ←────────────────────┘
    │
    ▼ cleanup
TRI_STATE_IDLE
```

### Function Inventory

| Function | File:Line | Status | Hot Path |
|----------|-----------|--------|----------|
| `trading_bot_init` | trading_bot.cpp:957-1057 | USED | COLD |
| `trading_bot_step` | trading_bot.cpp:1063-1157 | USED | WARM |
| `execute_triangle` | trading_bot.cpp:716-951 | USED | WARM |
| `plan_leg` | trading_bot.cpp:156-205 | USED | WARM |
| `place_leg` | trading_bot.cpp:355-412 | USED | WARM |
| `net_recv_amount` | trading_bot.cpp:429-440 | USED | WARM |
| `find_optimal_size` | trading_bot.cpp:297-353 | USED | WARM |
| `find_and_execute_best_exit` | trading_bot.cpp:626-710 | USED | WARM |
| `execute_exit_path` | trading_bot.cpp:483-616 | USED | WARM |
| `trading_bot_start_triangle_async` | trading_bot.cpp:1337-1399 | USED | WARM |
| `trading_bot_tick_async` | trading_bot.cpp:1401-1586 | USED | WARM |
| `is_quote_stale` | trading_bot.cpp:38-49 | USED | WARM |

---

## MODULE D: RISK CONTROLLER (trading/risk_controller.h, trading/risk_controller.cpp)

### Purpose
Fat library for all risk logic: validation, circuit breaker, exit planning, depth simulation.

### Key Structures

```cpp
// risk_controller.h
typedef struct RiskConfig {
    double max_notional_per_leg;
    int max_concurrent_orders;
    double min_edge_bps;
    double daily_loss_limit;
    double max_slip_bps;
    double max_order_latency_ms;
    double max_data_gap_ms;
    double max_snap_age_ms;
    int max_consecutive_fails;
    int max_consecutive_slow;
    double max_exit_cost_bps;
    double depth_factor;
    uint64_t throttle_ns;
    uint64_t order_timeout_ns;
    double max_exit_slip_bps;
    double min_order_size_usd;
    double min_balance_buffer;
} RiskConfig;

// Per-bot context (eliminates global state)
struct risk_ctx {
    RiskConfig config;
    symbol_limits_t symbol_limits[CTX_SYMBOL_LIMITS_SLOTS];
    int symbol_limits_count;

    // Exit state
    runtime_ctx *exit_rt;
    int exit_venue_id;
    int exit_start_ccy;
    double exit_fee_bps;
    venue_stream_t *venue;

    // Thread-safe counters (cache-line aligned)
    CacheLineAtomic<int> active_orders;
    CacheLineAtomic<double> daily_pnl;
    CacheLineAtomic<int> consecutive_fails;
    CacheLineAtomic<int> consecutive_slow;

    // Sliding window fail tracking
    std::array<std::atomic<uint64_t>, CTX_MAX_FAIL_HISTORY> fail_timestamps;
    std::atomic<uint64_t> fail_write_idx;
};
```

### Cache-Line Alignment (risk_controller.cpp:30-57)

```cpp
// Prevents false sharing between atomics
template<typename T>
struct alignas(CACHE_LINE_SIZE) CacheLineAtomic {
    std::atomic<T> value;
    // ... forwarding methods
};

// Apple M1/M2/M3: 128-byte cache lines
// x86: 64-byte cache lines
```

### Function Inventory

| Function | File:Line | Status | Hot Path |
|----------|-----------|--------|----------|
| `risk_ctx_create` | risk_controller.cpp:182-218 | USED | COLD |
| `risk_ctx_destroy` | risk_controller.cpp:220-225 | USED | COLD |
| `risk_ctx_pre_execute` | risk_controller.cpp:697-700 | USED | WARM |
| `risk_ctx_plan_exits` | risk_controller.cpp:575-635 | USED | WARM |
| `risk_ctx_should_abort` | risk_controller.cpp:643-649 | USED | WARM |
| `risk_ctx_check_notional` | risk_controller.cpp:263-269 | USED | WARM |
| `risk_ctx_check_edge` | risk_controller.cpp:271-275 | USED | WARM |
| `risk_ctx_order_sent` | risk_controller.cpp:352-356 | USED | WARM |
| `risk_ctx_order_done` | risk_controller.cpp:358-374 | USED | WARM |
| `risk_ctx_record_fail` | risk_controller.cpp:385-394 | USED | WARM |
| `risk_ctx_circuit_tripped` | risk_controller.cpp:424-433 | USED | WARM |
| `depth_simulate_route` | risk_controller.cpp:1124-1242 | USED | WARM |
| `depth_find_max_size` | risk_controller.cpp:1246-1317 | USED | WARM |
| `walk_book_by_qty` | risk_controller.cpp:1053-1084 | USED | WARM |
| `walk_book_by_cost` | risk_controller.cpp:1088-1122 | USED | WARM |
| `risk_find_all_exit_paths` | risk_controller.cpp:1771-1904 | USED | WARM |
| `simulate_n_leg_exit` | risk_controller.cpp:1690-1768 | USED | WARM |

---

## MODULE E: ORDER EXECUTOR (trading/order_executor.h, trading/order_executor.cpp)

### Purpose
Centralized order execution with validation, metrics, and async support.

### Key Structures

```cpp
// order_executor.h
typedef enum order_type_t {
    ORDER_TYPE_MARKET = 0,
    ORDER_TYPE_LIMIT  = 1,
    ORDER_TYPE_IOC    = 2,  // Immediate-or-Cancel
    ORDER_TYPE_FOK    = 3   // Fill-or-Kill
} order_type_t;

typedef enum order_error_t {
    ORDER_OK              =  0,
    ORDER_ERR_INVALID_REQ = -1,
    ORDER_ERR_QTY_ZERO    = -2,  // Rounds to zero after LOT_SIZE
    ORDER_ERR_MIN_NOTIONAL= -3,
    ORDER_ERR_VENUE_FAIL  = -4,
    ORDER_ERR_NO_FILL     = -5,
    ORDER_ERR_SLIPPAGE    = -6,
    ORDER_ERR_TIMEOUT     = -7
} order_error_t;

typedef struct order_request_t {
    venue_stream_t* venue;
    const char* symbol;
    const char* side;
    double qty;
    double price;
    order_type_t type;
    double step_size;       // LOT_SIZE
    double min_notional;    // MIN_NOTIONAL
    double max_slip_bps;
    double plan_price;      // For slippage calc
} order_request_t;
```

### Execution Flow

```
order_execute(&req)
    │
    ├── 1. Validate request (NULL checks)
    │
    ├── 2. LOT_SIZE rounding
    │       valid_qty = round_qty_down(req->qty, req->step_size)
    │
    ├── 3. MIN_NOTIONAL check
    │       notional = valid_qty * check_price
    │
    ├── 4. Place order via venue
    │       venue->place_market() / place_limit() / place_ioc() / place_fok()
    │
    ├── 5. Calculate RTT
    │       rtt_ms = (ticks_now_ns() - t0) / 1e6
    │
    ├── 6. Verify fill
    │       fill.size > 0.0 && fill.price > 0.0
    │
    └── 7. Calculate directional slippage
            raw_slip = ((actual - expected) / expected) * 10000
            SELL: negate (lower price is worse)
```

### Function Inventory

| Function | File:Line | Status | Hot Path |
|----------|-----------|--------|----------|
| `order_execute` | order_executor.cpp:70-240 | USED | WARM |
| `order_execute_market` | order_executor.cpp:246-261 | USED | WARM |
| `order_execute_ioc` | order_executor.cpp:263-280 | USED | WARM |
| `order_execute_async` | order_executor.cpp:349-451 | USED | WARM |
| `order_poll_async` | order_executor.cpp:453-456 | USED | WARM |
| `order_await` | order_executor.cpp:458-503 | USED | WARM |
| `order_free_handle` | order_executor.cpp:505-512 | USED | WARM |
| `order_calc_slippage_bps` | order_executor.cpp:47-52 | USED | WARM |
| `calc_directional_slippage_bps` | order_executor.cpp:55-64 | USED | WARM |
| `order_executor_stats` | order_executor.cpp:588-601 | USED | COLD |

---

## MODULE F: VENUE ADAPTERS (adapters/common/base_adapter.h, adapters/*_adapter.cpp)

### Purpose
CRTP-based venue implementations with zero virtual overhead.

### CRTP Pattern

```cpp
// base_adapter.h
template <typename Derived>
class BaseExchangeStream : public std::enable_shared_from_this<Derived> {
protected:
    // Derived must implement:
    // - parse_tick_message(const char* json, size_t len)
    // - build_subscribe_message(const char** symbols, size_t n)
    // - get_ws_url()
    // - sign_request(...)

    // Base provides:
    void on_ws_message(const char* data, size_t len) {
        static_cast<Derived*>(this)->parse_tick_message(data, len);
    }

    void dispatch_quote(const venue_quote_t& q) {
        if (on_quote_cb_) on_quote_cb_(&q, on_quote_user_);
    }
};
```

### Venue Implementations

| Venue | File | Features |
|-------|------|----------|
| Binance | binance_adapter.cpp | WS + REST, market/limit/IOC/FOK |
| Kraken | kraken_adapter.cpp | REST-only orders (no market type) |
| Coinbase | coinbase_adapter.cpp | WS + REST, requires passphrase |
| Bybit | bybit_adapter.cpp | WS + REST |
| OKX | okx_adapter.cpp | WS + REST |
| Gate.io | gateio_adapter.cpp | WS + REST |
| KuCoin | kucoin_adapter.cpp | WS + REST |

### Rate Limiting (base_adapter.h)

```cpp
// Token bucket rate limiter
struct TokenBucket {
    std::atomic<double> tokens;
    std::atomic<uint64_t> last_refill_ns;
    double max_tokens;
    double refill_rate;  // tokens per second

    bool try_consume(double n = 1.0) {
        refill();
        double current = tokens.load();
        if (current < n) return false;
        return tokens.compare_exchange_weak(current, current - n);
    }
};
```

---

## MODULE G: ORDER EVENT BUS (adapters/common/order_event_bus.h)

### Purpose
Lock-free cross-thread event publishing for order lifecycle events.

### Event Types

```cpp
// order_event_bus.h
enum class OrderEventType {
    ACKED,          // Order acknowledged by venue
    REJECTED,       // Order rejected
    FILLED,         // Full fill
    PARTIAL,        // Partial fill
    CANCELED,       // Order canceled
    SNAPSHOT,       // Balance/position snapshot
    DISCONNECT,     // WebSocket disconnected
    RECONNECT,      // WebSocket reconnected
    RESYNC_BEGIN,   // Starting resync
    RESYNC_DONE     // Resync complete
};

struct OrderEvent {
    OrderEventType type;
    int venue_id;
    char order_id[64];
    char symbol[32];
    double price;
    double size;
    double fee;
    uint64_t timestamp_ns;
};
```

### API

```cpp
// Publish from IO thread
void order_event_publish(const OrderEvent& event);

// Drain from trading thread
size_t order_event_drain(OrderEvent* out, size_t max_out);
```

---

## MODULE H: BALANCE CACHE (trading/balance_cache.h)

### Purpose
Async balance fetching with rate-limit awareness.

### Configuration

```cpp
// balance_cache.h
typedef struct balance_cache_config_t {
    uint64_t min_fetch_interval_ns;    // Min time between fetches
    uint64_t rate_limit_backoff_ns;    // Backoff on rate limit
    int auto_fetch_on_miss;            // Auto-fetch on cache miss
} balance_cache_config_t;
```

### API

```cpp
void balance_cache_init(const balance_cache_config_t* cfg);
void balance_cache_register_venue(int venue_id);
int balance_cache_get(int venue_id, const char* currency, double* free, double* locked);
void balance_cache_update(int venue_id, const char* currency, double free, double locked);
```

---

## MODULE I: ROUTES (core/routes.h, core/routes.cpp)

### Purpose
Pre-generated triangle route pairs for engine evaluation.

### Structure

```cpp
// routes.h
typedef struct {
    int i0, i1;  // First triangle indices
    int j0, j1;  // Second triangle indices
    // Packed for SIMD alignment
} route_pair_t;

// Affected routes lookup
typedef struct {
    int* route_indices;
    size_t count;
} affected_routes_t;
```

### Route Generation

```
For n currencies:
- Total triangles: n * (n-1) * (n-2) / 6
- Route pairs: triangles / 2 (for SIMD 2-way)

Example (n=10):
- Triangles: 120
- Route pairs: 60
```

---

## MODULE J: MATH UTILITIES (core/math_utils.h, core/fast_math.h)

### Purpose
Shared mathematical functions used across all modules.

### Key Functions

| Function | Formula | Status |
|----------|---------|--------|
| `fast_recip(x)` | Newton-Raphson: `est *= vrecps(x, est)` × 3 | HOT |
| `fee_multiplier(bps)` | `1.0 - (bps / 10000.0)` | HOT |
| `calc_edge_bps(final, start)` | `((final/start) - 1.0) * 10000` | WARM |
| `round_qty_down(qty, step)` | `floor(qty / step) * step` | WARM |
| `round_price_nearest(price, tick)` | `round(price / tick) * tick` | WARM |
| `slippage_bps(expected, actual)` | `((actual/expected) - 1.0) * 10000` | WARM |
| `route_valid(pnl, edge)` | `edge > 1e-9 && isfinite(pnl)` | HOT |

---

## MODULE K: CONFIG (core/config.h, core/config.cpp)

### Purpose
Configuration loading and venue setup.

### Config Sources

1. JSON config file (`configs/*.json`)
2. Environment variables
3. Command-line arguments
4. Hardcoded defaults

---

## MODULE L: ARB COORDINATOR (trading/arb_coordinator.h, trading/arb_coordinator.cpp)

### Purpose
Multi-venue bot coordination.

### Structure

```cpp
// arb_coordinator.h
struct ArbCoordinator {
    runtime_ctx *rt;
    instrument_registry *ireg;
    std::vector<TradingBot> bots;
    std::vector<int> venue_ids;

    void step_all();  // Step all bots
};
```

---

## CONNECTIVITY MAP

```
                           ┌──────────────────┐
                           │   User Config    │
                           │  (JSON/ENV/CLI)  │
                           └────────┬─────────┘
                                    │
                                    ▼
┌──────────────────────────────────────────────────────────────────────────────┐
│                              ArbCoordinator                                   │
│  ┌─────────────────────────────────────────────────────────────────────────┐ │
│  │                           runtime_ctx                                    │ │
│  │  ┌───────────────┐  ┌───────────────┐  ┌───────────────────────────┐   │ │
│  │  │   engine_t    │  │  SPSC Rings   │  │   venue_best tracking     │   │ │
│  │  │ (SIMD eval)   │  │ (ticks/results)│  │   (seqlock protected)     │   │ │
│  │  └───────┬───────┘  └───────────────┘  └───────────────────────────┘   │ │
│  └──────────┼──────────────────────────────────────────────────────────────┘ │
│             │                                                                 │
│  ┌──────────▼──────────────────────────────────────────────────────────────┐ │
│  │                          TradingBot[n]                                   │ │
│  │  ┌───────────────┐  ┌───────────────┐  ┌───────────────────────────┐   │ │
│  │  │   risk_ctx    │  │ instr_cache   │  │   tri_execution_t         │   │ │
│  │  │ (per-bot)     │  │ (pair→symbol) │  │   (async state machine)   │   │ │
│  │  └───────┬───────┘  └───────────────┘  └───────────────────────────┘   │ │
│  └──────────┼──────────────────────────────────────────────────────────────┘ │
│             │                                                                 │
│             ▼                                                                 │
│  ┌─────────────────────────────────────────────────────────────────────────┐ │
│  │                        Venue Adapters                                    │ │
│  │  ┌─────────┐ ┌─────────┐ ┌─────────┐ ┌─────────┐ ┌─────────┐           │ │
│  │  │ Binance │ │ Kraken  │ │Coinbase │ │  Bybit  │ │   OKX   │ ...       │ │
│  │  └────┬────┘ └────┬────┘ └────┬────┘ └────┬────┘ └────┬────┘           │ │
│  └───────┼──────────┼──────────┼──────────┼──────────┼────────────────────┘ │
│          │          │          │          │          │                       │
└──────────┼──────────┼──────────┼──────────┼──────────┼───────────────────────┘
           │          │          │          │          │
           ▼          ▼          ▼          ▼          ▼
       ┌──────────────────────────────────────────────────┐
       │              Exchange WebSocket APIs              │
       └──────────────────────────────────────────────────┘
```

---

## CRITICAL CONSISTENCY CHECKS

### Check 1: Fee Consistency (Simulation vs Execution)

| Aspect | Simulation | Execution |
|--------|------------|-----------|
| **File** | risk_controller.cpp:1179 | trading_bot.cpp:815,886 |
| **Code** | `qty_mid *= fee_mult1` | `net_recv_amount(&e1, fee_bps)` |
| **Status** | ✅ FIXED - Both now use `fee_multiplier()` |

The fee mismatch bug (Funn 0 from math_inventory) was fixed by adding `net_recv_amount()` and `async_net_recv()` functions.

### Check 2: Inverted Pair Handling

| Aspect | Engine | Trading Bot |
|--------|--------|-------------|
| **Matrix** | `ask_recip[idx_inv] = ask` | N/A |
| **Leg Plan** | N/A | `inverted=0 → SELL at bid` |
| **Depth Sim** | N/A | `inverted=0 → walk BIDS` |
| **Status** | ✅ Consistent |

### Check 3: Rounding Conventions

| Function | Rounding | Side-Aware? |
|----------|----------|-------------|
| `round_qty_down` | Floor | No |
| `round_price_nearest` | Round | ⚠️ No - should be floor/ceil by side |

**Risk**: BUY rounding up could exceed balance. SELL rounding down could receive less.

### Check 4: Clock Domains

| Source | Clock | Format |
|--------|-------|--------|
| `ticks_now_ns()` | Local monotonic | ns since boot |
| `venue timestamp` | Exchange server | Varies by venue |
| `is_quote_stale()` | Compares both | ⚠️ MISMATCH RISK |

**Risk**: If venue sends server-time, age calculation is meaningless.

### Check 5: NaN/Inf Policy

| Location | Policy |
|----------|--------|
| SIMD eval | Branchless exponent masking |
| `route_valid()` | `isfinite(pnl)` check |
| Depth sim | `isfinite(price) && isfinite(qty)` |
| Exit cost | `INVALID_COST = NAN` sentinel |

**Status**: ✅ Consistent use of NaN as invalid marker.

### Check 6: Threshold Values

| Threshold | Value | Risk |
|-----------|-------|------|
| `MIN_EDGE_THRESHOLD` | 1e-9 | ⚠️ Too low - numerical noise |
| `max_data_gap_ms` | 5000 | OK for REST, risky for HFT |
| `LIMITING_LEG_THRESHOLD` | 0.999 | OK |
| `EXIT_MAX_HOPS` | 4 | OK |

---

## STATISTICS

| Category | Files | Functions | HOT | WARM | COLD |
|----------|-------|-----------|-----|------|------|
| Runtime | 2 | 10 | 3 | 5 | 2 |
| Engine | 3 | 10 | 6 | 2 | 2 |
| Trading Bot | 2 | 15 | 2 | 12 | 1 |
| Risk Controller | 2 | 25 | 0 | 23 | 2 |
| Order Executor | 2 | 12 | 0 | 10 | 2 |
| Venue Adapters | 14 | ~50 | 5 | 30 | 15 |
| Math Utils | 2 | 15 | 5 | 8 | 2 |
| **TOTAL** | **27** | **~137** | **21** | **90** | **26** |

---

*Generated by Claude Code - Full System Inventory*
