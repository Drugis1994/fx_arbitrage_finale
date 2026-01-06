# Trading Subsystem

This directory contains all order execution, trade planning, risk management, and position tracking logic for the HFT arbitrage bot.

## Directory Structure

```
trading/
├── execution/          Order execution and depth simulation
├── planning/           Trade planning and opportunity sizing
├── risk/               Risk management and position limits
├── registry/           Symbol metadata and trading limits
├── logging/            Trade logging and WAL (Write-Ahead Log)
└── bot/                Trading coordinator logic
```

---

## Module Overview

### 1. Execution (`execution/`)

Handles order submission and fill simulation.

**Key Files:**
- **`depth_simulator.cpp`** (1,210 lines) - Simulates orderbook fills with SIMD validation
- **`pair_arb_executor.cpp`** - Executes 2-leg pair arbitrage trades
- **`order_executor.cpp`** - Generic order execution coordinator
- **`order_send_wrappers.cpp`** - Async order submission wrappers

**Depth Simulator:**
```cpp
// Simulate filling 1.5 BTC at current orderbook
depth_simulation_result_t result;
depth_simulate_market_buy(
    orderbook_levels,   // Array of {price, qty} levels
    num_levels,         // Number of levels available
    1.5,                // Target quantity (BTC)
    &result             // Output: VWAP, slippage, feasibility
);

// Result contains:
// - result.vwap: Volume-weighted average price
// - result.total_filled: Actual quantity filled
// - result.total_spent: Total quote currency spent
// - result.feasible: true if full qty filled
```

**Performance:**
- SIMD validation: ~4 levels validated per cycle
- VWAP calculation: ~200-300ns for 20-level orderbook
- Used by: Pair arb planner, triangle arb coordinator

---

### 2. Planning (`planning/`)

Determines trade sizing and profit targets.

**Key Files:**
- **`pair_arb_planner.cpp`** - Plans cross-venue pair arbitrage trades
- **`pair_arb_depth_verifier.h`** - SIMD-based depth validation for pair arb
- **`pair_arb_cache.cpp`** - Caches viable pair arb opportunities
- **`flat_orderbook.h`** - Orderbook representation for planning

**Pair Arbitrage Planning Flow:**
1. **Signal Detection** - `pair_eval.h` detects spread > min_threshold
2. **Depth Verification** - `pair_arb_depth_verifier` checks if sufficient liquidity exists
3. **Sizing** - `pair_arb_planner` walks orderbook to determine optimal quantity
4. **Execution** - `pair_arb_executor` submits IOC orders to both venues

**Example:**
```cpp
// Plan a pair arb trade (buy Binance, sell Coinbase)
pair_arb_plan_t plan;
int result = pair_arb_plan(
    binance_orderbook,  // Venue 0 levels
    coinbase_orderbook, // Venue 1 levels
    spread_bps,         // Detected spread (e.g., 15 bps)
    max_position,       // Position limit (e.g., 5 BTC)
    &plan               // Output plan
);

if (result == 0) {
    // plan.buy_qty: Quantity to buy on Binance
    // plan.sell_qty: Quantity to sell on Coinbase
    // plan.expected_pnl: Expected P&L in USD
}
```

---

### 3. Risk Management (`risk/`)

Enforces position limits and risk controls.

**Key Files:**
- **`risk_controller.cpp`** - Global risk checks (position limits, drawdown)
- **`position_tracker.cpp`** - Tracks inventory across all venues
- **`risk_gate.h`** - Fast risk checks before order submission

**Risk Gates:**
1. **Position Limit** - Max inventory per asset (e.g., 10 BTC)
2. **Max Drawdown** - Kill switch if P&L < -$X
3. **Max Age** - Reject stale signals (e.g., >100ms old)
4. **Max Skew** - Reject if venue timestamps differ by >200ms
5. **Venue Health** - Block orders if venue disconnected

**Usage:**
```cpp
risk_check_result_t check = risk_gate_check(
    asset_id,
    proposed_qty,
    current_position,
    max_position_limit
);

if (check.rejected) {
    log_warn("Risk gate rejected: %s", check.reason);
    return -1;
}
```

---

### 4. Registry (`registry/`)

Stores symbol metadata and trading constraints.

**Key Files:**
- **`symbol_registry.cpp`** - Maps symbols to IDs and metadata
- **`symbol_limits_registry.cpp`** - Per-symbol trading limits (min/max qty, tick size)

**Symbol Limits:**
```cpp
// Get trading limits for BTC/USDT
const symbol_limits_t* limits = symbol_limits_get("BTC/USDT");

// limits->min_qty: Minimum order size (e.g., 0.001 BTC)
// limits->max_qty: Maximum order size (e.g., 100 BTC)
// limits->tick_size: Price increment (e.g., 0.01 USDT)
// limits->lot_size: Quantity increment (e.g., 0.0001 BTC)
```

---

### 5. Logging (`logging/`)

Records all trades and signals for audit and replay.

**Key Files:**
- **`order_journal.cpp`** - Write-Ahead Log (WAL) for all orders
- **`trade_logger.cpp`** - Trade execution log
- **`signal_logger.cpp`** - Arbitrage signal log

**WAL Format:**
```
timestamp_ns | venue_id | symbol | side | qty | price | order_id | status
```

**Replay:**
```bash
# Replay WAL to reconstruct state
./build-dev/wal_replay logs/order.wal
```

---

### 6. Bot Coordination (`bot/`)

High-level trading logic coordination.

**Key Files:**
- **`pair_arb_coordinator.cpp`** - Coordinates pair arbitrage execution
- **`triangle_arb_coordinator.cpp`** - Coordinates triangle arbitrage
- **`balance_monitor.cpp`** - Monitors venue balances

---

## Execution Pipeline (Pair Arbitrage)

```
┌─────────────────────────────────────────────────────────────────┐
│ 1. SIGNAL DETECTION (strategies/pair_arb/pair_eval.h)          │
│    - Detect spread > min_threshold (e.g., 5 bps)               │
│    - Check age < max_age (e.g., 100ms)                         │
└────────────────────┬────────────────────────────────────────────┘
                     │
                     ▼
┌─────────────────────────────────────────────────────────────────┐
│ 2. DEPTH VERIFICATION (planning/pair_arb_depth_verifier.h)     │
│    - SIMD validate 4 levels at a time                          │
│    - Check if sufficient liquidity exists                      │
└────────────────────┬────────────────────────────────────────────┘
                     │
                     ▼
┌─────────────────────────────────────────────────────────────────┐
│ 3. TRADE PLANNING (planning/pair_arb_planner.cpp)              │
│    - Walk orderbook to determine optimal quantity              │
│    - Calculate VWAP, slippage, expected P&L                    │
└────────────────────┬────────────────────────────────────────────┘
                     │
                     ▼
┌─────────────────────────────────────────────────────────────────┐
│ 4. RISK CHECKS (risk/risk_controller.cpp)                      │
│    - Position limit check                                      │
│    - Drawdown check                                            │
│    - Venue health check                                        │
└────────────────────┬────────────────────────────────────────────┘
                     │
                     ▼
┌─────────────────────────────────────────────────────────────────┐
│ 5. ORDER EXECUTION (execution/pair_arb_executor.cpp)           │
│    - Submit IOC buy order to venue A                           │
│    - Submit IOC sell order to venue B                          │
│    - Wait for fills (with timeout)                             │
└────────────────────┬────────────────────────────────────────────┘
                     │
                     ▼
┌─────────────────────────────────────────────────────────────────┐
│ 6. POSITION UPDATE & LOGGING (registry/ + logging/)            │
│    - Update position tracker                                   │
│    - Log trade to WAL                                          │
│    - Update P&L                                                │
└─────────────────────────────────────────────────────────────────┘
```

---

## Performance Characteristics

### Latency Breakdown (Pair Arb)

| Stage | Latency | Notes |
|-------|---------|-------|
| Signal detection | 6-10ns | SIMD evaluation in strategies/pair_eval.h |
| Depth verification | 200-300ns | SIMD orderbook validation |
| Trade planning | 500-800ns | Orderbook walk + VWAP calculation |
| Risk checks | 50-100ns | Position limit lookups |
| Order submission | 2-5ms | Network RTT to exchange |
| **Total (excluding network)** | **<2μs** | In-memory processing only |

### Triangle Arbitrage Latency

| Stage | Latency | Notes |
|-------|---------|-------|
| Triangle detection | ~35ns | SIMD 8x batching in core/engine |
| Depth simulation | ~1-2μs | 3-leg orderbook walking |
| Order submission (sequential) | 6-15ms | 3 legs × 2-5ms RTT |

---

## Configuration

**`configs/trading_params.json`:**
```json
{
  "pair_arb": {
    "min_spread_bps": 5.0,
    "max_age_ms": 100.0,
    "max_position_usd": 50000,
    "max_skew_ms": 200.0
  },
  "triangle_arb": {
    "min_edge_bps": 10.0,
    "max_route_age_ms": 50.0,
    "position_limit_usd": 10000
  },
  "risk": {
    "max_drawdown_usd": 5000,
    "position_limit_btc": 10.0,
    "position_limit_eth": 100.0
  }
}
```

---

## Testing

```bash
# Test depth simulator
./build-dev/depth_simulation_test

# Test pair arb planner
./build-dev/pair_arb_depth_test

# Test risk controller
./build-dev/risk_gate_test

# Full integration test
./build-dev/pair_arb_executor_test
```

---

## Debugging

**Enable execution logging:**
```cpp
// In pair_arb_executor.cpp
#define PAIR_ARB_DEBUG 1  // Verbose logging
```

**Monitor execution metrics:**
```bash
# Check order fill rates
grep "FILLED" logs/execution.log | wc -l

# Check rejected orders
grep "REJECTED" logs/execution.log
```

**Analyze depth simulation accuracy:**
```bash
# Compare simulated vs actual fills
./scripts/analyze_fill_accuracy.py logs/execution.log
```

---

## Known Issues & Limitations

### 1. Triangle Arbitrage Uses Fixed $1000 Size
**Issue:** Triangle execution currently uses blind $1000 per leg without depth validation.
**Risk:** High - may get poor fills or partial fills.
**TODO:** Integrate `depth_find_max_pnl_incremental()` for optimal sizing.
**Priority:** P0 (CRITICAL)

### 2. No Inventory Rebalancing
**Issue:** Bot can accumulate inventory skew over time.
**Impact:** Reduced capital efficiency.
**TODO:** Implement periodic rebalancing to neutral positions.
**Priority:** P1

### 3. Sequential Triangle Execution
**Issue:** 3 legs executed sequentially (6-15ms total latency).
**Impact:** Higher slippage risk.
**Alternative:** Parallel execution (risky - partial fill handling).
**Status:** Intentionally sequential for safety (see PERFORMANCE_AUDIT.md).

---

## Future Improvements

1. **Adaptive Sizing** - ML-based quantity optimization
2. **Smart Order Routing** - Route to venue with best liquidity
3. **Predictive Rebalancing** - Anticipate inventory needs
4. **Multi-Leg IOC** - Atomic 3-leg triangle execution
5. **Latency Arbitrage** - Front-run slow venues

---

## Resources

- [Execution Pipeline Documentation](execution/README.md)
- [Depth Simulator Design](execution/depth_simulator.cpp:1-50)
- [Risk Management Guide](risk/README.md)
- [Order Logging Format](logging/order_journal.cpp:10-30)

---

## Contact

For questions about trading logic:
- Pair arb: See `planning/pair_arb_planner.cpp`
- Triangle arb: See `bot/triangle_arb_coordinator.cpp`
- Risk management: See `risk/risk_controller.cpp`
