# Crypto Arbitrage System - Complete Architecture

```
┌─────────────────────────────────────────────────────────────────────────────────────────────────────────────┐
│                                         SYSTEM OVERVIEW                                                      │
│                                                                                                              │
│   ┌─────────────┐     ┌─────────────┐     ┌─────────────┐     ┌─────────────┐     ┌─────────────┐           │
│   │   BINANCE   │     │   KRAKEN    │     │  COINBASE   │     │    OKX      │     │   BYBIT     │           │
│   │  WebSocket  │     │  WebSocket  │     │  WebSocket  │     │  WebSocket  │     │  WebSocket  │           │
│   └──────┬──────┘     └──────┬──────┘     └──────┬──────┘     └──────┬──────┘     └──────┬──────┘           │
│          │                   │                   │                   │                   │                   │
│          ▼                   ▼                   ▼                   ▼                   ▼                   │
│   ┌──────────────────────────────────────────────────────────────────────────────────────────────────┐      │
│   │                              PER-VENUE IO THREADS (1 per venue)                                   │      │
│   │  ┌────────────┐  ┌────────────┐  ┌────────────┐  ┌────────────┐  ┌────────────┐                  │      │
│   │  │ io_context │  │ io_context │  │ io_context │  │ io_context │  │ io_context │                  │      │
│   │  │  Binance   │  │  Kraken    │  │  Coinbase  │  │    OKX     │  │   Bybit    │                  │      │
│   │  └─────┬──────┘  └─────┬──────┘  └─────┬──────┘  └─────┬──────┘  └─────┬──────┘                  │      │
│   └────────┼───────────────┼───────────────┼───────────────┼───────────────┼─────────────────────────┘      │
│            │               │               │               │               │                                 │
│            ▼               ▼               ▼               ▼               ▼                                 │
│   ┌──────────────────────────────────────────────────────────────────────────────────────────────────┐      │
│   │                                    ADAPTER LAYER                                                  │      │
│   │                                                                                                   │      │
│   │   ┌─────────────────────────────────────────────────────────────────────────────────────────┐    │      │
│   │   │  BaseAdapter<T> (CRTP Pattern)                                                           │    │      │
│   │   │  ├── simdjson ondemand parser (~1-2μs)                                                  │    │      │
│   │   │  ├── Zero-string hot path (pre-resolved indices)                                        │    │      │
│   │   │  ├── flat_book (cache-friendly order book)                                              │    │      │
│   │   │  └── Callbacks: on_quote, on_trade, on_depth, on_order                                  │    │      │
│   │   └─────────────────────────────────────────────────────────────────────────────────────────┘    │      │
│   └──────────────────────────────────────────────────────────────────────────────────────────────────┘      │
│                                              │                                                               │
│                                              ▼                                                               │
└──────────────────────────────────────────────────────────────────────────────────────────────────────────────┘

┌─────────────────────────────────────────────────────────────────────────────────────────────────────────────┐
│                                         QUOTE PROCESSING                                                     │
│                                                                                                              │
│   venue_quote_t {                                                                                            │
│     int venue_id;        // Pre-assigned venue ID                                                            │
│     int i0, j0;          // Pre-resolved currency indices (ZERO-STRING)                                     │
│     double bid, ask;     // Best bid/ask prices                                                              │
│     uint64_t ts_local;   // Nanosecond timestamp                                                             │
│   }                                                                                                          │
│                                              │                                                               │
│                              ┌───────────────┴───────────────┐                                               │
│                              ▼                               ▼                                               │
│                    ┌─────────────────┐             ┌─────────────────┐                                       │
│                    │   SYNC MODE     │             │   ASYNC MODE    │                                       │
│                    │   (~23ns)       │             │   (~5-25μs)     │                                       │
│                    ├─────────────────┤             ├─────────────────┤                                       │
│                    │ Direct inline   │             │ Queue to        │                                       │
│                    │ evaluation from │             │ tick_ring       │                                       │
│                    │ on_quote()      │             │ (SPSC buffer)   │                                       │
│                    └────────┬────────┘             └────────┬────────┘                                       │
│                             │                               │                                                │
│                             │                               ▼                                                │
│                             │                      ┌─────────────────┐                                       │
│                             │                      │  ENGINE THREAD  │                                       │
│                             │                      │  (polls ring)   │                                       │
│                             │                      └────────┬────────┘                                       │
│                             │                               │                                                │
│                             └───────────────┬───────────────┘                                                │
│                                             ▼                                                                │
└─────────────────────────────────────────────────────────────────────────────────────────────────────────────┘

┌─────────────────────────────────────────────────────────────────────────────────────────────────────────────┐
│                                         CORE ENGINE                                                          │
│                                                                                                              │
│   ┌─────────────────────────────────────────────────────────────────────────────────────────────────────┐   │
│   │  engine_t                                                                                            │   │
│   │                                                                                                      │   │
│   │   ┌───────────────────────────────────┐    ┌───────────────────────────────────┐                    │   │
│   │   │      BID MATRIX (n_ccy × n_ccy)   │    │      ASK MATRIX (n_ccy × n_ccy)   │                    │   │
│   │   │                                   │    │                                   │                    │   │
│   │   │   BTC  ETH  USDT SOL  ...         │    │   BTC  ETH  USDT SOL  ...         │                    │   │
│   │   │   ┌────┬────┬────┬────┬───┐       │    │   ┌────┬────┬────┬────┬───┐       │                    │   │
│   │   │ B │    │ 15 │ 42K│ 260│...│       │    │ B │    │ 15 │ 42K│ 260│...│       │                    │   │
│   │   │ T │    │    │    │    │   │       │    │ T │    │    │    │    │   │       │                    │   │
│   │   │ C ├────┼────┼────┼────┼───┤       │    │ C ├────┼────┼────┼────┼───┤       │                    │   │
│   │   │ E │.067│    │ 2.8K│ 17│...│       │    │ E │.067│    │ 2.8K│ 17│...│       │                    │   │
│   │   │ T │    │    │    │    │   │       │    │ T │    │    │    │    │   │       │                    │   │
│   │   │ H ├────┼────┼────┼────┼───┤       │    │ H ├────┼────┼────┼────┼───┤       │                    │   │
│   │   │   │... │... │... │... │...│       │    │   │... │... │... │... │...│       │                    │   │
│   │   │   └────┴────┴────┴────┴───┘       │    │   └────┴────┴────┴────┴───┘       │                    │   │
│   │   └───────────────────────────────────┘    └───────────────────────────────────┘                    │   │
│   │                                                                                                      │   │
│   │   ┌─────────────────────────────────────────────────────────────────────────────────────────────┐   │   │
│   │   │  ROUTES (Triangle Paths)                                                                     │   │   │
│   │   │                                                                                              │   │   │
│   │   │  Route 0: BTC → ETH → USDT → BTC    Route 1: ETH → SOL → USDT → ETH                         │   │   │
│   │   │  Route 2: BTC → SOL → ETH → BTC     Route 3: SOL → BTC → USDT → SOL    ...                  │   │   │
│   │   │                                                                                              │   │   │
│   │   │  Interleaved format: [(mid_0, end_0), (mid_1, end_1), ...]                                   │   │   │
│   │   └─────────────────────────────────────────────────────────────────────────────────────────────┘   │   │
│   │                                                                                                      │   │
│   │   ┌─────────────────────────────────────────────────────────────────────────────────────────────┐   │   │
│   │   │  EVALUATION (SIMD AVX2 optimized)                                                            │   │   │
│   │   │                                                                                              │   │   │
│   │   │  for each route:                                                                             │   │   │
│   │   │    profit = bid[A→B] × bid[B→C] × bid_recip[A→C]   // Reciprocal multiplication trick       │   │   │
│   │   │    edge = (profit - 1.0) × 10000.0                  // Convert to basis points              │   │   │
│   │   │    if (edge > min_edge && passes_validation):                                                │   │   │
│   │   │      emit result_t                                                                           │   │   │
│   │   └─────────────────────────────────────────────────────────────────────────────────────────────┘   │   │
│   └─────────────────────────────────────────────────────────────────────────────────────────────────────┘   │
│                                              │                                                               │
│                                              ▼                                                               │
│   result_t {                                                                                                 │
│     int route_id;                 // Which triangle                                                          │
│     int mid_i, end_i;             // Currency indices                                                        │
│     int leg1_venue_id;            // Which venue for leg 1                                                   │
│     double edge;                  // Profit margin (bps)                                                     │
│     double pnl;                   // Expected profit ($)                                                     │
│     bool executable;              // Passes all checks                                                       │
│   }                                                                                                          │
│                                              │                                                               │
└──────────────────────────────────────────────┼───────────────────────────────────────────────────────────────┘
                                               │
                                               ▼
┌─────────────────────────────────────────────────────────────────────────────────────────────────────────────┐
│                                         MAIN THREAD                                                          │
│                                                                                                              │
│   ┌─────────────────────────────────────────────────────────────────────────────────────────────────────┐   │
│   │  MAIN LOOP (apps/Run.cpp)                                                                            │   │
│   │                                                                                                      │   │
│   │  while (!g_shutdown_requested) {                                                                     │   │
│   │                                                                                                      │   │
│   │    ┌────────────────────────────────────────────────────────────────────────────────────────────┐   │   │
│   │    │  1. DRAIN ORDER EVENTS                                                                     │   │   │
│   │    │     order_bus::drain_all(64)  // Round-robin across all venue rings                        │   │   │
│   │    │       → Update OrderState map                                                               │   │   │
│   │    │       → Release balance_cache reservations                                                  │   │   │
│   │    │       → Advance TradingBot state machines                                                   │   │   │
│   │    └────────────────────────────────────────────────────────────────────────────────────────────┘   │   │
│   │                                                                                                      │   │
│   │    ┌────────────────────────────────────────────────────────────────────────────────────────────┐   │   │
│   │    │  2. ARB COORDINATOR STEP                                                                   │   │   │
│   │    │     arb_coordinator_step(&coord)                                                            │   │   │
│   │    │       → Process queued engine results                                                       │   │   │
│   │    │       → For each profitable result: trading_bot_try_execute()                               │   │   │
│   │    │       → Tick async triangle state machines                                                  │   │   │
│   │    └────────────────────────────────────────────────────────────────────────────────────────────┘   │   │
│   │                                                                                                      │   │
│   │    ┌────────────────────────────────────────────────────────────────────────────────────────────┐   │   │
│   │    │  3. PAIR ARB VERIFY (Cross-venue T3 Fast Path)                                             │   │   │
│   │    │     pair_arb_verify_step()                                                                  │   │   │
│   │    │       → Drain signals from PairArbCache (tick-triggered)                                    │   │   │
│   │    │       → SIMD depth verification (~16ns per signal)                                          │   │   │
│   │    │       → Buy on venue A, sell on venue B                                                     │   │   │
│   │    └────────────────────────────────────────────────────────────────────────────────────────────┘   │   │
│   │                                                                                                      │   │
│   │    // Adaptive backoff: spin → yield → sleep based on idle count                                    │   │
│   │  }                                                                                                   │   │
│   └─────────────────────────────────────────────────────────────────────────────────────────────────────┘   │
│                                                                                                              │
└─────────────────────────────────────────────────────────────────────────────────────────────────────────────┘

┌─────────────────────────────────────────────────────────────────────────────────────────────────────────────┐
│                                         TRADING LAYER                                                        │
│                                                                                                              │
│   ┌─────────────────────────────────────────────────────────────────────────────────────────────────────┐   │
│   │  ARB COORDINATOR                                                                                     │   │
│   │                                                                                                      │   │
│   │   ┌─────────────┐   ┌─────────────┐   ┌─────────────┐   ┌─────────────┐   ┌─────────────┐           │   │
│   │   │ TradingBot  │   │ TradingBot  │   │ TradingBot  │   │ TradingBot  │   │ TradingBot  │           │   │
│   │   │  Binance    │   │  Kraken     │   │  Coinbase   │   │   OKX       │   │   Bybit     │           │   │
│   │   │  venue_id=0 │   │  venue_id=1 │   │  venue_id=2 │   │  venue_id=3 │   │  venue_id=4 │           │   │
│   │   └──────┬──────┘   └──────┬──────┘   └──────┬──────┘   └──────┬──────┘   └──────┬──────┘           │   │
│   │          │                 │                 │                 │                 │                   │   │
│   │          └─────────────────┴────────┬────────┴─────────────────┴─────────────────┘                   │   │
│   │                                     ▼                                                                │   │
│   │   ┌─────────────────────────────────────────────────────────────────────────────────────────────┐   │   │
│   │   │  TRIANGLE EXECUTION STATE MACHINE                                                            │   │   │
│   │   │                                                                                              │   │   │
│   │   │   TRI_STATE_IDLE ─────► TRI_STATE_L1_PENDING ─────► TRI_STATE_L1_DONE                        │   │   │
│   │   │         │                       │                          │                                 │   │   │
│   │   │         │                       │ (timeout/reject)         │                                 │   │   │
│   │   │         │                       ▼                          ▼                                 │   │   │
│   │   │         │               TRI_STATE_UNWIND          TRI_STATE_L2_PENDING                       │   │   │
│   │   │         │                       │                          │                                 │   │   │
│   │   │         │                       ▼                          ▼                                 │   │   │
│   │   │         │               TRI_STATE_ABORT            TRI_STATE_L2_DONE                         │   │   │
│   │   │         │                       │                          │                                 │   │   │
│   │   │         │                       │                          ▼                                 │   │   │
│   │   │         │◄──────────────────────┘                  TRI_STATE_L3_PENDING                      │   │   │
│   │   │         │                                                  │                                 │   │   │
│   │   │         │                                                  ▼                                 │   │   │
│   │   │         │◄──────────────────────────────────────── TRI_STATE_COMPLETE                        │   │   │
│   │   │                                                                                              │   │   │
│   │   └─────────────────────────────────────────────────────────────────────────────────────────────┘   │   │
│   └─────────────────────────────────────────────────────────────────────────────────────────────────────┘   │
│                                                                                                              │
└─────────────────────────────────────────────────────────────────────────────────────────────────────────────┘

┌─────────────────────────────────────────────────────────────────────────────────────────────────────────────┐
│                                         ORDER EVENT BUS                                                      │
│                                                                                                              │
│   ┌─────────────────────────────────────────────────────────────────────────────────────────────────────┐   │
│   │  PER-VENUE SPSC RING BUFFERS (No cross-venue contention!)                                            │   │
│   │                                                                                                      │   │
│   │  ┌──────────────┐  ┌──────────────┐  ┌──────────────┐  ┌──────────────┐  ┌──────────────┐           │   │
│   │  │   BINANCE    │  │   KRAKEN     │  │   COINBASE   │  │     OKX      │  │    BYBIT     │           │   │
│   │  │  venue_id=0  │  │  venue_id=1  │  │  venue_id=2  │  │  venue_id=3  │  │  venue_id=4  │           │   │
│   │  │              │  │              │  │              │  │              │  │              │           │   │
│   │  │  ┌────────┐  │  │  ┌────────┐  │  │  ┌────────┐  │  │  ┌────────┐  │  │  ┌────────┐  │           │   │
│   │  │  │ SPSC   │  │  │  │ SPSC   │  │  │  │ SPSC   │  │  │  │ SPSC   │  │  │  │ SPSC   │  │           │   │
│   │  │  │ Ring   │  │  │  │ Ring   │  │  │  │ Ring   │  │  │  │ Ring   │  │  │  │ Ring   │  │           │   │
│   │  │  │ [1024] │  │  │  │ [1024] │  │  │  │ [1024] │  │  │  │ [1024] │  │  │  │ [1024] │  │           │   │
│   │  │  └───┬────┘  │  │  └───┬────┘  │  │  └───┬────┘  │  │  └───┬────┘  │  │  └───┬────┘  │           │   │
│   │  │      │       │  │      │       │  │      │       │  │      │       │  │      │       │           │   │
│   │  │      ▲       │  │      ▲       │  │      ▲       │  │      ▲       │  │      ▲       │           │   │
│   │  │  IO Thread   │  │  IO Thread   │  │  IO Thread   │  │  IO Thread   │  │  IO Thread   │           │   │
│   │  │  (producer)  │  │  (producer)  │  │  (producer)  │  │  (producer)  │  │  (producer)  │           │   │
│   │  └──────────────┘  └──────────────┘  └──────────────┘  └──────────────┘  └──────────────┘           │   │
│   │                                                                                                      │   │
│   │                               │ order_bus::drain_all() │                                             │   │
│   │                               │   (round-robin poll)   │                                             │   │
│   │                               ▼                        ▼                                             │   │
│   │                        ┌─────────────────────────────────────┐                                       │   │
│   │                        │         MAIN THREAD                 │                                       │   │
│   │                        │         (consumer)                  │                                       │   │
│   │                        └─────────────────────────────────────┘                                       │   │
│   │                                                                                                      │   │
│   │   OrderEvent (192 bytes, cache-line aligned)                                                         │   │
│   │   ┌─────────────────────────────────────────────────────────────────────────────────────────────┐   │   │
│   │   │ venue_id │ EventType │ side │ client_order_id[64] │ venue_order_id[64] │ symbol[32]        │   │   │
│   │   │ filled_qty │ avg_price │ last_fill_qty │ remaining_qty │ commission │ ts_local            │   │   │
│   │   └─────────────────────────────────────────────────────────────────────────────────────────────┘   │   │
│   │                                                                                                      │   │
│   │   EventType: PENDING → ACKED → PARTIAL → FILLED / CANCELED / REJECTED / EXPIRED                    │   │
│   │                                                                                                      │   │
│   └─────────────────────────────────────────────────────────────────────────────────────────────────────┘   │
│                                                                                                              │
└─────────────────────────────────────────────────────────────────────────────────────────────────────────────┘

┌─────────────────────────────────────────────────────────────────────────────────────────────────────────────┐
│                                         COMPLETE DATA FLOW                                                   │
│                                                                                                              │
│                                    MARKET DATA FLOW                                                          │
│   ┌────────────┐                                                                                             │
│   │  Exchange  │──WebSocket──► ┌─────────────┐──simdjson──► ┌───────────┐──zero-str──► ┌────────────┐       │
│   │  Server    │   (TLS)       │  Adapter    │   parse      │ on_quote  │   indices    │  Engine    │       │
│   └────────────┘               │  IO Thread  │              │ callback  │              │  (matrix)  │       │
│                                └─────────────┘              └───────────┘              └─────┬──────┘       │
│                                                                                              │              │
│                                                                                              ▼              │
│                                                                               ┌──────────────────────┐      │
│                                                                               │  result_t[]          │      │
│                                                                               │  (profitable routes) │      │
│                                                                               └──────────┬───────────┘      │
│                                                                                          │                  │
│                                    ORDER FLOW                                            ▼                  │
│   ┌────────────┐                                                                 ┌──────────────────┐       │
│   │  Exchange  │◄──HTTP/WS───── ┌─────────────┐◄──order_req── ┌───────────┐◄──── │  TradingBot      │       │
│   │  Server    │   (REST)       │  Adapter    │   place       │ Executor  │ plan │  (state machine) │       │
│   └─────┬──────┘                │  IO Thread  │               └───────────┘      └──────────────────┘       │
│         │                       └──────┬──────┘                                                             │
│         │                              │                                                                     │
│         │                              │  publish to order_bus                                               │
│         │                              ▼                                                                     │
│         │                       ┌──────────────────┐                                                         │
│         │ WS execution          │  Order Event     │ drain                                                   │
│         │ reports               │  Ring Buffer     │─────────────► on_order_event() ──► TradingBot          │
│         └──────────────────────►│  (per venue)     │                                     state update       │
│                                 └──────────────────┘                                                         │
│                                                                                                              │
└─────────────────────────────────────────────────────────────────────────────────────────────────────────────┘

┌─────────────────────────────────────────────────────────────────────────────────────────────────────────────┐
│                                         THREAD ARCHITECTURE                                                  │
│                                                                                                              │
│   MAIN THREAD                          PER-VENUE IO THREADS                    OPTIONAL THREADS             │
│   ═══════════                          ═══════════════════                     ════════════════             │
│                                                                                                              │
│   ┌──────────────────┐                 ┌──────────────────┐                   ┌──────────────────┐          │
│   │                  │                 │  Binance Thread  │                   │  Health/Metrics  │          │
│   │  - Signal setup  │                 │  ┌────────────┐  │                   │  ┌────────────┐  │          │
│   │  - Config load   │                 │  │io_context  │  │                   │  │HTTP Server │  │          │
│   │  - Venue init    │                 │  │.run()      │  │                   │  │port 9090   │  │          │
│   │  - Engine create │                 │  └────────────┘  │                   │  └────────────┘  │          │
│   │                  │                 │  - WS connect    │                   │  - /metrics      │          │
│   │  MAIN LOOP:      │                 │  - Parse msgs    │                   │  - /health       │          │
│   │  ┌────────────┐  │                 │  - Emit quotes   │                   └──────────────────┘          │
│   │  │drain events│  │                 │  - Place orders  │                                                 │
│   │  │step coord  │  │                 │  - Publish events│                   ┌──────────────────┐          │
│   │  │poll pair   │◄─┼──order events───│                  │                   │  Engine Thread   │          │
│   │  │print stats │  │                 └──────────────────┘                   │  (ASYNC mode)    │          │
│   │  └────────────┘  │                                                        │  ┌────────────┐  │          │
│   │                  │                 ┌──────────────────┐                   │  │Poll tick   │  │          │
│   │  - Shutdown      │                 │  Kraken Thread   │                   │  │ring, eval  │  │          │
│   │  - Cleanup       │                 │  ┌────────────┐  │                   │  │routes      │  │          │
│   │                  │                 │  │io_context  │  │                   │  └────────────┘  │          │
│   └──────────────────┘                 │  │.run()      │  │                   │  (bypassed in    │          │
│                                        │  └────────────┘  │                   │   SYNC mode)     │          │
│                                        └──────────────────┘                   └──────────────────┘          │
│                                                                                                              │
│                                        ┌──────────────────┐                                                  │
│                                        │  Coinbase Thread │                                                  │
│                                        │    OKX Thread    │                                                  │
│                                        │   Bybit Thread   │                                                  │
│                                        │       ...        │                                                  │
│                                        └──────────────────┘                                                  │
│                                                                                                              │
└─────────────────────────────────────────────────────────────────────────────────────────────────────────────┘

┌─────────────────────────────────────────────────────────────────────────────────────────────────────────────┐
│                                         LATENCY BREAKDOWN                                                    │
│                                                                                                              │
│   SYNC MODE (Recommended for HFT) - ~23ns tick-to-decision                                                  │
│   ════════════════════════════════════════════════════════                                                  │
│                                                                                                              │
│   Exchange WS ──► Adapter Parse ──► on_quote ──► Engine Eval ──► Result Queue ──► Total                     │
│      (network)      (~1-2μs)         (~0ns)       (~15-20ns)      (~5ns)           (~23ns)                  │
│                                                                                                              │
│   ASYNC MODE - ~5-25μs tick-to-decision                                                                     │
│   ═════════════════════════════════════                                                                     │
│                                                                                                              │
│   on_quote ──► Tick Ring Push ──► Engine Thread Poll ──► Eval ──► Result Ring ──► Total                    │
│     (~0ns)        (~10ns)            (~2-20μs)          (~20ns)     (~10ns)       (~5-25μs)                 │
│                                                                                                              │
└─────────────────────────────────────────────────────────────────────────────────────────────────────────────┘

┌─────────────────────────────────────────────────────────────────────────────────────────────────────────────┐
│                                         KEY OPTIMIZATIONS                                                    │
│                                                                                                              │
│   ZERO-STRING HOT PATH                      CACHE-LINE ALIGNMENT                                            │
│   ════════════════════                      ════════════════════                                            │
│                                                                                                              │
│   Cold (init):                              struct alignas(64) OrderEvent {                                 │
│     runtime_resolve_pair("BTC/USDT")          // 192 bytes = 3 cache lines                                  │
│     → returns (i0=0, j0=5, valid=true)        // No false sharing between venues                            │
│                                             };                                                               │
│   Hot (per tick):                                                                                           │
│     runtime_push_tick_by_indices(i0, j0)    RECIPROCAL MULTIPLICATION                                       │
│     → No string ops, no hash lookups        ════════════════════════                                        │
│                                                                                                              │
│   SPSC RING BUFFERS                         Instead of: bid[A][B] * bid[B][C] / ask[A][C]                   │
│   ═════════════════                         Use: bid[A][B] * bid[B][C] * (1.0/ask[A][C])                    │
│                                             Pre-compute reciprocal, avoid hot-path division                 │
│   - Power-of-2 size (bitmask modulo)                                                                        │
│   - Single producer, single consumer        SIMD (AVX2)                                                     │
│   - No locks, no CAS                        ═══════════                                                     │
│   - Bounded capacity (1024 slots)           Evaluate 4 routes in parallel with vectorized multiply          │
│                                                                                                              │
└─────────────────────────────────────────────────────────────────────────────────────────────────────────────┘

## Summary

This system is a **sub-100ns triangular arbitrage detection engine** with:

1. **Per-venue IO isolation** - Each exchange has its own thread + io_context
2. **Zero-string hot path** - All symbol lookups resolved at init time
3. **SPSC ring buffers** - Lock-free, cache-friendly inter-thread communication
4. **Sync eval mode** - 23ns tick-to-decision latency
5. **Per-venue order event bus** - No cross-venue contention
6. **Async triangle execution** - State machine for 3-leg trades

## Runtime Knobs

- Per-venue `start_ccy` is sourced from `#!start_ccy:` headers in each `instruments_file`.
- `sync_eval` defaults to true; set false for async evaluation.
- Edge/age sanity filters: `risk.max_edge_bps` and `risk.max_route_age_ms`.
- Staged startup for multi-stream testing: `staged_run`, `staged_run_step_sec`, `staged_run_max_venues`.
