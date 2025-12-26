# Async Order Execution - Konsekvensanalyse

## Nåværende arkitektur (SYNKRON)

```
┌─────────────────┐     ┌──────────────────┐     ┌─────────────────┐
│  trading_bot    │────▶│  order_executor  │────▶│  venue_stream   │
│  execute_tri()  │     │  order_execute() │     │  place_market() │
└─────────────────┘     └──────────────────┘     └─────────────────┘
                                                         │
                                                         ▼
                                               ┌─────────────────┐
                                               │  adapter_impl   │
                                               │  (binance etc)  │
                                               └─────────────────┘
                                                         │
                                                         ▼
                                               ┌─────────────────┐
                                               │  BinanceWsApi   │
                                               │  place_market() │◄── ASYNC callback
                                               └─────────────────┘
                                                         │
                                                         ▼
                                               ┌─────────────────┐
                                               │  promise/future │◄── BLOKKER HER
                                               │  wait_for(5s)   │
                                               └─────────────────┘
```

### Hvor blokkering skjer

**binance_adapter.cpp:721-730**:
```cpp
std::promise<std::pair<bool, std::string>> promise;
auto future = promise.get_future();

ws_api_->place_market_order(ws_sym, side_str, adj_qty,
    [&promise](bool success, const std::string& response) {
        promise.set_value({success, response});  // Callback setter promise
    });

future.wait_for(std::chrono::seconds(5));  // BLOKKER HER (5 sekunder)
```

**Viktig innsikt**: `BinanceWsApi::place_market_order()` er ALLEREDE async! Adapteren wrapper det med promise/future for å gjøre det synkront.

---

## Utfordring: Sekvensiell avhengighet

Triangle arbitrage kjører legs SEKVENSIELT fordi hver leg avhenger av forrige fill:

```
L1: BTC → ETH    (fill: 10.5 ETH)
                    │
                    ▼
L2: ETH → USDT   (bruker 10.5 ETH fra L1 fill)
                    │
                    ▼
L3: USDT → BTC   (bruker USDT fra L2 fill)
```

**trading_bot.cpp:789-809**:
```cpp
// LEG 1 utføres
int rc1 = place_leg(bot, &l1, &e1, ...);

// LEG 2 bruker L1 fill amount
double mid_amt = filled_recv_amount(&e1);  // <-- AVHENGIGHET
plan_leg(bot, mid_idx, end_idx, mid_amt, &l2);
int rc2 = place_leg(bot, &l2, &e2, ...);

// LEG 3 bruker L2 fill amount
double end_amt = filled_recv_amount(&e2);  // <-- AVHENGIGHET
```

### Konsekvens

Vi kan IKKE sende alle 3 legs parallelt fordi:
1. L2 quantity avhenger av L1 fill
2. L3 quantity avhenger av L2 fill

Men vi KAN spare tid ved å ikke blokkere IO-tråden mens vi venter på fill.

---

## Foreslått løsning: Async med state machine

### Ny arkitektur

```
┌─────────────────┐
│  trading_bot    │
│  state machine  │
└────────┬────────┘
         │ (1) start L1
         ▼
┌──────────────────┐      ┌─────────────────┐
│  order_executor  │─────▶│  venue_stream   │
│  order_async()   │      │  place_async()  │
└──────────────────┘      └─────────────────┘
         │                         │
         │                         ▼ async
         │                ┌─────────────────┐
         │                │  adapter_impl   │
         │                │  (no blocking)  │
         │                └─────────────────┘
         │                         │
         │ (2) return pending      │ WS callback
         ▼                         ▼
┌──────────────────┐      ┌─────────────────┐
│  pending_order   │◄─────│  on_fill_cb()   │
│  {state, fill}   │      │  updates state  │
└──────────────────┘      └─────────────────┘
         │
         │ (3) poll/callback
         ▼
┌─────────────────┐
│  trading_bot    │
│  continue L2... │
└─────────────────┘
```

---

## Filer som må endres

### 1. Interface-lag (venue_stream.h)

**Nye typer**:
```cpp
// Pending order handle
typedef struct order_handle_t {
    uint64_t id;
    int venue_id;
    volatile int status;  // 0=pending, 1=filled, -1=error
    venue_fill_t fill;
    const char* error_msg;
} order_handle_t;

// Async callback
typedef void (*on_order_complete_cb)(order_handle_t* handle, void* user);
```

**Nye funksjoner i venue_stream_t**:
```cpp
// Async order placement (returns immediately)
order_handle_t* (*place_market_async)(
    venue_stream_t* self,
    const char* symbol,
    const char* side,
    double size,
    on_order_complete_cb cb,
    void* user
);

// Poll order status (non-blocking)
int (*poll_order)(venue_stream_t* self, order_handle_t* handle);

// Cancel pending order
int (*cancel_async_order)(venue_stream_t* self, order_handle_t* handle);
```

### 2. Alle adaptere (7 filer)

| Fil | Endring |
|-----|---------|
| binance_adapter.cpp | Fjern promise/future, eksponér callback direkte |
| okx_adapter.cpp | Samme |
| bybit_adapter.cpp | Samme |
| coinbase_adapter.cpp | Implementer async (hvis ikke allerede) |
| kraken_adapter.cpp | Implementer async |
| kucoin_adapter.cpp | Implementer async |
| gateio_adapter.cpp | Implementer async |

**Eksempel binance_adapter.cpp endring**:
```cpp
// FØR (blokkerende):
int place_market_impl(..., venue_fill_t* out) {
    std::promise<...> promise;
    ws_api_->place_market_order(..., [&promise](...) {
        promise.set_value(...);
    });
    future.wait_for(5s);  // BLOKKER
    // parse fill into out
    return 0;
}

// ETTER (async):
order_handle_t* place_market_async_impl(..., on_order_complete_cb cb, void* user) {
    auto* handle = new order_handle_t{next_id++, venue_id, 0};

    ws_api_->place_market_order(..., [handle, cb, user](bool ok, const std::string& resp) {
        if (ok) {
            parse_fill(resp, &handle->fill);
            handle->status = 1;
        } else {
            handle->status = -1;
        }
        if (cb) cb(handle, user);
    });

    return handle;  // Returnerer umiddelbart
}
```

### 3. order_executor.cpp

**Nye funksjoner**:
```cpp
// Async versjon
order_handle_t* order_execute_async(
    const order_request_t* req,
    on_order_complete_cb cb,
    void* user
);

// Synkron wrapper (for bakoverkompatibilitet)
order_result_t order_execute(const order_request_t* req) {
    // Kan enten:
    // A) Kalle async og busy-wait (ikke ideelt)
    // B) Beholde gammel synkron path (anbefalt for migration)
}
```

### 4. trading_bot.cpp

**Fra:**
```cpp
int rc1 = place_leg(bot, &l1, &e1, "L1", &rtt_ms, &slip_bps);
if (rc1 != 0) { ... }
```

**Til (state machine):**
```cpp
// State for triangle execution
typedef enum {
    TRI_IDLE,
    TRI_L1_PENDING,
    TRI_L1_DONE,
    TRI_L2_PENDING,
    TRI_L2_DONE,
    TRI_L3_PENDING,
    TRI_COMPLETE,
    TRI_FAILED
} tri_state_t;

typedef struct {
    tri_state_t state;
    order_handle_t* pending_order;
    leg_exec_t legs[3];
    // ...
} tri_execution_t;

// Non-blocking tick function
int execute_triangle_tick(TradingBot* bot, tri_execution_t* exec) {
    switch (exec->state) {
        case TRI_IDLE:
            exec->pending_order = place_leg_async(bot, &l1, on_l1_complete, exec);
            exec->state = TRI_L1_PENDING;
            return 0;  // Still running

        case TRI_L1_PENDING:
            if (exec->pending_order->status == 0) return 0;  // Still waiting
            if (exec->pending_order->status < 0) {
                exec->state = TRI_FAILED;
                return -1;
            }
            exec->state = TRI_L1_DONE;
            // Fall through to start L2

        case TRI_L1_DONE:
            double mid_amt = filled_recv_amount(&exec->legs[0]);
            exec->pending_order = place_leg_async(bot, &l2, on_l2_complete, exec);
            exec->state = TRI_L2_PENDING;
            return 0;
        // ...
    }
}
```

---

## Risikoanalyse

### Høy risiko

| Risiko | Konsekvens | Mitigering |
|--------|------------|------------|
| Partial fill handling | Kan sitte fast med halvfylt ordre | Timeout + unwind logic |
| Memory leaks | order_handle_t allokeres, hvem frigir? | Clear ownership: caller owns handle |
| Race conditions | Callback kan komme før handle returneres | Atomic status, mutex på kritiske seksjoner |
| Timeout logic | Må håndteres annerledes enn synkron | State machine med timestamp check |

### Medium risiko

| Risiko | Konsekvens | Mitigering |
|--------|------------|------------|
| Callback thread safety | Callbacks kommer fra IO thread | Ensure trading logic is thread-safe or queue |
| Order ID matching | Må matche async response til riktig ordre | Request ID i handle |
| Backpressure | For mange pending orders | Max concurrent orders limit |

### Lav risiko

| Risiko | Konsekvens | Mitigering |
|--------|------------|------------|
| API compatibility | Gamle kall feiler | Behold synkron path som fallback |

---

## Migrasjonsplan

### Fase 1: Parallell implementasjon (trygg)

1. Legg til `place_market_async()` i venue_stream.h (ny funksjon)
2. Implementer i alle adaptere UTEN å endre eksisterende `place_market()`
3. Legg til `order_execute_async()` i order_executor (ny funksjon)
4. Test async path isolert

**Fordel**: Gammel kode fungerer fortsatt 100%

### Fase 2: Opt-in async i trading_bot

1. Legg til config flag: `bot->cfg.use_async_orders`
2. Implementer state machine versjon av execute_triangle
3. Behold gammel synkron path som fallback
4. Test grundig med paper trading

### Fase 3: Migrer til async som default

1. Sett async som default
2. Monitor i produksjon
3. Fjern gammel synkron path når stabil

---

## Estimert kompleksitet

| Komponent | Linjer endret | Risiko | Avhengigheter |
|-----------|---------------|--------|---------------|
| venue_stream.h | ~30 | Lav | Ingen |
| binance_adapter | ~100 | Medium | venue_stream.h |
| okx_adapter | ~100 | Medium | venue_stream.h |
| bybit_adapter | ~100 | Medium | venue_stream.h |
| coinbase_adapter | ~150 | Medium | venue_stream.h |
| kraken_adapter | ~150 | Høy | venue_stream.h (REST-only?) |
| kucoin_adapter | ~150 | Medium | venue_stream.h |
| gateio_adapter | ~150 | Medium | venue_stream.h |
| order_executor | ~80 | Lav | venue_stream.h |
| trading_bot | ~300 | Høy | order_executor |

**Totalt**: ~1300 linjer, høyest risiko i trading_bot state machine

---

## Anbefaling

**Start med Fase 1**: Implementer async som parallell path uten å røre eksisterende kode. Dette gir:

1. Ingen risiko for å ødelegge produksjon
2. Mulighet til å teste async isolert
3. Lett rollback hvis problemer oppstår

**Kritisk suksessfaktor**: God test coverage før og etter.
