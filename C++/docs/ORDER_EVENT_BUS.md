# Order Event Bus

The order event bus standardizes WS/private order outcomes and resync signals,
without coupling them to trading state in IO threads.

## Hvordan trading senere abonnerer pa disse eventene

1) Register callback once (startup).
2) Drain from the trading thread loop (non-blocking, bounded per tick).

```cpp
#include "adapters/common/order_event_bus.h"

static void on_order_event(const adapter::OrderEvent& ev, void* user) {
    (void)user;
    // Handle ACK/REJECT/FILL/PARTIAL/CANCEL/SNAPSHOT/etc. on trading thread.
}

void init_trading() {
    adapter::set_order_event_callback(on_order_event, nullptr);
}

void trading_loop_step() {
    // Drain a bounded number of events per loop iteration.
    adapter::drain_order_events(256);
}
```

Notes:
- `filled_qty` is cumulative filled quantity when available.
- `publish_order_event()` is non-blocking; if the queue is full, events are dropped and WARN logged.
- Current queue is SPSC; publish from the single IO thread/strand (publisher thread enforced).
