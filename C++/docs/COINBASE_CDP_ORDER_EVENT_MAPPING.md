# Coinbase CDP Order Event Mapping (User WS)

Sources:
- Advanced Trade WebSocket Channels (user channel + order fields): https://docs.cdp.coinbase.com/coinbase-app/advanced-trade-apis/websocket/websocket-channels
- WebSocket Overview (subscribe/unsubscribe; no order placement): https://docs.cdp.coinbase.com/coinbase-app/advanced-trade-apis/websocket/websocket-overview
- WebSocket Authentication (JWT for private channels): https://docs.cdp.coinbase.com/coinbase-app/advanced-trade-apis/websocket/websocket-authentication
- WebSocket Guide (endpoints, user-order endpoint): https://docs.cdp.coinbase.com/coinbase-app/advanced-trade-apis/guides/websocket

## Endpoint
- User Order Data endpoint: `wss://advanced-trade-ws-user.coinbase.com`

## Message Envelope (User Channel)
From `websocket-channels`:
```
{
  "channel": "user",
  "client_id": "",
  "timestamp": "...",
  "sequence_num": 0,
  "events": [
    {
      "type": "snapshot",
      "orders": [ ... ],
      "positions": { ... }
    }
  ]
}
```

## Order Fields -> OrderEvent fields
Order object fields (from `websocket-channels`):
- `client_order_id` -> `OrderEvent.client_order_id`
- `order_id` -> `OrderEvent.venue_order_id`
- `cumulative_quantity` (base filled) -> `OrderEvent.filled_qty` (cumulative)
- `avg_price` -> `OrderEvent.avg_price`
- `sequence_num` (message-level) -> `OrderEvent.venue_seq`
- `timestamp` -> not used (we use `ts_ns_local` from local monotonic clock)
- `last_fill_qty` / `last_fill_price` -> not provided by WS; left as 0
- `reject_reason` / `cancel_reason` -> not in `OrderEvent` (logged; `error_code` set to -1 on reject)

## OrderEventType Mapping
### Snapshot
- If `events[].type == "snapshot"`:
  - Emit `OrderEventType::SNAPSHOT` for each order in `events[].orders[]`.

### Lifecycle updates (non-snapshot)
Use `orders[].status` (from `websocket-channels` order status enum):
- `PENDING` or `OPEN` -> `ACKED` unless partially filled.
  - If `cumulative_quantity > 0` and `leaves_quantity > 0` -> `PARTIAL`.
- `FILLED` -> `FILLED`
- `CANCELLED` or `EXPIRED` -> `CANCELED`
- `CANCEL_QUEUED` -> `CANCELED` (policy default; cancel in progress)
- `FAILED` -> `REJECTED` (`error_code = -1`)
- Unknown status -> ignored

## WS Order Placement Support (CDP)
Per `websocket-overview`, Advanced Trade WebSocket supports only `subscribe`/`unsubscribe` messages
for data channels; official docs do not describe WS order placement. Order placement remains REST
(or FIX for institutional access).

## User Channel Notes (from docs)
- One connection per user; product_ids are set at subscribe time (reconnect to change).
- Initial open-order snapshot is batched by 50 orders; final batch has <50 orders.
- JWT expires after 2 minutes; refresh subscriptions before expiry (we use ~110s).
