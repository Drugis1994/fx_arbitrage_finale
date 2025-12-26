# Exchange WebSocket Optimization Report

## Scope and assumptions
- Focus: spot market data and order execution unless noted.
- Goal: lowest latency with stable, correct order book state for HFT.
- Repo references used: `configs/*`, `configs/instrument_lists/*`, `scripts/generate_instrument_lists.py`, `adapters/*`, `docs/ASYNC_ORDER_ANALYSIS.md`, `docs/VENUE_SKEW_DESIGN.md`.

## Definitions
- Public market data = public WebSocket feeds such as order book, trades, tickers.
- Private WebSocket = authenticated channels such as orders, fills, balances.
- WS order API = placing orders over WebSocket (vs REST).

## Quick comparison (public + private endpoints, limits, heartbeat)

| Exchange | Public WS endpoints | Private / order WS endpoints | Heartbeat / ping | Key limits (official docs) |
| --- | --- | --- | --- | --- |
| Binance | `wss://stream.binance.com:9443` (or :443), combined `/stream?streams=` or raw `/ws/<stream>` | WS order API: `wss://ws-api.binance.com:443/ws-api/v3` | Server ping every 20s, must pong within 1 min; 24h connection limit | 5 incoming msgs/sec per connection; 1024 streams/connection; 300 connections per 5 min per IP (spot WS) | 
| Bybit | `wss://stream.bybit.com/v5/public/spot` (also linear/inverse/option) | Private: `wss://stream.bybit.com/v5/private`, Order WS: `wss://stream.bybit.com/v5/trade` | Disconnect if no ping-pong or data for 10 min; `max_active_time` 30-600s on private/order | Do not create >500 connections in 5 min per WS domain; public args length <= 21000 chars; spot max 10 args per subscribe request; options max 2000 args; IP rate limit 3000 req/s for trade WS | 
| OKX | `wss://ws.okx.com:8443/ws/v5/public` (prod) | `.../private`, `.../business` (prod) | If no message within <30s, send `ping`, expect `pong` within N seconds | Connect: 3 req/s per IP; subscribe/unsubscribe/login: 480 per hour per connection; 30 connections per channel per sub-account for certain private channels | 
| Kraken | `wss://ws.kraken.com/v2` (WS v2), `wss://ws.kraken.com` (v1) | WS v2 supports order ops (add/cancel/etc) | App-level ping -> pong; heartbeat auto sent ~1/sec when idle | No explicit subscription/connection caps in docs; use conservative batching | 
| KuCoin | `wss://ws-api-spot.kucoin.com/` via bullet token | Private bullet token via `/api/v1/bullet-private` | pingInterval / pingTimeout provided in bullet response | Max multiplex tunnels: 5; no explicit per-connection sub caps in docs | 
| Coinbase | `wss://advanced-trade-ws.coinbase.com` (Advanced Trade) | Private channels only (no WS order placement) | Heartbeats channel required to keep connection alive (adapter + docs) | No explicit WS sub caps found; batch product_ids (adapter uses 100) | 
| Gate.io | `wss://api.gateio.ws/ws/v4/` (adapter default) | Private channels via auth; no WS order placement | Docs not accessible here; verify ping and limits | Official docs link is blocked in this environment; use conservative batching and keepalive | 

## Exchange details and best practices

### Binance
- WS market data docs list: 24h max connection lifetime, server ping every 20s, 1024 streams per connection, 5 incoming messages per second, and 300 connections per 5 minutes per IP.
- Combined streams reduce connections; if you need >1024 streams, split across multiple connections.
- Order book integrity: `@depth` diff stream includes `U` (first update id) and `u` (final update id); use REST snapshot + apply updates in order; resync on gap.
- WebSocket Order API uses `wss://ws-api.binance.com:443/ws-api/v3` with same 24h limit and ping behavior.

Suggested pooling:
- Market data: one connection per ~300 symbols if you subscribe to 3 streams (quotes + trades + depth).
- Orders: dedicated WS order connection; separate from market data.

### Bybit
- Public endpoints include `wss://stream.bybit.com/v5/public/spot` (spot), and other categories for derivatives.
- Private endpoint: `wss://stream.bybit.com/v5/private`.
- Order WS endpoint: `wss://stream.bybit.com/v5/trade`.
- Limits: do not open >500 connections in 5 minutes per domain; public `args` length <= 21000 chars; spot max 10 args per subscribe request; options max 2000 args.
- Private connections drop after 10 minutes without ping-pong or data; use `max_active_time` (30-600s) and periodic ping.
- Use `execution.fast` for lower-latency fill updates (private channel) where applicable.

Suggested pooling:
- Market data: split per channel type or per N symbols to keep `args` length under 21000 and avoid large subscribe bursts.
- Orders: dedicated trade WS connection, separate from private account updates.

### OKX
- Production endpoints: public/private/business. Demo uses `wspap.okx.com` endpoints.
- Connect limit: 3 req/s per IP. Subscribe/unsubscribe/login capped at 480 per hour per connection.
- Ping/pong: send `ping` if no message within <30s, expect `pong` within N seconds or reconnect.
- Connection count limit: 30 connections per channel per sub-account for certain private channels (orders/account/positions/balance and positions/position risk warning/account greeks).
- Order book updates include `seqId`, `prevSeqId`, and `checksum`.

Suggested pooling:
- Keep public and private connections separate.
- Avoid frequent resubscribe; pre-batch subscriptions to stay under 480/hour.

### Kraken
- WS v2 endpoint: `wss://ws.kraken.com/v2`.
- Ping is app-level; server responds with pong. Heartbeat is automatic (~1/sec when idle).
- Book channel supports snapshot + updates; checksum CRC32 of top 10 bids/asks; updates must be processed in sequence.
- REST AddOrder supports market orders; WS v2 includes add_order, cancel, etc.

Suggested pooling:
- Use multiple connections if orderbook depth or symbol count is large; no explicit caps listed.

### KuCoin
- Bullet token flow: call `/api/v1/bullet-public` or `/api/v1/bullet-private`, receive `token`, `endpoint`, `pingInterval`, `pingTimeout`.
- Recommended: one WS connection and subscribe to multiple channels.
- Multiplex tunnel limit: 5.
- Level-2 updates include `sequenceStart` and `sequenceEnd` for consistency.

Suggested pooling:
- Use one public connection per token; multiple connections if symbol count is huge, but keep within 5 multiplex tunnels.

### Coinbase
- Advanced Trade WS: `wss://advanced-trade-ws.coinbase.com`.
- Heartbeats channel required to keep connection alive (adapter uses this, docs state requirement).
- No WS order placement (use REST or FIX for Exchange).

Suggested pooling:
- Separate public and private connections; batch product_ids in groups (adapter uses 100).

### Gate.io
- Adapter defaults to `wss://api.gateio.ws/ws/v4/` for WS and `https://api.gateio.ws` for REST.
- Order placement via REST; WS used for market data and order updates.
- Official WS docs could not be accessed here; validate ping/limits in the official docs.

Suggested pooling:
- Use separate public/private connections; batch symbols per message.

## Instrument list strategy (max triangles)
- The repo already includes `scripts/generate_instrument_lists.py` which builds per-venue lists, caps by WS limits, and maximizes triangles around a start currency.
- Current script choices indicate best starts (prior measurements):
  - Kraken: USD
  - Coinbase: USDC
  - Binance/OKX: USDT
- The script currently supports Binance/OKX/Kraken/Coinbase only. Extend it to Bybit/KuCoin/Gate.io and auto-select the best start currency among USD/USDT/USDC by counting triangles.

Recommended next step:
- Extend `scripts/generate_instrument_lists.py` to fetch spot markets for Bybit/KuCoin/Gate.io, compute best start currency per venue, and regenerate `configs/instrument_lists/*.txt`.

## Low-latency WS order API setup (Binance, Bybit, OKX)

Recommended pattern (shared across all three):
1) Dedicated WS order connection (no market data traffic).
2) Pre-authenticate immediately on connect.
3) Keep-alive with exchange-specific ping/pong.
4) Warm-up: send a lightweight request (e.g., account snapshot) to avoid first-request latency.
5) Use client order IDs for idempotency.
6) Subscribe to execution/fill updates on a separate private stream if needed.

Notes by exchange:
- Binance: `wss://ws-api.binance.com:443/ws-api/v3` (24h max). Use order-response + user data stream for fills.
- Bybit: `wss://stream.bybit.com/v5/trade`. Use `execution.fast` for lowest-latency fills.
- OKX: `wss://ws.okx.com:8443/ws/v5/private`. Login required; keepalive ping every ~25s.

## Snapshot vs incremental order books
- Binance: REST snapshot + `@depth` diff stream (`U`/`u` update IDs). Resync on gap.
- Bybit: snapshot + delta messages; reset on snapshot.
- OKX: snapshot/update with `seqId` + `prevSeqId` and `checksum`.
- Kraken: snapshot + update; CRC32 checksum of top 10 levels.
- KuCoin: snapshot + `sequenceStart`/`sequenceEnd` updates.
- Coinbase: `l2_data` snapshot/update (Advanced Trade); ensure sequence continuity.
- Gate.io: snapshot + updates (verify checksum/sequence in official docs).

## Security and stability recommendations
- API key rotation: keep two active keys per venue; rotate with overlap; store via env vars; test new key on private WS before switching.
- IP whitelisting: enable on all venues that support it (Binance, Bybit, OKX, Kraken, KuCoin, Coinbase, Gate.io).
- Graceful degradation: if WS order API disconnects, fall back to REST with reduced size and higher slippage thresholds; if market data stale, halt trading.
- Circuit breaker: use per-venue fail counters (`max_consecutive_fails`, `max_consecutive_slow`), plus global kill-switch on repeated latency spikes.
- Duplicate order prevention: use clientOrderId; track in-flight IDs; reject duplicates on reconnect.
- Stale data detection: tighten `stale_timeout_ms`, `max_data_gap_ms`, and add venue skew checks (see `docs/VENUE_SKEW_DESIGN.md`).

## Recommended config values (starting point)

These are conservative HFT defaults; tune per venue latency and your infra.

- `ws_ping_interval_sec`:
  - Binance: 15-20 (server ping 20s)
  - Bybit: 20-30 (use `max_active_time` 300-600s for private)
  - OKX: 25 (OKX inactivity disconnects quickly)
  - Kraken: 30
  - KuCoin: use bullet `pingInterval` (ms)
  - Coinbase: 30
  - Gate.io: 30 (verify in docs)

- `stale_timeout_ms`: 300-1000 (current 5000 is high for HFT)
- `max_data_gap_ms`: 200-500
- `max_order_latency_ms`: 50-150 (raise if using REST fallback)
- `decision_min_interval_ns`: 250000-1000000 (0.25-1ms), tune for CPU headroom

## FIX API availability (high level)
- Binance: FIX docs exist; typically requires institutional access or application.
- Bybit: FIX access generally institutional.
- OKX: FIX available for institutional clients.
- Kraken: FIX available for eligible clients.
- Coinbase Exchange: FIX available (institutional/eligible). Advanced Trade does not expose FIX.
- KuCoin/Gate.io: no widely advertised FIX for retail.

## Prioritized improvements for this repo
1) Remove WS order blocking and implement true async order state machine (see `docs/ASYNC_ORDER_ANALYSIS.md`).
2) Split market data and order execution onto separate WS connections (and possibly separate io_context threads) to prevent order sends from blocking tick ingestion.
3) Add venue skew gate using `max_venue_skew_ms` (see `docs/VENUE_SKEW_DESIGN.md`).
4) Enforce per-venue subscription caps in code (e.g., Binance 1024 streams; Bybit args length 21000; OKX 480 sub ops/hour).
5) Extend instrument list generator to Bybit/KuCoin/Gate.io, and auto-select best start currency per venue.
6) Implement order book resync logic on sequence gaps for all venues (verify checksum/sequence per exchange).

## Sources
- Binance WebSocket streams: https://raw.githubusercontent.com/binance/binance-spot-api-docs/master/web-socket-streams.md
- Binance WebSocket API: https://raw.githubusercontent.com/binance/binance-spot-api-docs/master/web-socket-api.md
- Binance FIX: https://raw.githubusercontent.com/binance/binance-spot-api-docs/master/fix-api.md
- Bybit WS connect: https://bybit-exchange.github.io/docs/v5/ws/connect
- Bybit WS trade guidelines: https://bybit-exchange.github.io/docs/v5/websocket/trade/guideline
- Bybit fast execution: https://bybit-exchange.github.io/docs/v5/websocket/private/fast-execution
- Bybit orderbook: https://bybit-exchange.github.io/docs/v5/websocket/public/orderbook
- OKX WebSocket API: https://www.okx.com/docs-v5/en/#websocket-api
- Kraken WS v2 book: https://docs.kraken.com/api/docs/websocket-v2/book/
- Kraken WS v2 ping: https://docs.kraken.com/api/docs/websocket-v2/ping/
- Kraken WS v2 heartbeat: https://docs.kraken.com/api/docs/websocket-v2/heartbeat/
- KuCoin API docs (Websocket feed and Level-2): https://raw.githubusercontent.com/Kucoin/kucoin-api-docs/master/source/localizable/index.html.md
- Coinbase Advanced Trade WS: https://docs.cloud.coinbase.com/coinbase-app/advanced-trade-apis/guides/websocket
- Coinbase Exchange WS: https://docs.cloud.coinbase.com/exchange/docs/websocket-overview
- Gate.io WS docs (official, access blocked here): https://www.gate.io/docs/developers/apiv4/en/#websocket
- Gate.io gatews SDK: https://github.com/gateio/gatews
