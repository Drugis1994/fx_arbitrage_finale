# Kraken Adapter Audit Findings

## Dead includes / unused functions
- Unused book helpers: `production/src/adapters/kraken/kraken_book_snapshot.cpp` (apply_book_side_bid/ask) and their declarations in `production/src/adapters/kraken/kraken_adapter.h`.
- Unused include: `production/src/adapters/kraken/kraken_ws_api.cpp` includes `parsing/fast_parser.h` but does not use it.

## Duplicate constants / helpers
- Endpoint strings duplicated across `production/src/adapters/kraken/kraken_adapter.h`, `production/src/adapters/kraken/kraken_ws_api.cpp`, `production/src/adapters/kraken/kraken_ws_auth.h`, `production/src/adapters/kraken/kraken_ws_utils.h`, and `production/src/adapters/common/fast_order_json.h`.
- Channel/method/field strings duplicated across `production/src/adapters/kraken/kraken_ws_input.cpp`, `production/src/adapters/kraken/kraken_ws_protocol.h`, and `production/src/adapters/common/fast_order_json.h`.
- Signing helper duplication: `KrakenAdapter::sign_request` in `production/src/adapters/kraken/kraken_exchange_info.cpp` vs direct `auth::kraken_sign` usage in `production/src/adapters/kraken/kraken_ws_auth.h`.

## WS v1 usage (should be removed)
- Default public WS URL is v1 (`wss://ws.kraken.com`) in `production/src/adapters/kraken/kraken_adapter.h`, so current config prefers v1 unless overridden.
- v1 array/event parsing path remains in `production/src/adapters/kraken/kraken_ws_input.cpp` (spread/ticker/trade/book + subscriptionStatus/heartbeat).
- v1 ping payload in `production/src/adapters/kraken/kraken_ws_utils.h`.
- This blocks the v2-only requirements (book checksum semantics, req_id behavior, method responses, channel schema) and keeps old formats alive.

## nlohmann::json usage + hot-path impact
- `production/src/adapters/kraken/kraken_adapter.cpp` (build_subscribe_payload) uses nlohmann::json; not hot path but alloc-heavy.
- `production/src/adapters/kraken/kraken_exchange_info.cpp` uses nlohmann::json for REST metadata; startup path.
- `production/src/adapters/kraken/kraken_rest_orders.cpp` uses nlohmann::json for order REST; this can be on the trading path (sync order calls) and adds latency/allocations.

## Per-message std::string allocations
- `production/src/adapters/kraken/kraken_ws_input.cpp` copies every inbound WS message when cb_message is set.
- `production/src/adapters/kraken/kraken_ws_order_entry.h` copies each response payload into std::string for callbacks.
- `production/src/adapters/kraken/kraken_ws_input.cpp` allocates `std::string(symbol_sv)` on resync paths.

## Hot-path locking / contention
- `production/src/adapters/kraken/kraken_ws_input.cpp` takes `state.books_mtx` when a symbol’s book is missing (first message per symbol). This is on the WS thread.
- `production/src/adapters/kraken/kraken_ws_input.cpp` takes `state.meta_mtx` until meta_sealed; checksum path calls this per book message.
- `production/src/adapters/kraken/kraken_async_orders.cpp` locks `state_.books_mtx` to read best price for market/IOC async orders, potentially contending with WS book updates.
- `production/src/adapters/kraken/kraken_ws_user_stream.h` scans `async_orders_` linearly per execution report (O(n) over MAX_ORDERS_PER_VENUE).

## Networking stack violations (must replace)
- Boost.Asio/Beast WebSocket client in `production/src/adapters/common/websocket/ws_client_async.h`.
- Boost.Asio timers + io_context usage in `production/src/adapters/kraken/kraken_ws_api.h` and `production/src/adapters/kraken/kraken_ws_output.h`.
- libcurl HTTP client in `production/src/adapters/common/http/http_client.h` used by `production/src/adapters/kraken/kraken_ws_auth.h` and REST modules.

## Correctness / spec mismatches vs Kraken WS v2
- Dead Man’s Switch uses `cancel_after` in `production/src/adapters/common/fast_order_json.h` and `production/src/adapters/kraken/kraken_ws_protocol.h`; current docs require `cancel_all_orders_after`.
- Order entry only supports `add_order` IOC; missing amend/cancel/cancel_all/batch_add/batch_cancel/edit_order (required by task) in `production/src/adapters/kraken/kraken_ws_order_entry.h`.
- Book checksum uses double formatting in `production/src/adapters/common/orderbook/orderbook_checksum.h`; v2 checksum spec expects exact decimal-string construction (float round-trip risk).
- Book depth truncation after updates is not enforced; `hft::FullBook` retains all levels up to capacity, but v2 requires truncation to subscription depth (updates do not send qty=0 for out-of-scope levels).
- Authentication flow assumes success: `KrakenWsApi::connect` sets authenticated_ true before WS auth/subscribe responses; no retry on auth failure.
- Private data: executions channel handled, balances channel not implemented (required if used) in `production/src/adapters/kraken/kraken_ws_user_stream.h`.
- Instruments/reference data pulled from REST AssetPairs only; v2 WS `instrument` channel not implemented.
- WS msg-rate errors logged but no backoff/throttle behavior in `production/src/adapters/kraken/kraken_ws_input.cpp`.
