PERF NOTES (Coinbase Usocket Adapters)

Baseline (pre-change)
- WS replay bench (Boost/Beast adapter): not captured in this branch; old adapters remain untouched for follow-up runs if needed.
- WS client profile (uSockets, pre-handshake-fix): 0 msgs received in 5s (handshake write could stall on SSL_WANT_READ).

Changes made
- uSockets WS handshake write buffering + retry on on_writable/on_data to handle partial/blocked SSL_write.
- uSockets loop stability: no-op pre/post callbacks to avoid null callback crashes.
- ALPN http/1.1 on TLS contexts (WS + REST) to avoid HTTP/2 negotiation issues (verified 2025-01).

Final metrics (this run)
- WS replay bench (`coinbase_ws_replay_bench`, 10,000,000 msgs, warmup 50,000):
  - msgs/s: 4,911,135
  - CPU: 97.6%
  - latency: p50=207ns, p99=249ns, p99.9=541ns
  - allocs/msg: 0.0000, bytes/msg: 0.00
- WS client profile (`coinbase_ws_client_profile`, 5s):
  - connect_ms: 675.93
  - first_msg_ms: 816.15
  - send_done_ms: 675.97
  - msgs: 10 (2.0 msgs/s over 5s)

Rationale / trade-offs
- Handshake buffering fixes correctness under TLS backpressure without adding allocations on the hot path.
- ALPN forcing HTTP/1.1 maintains WebSocket/REST compatibility; HTTP/2 is not negotiated.
- WS client profile is low volume by design; use replay bench for parsing throughput and allocation data.
