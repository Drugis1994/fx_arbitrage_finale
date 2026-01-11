# Metrics Spec (Latency Pipeline)

## Time Source
- Time base: invariant TSC cycles, converted to ns via `tsc_to_ns_fast`.
- Overhead: subtract `2 * tsc_overhead_cycles()` for each start/end pair.
- Validation: `metrics_selftest_run()` in `production/src/apps/Run.cpp` (monotonicity, drift, overhead, percentiles).

## RX->PARSED_ARRAY_NS
- **Start (RX):** earliest user-space WS receive timestamp captured in:
  - `WsClientAsync::on_data` (µSockets) in `production/src/Usocket Adapters/common/websocket/ws_client_async.cpp`
  - `WsClientAsync::on_read` (Boost/Beast) in `production/src/adapters/common/websocket/ws_client_async.cpp`
  - Stored per-message in `ws_context::set_message_context(...)` (`production/src/core/utils/ws_message_context.h`).
- **End (PARSED_ARRAY):** `venue_quote_t::ts_local` set immediately after parsing, right before `cb_quote` is invoked.
  - See `quote.ts_local = tsc_cycles()` in venue WS parsers (e.g., OKX/Binance/coinbase handlers).
- **Recorded:** at the top of `hft_eval::on_quote` in `production/src/apps/events/hft_eval.cpp`.

## PARSED_ARRAY->SIGNAL_READY_NS
- **Start (PARSED_ARRAY):** `venue_quote_t::ts_local` (parse-complete timestamp).
- **End (SIGNAL_READY):** `signal_ready_tsc` captured after evaluation + filtering, just before queuing results:
  - `hft_eval::on_quote` right before `runtime_queue_results(...)` in `production/src/apps/events/hft_eval.cpp`.
- **Recorded:** at the end of `hft_eval::on_quote` (after filtering, before any early return).

## PARSED_ARRAY->EVAL_DONE_NS
- **Start (PARSED_ARRAY):** `venue_quote_t::ts_local` (parse-complete timestamp).
- **End (EVAL_DONE):** `eval_done_tsc` captured after evaluation completes:
  - After `runtime_push_tick_sync_by_indices(...)` (and after filtering when results exist).
- **Recorded:** once per tick in `hft_eval::on_quote` for the sync-eval path, even if no signal is produced.

## RX->SIGNAL_READY_NS
- **Start (RX):** `ws_context::rx_tsc()` (same as RX->PARSED_ARRAY).
- **End (SIGNAL_READY):** same `signal_ready_tsc` as above.
- **Recorded:** alongside PARSED_ARRAY->SIGNAL_READY_NS in `hft_eval::on_quote`.

## Notes
- Kernel/NIC timestamping is not enabled; RX uses earliest user-space WS receive time.
- Metrics are recorded only when `metrics_valid==true` and required timestamps are available.
- Percentile windows ignore the first 10 seconds after startup (warmup gate).
- Window size: `params::tuning::LATENCY_SAMPLE_WINDOW` (raw samples).
- Ordering guardrails:
  - `parsed_tsc >= rx_tsc`
  - `signal_ready_tsc >= parsed_tsc`
  - `signal_ready_tsc >= rx_tsc`
- Violations mark metrics invalid and trading fails closed.
