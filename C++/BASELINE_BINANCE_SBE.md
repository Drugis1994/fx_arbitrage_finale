# Baseline Binance SBE Replay Bench

Git:
- 411420154cdf3a49054cfb1cc49a6c67cd1df8a2

Build:
- cmake -S . -B build-production -DBUILD_TESTS=ON
- cmake --build build-production --target binance_sbe_replay_bench -j

Run:
- ./build-production/binance_sbe_replay_bench --capture-seconds 60 --max-frames 100000 --warmup 2000

Notes:
- Requires BINANCE_API_KEY (loaded via .env or environment) for SBE WS handshake.
- Captures live SBE frames, then replays them once (no wrap) to avoid update-id discontinuities.

Capture:
- captured=13801 text_frames=1 binary_frames=13801 bytes=1712661
- templates: diff=1169 snapshot=1169 trades=211 bbo=11252 unknown=0

Replay:
- captured_symbol=BTCUSDT canonical=BTC/USDT
- warmup=2000 iterations=11801
- msgs/s=8468094 cpu=100.2%
- latency_ns p50=83.0 p90=125.0 p99=334.0 p99.9=4477.0
- allocs/msg=0.0000 bytes/msg=0.00
- callbacks depth=1169 trades=225 quotes=12421
