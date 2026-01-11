# Binance SBE Replay Bench — Before/After

Git:
- baseline: 411420154cdf3a49054cfb1cc49a6c67cd1df8a2
- after step 2: 411420154cdf3a49054cfb1cc49a6c67cd1df8a2 (dirty working tree)
- after step 3: 411420154cdf3a49054cfb1cc49a6c67cd1df8a2 (dirty working tree)

Command:
- ./build-production/binance_sbe_replay_bench --capture-seconds 60 --max-frames 100000 --warmup 2000

Baseline (from BASELINE_BINANCE_SBE.md):
- captured=13801 text_frames=1 binary_frames=13801 bytes=1712661
- templates: diff=1169 snapshot=1169 trades=211 bbo=11252 unknown=0
- warmup=2000 iterations=11801
- msgs/s=8468094 cpu=100.2%
- latency_ns p50=83.0 p90=125.0 p99=334.0 p99.9=4477.0
- allocs/msg=0.0000 bytes/msg=0.00
- callbacks depth=1169 trades=225 quotes=12421

After Step 2 (docs compliance hardening):
- captured=6145 text_frames=1 binary_frames=6145 bytes=1204741
- templates: diff=1176 snapshot=1176 trades=160 bbo=3633 unknown=0
- warmup=2000 iterations=4145
- msgs/s=1861771 cpu=55.4%
- latency_ns p50=42.0 p90=333.0 p99=3959.0 p99.9=87593.0
- allocs/msg=0.0000 bytes/msg=0.00
- callbacks depth=1176 trades=171 quotes=4809

After Step 3 (hot-path perf changes):
- captured=8757 text_frames=1 binary_frames=8757 bytes=1387212
- templates: diff=1169 snapshot=1169 trades=181 bbo=6238 unknown=0
- warmup=2000 iterations=6757
- msgs/s=7730750 cpu=100.2%
- latency_ns p50=42.0 p90=292.0 p99=1250.0 p99.9=3666.0
- allocs/msg=0.0000 bytes/msg=0.00
- callbacks depth=1169 trades=188 quotes=7407

Notes:
- Capture sizes differ (live capture variability). Consider replaying from the same capture set for apples-to-apples comparisons.
- Percentiles are computed from raw samples (sorted) per bench implementation.
