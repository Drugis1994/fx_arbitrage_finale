#!/bin/bash
# runPGO.sh - PGO optimization workflow
#
# Usage:
#   ./scripts/runPGO.sh              # Quick: rebuild run_bot with existing profile
#   ./scripts/runPGO.sh train        # Full: 10 training iterations + rebuild
#   ./scripts/runPGO.sh train 20     # Full: 20 training iterations + rebuild
#   ./scripts/runPGO.sh bench        # Just run benchmark comparison

set -e
cd "$(dirname "$0")/.."

MODE=${1:-quick}
ITERATIONS=${2:-10}
PGO_DIR="pgo_data"

if [[ "$MODE" == "train" ]]; then
    echo "═══════════════════════════════════════════════════════════════════════════════"
    echo "PGO FULL TRAINING ($ITERATIONS iterations)"
    echo "═══════════════════════════════════════════════════════════════════════════════"

    # Clean old profile data
    rm -f "$PGO_DIR"/*.profraw "$PGO_DIR"/merged.profdata 2>/dev/null || true

    # Build instrumented benchmark
    echo "Building instrumented binary..."
    cmake --build build-pgo-gen --target bench_engine -j 2>&1 | tail -2

    # Run training iterations
    echo ""
    echo "Training with bench_engine..."
    for i in $(seq 1 $ITERATIONS); do
        echo -n "  [$i/$ITERATIONS] "
        LLVM_PROFILE_FILE="$PGO_DIR/bench-$i.profraw" "./build-pgo-gen/bench_engine" --quick 2>&1 | grep -oE "[0-9]+\.[0-9]+ M ticks/sec" || echo "done"
    done

    # Merge profiles
    echo ""
    echo "Merging profiles..."
    xcrun llvm-profdata merge -o "$PGO_DIR/merged.profdata" "$PGO_DIR"/*.profraw
    echo "Profile created: $PGO_DIR/merged.profdata"
fi

if [[ "$MODE" == "bench" ]]; then
    echo "═══════════════════════════════════════════════════════════════════════════════"
    echo "PGO BENCHMARK COMPARISON"
    echo "═══════════════════════════════════════════════════════════════════════════════"
    echo ""
    echo "DEV build:"
    ./build-dev/bench_engine --quick 2>&1 | grep -E "Throughput|p50|p99"
    echo ""
    echo "PGO-USE build:"
    ./build-pgo-use/bench_engine --quick 2>&1 | grep -E "Throughput|p50|p99"
    exit 0
fi

# Check for existing profile
if [[ ! -f "$PGO_DIR/merged.profdata" ]]; then
    echo "ERROR: No profile data found. Run: ./scripts/runPGO.sh train"
    exit 1
fi

# Build PGO-optimized run_bot
echo ""
echo "Building PGO-optimized run_bot..."
cmake --build build-pgo-use --target run_bot -j 2>&1 | tail -3

echo ""
echo "═══════════════════════════════════════════════════════════════════════════════"
echo "PGO BUILD COMPLETE"
echo "═══════════════════════════════════════════════════════════════════════════════"
echo "  Binary: build-pgo-use/run_bot"
echo ""
echo "  Run with: ./build-pgo-use/run_bot"
echo "═══════════════════════════════════════════════════════════════════════════════"
