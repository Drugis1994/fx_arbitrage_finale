#!/bin/bash
# PGO Training Script for HFT Engine
# Trains profile data using real market patterns across 4 scenarios
set -e

cd "$(dirname "$0")/.."

BUILD_DIR="${1:-build-pgo-gen}"
PGO_DIR="pgo_data"  # Shared at project root (matches CMakeLists.txt)
CONFIG="${2:-production/config/config.mainnet-readonly.json}"

echo "=== PGO Training Script ==="
echo "Build dir: $BUILD_DIR"
echo "Config: $CONFIG"
echo ""

# Check prerequisites
if [[ ! -x "$BUILD_DIR/run_bot" ]]; then
    echo "ERROR: $BUILD_DIR/run_bot not found"
    echo "Build with: cmake -B $BUILD_DIR -DBUILD_PROFILE=PRODUCTION -DENABLE_PGO_GENERATE=ON -DBUILD_RUN_BOT=ON"
    exit 1
fi

if [[ ! -f "$CONFIG" ]]; then
    echo "ERROR: Config file not found: $CONFIG"
    exit 1
fi

mkdir -p "$PGO_DIR"

# Clean old profiles
rm -f "$PGO_DIR"/*.profraw 2>/dev/null || true

# Helper to run run_bot with timeout (macOS compatible)
run_bot_timeout() {
    local seconds=$1
    local profile=$2

    LLVM_PROFILE_FILE="$profile" CONFIG_PATH="$CONFIG" \
        "$BUILD_DIR/run_bot" &
    local pid=$!
    sleep "$seconds"
    kill $pid 2>/dev/null || true
    wait $pid 2>/dev/null || true
}

echo "=== PGO Training: 4 Scenarios ==="
echo ""

# Scenario A: Steady state (50% of training time)
# Normal market conditions, typical tick rates
echo "[A] Steady state - 5 minutes with live market data..."
echo "    Captures: normal branch patterns, typical cache access"
run_bot_timeout 300 "$PGO_DIR/steady-%p.profraw"
echo "    Done."
echo ""

# Scenario B: High activity (25% of training time)
# Run benchmark to simulate burst patterns
echo "[B] Burst/stress mode - running bench_engine 100x..."
echo "    Captures: hot loop patterns, SIMD paths"
if [[ -x "$BUILD_DIR/bench_engine" ]]; then
    for i in $(seq 1 100); do
        LLVM_PROFILE_FILE="$PGO_DIR/burst-$i.profraw" \
            "$BUILD_DIR/bench_engine" >/dev/null 2>&1 || true
    done
    echo "    Done."
else
    echo "    SKIP: bench_engine not found"
fi
echo ""

# Scenario C: Reconnect simulation (15% of training time)
# Multiple short runs to capture startup/reconnect patterns
echo "[C] Reconnect simulation - 5x 30-second runs..."
echo "    Captures: cold start, initialization, reconnect paths"
for i in $(seq 1 5); do
    echo "    Run $i/5..."
    run_bot_timeout 30 "$PGO_DIR/reconnect-$i.profraw"
    sleep 2
done
echo "    Done."
echo ""

# Scenario D: Multi-venue stress (10% of training time)
# If config_all_venues.json exists, use it
echo "[D] Extended benchmark stress..."
echo "    Captures: edge cases, error handling paths"
if [[ -x "$BUILD_DIR/stress_benchmark" ]]; then
    for i in $(seq 1 20); do
        LLVM_PROFILE_FILE="$PGO_DIR/stress-$i.profraw" \
            "$BUILD_DIR/stress_benchmark" >/dev/null 2>&1 || true
    done
    echo "    Done."
else
    echo "    SKIP: stress_benchmark not found"
fi
echo ""

# Merge all profiles
echo "=== Merging profiles ==="
PROFILE_COUNT=$(ls -1 "$PGO_DIR"/*.profraw 2>/dev/null | wc -l)
echo "Found $PROFILE_COUNT profile files"

if [[ $PROFILE_COUNT -eq 0 ]]; then
    echo "ERROR: No profile data generated!"
    exit 1
fi

# Use xcrun on macOS, llvm-profdata on Linux
if command -v xcrun &>/dev/null; then
    xcrun llvm-profdata merge -output="$PGO_DIR/merged.profdata" "$PGO_DIR"/*.profraw
else
    llvm-profdata merge -output="$PGO_DIR/merged.profdata" "$PGO_DIR"/*.profraw
fi

echo ""
echo "=== Profile Summary ==="
if command -v xcrun &>/dev/null; then
    xcrun llvm-profdata show "$PGO_DIR/merged.profdata" --counts --all-functions 2>/dev/null | head -20
else
    llvm-profdata show "$PGO_DIR/merged.profdata" --counts --all-functions 2>/dev/null | head -20
fi

echo ""
echo "=== Done ==="
echo "Profile saved: $PGO_DIR/merged.profdata"
echo ""
echo "Next steps:"
echo "  1. Build optimized version:"
echo "     cmake -B build-pgo-use -DBUILD_PROFILE=PRODUCTION -DENABLE_PGO_USE=ON -DBUILD_BENCHMARKS=ON"
echo "     cmake --build build-pgo-use"
echo ""
echo "  2. Compare performance:"
echo "     ./scripts/pgo_compare.sh"
