#!/bin/bash
# PGO Benchmark Comparison Script
# Compares baseline vs PGO-optimized builds
set -e

cd "$(dirname "$0")/.."

BASELINE_DIR="${1:-build-production}"
PGO_DIR="${2:-build-pgo-use}"
RUNS="${3:-10}"

echo "=== PGO Benchmark Comparison ==="
echo "Baseline: $BASELINE_DIR"
echo "PGO:      $PGO_DIR"
echo "Runs:     $RUNS per build"
echo ""

# Check prerequisites
if [[ ! -x "$BASELINE_DIR/bench_engine" ]]; then
    echo "ERROR: $BASELINE_DIR/bench_engine not found"
    echo "Build with: cmake -B $BASELINE_DIR -DBUILD_PROFILE=PRODUCTION -DBUILD_BENCHMARKS=ON"
    exit 1
fi

if [[ ! -x "$PGO_DIR/bench_engine" ]]; then
    echo "ERROR: $PGO_DIR/bench_engine not found"
    echo "Build with: cmake -B $PGO_DIR -DBUILD_PROFILE=PRODUCTION -DENABLE_PGO_USE=ON -DBUILD_BENCHMARKS=ON"
    exit 1
fi

# Warmup
echo "=== Warmup (3 runs each) ==="
for i in 1 2 3; do
    "$BASELINE_DIR/bench_engine" >/dev/null 2>&1 || true
    "$PGO_DIR/bench_engine" >/dev/null 2>&1 || true
done
echo "Done."
echo ""

# Collect baseline results
echo "=== Baseline Results ==="
BASELINE_RESULTS=$(mktemp)
for i in $(seq 1 $RUNS); do
    "$BASELINE_DIR/bench_engine" 2>&1 | tee -a "$BASELINE_RESULTS"
done
echo ""

# Collect PGO results
echo "=== PGO Results ==="
PGO_RESULTS=$(mktemp)
for i in $(seq 1 $RUNS); do
    "$PGO_DIR/bench_engine" 2>&1 | tee -a "$PGO_RESULTS"
done
echo ""

# Summary - use p50 for stable comparison (not mean which has outliers)
echo "=== Summary ==="
echo ""
echo "Baseline p50 ($RUNS runs):"
grep -oE 'p50=[0-9]+\.[0-9]+' "$BASELINE_RESULTS" | sed 's/p50=//' | sort -n
echo ""
echo "PGO p50 ($RUNS runs):"
grep -oE 'p50=[0-9]+\.[0-9]+' "$PGO_RESULTS" | sed 's/p50=//' | sort -n
echo ""

# Calculate improvement using p50 (more stable than mean)
if command -v bc &>/dev/null; then
    # Extract p50 values and get median of those
    BASELINE_P50=$(grep -oE 'p50=[0-9]+\.[0-9]+' "$BASELINE_RESULTS" | sed 's/p50=//' | sort -n | head -$(((RUNS+1)/2)) | tail -1)
    PGO_P50=$(grep -oE 'p50=[0-9]+\.[0-9]+' "$PGO_RESULTS" | sed 's/p50=//' | sort -n | head -$(((RUNS+1)/2)) | tail -1)

    if [[ -n "$BASELINE_P50" && -n "$PGO_P50" ]]; then
        IMPROVEMENT=$(echo "scale=2; (($BASELINE_P50 - $PGO_P50) / $BASELINE_P50) * 100" | bc)
        echo "Baseline p50:    ${BASELINE_P50} ns"
        echo "PGO p50:         ${PGO_P50} ns"
        echo "Improvement:     ${IMPROVEMENT}%"

        if (( $(echo "$IMPROVEMENT > 2" | bc -l) )); then
            echo "Status: KEEP PGO (>2% improvement)"
        elif (( $(echo "$IMPROVEMENT < -2" | bc -l) )); then
            echo "Status: REVERT PGO (regression detected)"
        else
            echo "Status: NEUTRAL (within noise margin)"
        fi
    fi
fi

# Cleanup
rm -f "$BASELINE_RESULTS" "$PGO_RESULTS"

echo ""
echo "=== Tests ==="
echo "Running validation tests on PGO build..."
if [[ -x "$PGO_DIR/engine_math_test" ]]; then
    "$PGO_DIR/engine_math_test" && echo "engine_math_test: PASS" || echo "engine_math_test: FAIL"
fi
if [[ -x "$PGO_DIR/simd_validation_test" ]]; then
    "$PGO_DIR/simd_validation_test" && echo "simd_validation_test: PASS" || echo "simd_validation_test: FAIL"
fi
