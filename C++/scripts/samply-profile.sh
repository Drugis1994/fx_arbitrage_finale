#!/bin/bash
# =============================================================================
# samply-profile.sh - Profile HFT engine with samply (macOS/Apple Silicon)
# =============================================================================
# Usage:
#   ./scripts/samply-profile.sh bench_engine       # Profile bench_engine
#   ./scripts/samply-profile.sh run_bot            # Profile run_bot
#   ./scripts/samply-profile.sh bench_engine 10    # Run for 10 seconds
#
# Requires: samply (cargo install samply)
# =============================================================================

set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
PROJECT_DIR="$(dirname "$SCRIPT_DIR")"
BUILD_DIR="${PROJECT_DIR}/build-profile"

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m' # No Color

# Check samply is installed
if ! command -v samply &> /dev/null; then
    echo -e "${RED}Error: samply not found${NC}"
    echo "Install with: cargo install samply"
    exit 1
fi

# Parse arguments
TARGET="${1:-bench_engine}"
DURATION="${2:-5}"

echo -e "${GREEN}=== HFT Engine Profiler (samply) ===${NC}"
echo "Target:   ${TARGET}"
echo "Duration: ${DURATION}s (if applicable)"
echo ""

# Build with PROFILE mode if not exists
if [ ! -f "${BUILD_DIR}/${TARGET}" ]; then
    echo -e "${YELLOW}Building ${TARGET} with PROFILE mode...${NC}"
    cmake -B "${BUILD_DIR}" -S "${PROJECT_DIR}" \
        -DBUILD_PROFILE=PROFILE \
        -DBUILD_RUN_BOT=ON \
        -DBUILD_TESTS=ON \
        -DBUILD_BENCHMARKS=ON \
        -GNinja
    ninja -C "${BUILD_DIR}" "${TARGET}"
fi

# Verify binary has frame pointers (dwarf info)
echo -e "${GREEN}Checking binary for debug symbols...${NC}"
if otool -l "${BUILD_DIR}/${TARGET}" | grep -q "uuid"; then
    echo "✓ Binary has UUID (symbols available)"
else
    echo -e "${YELLOW}Warning: Binary may lack debug symbols${NC}"
fi

# Run samply
BINARY="${BUILD_DIR}/${TARGET}"
echo ""
echo -e "${GREEN}Starting samply profiler...${NC}"
echo "Binary: ${BINARY}"
echo ""

# For benchmarks, just run directly
# For run_bot, use timeout
case "${TARGET}" in
    run_bot)
        echo -e "${YELLOW}Profiling run_bot for ${DURATION} seconds...${NC}"
        echo "(Ctrl+C to stop early, samply will still capture profile)"
        samply record --rate 10000 timeout "${DURATION}" "${BINARY}" 2>/dev/null || true
        ;;
    *)
        echo -e "${YELLOW}Profiling ${TARGET}...${NC}"
        samply record --rate 10000 "${BINARY}"
        ;;
esac

echo ""
echo -e "${GREEN}Done! samply should have opened Firefox Profiler.${NC}"
echo ""
echo "Tips for analyzing HFT hot paths:"
echo "  1. Sort by 'Self Time' to find expensive functions"
echo "  2. Look for unexpected allocations (malloc, new)"
echo "  3. Check for lock contention (pthread_mutex_lock)"
echo "  4. Hot path should be: on_tick → evaluate_all → fast_path"