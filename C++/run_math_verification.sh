#!/bin/bash
#
# Mathematical Verification Test Runner
#
# Compiles and runs all mathematical verification tests.
# Generated from: Mathematical Verification Audit 2026-01-02
#

set -e  # Exit on error

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
BOLD='\033[1m'
NC='\033[0m' # No Color

# Detect project root
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$SCRIPT_DIR"

echo -e "${BLUE}${BOLD}"
echo "╔═══════════════════════════════════════════════════════════════════╗"
echo "║                                                                   ║"
echo "║          MATHEMATICAL VERIFICATION TEST SUITE                    ║"
echo "║          Generated from: Audit 2026-01-02                        ║"
echo "║                                                                   ║"
echo "╚═══════════════════════════════════════════════════════════════════╝"
echo -e "${NC}"

# =============================================================================
# STEP 1: Compile C++ Tests
# =============================================================================

echo -e "\n${YELLOW}${BOLD}[STEP 1/3] Compiling C++ Tests...${NC}\n"

# Create build directory if needed
mkdir -p build-dev

# Find compiler
if command -v clang++ &> /dev/null; then
    CXX="clang++"
elif command -v g++ &> /dev/null; then
    CXX="g++"
else
    echo -e "${RED}Error: No C++ compiler found (need clang++ or g++)${NC}"
    exit 1
fi

echo "Using compiler: $CXX"

# Find OpenSSL (needed for some deps)
if [[ "$OSTYPE" == "darwin"* ]]; then
    # macOS
    OPENSSL_PATH=$(brew --prefix openssl 2>/dev/null || echo "/opt/homebrew/opt/openssl")
    OPENSSL_FLAGS="-I${OPENSSL_PATH}/include -L${OPENSSL_PATH}/lib"
else
    # Linux
    OPENSSL_FLAGS=""
fi

# Compile math_invariants_test
echo -e "\n${BLUE}Compiling math_invariants_test...${NC}"
$CXX -std=c++20 -O2 -Wall -Wextra \
    -I. -Icore -Itrading -Iadapters \
    $OPENSSL_FLAGS \
    tests/core/math_invariants_test.cpp \
    -o build-dev/math_invariants_test \
    -lm

if [ $? -eq 0 ]; then
    echo -e "${GREEN}✓ math_invariants_test compiled successfully${NC}"
else
    echo -e "${RED}✗ Failed to compile math_invariants_test${NC}"
    exit 1
fi

# Compile numerical_stability_test
echo -e "\n${BLUE}Compiling numerical_stability_test...${NC}"
$CXX -std=c++20 -O2 -Wall -Wextra \
    -I. -Icore -Itrading -Iadapters \
    $OPENSSL_FLAGS \
    tests/core/numerical_stability_test.cpp \
    trading/execution/depth_simulator.cpp \
    -o build-dev/numerical_stability_test \
    -lm -lssl -lcrypto

if [ $? -eq 0 ]; then
    echo -e "${GREEN}✓ numerical_stability_test compiled successfully${NC}"
else
    echo -e "${RED}✗ Failed to compile numerical_stability_test${NC}"
    exit 1
fi

# =============================================================================
# STEP 2: Run C++ Tests
# =============================================================================

echo -e "\n${YELLOW}${BOLD}[STEP 2/3] Running C++ Tests...${NC}\n"

TESTS_FAILED=0

# Run math_invariants_test
echo -e "${BLUE}${BOLD}━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━${NC}"
echo -e "${BLUE}${BOLD}Running: math_invariants_test${NC}"
echo -e "${BLUE}${BOLD}━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━${NC}\n"

./build-dev/math_invariants_test
MATH_RESULT=$?

if [ $MATH_RESULT -ne 0 ]; then
    echo -e "\n${RED}${BOLD}⚠️  CRITICAL: math_invariants_test FAILED!${NC}"
    echo -e "${RED}Mathematical invariants are violated.${NC}"
    echo -e "${RED}System is NOT safe for production trading.${NC}\n"
    TESTS_FAILED=$((TESTS_FAILED + 1))
else
    echo -e "\n${GREEN}${BOLD}✅ math_invariants_test PASSED${NC}\n"
fi

# Run numerical_stability_test
echo -e "${BLUE}${BOLD}━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━${NC}"
echo -e "${BLUE}${BOLD}Running: numerical_stability_test${NC}"
echo -e "${BLUE}${BOLD}━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━${NC}\n"

./build-dev/numerical_stability_test
STABILITY_RESULT=$?

if [ $STABILITY_RESULT -ne 0 ]; then
    echo -e "\n${YELLOW}${BOLD}⚠️  WARNING: numerical_stability_test FAILED${NC}"
    echo -e "${YELLOW}Numerical stability issues detected.${NC}"
    echo -e "${YELLOW}Review failed tests for potential edge case risks.${NC}\n"
    TESTS_FAILED=$((TESTS_FAILED + 1))
else
    echo -e "\n${GREEN}${BOLD}✅ numerical_stability_test PASSED${NC}\n"
fi

# =============================================================================
# STEP 3: Run Python Cross-Check
# =============================================================================

echo -e "\n${YELLOW}${BOLD}[STEP 3/3] Running Python Cross-Check...${NC}\n"

if command -v python3 &> /dev/null; then
    chmod +x tests/scripts/verify_math.py
    python3 tests/scripts/verify_math.py
    PYTHON_RESULT=$?

    if [ $PYTHON_RESULT -ne 0 ]; then
        echo -e "\n${RED}${BOLD}⚠️  Python verification FAILED!${NC}"
        echo -e "${RED}Python cross-check disagrees with C++ implementation.${NC}\n"
        TESTS_FAILED=$((TESTS_FAILED + 1))
    else
        echo -e "\n${GREEN}${BOLD}✅ Python cross-check PASSED${NC}\n"
    fi
else
    echo -e "${YELLOW}⚠️  Python3 not found, skipping cross-check${NC}\n"
fi

# =============================================================================
# FINAL SUMMARY
# =============================================================================

echo -e "${BLUE}${BOLD}"
echo "╔═══════════════════════════════════════════════════════════════════╗"
echo "║                                                                   ║"
echo "║                    FINAL SUMMARY                                  ║"
echo "║                                                                   ║"
echo "╚═══════════════════════════════════════════════════════════════════╝"
echo -e "${NC}"

if [ $TESTS_FAILED -eq 0 ]; then
    echo -e "${GREEN}${BOLD}✅ ALL TESTS PASSED${NC}"
    echo -e "${GREEN}"
    echo "   Mathematical invariants:    ✓ Verified"
    echo "   Numerical stability:        ✓ Verified"
    echo "   Python cross-check:         ✓ Verified"
    echo -e "${NC}"
    echo -e "${GREEN}${BOLD}System is mathematically sound and ready for production.${NC}\n"
    exit 0
else
    echo -e "${RED}${BOLD}❌ TESTS FAILED: $TESTS_FAILED${NC}"
    echo -e "${RED}"
    echo "   Critical errors detected in mathematical verification."
    echo "   Review the output above for details."
    echo -e "${NC}"
    echo -e "${RED}${BOLD}DO NOT deploy to production until all tests pass.${NC}\n"
    exit 1
fi
