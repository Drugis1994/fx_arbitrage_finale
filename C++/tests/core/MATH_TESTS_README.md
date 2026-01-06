# Mathematical Verification Test Suite

**Generated from**: Mathematical Verification Audit (2026-01-02)

## Overview

This test suite verifies the mathematical correctness of the trading system under all conditions. These tests validate critical invariants that MUST hold for the system to be safe for production trading.

## Test Files

### 1. `math_invariants_test.cpp`
**Critical**: Tests fundamental mathematical properties

- ✅ **Triangle Closure**: Verifies `final_qty = start_qty × p1 × p2 × p3 × fee³`
- ✅ **Fee Commutativity**: Confirms fees compound (multiply), not add
- ✅ **Spread Conservation**: Ensures fees aren't double-subtracted
- ✅ **Edge Consistency**: Validates same formula across codebase

**Run**: `./build-dev/math_invariants_test`

### 2. `numerical_stability_test.cpp`
**Important**: Tests system behavior under extreme conditions

- ✅ **Near-Zero Quantities**: 1 satoshi, 1 wei (10^-18)
- ✅ **Very High Prices**: BTC @ $1M+
- ✅ **Tight Spreads**: Sub-bps detection (0.01 bps)
- ✅ **Deep Orderbooks**: 1000+ levels without overflow
- ✅ **Division Guards**: Zero-division protection
- ✅ **NaN/Inf Rejection**: Invalid price filtering

**Run**: `./build-dev/numerical_stability_test`

## Building the Tests

### Option 1: Add to Existing CMakeLists.txt

Add these lines to `/Users/sigurdberner/Crypto/Crypto_arbitrage/C++/CMakeLists.txt`:

```cmake
# Mathematical Verification Tests (Audit 2026-01-02)
if(BUILD_TESTS)
    add_executable(math_invariants_test
        tests/core/math_invariants_test.cpp
        core/utils/math_utils.h
    )
    target_include_directories(math_invariants_test PRIVATE
        ${CMAKE_SOURCE_DIR}
        ${CMAKE_SOURCE_DIR}/core
        ${CMAKE_SOURCE_DIR}/trading
    )
    target_link_libraries(math_invariants_test PRIVATE
        m  # Math library
    )

    add_executable(numerical_stability_test
        tests/core/numerical_stability_test.cpp
        core/utils/math_utils.h
        trading/execution/depth_simulator.cpp
    )
    target_include_directories(numerical_stability_test PRIVATE
        ${CMAKE_SOURCE_DIR}
        ${CMAKE_SOURCE_DIR}/core
        ${CMAKE_SOURCE_DIR}/trading
        ${CMAKE_SOURCE_DIR}/adapters
    )
    target_link_libraries(numerical_stability_test PRIVATE
        m  # Math library
    )

    # Add to test suite
    add_test(NAME MathInvariants COMMAND math_invariants_test)
    add_test(NAME NumericalStability COMMAND numerical_stability_test)
endif()
```

### Option 2: Manual Compilation

```bash
# From C++ directory:

# Compile math invariants test
clang++ -std=c++20 -O2 \
    -I. -Icore -Itrading -Iadapters \
    tests/core/math_invariants_test.cpp \
    -o build-dev/math_invariants_test

# Compile numerical stability test
clang++ -std=c++20 -O2 \
    -I. -Icore -Itrading -Iadapters \
    tests/core/numerical_stability_test.cpp \
    trading/execution/depth_simulator.cpp \
    -o build-dev/numerical_stability_test
```

## Running the Tests

```bash
# Run all math tests
./build-dev/math_invariants_test
./build-dev/numerical_stability_test

# Or with CTest (if added to CMake)
ctest -R "Math|Numerical"
```

## Expected Output

### ✅ All Tests Passing

```
╔════════════════════════════════════════════════════════════════╗
║ TEST SUMMARY                                                   ║
╠════════════════════════════════════════════════════════════════╣
║ ✓ Passed: 15                                                   ║
║ ✗ Failed:  0                                                   ║
╚════════════════════════════════════════════════════════════════╝

✅ All mathematical invariants verified!
    System is mathematically sound.
```

### ❌ Critical Failure Example

```
  ✗ [FAIL] Fee Commutativity (10 bps)
      Expected: 0.997002999000000
      Actual:   0.997000000000000

⚠️  CRITICAL: Mathematical invariants violated!
    System is NOT safe for production trading.
```

## What to Do If Tests Fail

### Priority 1: STOP TRADING IMMEDIATELY

If `math_invariants_test` fails ANY test:
1. **Stop all live trading** - mathematical error could cause monetary loss
2. **Review the failed assertion** - compare expected vs actual values
3. **Check recent code changes** - what changed in the formula?
4. **Verify fix** - ensure ALL tests pass before resuming

### Priority 2: Investigate Root Cause

If `numerical_stability_test` fails:
1. **Assess impact** - does it affect production scenarios?
2. **Check edge cases** - is it only extreme values (1 satoshi)?
3. **Add guards** - implement bounds checking if needed
4. **Document limits** - update system documentation

## Integration with CI/CD

### GitHub Actions Example

```yaml
name: Mathematical Verification

on: [push, pull_request]

jobs:
  math-tests:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v3
      - name: Build Tests
        run: |
          cmake -B build -DBUILD_TESTS=ON
          cmake --build build --target math_invariants_test numerical_stability_test
      - name: Run Math Invariants (CRITICAL)
        run: ./build/math_invariants_test
      - name: Run Numerical Stability
        run: ./build/numerical_stability_test
```

## Adding New Tests

When adding new mathematical functions:

1. **Add invariant test** to `math_invariants_test.cpp`:
   ```cpp
   bool test_new_invariant() {
       printf("\n=== Test: New Mathematical Property ===\n");

       // Setup test case
       double input = 1000.0;
       double output = new_function(input);
       double expected = calculate_expected(input);

       // Verify invariant
       EXPECT_NEAR(output, expected, 0.001,
                   "New invariant: output matches expected");
   }
   ```

2. **Add stability test** to `numerical_stability_test.cpp`:
   ```cpp
   bool test_new_function_edge_cases() {
       // Test with extreme values
       test_with_zero();
       test_with_infinity();
       test_with_nan();
       test_with_huge_values();
   }
   ```

3. **Call from main()**:
   ```cpp
   test_new_invariant();
   test_new_function_edge_cases();
   ```

## Audit Trail

**Audit Date**: 2026-01-02
**Auditor**: Senior Quantitative Developer
**Status**: All tests PASS (as of initial audit)
**Next Review**: After any changes to math_utils.h, fee calculations, or spread formulas

## Contact

For questions about these tests:
- Review the full audit report: `Mathematical_Verification_Audit_2026-01-02.md`
- Check code comments in test files for rationale
- Consult the mathematical verification protocol documentation
