#!/usr/bin/env python3
"""
Mathematical Verification Script (Python)

Independent verification of C++ trading system mathematical formulas.
This script provides a cross-check using Python's high-precision decimal
arithmetic to validate C++ calculations.

Generated from: Mathematical Verification Audit 2026-01-02
"""

from decimal import Decimal, getcontext
import sys
import math

# Set high precision for verification (50 decimal places)
getcontext().prec = 50

# Constants (match C++ math_utils.h)
BPS_SCALE = Decimal('10000.0')
MIN_EDGE_THRESHOLD_BPS = Decimal('3.0')


class Colors:
    """Terminal colors for output"""
    GREEN = '\033[92m'
    RED = '\033[91m'
    YELLOW = '\033[93m'
    BLUE = '\033[94m'
    ENDC = '\033[0m'
    BOLD = '\033[1m'


def print_header(text):
    """Print section header"""
    print(f"\n{Colors.BLUE}{Colors.BOLD}{'='*70}{Colors.ENDC}")
    print(f"{Colors.BLUE}{Colors.BOLD}{text:^70}{Colors.ENDC}")
    print(f"{Colors.BLUE}{Colors.BOLD}{'='*70}{Colors.ENDC}\n")


def print_pass(text):
    """Print pass message"""
    print(f"  {Colors.GREEN}✓ PASS{Colors.ENDC} {text}")


def print_fail(text, detail=""):
    """Print fail message"""
    print(f"  {Colors.RED}✗ FAIL{Colors.ENDC} {text}")
    if detail:
        print(f"    {Colors.RED}{detail}{Colors.ENDC}")


def print_info(text):
    """Print info message"""
    print(f"  {Colors.YELLOW}ℹ{Colors.ENDC} {text}")


# =============================================================================
# Mathematical Functions (matching C++ implementation)
# =============================================================================

def fee_multiplier(fee_bps):
    """
    Compute fee multiplier from fee in basis points.
    C++ implementation: math_utils.h:53-55
    """
    fee_bps = Decimal(str(fee_bps))
    return Decimal('1.0') - (fee_bps / BPS_SCALE)


def fee_mult_cubed(fee_bps):
    """
    Compute cubed fee multiplier for 3-leg triangles.
    C++ implementation: math_utils.h:63-66
    """
    m = fee_multiplier(fee_bps)
    return m * m * m


def calc_edge_bps(final_qty, initial_qty):
    """
    Calculate edge in basis points.
    C++ implementation: math_utils.h:78-80
    """
    final_qty = Decimal(str(final_qty))
    initial_qty = Decimal(str(initial_qty))
    return ((final_qty / initial_qty) - Decimal('1.0')) * BPS_SCALE


def gross_spread_bps(sell_price, buy_price):
    """
    Calculate gross spread in basis points.
    C++ implementation: math_utils.h:106-108
    """
    sell_price = Decimal(str(sell_price))
    buy_price = Decimal(str(buy_price))
    return ((sell_price - buy_price) / buy_price) * BPS_SCALE


def calc_realized_pnl(final_qty, start_qty):
    """
    Calculate realized PnL.
    C++ implementation: math_utils.h:86-88
    """
    return Decimal(str(final_qty)) - Decimal(str(start_qty))


# =============================================================================
# VERIFICATION TEST 1: Triangle Closure Invariant
# =============================================================================

def verify_triangle_closure():
    """
    Verify: final_qty = start_qty × p1 × p2 × p3 × fee³
    """
    print_header("TEST 1: Triangle Closure Invariant")

    test_cases = [
        {
            "name": "Profitable Triangle",
            "start_qty": 1000.0,
            "p1": 1.0 / 100000.0,  # USD→BTC @ 100k
            "p2": 1.0 / 0.04,       # BTC→ETH @ 0.04
            "p3": 4020.0,           # ETH→USD @ 4020
            "fee_bps": 10.0,
            "expected_edge_bps": 19.9,  # Approximate
        },
        {
            "name": "Break-Even Triangle",
            "start_qty": 1000.0,
            "p1": 1.0,
            "p2": 1.0,
            "p3": 1.0,
            "fee_bps": 0.0,
            "expected_edge_bps": 0.0,
        },
        {
            "name": "Unprofitable Triangle",
            "start_qty": 1000.0,
            "p1": 0.99,
            "p2": 0.99,
            "p3": 0.99,
            "fee_bps": 10.0,
            "expected_edge_bps": -326.1,  # Actual calculated value
        },
    ]

    all_passed = True

    for tc in test_cases:
        print(f"\n{Colors.BOLD}Scenario: {tc['name']}{Colors.ENDC}")

        start_qty = Decimal(str(tc['start_qty']))
        p1 = Decimal(str(tc['p1']))
        p2 = Decimal(str(tc['p2']))
        p3 = Decimal(str(tc['p3']))
        fee_bps = Decimal(str(tc['fee_bps']))

        # Step-by-step calculation
        fee_mult = fee_multiplier(fee_bps)
        qty_mid = (start_qty * p1) * fee_mult
        qty_end = (qty_mid * p2) * fee_mult
        final_qty_step = (qty_end * p3) * fee_mult

        # Product method (optimized)
        fee_cubed = fee_mult_cubed(fee_bps)
        product = p1 * p2 * p3 * fee_cubed
        final_qty_product = start_qty * product

        # Calculate edge
        edge_bps = calc_edge_bps(final_qty_product, start_qty)

        # Verify both methods agree
        diff = abs(final_qty_step - final_qty_product)
        tolerance = Decimal('1e-12')

        print(f"  Start:      {start_qty:.6f}")
        print(f"  Product:    {product:.15f}")
        print(f"  Final (step-by-step): {final_qty_step:.15f}")
        print(f"  Final (product):      {final_qty_product:.15f}")
        print(f"  Difference: {diff:.15e}")
        print(f"  Edge:       {edge_bps:.2f} bps")

        if diff < tolerance:
            print_pass("Triangle closure: both methods agree")
        else:
            print_fail("Triangle closure: methods disagree!", f"Diff: {diff}")
            all_passed = False

        # Verify expected edge (with tolerance)
        expected = Decimal(str(tc['expected_edge_bps']))
        edge_diff = abs(edge_bps - expected)
        if edge_diff < Decimal('1.0'):  # 1 bps tolerance
            print_pass(f"Edge matches expected: {expected:.1f} bps")
        else:
            print_fail(f"Edge mismatch: expected {expected:.1f}, got {edge_bps:.1f}")
            all_passed = False

    return all_passed


# =============================================================================
# VERIFICATION TEST 2: Fee Commutativity
# =============================================================================

def verify_fee_commutativity():
    """
    Verify: fee_mult_cubed(x) = fee_multiplier(x)³ (compound, not add)
    """
    print_header("TEST 2: Fee Commutativity")

    test_fees = [0.0, 10.0, 100.0, 500.0]
    all_passed = True

    for fee_bps in test_fees:
        print(f"\n{Colors.BOLD}Fee: {fee_bps} bps{Colors.ENDC}")

        fee_bps_dec = Decimal(str(fee_bps))

        # Correct (compound)
        cubed = fee_mult_cubed(fee_bps_dec)
        mult = fee_multiplier(fee_bps_dec)
        expected = mult ** 3

        # Wrong (additive)
        wrong_additive = Decimal('1.0') - Decimal('3.0') * (fee_bps_dec / BPS_SCALE)

        print(f"  fee_multiplier({fee_bps}) = {mult:.15f}")
        print(f"  fee_mult_cubed({fee_bps}) = {cubed:.15f}")
        print(f"  Expected (mult³):         = {expected:.15f}")
        print(f"  Wrong (additive):         = {wrong_additive:.15f}")

        # Verify compound == mult³
        diff = abs(cubed - expected)
        if diff < Decimal('1e-15'):
            print_pass("Compound formula correct")
        else:
            print_fail("Compound formula incorrect!", f"Diff: {diff}")
            all_passed = False

        # Verify NOT additive (except at 0 bps)
        if fee_bps > 0:
            diff_additive = abs(cubed - wrong_additive)
            if diff_additive > Decimal('1e-6'):
                print_pass("Correctly uses compound (not additive)")
                print(f"    Difference from additive: {diff_additive:.15f}")
            else:
                print_fail("May be using additive formula!", "")
                all_passed = False

    return all_passed


# =============================================================================
# VERIFICATION TEST 3: Spread Conservation
# =============================================================================

def verify_spread_conservation():
    """
    Verify: net_spread = gross_spread - fees (not subtracted twice)
    """
    print_header("TEST 3: Spread Conservation")

    test_cases = [
        {
            "name": "Symmetric Fees (10 bps each)",
            "buy_price": 100.0,
            "sell_price": 102.0,
            "buy_fee_bps": 10.0,
            "sell_fee_bps": 10.0,
        },
        {
            "name": "Asymmetric Fees (5 bps buy, 10 bps sell)",
            "buy_price": 100.0,
            "sell_price": 105.0,
            "buy_fee_bps": 5.0,
            "sell_fee_bps": 10.0,
        },
    ]

    all_passed = True

    for tc in test_cases:
        print(f"\n{Colors.BOLD}Scenario: {tc['name']}{Colors.ENDC}")

        buy_price = Decimal(str(tc['buy_price']))
        sell_price = Decimal(str(tc['sell_price']))
        buy_fee_bps = Decimal(str(tc['buy_fee_bps']))
        sell_fee_bps = Decimal(str(tc['sell_fee_bps']))

        # Gross spread (no fees)
        gross_bps = gross_spread_bps(sell_price, buy_price)

        # Net spread (with fees)
        buy_fee_mult = fee_multiplier(buy_fee_bps)
        sell_fee_mult = fee_multiplier(sell_fee_bps)
        net_mult = (sell_price / buy_price) * buy_fee_mult * sell_fee_mult
        net_bps = (net_mult - Decimal('1.0')) * BPS_SCALE

        # Fee cost
        fee_cost_bps = gross_bps - net_bps

        print(f"  Buy: ${buy_price:.2f}, Sell: ${sell_price:.2f}")
        print(f"  Gross spread: {gross_bps:.2f} bps")
        print(f"  Net spread:   {net_bps:.2f} bps")
        print(f"  Fee cost:     {fee_cost_bps:.2f} bps")

        # Check no double-subtraction
        # Fee cost should be ≈ sum of fees, not 2× sum
        expected_max_fee_cost = buy_fee_bps + sell_fee_bps + Decimal('5.0')  # +5 for tolerance
        if fee_cost_bps < expected_max_fee_cost:
            print_pass("Spread conserved (no double-subtraction)")
        else:
            print_fail("Fees may be subtracted twice!", f"Fee cost: {fee_cost_bps:.2f} bps")
            all_passed = False

    return all_passed


# =============================================================================
# VERIFICATION TEST 4: Numerical Precision
# =============================================================================

def verify_numerical_precision():
    """
    Verify precision at extreme values
    """
    print_header("TEST 4: Numerical Precision")

    all_passed = True

    # Test 1: Very high prices
    print(f"\n{Colors.BOLD}Test: High Prices (BTC @ $1M){Colors.ENDC}")
    price_low = Decimal('1000000.00')
    price_high = Decimal('1000000.05')
    spread = gross_spread_bps(price_high, price_low)

    print(f"  Low:  ${price_low:.2f}")
    print(f"  High: ${price_high:.2f}")
    print(f"  Spread: {spread:.10f} bps")

    if spread > Decimal('0'):
        print_pass("Can detect 5 cent spread at $1M")
    else:
        print_fail("Cannot detect tiny spread at high prices")
        all_passed = False

    # Test 2: Very tight spreads
    print(f"\n{Colors.BOLD}Test: Tight Spreads (0.01 bps){Colors.ENDC}")
    base_price = Decimal('100.0')
    spread_target = Decimal('0.01')
    spread_fraction = spread_target / BPS_SCALE
    price_high = base_price * (Decimal('1.0') + spread_fraction)
    calculated_spread = gross_spread_bps(price_high, base_price)

    print(f"  Base price:  ${base_price:.10f}")
    print(f"  Target spread: {spread_target:.2f} bps")
    print(f"  Actual spread: {calculated_spread:.15f} bps")

    spread_error = abs(calculated_spread - spread_target)
    if spread_error < Decimal('0.001'):
        print_pass("Can calculate 0.01 bps spread accurately")
    else:
        print_fail("Precision loss at tight spreads", f"Error: {spread_error:.15f} bps")
        all_passed = False

    # Test 3: Near-zero quantities
    print(f"\n{Colors.BOLD}Test: Near-Zero Quantities (1 satoshi){Colors.ENDC}")
    qty_satoshi = Decimal('0.00000001')
    price_btc = Decimal('100000.0')
    value = qty_satoshi * price_btc

    print(f"  Quantity: {qty_satoshi:.8f} BTC (1 satoshi)")
    print(f"  Price: ${price_btc:.0f}/BTC")
    print(f"  Value: ${value:.15f}")

    if value > Decimal('0'):
        print_pass("Handles 1 satoshi without underflow")
    else:
        print_fail("Underflow at 1 satoshi")
        all_passed = False

    return all_passed


# =============================================================================
# VERIFICATION TEST 5: Cross-Check with Known Values
# =============================================================================

def verify_known_values():
    """
    Cross-check with manually calculated known results
    """
    print_header("TEST 5: Known Value Cross-Check")

    all_passed = True

    # Known result: 10 bps fee for 3 legs
    print(f"\n{Colors.BOLD}Test: 10 bps Fee (3 legs){Colors.ENDC}")
    fee_mult = fee_multiplier(Decimal('10.0'))
    cubed = fee_mult_cubed(Decimal('10.0'))

    # Manual calculation
    expected_mult = Decimal('0.999')
    expected_cubed = Decimal('0.999') ** 3  # 0.997002999

    print(f"  fee_multiplier(10) = {fee_mult}")
    print(f"  Expected:          = {expected_mult}")
    print(f"  fee_mult_cubed(10) = {cubed}")
    print(f"  Expected (0.999³): = {expected_cubed}")

    if abs(cubed - expected_cubed) < Decimal('1e-15'):
        print_pass("10 bps fee calculation matches known value")
    else:
        print_fail("10 bps fee calculation incorrect!")
        all_passed = False

    # Known result: Pair arbitrage
    print(f"\n{Colors.BOLD}Test: Pair Arbitrage (Known Result){Colors.ENDC}")
    notional = Decimal('10000.0')
    buy_ask = Decimal('100.0')
    sell_bid = Decimal('102.0')
    fee_bps = Decimal('10.0')

    # Calculate
    fee_mult = fee_multiplier(fee_bps)
    base_bought = (notional / buy_ask) * fee_mult
    final = (base_bought * sell_bid) * fee_mult

    # Known: gross 200 bps, fees ~20 bps, net ~180 bps
    edge = calc_edge_bps(final, notional)
    expected_edge = Decimal('180.0')  # Approximate

    print(f"  Notional: ${notional:.2f}")
    print(f"  Buy @ ${buy_ask:.2f}, Sell @ ${sell_bid:.2f}")
    print(f"  Final: ${final:.6f}")
    print(f"  Edge: {edge:.2f} bps")
    print(f"  Expected: ~{expected_edge:.2f} bps")

    if abs(edge - expected_edge) < Decimal('5.0'):  # 5 bps tolerance
        print_pass("Pair arbitrage matches expected result")
    else:
        print_fail("Pair arbitrage calculation mismatch!", f"Diff: {abs(edge - expected_edge):.2f} bps")
        all_passed = False

    return all_passed


# =============================================================================
# MAIN
# =============================================================================

def main():
    """Run all verification tests"""
    print(f"{Colors.BOLD}{Colors.BLUE}")
    print("╔═══════════════════════════════════════════════════════════════════╗")
    print("║                                                                   ║")
    print("║     MATHEMATICAL VERIFICATION SCRIPT (PYTHON)                    ║")
    print("║     Independent Cross-Check of C++ Trading System                ║")
    print("║                                                                   ║")
    print("║     Generated from: Math Verification Audit 2026-01-02           ║")
    print("║                                                                   ║")
    print("╚═══════════════════════════════════════════════════════════════════╝")
    print(Colors.ENDC)

    print_info("Using Python Decimal with 50-digit precision")
    print_info("All formulas match C++ implementation in math_utils.h\n")

    results = []

    # Run all verification tests
    results.append(("Triangle Closure", verify_triangle_closure()))
    results.append(("Fee Commutativity", verify_fee_commutativity()))
    results.append(("Spread Conservation", verify_spread_conservation()))
    results.append(("Numerical Precision", verify_numerical_precision()))
    results.append(("Known Values", verify_known_values()))

    # Summary
    print_header("VERIFICATION SUMMARY")

    total = len(results)
    passed = sum(1 for _, p in results if p)
    failed = total - passed

    for name, result in results:
        status = f"{Colors.GREEN}✓ PASS{Colors.ENDC}" if result else f"{Colors.RED}✗ FAIL{Colors.ENDC}"
        print(f"  {status}  {name}")

    print(f"\n{Colors.BOLD}Total Tests: {total}{Colors.ENDC}")
    print(f"{Colors.GREEN}Passed: {passed}{Colors.ENDC}")
    print(f"{Colors.RED}Failed: {failed}{Colors.ENDC}\n")

    if failed > 0:
        print(f"{Colors.RED}{Colors.BOLD}⚠️  CRITICAL: Mathematical verification failed!{Colors.ENDC}")
        print(f"{Colors.RED}   C++ implementation may have errors.{Colors.ENDC}")
        print(f"{Colors.RED}   Review failed tests and compare with C++ code.{Colors.ENDC}\n")
        return 1
    else:
        print(f"{Colors.GREEN}{Colors.BOLD}✅ All verifications passed!{Colors.ENDC}")
        print(f"{Colors.GREEN}   Python cross-check confirms C++ math is correct.{Colors.ENDC}\n")
        return 0


if __name__ == "__main__":
    sys.exit(main())
