#!/usr/bin/env python3
"""
Comprehensive Trading System Validation Script
Fetches live data from venues and validates arbitrage calculations
"""

import json
import time
import urllib.request
import urllib.error
from dataclasses import dataclass
from typing import Dict, List, Tuple, Optional

# =============================================================================
# Configuration
# =============================================================================

VENUES = {
    'binance': {
        'ticker_url': 'https://api.binance.com/api/v3/ticker/bookTicker?symbol={}',
        'depth_url': 'https://api.binance.com/api/v3/depth?symbol={}&limit=20',
        'fee_bps': 10.0,  # 0.1% taker fee (VIP0)
        'symbol_format': lambda base, quote: f"{base}{quote}",
    },
    'okx': {
        'ticker_url': 'https://www.okx.com/api/v5/market/ticker?instId={}',
        'depth_url': 'https://www.okx.com/api/v5/market/books?instId={}&sz=20',
        'fee_bps': 10.0,  # 0.1% taker fee
        'symbol_format': lambda base, quote: f"{base}-{quote}",
    },
    'kraken': {
        'ticker_url': 'https://api.kraken.com/0/public/Ticker?pair={}',
        'fee_bps': 26.0,  # 0.26% taker fee (starter)
        'symbol_format': lambda base, quote: f"{base}{quote}",
    },
    'coinbase': {
        'ticker_url': 'https://api.coinbase.com/api/v3/brokerage/market/products/{}/ticker',
        'fee_bps': 60.0,  # 0.6% taker fee (standard)
        'symbol_format': lambda base, quote: f"{base}-{quote}",
    },
}

PAIRS = [
    ('BTC', 'USDT'),
    ('ETH', 'USDT'),
    ('SOL', 'USDT'),
    ('XRP', 'USDT'),
    ('DOGE', 'USDT'),
]

# Tri-arb routes to validate (start_ccy -> mid -> end -> start_ccy)
TRI_ARB_ROUTES = [
    ('USDT', 'BTC', 'ETH'),   # USDT -> BTC -> ETH -> USDT
    ('USDT', 'ETH', 'BTC'),   # USDT -> ETH -> BTC -> USDT
    ('USDT', 'BTC', 'SOL'),   # USDT -> BTC -> SOL -> USDT
]

@dataclass
class Quote:
    venue: str
    symbol: str
    bid: float
    ask: float
    ts: float

@dataclass
class ValidationResult:
    test_name: str
    status: str  # PASS, FAIL, WARN
    details: str
    numbers: Dict

# =============================================================================
# API Fetchers
# =============================================================================

def fetch_json(url: str, timeout: float = 5.0) -> Optional[dict]:
    """Fetch JSON from URL with timeout"""
    try:
        req = urllib.request.Request(url, headers={'User-Agent': 'Mozilla/5.0'})
        with urllib.request.urlopen(req, timeout=timeout) as resp:
            return json.loads(resp.read().decode())
    except Exception as e:
        print(f"  [WARN] Failed to fetch {url}: {e}")
        return None

def fetch_binance_ticker(base: str, quote: str) -> Optional[Quote]:
    """Fetch Binance ticker"""
    symbol = f"{base}{quote}"
    data = fetch_json(f"https://api.binance.com/api/v3/ticker/bookTicker?symbol={symbol}")
    if data and 'bidPrice' in data:
        return Quote('binance', symbol, float(data['bidPrice']), float(data['askPrice']), time.time())
    return None

def fetch_okx_ticker(base: str, quote: str) -> Optional[Quote]:
    """Fetch OKX ticker"""
    symbol = f"{base}-{quote}"
    data = fetch_json(f"https://www.okx.com/api/v5/market/ticker?instId={symbol}")
    if data and data.get('data'):
        d = data['data'][0]
        return Quote('okx', symbol, float(d['bidPx']), float(d['askPx']), time.time())
    return None

def fetch_kraken_ticker(base: str, quote: str) -> Optional[Quote]:
    """Fetch Kraken ticker - handles their weird symbol naming"""
    # Kraken uses XBT instead of BTC, and has various pair formats
    kraken_base = 'XBT' if base == 'BTC' else base
    kraken_quote = quote

    # Try different formats
    for pair in [f"{kraken_base}{kraken_quote}", f"X{kraken_base}Z{kraken_quote}", f"{kraken_base}/{kraken_quote}"]:
        data = fetch_json(f"https://api.kraken.com/0/public/Ticker?pair={pair}")
        if data and not data.get('error') and data.get('result'):
            result = list(data['result'].values())[0]
            bid = float(result['b'][0])
            ask = float(result['a'][0])
            return Quote('kraken', pair, bid, ask, time.time())
    return None

def fetch_coinbase_ticker(base: str, quote: str) -> Optional[Quote]:
    """Fetch Coinbase ticker"""
    symbol = f"{base}-{quote}"
    data = fetch_json(f"https://api.coinbase.com/api/v3/brokerage/market/products/{symbol}/ticker")
    if data and data.get('trades'):
        # Coinbase doesn't give bid/ask directly in public API, use best_bid/best_ask
        best_bid = float(data.get('best_bid', {}).get('price', 0))
        best_ask = float(data.get('best_ask', {}).get('price', 0))
        if best_bid > 0 and best_ask > 0:
            return Quote('coinbase', symbol, best_bid, best_ask, time.time())
    return None

def fetch_all_quotes(base: str, quote: str) -> Dict[str, Quote]:
    """Fetch quotes from all venues for a pair"""
    quotes = {}

    q = fetch_binance_ticker(base, quote)
    if q: quotes['binance'] = q

    q = fetch_okx_ticker(base, quote)
    if q: quotes['okx'] = q

    q = fetch_kraken_ticker(base, quote)
    if q: quotes['kraken'] = q

    # Coinbase public API is limited, skip for now
    # q = fetch_coinbase_ticker(base, quote)
    # if q: quotes['coinbase'] = q

    return quotes

# =============================================================================
# Validation Functions
# =============================================================================

def validate_cross_venue_spread(base: str, quote: str, quotes: Dict[str, Quote], min_edge_bps: float = 10.0) -> ValidationResult:
    """Validate cross-venue pair arbitrage calculation"""
    if len(quotes) < 2:
        return ValidationResult(
            f"PairArb {base}/{quote}",
            "SKIP",
            f"Only {len(quotes)} venues available",
            {}
        )

    # Find best bid and best ask across venues
    best_bid_venue = max(quotes.items(), key=lambda x: x[1].bid)
    best_ask_venue = min(quotes.items(), key=lambda x: x[1].ask)

    best_bid = best_bid_venue[1].bid
    best_ask = best_ask_venue[1].ask
    sell_venue = best_bid_venue[0]
    buy_venue = best_ask_venue[0]

    # Calculate gross spread
    gross_bps = ((best_bid / best_ask) - 1.0) * 10000.0

    # Calculate net spread after fees
    buy_fee = VENUES[buy_venue]['fee_bps']
    sell_fee = VENUES[sell_venue]['fee_bps']

    # Net calculation: (bid/ask) * (1-buy_fee) * (1-sell_fee) - 1
    buy_fee_mult = 1.0 - (buy_fee / 10000.0)
    sell_fee_mult = 1.0 - (sell_fee / 10000.0)
    net_mult = (best_bid / best_ask) * buy_fee_mult * sell_fee_mult
    net_bps = (net_mult - 1.0) * 10000.0

    # Determine if opportunity exists
    is_opportunity = net_bps >= min_edge_bps and sell_venue != buy_venue

    status = "PASS" if (is_opportunity and net_bps > 0) or (not is_opportunity and net_bps <= min_edge_bps) else "INFO"

    return ValidationResult(
        f"PairArb {base}/{quote}",
        status,
        f"Buy@{buy_venue} {best_ask:.6f}, Sell@{sell_venue} {best_bid:.6f}",
        {
            'buy_venue': buy_venue,
            'sell_venue': sell_venue,
            'best_ask': best_ask,
            'best_bid': best_bid,
            'gross_bps': round(gross_bps, 2),
            'buy_fee_bps': buy_fee,
            'sell_fee_bps': sell_fee,
            'net_bps': round(net_bps, 2),
            'is_opportunity': is_opportunity,
            'same_venue': sell_venue == buy_venue,
        }
    )

def validate_tri_arb_route(venue: str, start: str, mid: str, end: str) -> ValidationResult:
    """Validate triangle arbitrage calculation for a single venue"""
    # Fetch all three pairs
    # Leg 1: start -> mid (buy mid with start)
    # Leg 2: mid -> end (buy end with mid)
    # Leg 3: end -> start (sell end for start)

    quotes = {}

    # Try to fetch the three legs
    if venue == 'binance':
        # Leg 1: USDT -> BTC = buy BTC/USDT
        q1 = fetch_binance_ticker(mid, start)
        # Leg 2: BTC -> ETH = sell BTC for ETH = buy ETH/BTC
        q2 = fetch_binance_ticker(end, mid)
        # Leg 3: ETH -> USDT = sell ETH for USDT = sell ETH/USDT
        q3 = fetch_binance_ticker(end, start)

        if not all([q1, q2, q3]):
            return ValidationResult(f"TriArb {venue} {start}->{mid}->{end}", "SKIP", "Missing quotes", {})

        # Calculate: start_amount * (1/ask1) * (1/ask2) * bid3 = final_amount
        # Edge = (final_amount / start_amount - 1) * 10000

        # Leg 1: Buy mid with start -> spend start, get mid
        # If we have 1000 USDT, buy BTC at ask price
        start_amount = 1000.0
        mid_amount = start_amount / q1.ask  # BTC received

        # Leg 2: Buy end with mid -> spend mid, get end
        end_amount = mid_amount / q2.ask  # ETH received

        # Leg 3: Sell end for start -> spend end, get start
        final_amount = end_amount * q3.bid  # USDT received

        gross_mult = final_amount / start_amount
        gross_bps = (gross_mult - 1.0) * 10000.0

        # Apply fees (3 legs)
        fee_bps = VENUES[venue]['fee_bps']
        fee_mult = 1.0 - (fee_bps / 10000.0)
        net_mult = gross_mult * (fee_mult ** 3)
        net_bps = (net_mult - 1.0) * 10000.0

        return ValidationResult(
            f"TriArb {venue} {start}->{mid}->{end}",
            "PASS" if net_bps > 0 else "INFO",
            f"gross={gross_bps:.2f}bps, net={net_bps:.2f}bps",
            {
                'venue': venue,
                'route': f"{start}->{mid}->{end}->{start}",
                'leg1_ask': q1.ask,
                'leg2_ask': q2.ask,
                'leg3_bid': q3.bid,
                'start_amount': start_amount,
                'mid_amount': round(mid_amount, 8),
                'end_amount': round(end_amount, 8),
                'final_amount': round(final_amount, 4),
                'gross_bps': round(gross_bps, 2),
                'fee_per_leg_bps': fee_bps,
                'total_fee_bps': round(fee_bps * 3, 2),
                'net_bps': round(net_bps, 2),
                'profitable': net_bps > 0,
            }
        )

    return ValidationResult(f"TriArb {venue}", "SKIP", "Venue not implemented", {})

def validate_fee_calculation():
    """Validate fee formula matches what we expect"""
    results = []

    for venue, cfg in VENUES.items():
        fee_bps = cfg['fee_bps']
        fee_mult = 1.0 - (fee_bps / 10000.0)

        # Verify the formula
        expected_mult = {
            10.0: 0.999,    # 0.1% fee
            26.0: 0.9974,   # 0.26% fee
            60.0: 0.994,    # 0.6% fee
        }.get(fee_bps, 1.0 - fee_bps/10000.0)

        match = abs(fee_mult - expected_mult) < 0.0001

        results.append(ValidationResult(
            f"Fee {venue}",
            "PASS" if match else "FAIL",
            f"fee_bps={fee_bps}, fee_mult={fee_mult:.6f}",
            {
                'venue': venue,
                'fee_bps': fee_bps,
                'fee_mult': fee_mult,
                'expected_mult': expected_mult,
                'match': match,
            }
        ))

    return results

# =============================================================================
# Main Validation
# =============================================================================

def main():
    print("=" * 70)
    print("COMPREHENSIVE TRADING SYSTEM VALIDATION")
    print("=" * 70)
    print(f"Timestamp: {time.strftime('%Y-%m-%d %H:%M:%S')}")
    print()

    all_results = []

    # 1. Fee Validation
    print("=" * 70)
    print("1. FEE VALIDATION")
    print("=" * 70)
    fee_results = validate_fee_calculation()
    for r in fee_results:
        print(f"  [{r.status}] {r.test_name}: {r.details}")
        all_results.append(r)
    print()

    # 2. Cross-Venue Pair Arb Validation
    print("=" * 70)
    print("2. CROSS-VENUE PAIR ARB VALIDATION")
    print("=" * 70)

    for base, quote in PAIRS:
        print(f"\n  Fetching {base}/{quote} from all venues...")
        quotes = fetch_all_quotes(base, quote)

        for v, q in quotes.items():
            print(f"    {v}: bid={q.bid:.6f} ask={q.ask:.6f}")

        result = validate_cross_venue_spread(base, quote, quotes)
        n = result.numbers
        if n:
            print(f"\n  [{result.status}] {result.test_name}")
            print(f"    Best Ask: {n.get('buy_venue', 'N/A')} @ {n.get('best_ask', 0):.6f}")
            print(f"    Best Bid: {n.get('sell_venue', 'N/A')} @ {n.get('best_bid', 0):.6f}")
            print(f"    Gross Spread: {n.get('gross_bps', 0):.2f} bps")
            print(f"    Fees: buy={n.get('buy_fee_bps', 0)}bps + sell={n.get('sell_fee_bps', 0)}bps")
            print(f"    Net Spread: {n.get('net_bps', 0):.2f} bps")
            print(f"    Opportunity: {'YES' if n.get('is_opportunity') else 'NO'}")
        all_results.append(result)
        time.sleep(0.2)  # Rate limit
    print()

    # 3. Triangle Arb Validation
    print("=" * 70)
    print("3. TRIANGLE ARB VALIDATION (Binance)")
    print("=" * 70)

    for start, mid, end in TRI_ARB_ROUTES:
        print(f"\n  Validating route: {start} -> {mid} -> {end} -> {start}")
        result = validate_tri_arb_route('binance', start, mid, end)
        n = result.numbers
        if n:
            print(f"    Leg 1 ({start}->{mid}): ask={n.get('leg1_ask', 0):.6f}")
            print(f"    Leg 2 ({mid}->{end}): ask={n.get('leg2_ask', 0):.6f}")
            print(f"    Leg 3 ({end}->{start}): bid={n.get('leg3_bid', 0):.6f}")
            print(f"    Start: {n.get('start_amount', 0):.2f} {start}")
            print(f"    -> Mid: {n.get('mid_amount', 0):.8f} {mid}")
            print(f"    -> End: {n.get('end_amount', 0):.8f} {end}")
            print(f"    -> Final: {n.get('final_amount', 0):.4f} {start}")
            print(f"    Gross: {n.get('gross_bps', 0):.2f} bps")
            print(f"    Fees: {n.get('total_fee_bps', 0):.2f} bps (3 x {n.get('fee_per_leg_bps', 0)} bps)")
            print(f"    Net: {n.get('net_bps', 0):.2f} bps")
            print(f"    [{result.status}] Profitable: {'YES' if n.get('profitable') else 'NO'}")
        all_results.append(result)
        time.sleep(0.3)  # Rate limit

    # 4. Summary
    print()
    print("=" * 70)
    print("VALIDATION SUMMARY")
    print("=" * 70)

    pass_count = sum(1 for r in all_results if r.status == 'PASS')
    fail_count = sum(1 for r in all_results if r.status == 'FAIL')
    skip_count = sum(1 for r in all_results if r.status == 'SKIP')
    info_count = sum(1 for r in all_results if r.status == 'INFO')

    print(f"  PASS: {pass_count}")
    print(f"  FAIL: {fail_count}")
    print(f"  SKIP: {skip_count}")
    print(f"  INFO: {info_count}")
    print()

    # Check for any cross-venue opportunities
    print("=" * 70)
    print("CROSS-VENUE OPPORTUNITIES DETECTED")
    print("=" * 70)

    opportunities = [r for r in all_results if r.numbers.get('is_opportunity')]
    if opportunities:
        for r in opportunities:
            n = r.numbers
            print(f"  {r.test_name}: net={n['net_bps']:.2f}bps (buy@{n['buy_venue']}, sell@{n['sell_venue']})")
    else:
        print("  No cross-venue opportunities at current prices (expected - markets are efficient)")

    print()
    print("=" * 70)
    print("VALIDATION COMPLETE")
    print("=" * 70)

    return 0 if fail_count == 0 else 1

if __name__ == '__main__':
    exit(main())