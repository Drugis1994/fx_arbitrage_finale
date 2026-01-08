#!/usr/bin/env python3
"""Generate per-venue instrument lists capped to websocket limits.

Heuristic: maximize triangular routes around a start currency by prioritizing
alts that connect to USDT and multiple core currencies (BTC/ETH/etc).
"""
from __future__ import annotations

import json
import urllib.request
from collections import defaultdict
from dataclasses import dataclass
from itertools import combinations
from pathlib import Path
from typing import Dict, Iterable, List, Optional, Sequence, Set, Tuple

USER_AGENT = "Mozilla/5.0"
START_CCY = "USDT"

# Canonical currency aliases (from core/venue_symbol_normalizer.cpp)
ALIASES = {
    "XBT": "BTC",
    "XXBT": "BTC",
    "XETH": "ETH",
    "XLTC": "LTC",
    "XXRP": "XRP",
    "XXLM": "XLM",
    "XDOGE": "DOGE",
    "XXMR": "XMR",
    "ZUSD": "USD",
    "ZEUR": "EUR",
    "ZGBP": "GBP",
    "ZJPY": "JPY",
    "ZCAD": "CAD",
    "ZAUD": "AUD",
    "ETH2": "ETH",
    "WETH": "ETH",
    "WBTC": "BTC",
}

@dataclass
class VenuePlan:
    name: str
    venue_id: int
    max_pairs: int
    fixed_cores: List[str]
    extra_core_count: int
    max_core_links: int
    start_ccy: str = "USDT"  # Per-venue start currency for triangles

PLANS: Dict[str, VenuePlan] = {
    "binance": VenuePlan(
        name="binance",
        venue_id=1,
        max_pairs=260,  # Target 200-400 triangles per venue
        fixed_cores=["BTC", "ETH", "BNB", "USDC"],
        extra_core_count=2,
        max_core_links=3,
    ),
    "okx": VenuePlan(
        name="okx",
        venue_id=3,
        max_pairs=300,  # Target 200-400 triangles per venue
        fixed_cores=["BTC", "ETH", "USDC"],
        extra_core_count=3,
        max_core_links=3,
    ),
    "kraken": VenuePlan(
        name="kraken",
        venue_id=4,
        max_pairs=260,  # Target 200-400 triangles per venue
        fixed_cores=["BTC", "ETH", "EUR", "USDC", "USDT"],
        extra_core_count=2,
        max_core_links=3,
        start_ccy="USD",  # USD has 1618 triangles vs USDT's 398
    ),
    "coinbase": VenuePlan(
        name="coinbase",
        venue_id=6,
        max_pairs=400,  # CDP has no explicit limit; increased for more triangles
        fixed_cores=["BTC", "ETH", "USD", "EUR"],
        extra_core_count=2,
        max_core_links=3,
        start_ccy="USDC",  # USDC has 242 triangles vs USD's 124
    ),
}


def fetch_json(url: str):
    req = urllib.request.Request(url, headers={"User-Agent": USER_AGENT})
    with urllib.request.urlopen(req, timeout=30) as resp:
        return json.loads(resp.read().decode("utf-8", errors="ignore"))


def canon_ccy(ccy: str) -> str:
    c = ccy.strip().upper()
    return ALIASES.get(c, c)


def canon_pair(base: str, quote: str) -> str:
    return f"{canon_ccy(base)}/{canon_ccy(quote)}"


def parse_binance_pairs() -> Set[str]:
    data = fetch_json("https://api.binance.com/api/v3/exchangeInfo")
    out: Set[str] = set()
    for s in data.get("symbols", []):
        if s.get("status") != "TRADING":
            continue
        if not s.get("isSpotTradingAllowed", True):
            continue
        base = s.get("baseAsset")
        quote = s.get("quoteAsset")
        if not base or not quote:
            continue
        out.add(canon_pair(base, quote))
    return out


def parse_okx_pairs() -> Set[str]:
    data = fetch_json("https://www.okx.com/api/v5/public/instruments?instType=SPOT")
    out: Set[str] = set()
    for item in data.get("data", []):
        if item.get("state") and item.get("state") != "live":
            continue
        inst_id = item.get("instId", "")
        if "-" not in inst_id:
            continue
        base, quote = inst_id.split("-", 1)
        out.add(canon_pair(base, quote))
    return out


def parse_kraken_pairs() -> Set[str]:
    data = fetch_json("https://api.kraken.com/0/public/AssetPairs")
    out: Set[str] = set()
    for item in data.get("result", {}).values():
        wsname = item.get("wsname")
        if not wsname or "/" not in wsname:
            continue
        base, quote = wsname.split("/", 1)
        out.add(canon_pair(base, quote))
    return out


def parse_coinbase_pairs() -> Set[str]:
    data = fetch_json("https://api.coinbase.com/api/v3/brokerage/market/products")
    out: Set[str] = set()
    for p in data.get("products", []):
        if p.get("product_type") != "SPOT":
            continue
        if p.get("status") != "online":
            continue
        if p.get("trading_disabled") or p.get("is_disabled") or p.get("view_only"):
            continue
        base = p.get("base_currency_id")
        quote = p.get("quote_currency_id")
        if not base or not quote:
            continue
        out.add(canon_pair(base, quote))
    return out


def all_currencies(pairs: Iterable[str]) -> Set[str]:
    out: Set[str] = set()
    for p in pairs:
        base, quote = p.split("/")
        out.add(base)
        out.add(quote)
    return out


def find_pair(a: str, b: str, pairs: Set[str]) -> Optional[str]:
    pa = f"{a}/{b}"
    pb = f"{b}/{a}"
    if pa in pairs:
        return pa
    if pb in pairs:
        return pb
    return None


def build_cores(pairs: Set[str], plan: VenuePlan) -> Tuple[List[str], List[str]]:
    start_ccy = plan.start_ccy
    # Degree per currency
    degree: Dict[str, int] = defaultdict(int)
    for p in pairs:
        a, b = p.split("/")
        degree[a] += 1
        degree[b] += 1

    # Only cores that connect to start currency are useful for triangles
    eligible = [
        c for c in degree.keys() if c != start_ccy and find_pair(c, start_ccy, pairs)
    ]
    ranked = sorted(eligible, key=lambda c: degree[c], reverse=True)

    cores = [start_ccy]
    for c in plan.fixed_cores:
        if c != start_ccy and c in degree and c not in cores and find_pair(c, start_ccy, pairs):
            cores.append(c)

    for c in ranked:
        if c in cores:
            continue
        cores.append(c)
        if len(cores) >= 1 + len(plan.fixed_cores) + plan.extra_core_count:
            break

    # Priority: fixed cores first, then by degree
    core_priority = [c for c in plan.fixed_cores if c in cores and c != start_ccy]
    for c in ranked:
        if c in cores and c not in core_priority and c != start_ccy:
            core_priority.append(c)

    return cores, core_priority


def build_list(pairs: Set[str], plan: VenuePlan) -> List[str]:
    start_ccy = plan.start_ccy
    cores, core_priority = build_cores(pairs, plan)
    core_set = set(cores)

    selected: List[str] = []
    selected_set: Set[str] = set()

    def add_pair(p: Optional[str]):
        if not p:
            return
        if p not in selected_set:
            selected_set.add(p)
            selected.append(p)

    # Add core-core pairs first
    for a, b in combinations(cores, 2):
        add_pair(find_pair(a, b, pairs))

    # Build candidate alts
    currencies = sorted(all_currencies(pairs))
    candidates: List[Tuple[int, str, List[str]]] = []
    for alt in currencies:
        if alt in core_set:
            continue
        if not find_pair(alt, start_ccy, pairs):
            continue
        other_cores = [c for c in cores if c != start_ccy and find_pair(alt, c, pairs)]
        if not other_cores:
            continue
        candidates.append((-len(other_cores), alt, other_cores))

    candidates.sort()

    # Add alts by connectivity
    for _, alt, other_cores in candidates:
        if len(selected) >= plan.max_pairs:
            break
        add_pair(find_pair(alt, start_ccy, pairs))
        ordered = [c for c in core_priority if c in other_cores]
        for c in ordered[: plan.max_core_links]:
            if len(selected) >= plan.max_pairs:
                break
            add_pair(find_pair(alt, c, pairs))

    return selected[: plan.max_pairs]


def count_triangles(pairs: Sequence[str], start: str) -> int:
    # Replicate build_tri_routes logic (undirected edges)
    ccys = sorted(all_currencies(pairs))
    if start not in ccys:
        return 0
    idx = {c: i for i, c in enumerate(ccys)}
    n = len(ccys)
    has_edge = [[0] * n for _ in range(n)]
    for p in pairs:
        a, b = p.split("/")
        i = idx[a]
        j = idx[b]
        has_edge[i][j] = 1
        has_edge[j][i] = 1

    start_i = idx[start]
    count = 0
    for mid in range(n):
        if mid == start_i:
            continue
        if not has_edge[start_i][mid]:
            continue
        for end in range(n):
            if end == start_i or end == mid:
                continue
            if has_edge[mid][end] and has_edge[end][start_i]:
                count += 1
    return count


def write_list(path: Path, pairs: List[str], plan: Optional[VenuePlan] = None) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", encoding="utf-8") as f:
        if plan:
            f.write(f"#!venue_id: {plan.venue_id}\n")
            f.write(f"#!start_ccy: {plan.start_ccy}\n")
            f.write(f"#!name: {plan.name}\n\n")
        for p in pairs:
            f.write(p + "\n")


def main() -> int:
    print("Fetching venue products...")
    venue_pairs = {
        "binance": parse_binance_pairs(),
        "okx": parse_okx_pairs(),
        "kraken": parse_kraken_pairs(),
        "coinbase": parse_coinbase_pairs(),
    }

    out_dir = Path("production/config/instrument_lists")

    all_selected: Dict[str, List[str]] = {}
    for venue, pairs in venue_pairs.items():
        plan = PLANS[venue]
        selected = build_list(pairs, plan)
        all_selected[venue] = selected
        write_list(out_dir / f"{venue}.txt", selected, plan=plan)
        tri = count_triangles(selected, plan.start_ccy)
        print(
            f"{venue}: selected={len(selected)} triangles={tri} (max={plan.max_pairs})"
        )

    # Write union list for convenience
    union = sorted({p for lst in all_selected.values() for p in lst})
    write_list(out_dir / "_union.txt", union)
    print(f"union: {len(union)} pairs -> {out_dir / '_union.txt'}")

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
