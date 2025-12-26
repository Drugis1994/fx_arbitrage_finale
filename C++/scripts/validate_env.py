#!/usr/bin/env python3
import argparse
import json
import os
import re
import sys

ENV_KEY_RE = re.compile(r"^[A-Za-z_][A-Za-z0-9_]*$")


def strip_inline_comment(s: str) -> str:
    in_single = False
    in_double = False
    for i, c in enumerate(s):
        if c == "'" and not in_double:
            in_single = not in_single
        elif c == '"' and not in_single:
            in_double = not in_double
        elif c == "#" and not in_single and not in_double:
            return s[:i]
    return s


def unclosed_double_quote(val: str) -> bool:
    count = 0
    esc = False
    for ch in val:
        if ch == '"' and not esc:
            count += 1
        if ch == "\\" and not esc:
            esc = True
        else:
            esc = False
    return (count % 2) == 1


def parse_env(path: str):
    keys = {}
    invalid_lines = []
    in_multiline = False
    line_no = 0

    with open(path, "r", encoding="utf-8") as f:
        for raw in f:
            line_no += 1
            line = raw.rstrip("\n")
            stripped = line.strip()

            if in_multiline:
                if stripped.endswith('"'):
                    in_multiline = False
                continue

            if not stripped or stripped.startswith("#"):
                continue

            work = stripped
            if work.startswith("export "):
                work = work[7:].strip()
            work = strip_inline_comment(work).strip()
            if "=" not in work:
                invalid_lines.append(line_no)
                continue

            key, val = work.split("=", 1)
            key = key.strip()
            if not key or ENV_KEY_RE.match(key) is None:
                invalid_lines.append(line_no)
                continue
            keys[key] = keys.get(key, 0) + 1
            val = val.strip()
            if val.startswith('"') and unclosed_double_quote(val):
                in_multiline = True

    return keys, invalid_lines


def load_venues_from_config(path: str):
    with open(path, "r", encoding="utf-8") as f:
        data = json.load(f)
    venues = []
    for v in data.get("venues", []):
        name = v.get("name", "")
        if name:
            venues.append(name.upper())
    return venues


def main() -> int:
    ap = argparse.ArgumentParser(description="Validate .env format and required keys.")
    ap.add_argument("--env", default=".env", help="Path to .env file (default: .env)")
    ap.add_argument("--config", default="", help="Optional config.json to infer venues")
    args = ap.parse_args()

    if not os.path.exists(args.env):
        print(f"ERROR: {args.env} not found", file=sys.stderr)
        return 1

    keys, invalid = parse_env(args.env)
    print(f"Env keys found: {len(keys)}")
    print(f"Invalid lines: {len(invalid)}")
    if invalid:
        print(f"Invalid line numbers: {', '.join(str(x) for x in invalid)}")

    if args.config:
        if not os.path.exists(args.config):
            print(f"ERROR: {args.config} not found", file=sys.stderr)
            return 1
        venues = load_venues_from_config(args.config)
        if not venues:
            print("No venues found in config.")
            return 0
        print("Per-venue key presence:")
        for v in venues:
            key_k = f"{v}_API_KEY"
            key_s = f"{v}_API_SECRET"
            key_p = f"{v}_API_PASSPHRASE"
            print(
                f"  {v}: API_KEY={'YES' if key_k in keys else 'NO'} "
                f"API_SECRET={'YES' if key_s in keys else 'NO'} "
                f"API_PASSPHRASE={'YES' if key_p in keys else 'NO'}"
            )

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
