#!/usr/bin/env python3
import argparse
import datetime
import os
import re
import shutil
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


def is_assignment(line: str) -> bool:
    work = line.strip()
    if not work or work.startswith("#"):
        return False
    if work.startswith("export "):
        work = work[7:].strip()
    work = strip_inline_comment(work).strip()
    if "=" not in work:
        return False
    key, _val = work.split("=", 1)
    key = key.strip()
    if not key:
        return False
    return ENV_KEY_RE.match(key) is not None


def detect_multiline_start(line: str) -> bool:
    work = line.strip()
    if not work or work.startswith("#"):
        return False
    if work.startswith("export "):
        work = work[7:].strip()
    work = strip_inline_comment(work).strip()
    if "=" not in work:
        return False
    _key, val = work.split("=", 1)
    val = val.strip()
    return val.startswith('"') and unclosed_double_quote(val)


def normalize_env(path: str) -> int:
    if not os.path.exists(path):
        print(f"ERROR: {path} not found", file=sys.stderr)
        return 1

    with open(path, "r", encoding="utf-8") as f:
        lines = f.readlines()

    out = []
    in_multiline = False
    invalid_count = 0

    for line in lines:
        if in_multiline:
            out.append(line)
            if line.strip().endswith('"'):
                in_multiline = False
            continue

        if detect_multiline_start(line):
            in_multiline = True
            out.append(line)
            continue

        if line.strip() == "" or line.lstrip().startswith("#"):
            out.append(line)
            continue

        if is_assignment(line):
            out.append(line)
            continue

        invalid_count += 1
        out.append("# INVALID_LINE: " + line)

    if out == lines:
        print("No changes needed.")
        return 0

    ts = datetime.datetime.utcnow().strftime("%Y%m%d%H%M%S")
    backup = f"{path}.bak.{ts}"
    shutil.copy2(path, backup)
    with open(path, "w", encoding="utf-8", newline="") as f:
        f.writelines(out)

    print(f"Commented invalid lines: {invalid_count}")
    print(f"Backup written: {backup}")
    return 0


def main() -> int:
    ap = argparse.ArgumentParser(description="Normalize .env by commenting invalid lines.")
    ap.add_argument("--env", default=".env", help="Path to .env file (default: .env)")
    args = ap.parse_args()
    return normalize_env(args.env)


if __name__ == "__main__":
    raise SystemExit(main())
