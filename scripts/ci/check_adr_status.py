#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Fail when an ADR's `## Status` word differs from its row in docs/ADR/README.md (BT-6180).

The status word is the first word of the status text (`Implemented`, `Accepted`,
`Superseded`, ...), ignoring markdown bold and any parenthetical or trailing detail.
Intended exceptions go in ALLOWLIST as `<adr number>: <reason>` lines; a stale entry fails.
"""
import glob
import os
import re
import subprocess
import sys

INDEX = "docs/ADR/README.md"
ALLOWLIST = "scripts/ci/adr-status-allowlist.txt"
ROW = re.compile(r"^\|\s*\[(\d{4})\]\(([^)]+)\)\s*\|.*\|\s*([^|]*?)\s*\|\s*\d{4}-\d\d-\d\d\s*\|\s*$")


def status_word(text):
    """First word of the first non-empty line under `## Status`, or None."""
    m = re.search(r"^## Status[ \t]*\n(.*?)(?=^## |\Z)", text, re.M | re.S)
    if not m:
        return None
    for line in m.group(1).splitlines():
        line = line.strip().lstrip("*_ ").strip()
        if line:
            w = re.match(r"[A-Za-z]+", line)
            return w.group(0) if w else None
    return None


def index_rows(text):
    """{number: (file, status word)} from the index table."""
    rows = {}
    for line in text.splitlines():
        m = ROW.match(line)
        if m:
            w = re.match(r"[A-Za-z]+", m.group(3).lstrip("*_ "))
            rows[m.group(1)] = (m.group(2), w.group(0) if w else None)
    return rows


def check(index_text, adr_texts, allow=()):
    """Return problems. `adr_texts` maps file name to text; `allow` is a set of ADR numbers."""
    problems = []
    rows = index_rows(index_text)
    for num, (fname, idx) in sorted(rows.items()):
        if num in allow:
            continue
        if fname not in adr_texts:
            problems.append(f"{INDEX}: row {num} links {fname}, which does not exist")
            continue
        adr = status_word(adr_texts[fname])
        if adr != idx:
            problems.append(f"ADR {num}: ADR status is {adr!r} but the index row says {idx!r}")
    for fname in sorted(adr_texts):
        num = fname[:4]
        if num not in rows and num.isdigit():
            problems.append(f"ADR {num}: {fname} has no row in {INDEX}")
    return problems


def load_allowlist(path):
    out = {}
    if os.path.exists(path):
        for line in open(path, encoding="utf-8"):
            line = line.strip()
            if line and not line.startswith("#"):
                num, _, why = line.partition(": ")
                out[num] = why
    return out


def stale_allowlist_problems(allow, rows, adrs):
    """Problems for allowlist entries that name no index row or whose ADR now agrees."""
    problems = []
    for num in allow:
        if num not in rows:
            problems.append(f"{ALLOWLIST}: stale entry for ADR {num}")
        elif rows[num][0] in adrs and status_word(adrs[rows[num][0]]) == rows[num][1]:
            problems.append(f"{ALLOWLIST}: stale entry for ADR {num} (status now matches)")
    return problems


def main():
    os.chdir(subprocess.check_output(["git", "rev-parse", "--show-toplevel"], text=True).strip())
    adrs = {}
    for p in sorted(glob.glob("docs/ADR/[0-9][0-9][0-9][0-9]-*.md")):
        adrs[os.path.basename(p)] = open(p, encoding="utf-8").read()
    allow = load_allowlist(ALLOWLIST)
    rows = index_rows(open(INDEX, encoding="utf-8").read())
    problems = check(open(INDEX, encoding="utf-8").read(), adr_texts=adrs, allow=set(allow))
    problems += stale_allowlist_problems(allow, rows, adrs)
    if problems:
        print("ADR status check failed:")
        for p in problems:
            print("  " + p)
        return 1
    print(f"ADR status check: {len(rows)} ADRs agree with {INDEX}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
