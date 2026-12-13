# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci nextest-partition`: prove a sharded nextest run covers every test exactly once (BT-5771).

Takes the `cargo nextest list --message-format json` output of the unsharded
run and of each `--partition` shard (same filterset), and fails unless the
shards' selected tests are pairwise disjoint and their union equals the
unsharded selection. Used by `just check-rust-platform-partition`.

Usage: bt-ci nextest-partition FULL.json SHARD1.json [SHARD2.json ...]
"""

import argparse
import json
import sys
from typing import Any, Sequence

from . import core


def selected(path: str) -> set[tuple[str, str]]:
    """The (binary-id, test name) pairs a nextest JSON listing would run."""
    with open(path, encoding="utf-8") as f:
        listing = json.load(f)
    tests: set[tuple[str, str]] = set()
    for binary_id, suite in listing.get("rust-suites", {}).items():
        for name, case in suite.get("testcases", {}).items():
            if case.get("filter-match", {}).get("status") == "matches":
                tests.add((binary_id, name))
    return tests


def problems(full: set[tuple[str, str]], shards: Sequence[set[tuple[str, str]]]) -> list[str]:
    """Every way the shards fail to partition `full`; empty when they do."""
    out: list[str] = []
    seen: dict[tuple[str, str], int] = {}
    for i, shard in enumerate(shards, 1):
        for test in shard:
            if test in seen:
                out.append(f"{test[0]} {test[1]}: in shard {seen[test]} and shard {i}")
            seen.setdefault(test, i)
    union = set(seen)
    out += [f"{b} {n}: in no shard" for b, n in sorted(full - union)]
    out += [f"{b} {n}: in a shard but not the unsharded run" for b, n in sorted(union - full)]
    return out


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("full", help="the unsharded `cargo nextest list --message-format json` output")
    parser.add_argument("shards", nargs="+", help="the same listing for each --partition shard")


def run(args: argparse.Namespace) -> int:
    full = selected(args.full)
    shards = [selected(p) for p in args.shards]
    found = problems(full, shards)
    sizes = " + ".join(str(len(s)) for s in shards)
    if found:
        for p in found[:50]:
            print(f"::error::{p}")
        print(f"❌ {len(shards)} shards ({sizes} = {sum(map(len, shards))}) do not partition the {len(full)} tests")
        return core.EXIT_FAIL
    if not full:
        print("❌ the unsharded listing selects no tests")
        return core.EXIT_FAIL
    print(f"✅ {len(shards)} shards ({sizes}) partition all {len(full)} tests exactly once")
    return core.EXIT_OK
