# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Prove a sharded nextest run covers every test exactly once (BT-5771).

Takes the `cargo nextest list --message-format json` output of the unsharded
run and of each `--partition` shard (same filterset), and fails unless the
shards' selected tests are pairwise disjoint and their union equals the
unsharded selection. Used by `just check-rust-platform-partition`.

Usage: check_nextest_partition.py FULL.json SHARD1.json [SHARD2.json ...]
"""

import json
import sys


def selected(path):
    """The (binary-id, test name) pairs a nextest JSON listing would run."""
    with open(path, encoding="utf-8") as f:
        listing = json.load(f)
    tests = set()
    for binary_id, suite in listing.get("rust-suites", {}).items():
        for name, case in suite.get("testcases", {}).items():
            if case.get("filter-match", {}).get("status") == "matches":
                tests.add((binary_id, name))
    return tests


def problems(full, shards):
    """Every way the shards fail to partition `full`; empty when they do."""
    out = []
    seen = {}
    for i, shard in enumerate(shards, 1):
        for test in shard:
            if test in seen:
                out.append(f"{test[0]} {test[1]}: in shard {seen[test]} and shard {i}")
            seen.setdefault(test, i)
    union = set(seen)
    out += [f"{b} {n}: in no shard" for b, n in sorted(full - union)]
    out += [f"{b} {n}: in a shard but not the unsharded run" for b, n in sorted(union - full)]
    return out


def main(argv):
    if len(argv) < 2:
        print(__doc__.strip().splitlines()[-1], file=sys.stderr)
        return 2
    full = selected(argv[0])
    shards = [selected(p) for p in argv[1:]]
    found = problems(full, shards)
    sizes = " + ".join(str(len(s)) for s in shards)
    if found:
        for p in found[:50]:
            print(f"::error::{p}")
        print(f"❌ {len(shards)} shards ({sizes} = {sum(map(len, shards))}) do not partition the {len(full)} tests")
        return 1
    if not full:
        print("❌ the unsharded listing selects no tests")
        return 1
    print(f"✅ {len(shards)} shards ({sizes}) partition all {len(full)} tests exactly once")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
