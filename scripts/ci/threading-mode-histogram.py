#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""BT-5947 (ADR 0156 C3): ThreadingMode histogram for `just verify-threaded-ir`.

Aggregates the `THREADMODE` lines the compiler appends to the file named by
`BEAMTALK_THREADING_MODE_CENSUS` (crates/beamtalk-codegen/.../threaded_ir/census.rs).
Each `file:line@offset scope kind mode` node counts once however often the verifier saw it.

Usage: threading-mode-histogram.py <census file> [--json <out>]
"""
import collections
import json
import re
import sys
from pathlib import Path

LINE = re.compile(r"THREADMODE (\S+) scope=(\w+) kind=(\w+) mode=(\S+)$")


def main(argv):
    path = Path(argv[0])
    nodes = set()
    for raw in path.read_text().splitlines() if path.exists() else []:
        m = LINE.match(raw)
        if m:
            nodes.add(m.groups())
    if not nodes:
        sys.exit(f"error: no THREADMODE lines in {path}: the census did not run")
    by_mode = collections.Counter()
    by_ctx_mode = collections.Counter()
    reasons = collections.Counter()
    for (_loc, scope, kind, mode) in nodes:
        base = mode.split(":")[0]
        ctx = "Actor" if scope == "Instance" else "NonActor"
        by_mode[base] += 1
        by_ctx_mode[(ctx, base)] += 1
        if base == "StateAcc":
            reasons[(ctx, mode.split(":", 1)[1])] += 1
    modes = ["DirectParams", "TupleAcc", "Hybrid", "StateAcc"]
    print(f"ThreadingMode histogram: {len(nodes)} distinct Threaded/ConditionalLoop nodes")
    print(f"  {'':<10}" + "".join(f"{m:>14}" for m in modes) + f"{'total':>9}")
    for ctx in ("Actor", "NonActor"):
        row = [by_ctx_mode[(ctx, m)] for m in modes]
        print(f"  {ctx:<10}" + "".join(f"{n:>14}" for n in row) + f"{sum(row):>9}")
    print(f"  {'all':<10}" + "".join(f"{by_mode[m]:>14}" for m in modes) + f"{len(nodes):>9}")
    print("  StateAcc fallback reasons:")
    for (ctx, reason), n in sorted(reasons.items(), key=lambda x: (-x[1], x[0])):
        print(f"    {n:>5}  {ctx:<9}{reason}")
    if "--json" in argv:
        out = Path(argv[argv.index("--json") + 1])
        out.write_text(json.dumps({
            "nodes": len(nodes),
            "by_mode": dict(by_mode),
            "by_ctx_mode": {f"{c}/{m}": n for (c, m), n in by_ctx_mode.items()},
            "stateacc_reasons": {f"{c}/{r}": n for (c, r), n in reasons.items()},
        }, indent=2, sort_keys=True) + "\n")


if __name__ == "__main__":
    main(sys.argv[1:])
