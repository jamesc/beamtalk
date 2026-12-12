#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""BT-5947 (ADR 0156 C3): ThreadingMode histogram for `just verify-threaded-ir`.

Aggregates the `THREADMODE` lines the compiler appends to the file named by
`BEAMTALK_THREADING_MODE_CENSUS` (crates/beamtalk-codegen/.../threaded_ir/census.rs).
Each `file:line@offset scope meth kind mode` node counts once however often the verifier saw it.
`meth` (BT-6010) is the method kind from the generator context: actor method, actor closure,
class method, value type, REPL or other. `scope` is the verifier's `ScopeKind`, which lumps actor
methods' closures and class methods together, so it is not used for the rows.

Usage: threading-mode-histogram.py <census file> [--json <out>]
"""
import collections
import json
import re
import sys
from pathlib import Path

LINE = re.compile(r"THREADMODE (\S+) scope=(\w+) meth=(\w+) kind=(\w+) mode=(\S+)$")

# census `meth=` token -> row label, in print order.
KINDS = [
    ("ActorMethod", "actor method"),
    ("ActorClosure", "actor closure"),
    ("ClassMethod", "class method"),
    ("ValueType", "value type"),
    ("Repl", "REPL"),
    ("Other", "other"),
]
MODES = ["DirectParams", "TupleAcc", "StateAcc"]


def read_nodes(path):
    nodes = set()
    for raw in path.read_text().splitlines() if path.exists() else []:
        m = LINE.match(raw)
        if m:
            nodes.add(m.groups())
    return nodes


def render(nodes):
    """The histogram text for a set of distinct `(loc, scope, meth, kind, mode)` nodes."""
    by_mode = collections.Counter()
    by_kind_mode = collections.Counter()
    reasons = collections.Counter()
    for (_loc, _scope, meth, _kind, mode) in nodes:
        base = mode.split(":")[0]
        by_mode[base] += 1
        by_kind_mode[(meth, base)] += 1
        if base == "StateAcc":
            reasons[(meth, mode.split(":", 1)[1])] += 1
    label = dict(KINDS)
    width = max(len(v) for v in label.values()) + 2
    out = [f"ThreadingMode histogram: {len(nodes)} distinct Threaded/ConditionalLoop nodes"]
    out.append(f"  {'':<{width}}" + "".join(f"{m:>14}" for m in MODES) + f"{'total':>9}")
    for meth, name in KINDS:
        row = [by_kind_mode[(meth, m)] for m in MODES]
        if sum(row) == 0 and meth in ("Repl", "Other"):
            continue
        out.append(f"  {name:<{width}}" + "".join(f"{n:>14}" for n in row) + f"{sum(row):>9}")
    out.append(f"  {'all':<{width}}" + "".join(f"{by_mode[m]:>14}" for m in MODES) + f"{len(nodes):>9}")
    out.append("  StateAcc fallback reasons:")
    for (meth, reason), n in sorted(reasons.items(), key=lambda x: (-x[1], x[0])):
        out.append(f"    {n:>5}  {label.get(meth, meth):<{width}}{reason}")
    return "\n".join(out), by_mode, by_kind_mode, reasons


def main(argv):
    path = Path(argv[0])
    nodes = read_nodes(path)
    if not nodes:
        sys.exit(f"error: no THREADMODE lines in {path}: the census did not run")
    text, by_mode, by_kind_mode, reasons = render(nodes)
    print(text)
    if "--json" in argv:
        out = Path(argv[argv.index("--json") + 1])
        out.write_text(json.dumps({
            "nodes": len(nodes),
            "by_mode": dict(by_mode),
            "by_kind_mode": {f"{k}/{m}": n for (k, m), n in by_kind_mode.items()},
            "stateacc_reasons": {f"{k}/{r}": n for (k, r), n in reasons.items()},
        }, indent=2, sort_keys=True) + "\n")


if __name__ == "__main__":
    main(sys.argv[1:])
