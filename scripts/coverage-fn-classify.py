#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Classify production functions by which coverage profiles reach them (BT-6009).

Reads `cargo llvm-cov report --json` exports and prints, for every production
function under a source directory, whether each profile reached it:

  T  Rust tests (fast tier + corpus tier)
  W  CLI workloads (build-stdlib, test-stdlib, BUnit `test`, package builds)
  R  the REPL (`just test-repl-protocol` with beamtalk-compiler-port instrumented)

Functions are keyed by (file, first line of the entry region), so generic
instantiations merge (max count wins). Functions inside `#[cfg(test)]` modules
and closures (their first line is not a `fn` line) are skipped; a closure is
counted with its enclosing function.

Usage:
  coverage-fn-classify.py --src crates/beamtalk-codegen/src/core_erlang \
      --tests tests.json --all all.json --repl repl.json [--format md|tsv]

`--all` is the union of the Rust tests and the CLI workloads, so W-only is
derived as "reached in --all but not in --tests" is NOT possible; instead pass
`--workloads` (a profile with only the CLI workloads) when you have one. When
only `--tests` and `--all` are given, W is "count(all) > count(tests)", which is
exact for a function reached by a workload but is blind to one both reached.
"""
import argparse
import json
import re
import sys
from pathlib import Path

FN_RE = re.compile(r"\bfn\s+([A-Za-z_][A-Za-z0-9_]*)")


def load(path):
    """{(file, line): max count} over the functions of one llvm-cov export."""
    out = {}
    if not path:
        return out
    data = json.load(open(path))["data"][0]
    for f in data["functions"]:
        if not f["regions"]:
            continue
        key = (f["filenames"][0], f["regions"][0][0])
        out[key] = max(out.get(key, 0), f["count"])
    return out


def test_ranges(lines, path):
    """Line ranges (1-based, inclusive) of `#[cfg(test)]` modules in a file."""
    ranges = []
    i = 0
    while i < len(lines):
        if lines[i].strip().startswith("#[cfg(test)]"):
            j = i + 1
            while j < len(lines) and lines[j].strip().startswith("#["):
                j += 1
            if j < len(lines):
                m = re.match(r"\s*(?:pub(?:\([^)]*\))?\s+)?mod\s+\w+\s*(\{|;)", lines[j])
                if m and m.group(1) == "{":
                    depth, k = 0, j
                    while k < len(lines):
                        depth += lines[k].count("{") - lines[k].count("}")
                        if depth <= 0 and "{" in "".join(lines[j : k + 1]):
                            break
                        k += 1
                    ranges.append((i + 1, k + 1))
                    i = k
                elif m:
                    pass  # `mod tests;` — the file itself is skipped by name
                else:
                    # a #[cfg(test)] item (fn / impl / use): skip just that item
                    depth, k = 0, j
                    while k < len(lines):
                        depth += lines[k].count("{") - lines[k].count("}")
                        if depth <= 0 and (";" in lines[k] or "}" in lines[k]):
                            break
                        k += 1
                    ranges.append((i + 1, k + 1))
                    i = k
        i += 1
    return ranges


def is_test_file(p):
    return p.name in ("tests.rs",) or "tests" in p.parts or p.name.endswith("_tests.rs")


def enumerate_functions(src):
    """Yield (file, line, name, end_line) for each production fn under `src`."""
    for p in sorted(Path(src).rglob("*.rs")):
        if is_test_file(p):
            continue
        lines = p.read_text().splitlines()
        trs = test_ranges(lines, p)
        for n, text in enumerate(lines, 1):
            m = FN_RE.search(text)
            if not m or text.lstrip().startswith("//"):
                continue
            if any(a <= n <= b for a, b in trs):
                continue
            yield str(p.resolve()), n, m.group(1), lines


def span(lines, start):
    """Line count of the fn starting at `start` (1-based), by brace matching."""
    depth, seen = 0, False
    for k in range(start - 1, len(lines)):
        depth += lines[k].count("{") - lines[k].count("}")
        if "{" in lines[k]:
            seen = True
        if seen and depth <= 0:
            return k - start + 2
        if not seen and lines[k].rstrip().endswith(";"):
            return 1
    return 1


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--src", required=True)
    ap.add_argument("--tests")
    ap.add_argument("--workloads")
    ap.add_argument("--all")
    ap.add_argument("--repl", required=True)
    ap.add_argument("--format", choices=("md", "tsv"), default="tsv")
    a = ap.parse_args()

    t, w, al, r = load(a.tests), load(a.workloads), load(a.all), load(a.repl)
    rows = []
    for f, line, name, lines in enumerate_functions(a.src):
        key = (f, line)
        # llvm-cov puts the entry region on the line of the `fn` keyword or the
        # line carrying the opening brace; accept either (within the signature).
        def get(d):
            for off in range(0, 12):
                if (f, line + off) in d:
                    return d[(f, line + off)]
            return None

        rt, rw, ra, rr = get(t), get(w), get(al), get(r)
        if rt is None and rw is None and ra is None and rr is None:
            continue  # not compiled in any profile (cfg'd out, or a trait decl)
        T = (rt or 0) > 0
        if a.workloads:
            W = (rw or 0) > 0
        else:
            W = (ra or 0) > (rt or 0)
        R = (rr or 0) > 0
        rows.append((str(Path(f).relative_to(Path.cwd())), line, name, span(lines, line), T, W, R))

    def cls(T, W, R):
        if not (T or W or R):
            return "dead"
        if R and not (T or W):
            return "REPL only"
        if R and not W:
            return "tests + REPL"
        if T and not W:
            return "tests only"
        return "workload"

    if a.format == "tsv":
        for f, line, name, n, T, W, R in rows:
            print("\t".join([f, str(line), name, str(n), "T" if T else "-", "W" if W else "-", "R" if R else "-", cls(T, W, R)]))
    else:
        print("| Function | File:line | Lines | T | W | R | Class |")
        print("|---|---|--:|:-:|:-:|:-:|---|")
        for f, line, name, n, T, W, R in rows:
            print(f"| `{name}` | `{f.split('core_erlang/')[-1]}:{line}` | {n} | {'x' if T else ''} | {'x' if W else ''} | {'x' if R else ''} | {cls(T, W, R)} |")


if __name__ == "__main__":
    sys.exit(main())
