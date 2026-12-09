#!/usr/bin/env python3
# BT-5918: aggregate the `LOOPMODE` lines written by the local ThreadingMode
# probe (loop_mode_probe.patch) into a per-corpus histogram.
#
# Usage: loop_mode_histogram.py <probe dir> [<repo root for file filtering>]
# Probe files are named <corpus>.<phase>.txt (phase: src | test | bootstrap | bunit).
# A loop is counted once per (file, line, ctx, mode, mut, ro, locals).
# If <repo root> is given as <corpus>=<dir> pairs, lines whose file does not exist under that
# directory (dependency files compiled into the same build) are dropped.
import collections
import re
import sys
from pathlib import Path

LINE = re.compile(
    r"LOOPMODE (\S+):(\d+) ctx=(\w+) mode=(.+?) mut=(\d+) ro=(\d+) locals=(\d+)$"
)


def kind(mode):
    m = re.match(r"(\w+)", mode)
    return m.group(1)


def main(argv):
    pdir = Path(argv[0])
    roots = dict(a.split("=", 1) for a in argv[1:])
    per = collections.defaultdict(set)
    for f in sorted(pdir.glob("*.txt")):
        corpus, phase, _ = f.name.split(".")
        for raw in f.read_text().splitlines():
            m = LINE.match(raw)
            if not m:
                continue
            file, line, ctx, mode, mut, ro, loc = m.groups()
            if corpus in roots and not (Path(roots[corpus]) / file).exists():
                continue
            per[corpus].add((phase, file, int(line), ctx, mode, int(mut), int(ro), int(loc)))
    reasons_all = collections.Counter()
    print(f"{'corpus':<12}{'loops':>6}{'Actor':>7}{'Value':>7}  Actor: Direct Tuple Hybrid StateAcc | Value: Direct Tuple Hybrid StateAcc")
    for corpus in sorted(per):
        rows = {r[1:] for r in per[corpus]}  # dedupe across phases
        by = collections.Counter()
        for (_f, _l, ctx, mode, *_rest) in rows:
            by[(ctx, kind(mode))] += 1
        a = sum(v for (c, _), v in by.items() if c == "Actor")
        v_ = sum(v for (c, _), v in by.items() if c != "Actor")
        cols = ["DirectParams", "TupleAcc", "Hybrid", "StateAcc"]
        print(
            f"{corpus:<12}{len(rows):>6}{a:>7}{v_:>7}  "
            + " ".join(f"{by[('Actor', k)]:>6}" for k in cols)
            + " |       "
            + " ".join(f"{by[('ValueType', k)] + by[('Class', k)]:>6}" for k in cols)
        )
        reasons = collections.Counter()
        for (_f, _l, ctx, mode, *_rest) in rows:
            if kind(mode) == "StateAcc":
                reasons[(ctx, mode)] += 1
                reasons_all[(ctx, mode)] += 1
        for (ctx, mode), n in sorted(reasons.items(), key=lambda x: -x[1]):
            print(f"    {n:>4}  {ctx:<10}{mode}")
        for (f, l, ctx, mode, mut, ro, loc) in sorted(rows):
            if kind(mode) == "Hybrid":
                print(f"    HYBRID {f}:{l} ctx={ctx} mutated_fields={mut} readonly_fields={ro} locals={loc}")
    print("\nALL corpora, StateAcc fallback reasons:")
    for (ctx, mode), n in sorted(reasons_all.items(), key=lambda x: -x[1]):
        print(f"  {n:>5}  {ctx:<10}{mode}")


if __name__ == "__main__":
    main(sys.argv[1:])
