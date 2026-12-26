#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Reduces a program that run.py reported: reduce.py SEED [--size K] [--bt PATH]."""
import argparse, copy, os, sys, tempfile
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from gen import Gen, INPUTS, LOCALS
from lang import TooBig, render
from run import compare, expected, typed

SIMPLE = [("lit", 0), ("lit", True), ("lit", ""), ("list", []), ("lit", None)]


def size(n): return 1 + sum(size(x) for x in n) if isinstance(n, (tuple, list)) else 1


def smaller(n):
    """Every program one step simpler than node `n` (a list of statements or a tuple)."""
    if isinstance(n, list):
        for i in range(len(n)):
            if len(n) > 1: yield n[:i] + n[i + 1:]
            for m in smaller(n[i]): yield n[:i] + [m] + n[i + 1:]
        return
    if not isinstance(n, tuple) or not n: return
    if isinstance(n[0], str) and n[0] not in ("pv", "pl"):
        if n[0] not in ("lit", "var", "blk", "cls", "self") and not n[0].startswith("p"):
            for m in SIMPLE: yield m
            for x in n[1:]:
                for y in x if isinstance(x, list) else [x]:
                    if isinstance(y, tuple) and y and isinstance(y[0], str) and y[0] not in ("blk", "cls", "self") and len(y) > 1 and not y[0].startswith("p"): yield y
                    if isinstance(y, tuple) and y and y[0] == "blk" and not y[1]:
                        for z in y[2]: yield z
        elif n[0] == "var":
            yield ("lit", 0)
    for i in range(1 if isinstance(n[0], str) else 0, len(n)):
        if isinstance(n[i], (tuple, list)) and not (n[0] == "blk" and i == 1):
            for m in smaller(n[i]):
                if m != [] or n[0] in ("list", "arr", "dict"): yield n[:i] + (m,) + n[i + 1:]


def signature(d):
    e = lambda v: "error" if isinstance(v, tuple) else "value"
    return {(w, e(v), v[2][:40] if isinstance(v, tuple) and v[0] != "!" else "") for w, v in d[4].items()}


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("seed", type=int); ap.add_argument("--size", type=int, default=3)
    ap.add_argument("--bt", default="beamtalk")
    ap.add_argument("--kinds", default="VCAFT"); ap.add_argument("--rounds", type=int, default=25); ap.add_argument("--batch", type=int, default=100)
    o = ap.parse_args()
    out = tempfile.mkdtemp(prefix=f"random-programs-reduce{o.seed}-")
    prog = Gen(o.seed, o.size, o.kinds == "F").program()
    def run(ps, kinds, prompt):
        ds, lost = compare(out, o.bt, dict(enumerate(ps)), prompt, typed(o.seed), kinds)[3:]
        if not lost: return ds
        if len(ps) == 1:  # it hangs or crashes: not the difference looked for
            print("no results of", ". ".join(render(x) for x in ps[0]), file=sys.stderr)
            return ds
        h = len(ps) // 2  # one program took the results of the others with it
        return run(ps[:h], kinds, prompt) + [(d[0] + h, *d[1:]) for d in run(ps[h:], kinds, prompt)]
    first, lost = compare(out, o.bt, {0: prog}, o.kinds != "F", typed(o.seed), o.kinds)[3:]
    if lost: sys.exit(f"{len(lost)} results are missing (a hang, a crash or a failed build): reduce this one by hand, from {out}")
    if not first: sys.exit("no difference")
    want = signature(first[0]); ks = "".join(sorted({w[0] for w, _, _ in want for w in w.split()}))
    print("reducing", want, file=sys.stderr)
    kinds, prompt = "".join(k for k in ks if k in "VCAFT"), any(k in "PS" for k in ks)
    done = set()
    for _ in range(o.rounds):
        cs, seen = [], set()
        for c in sorted(smaller(prog), key=size):
            t = repr(c)
            if t in seen or t in done or size(c) >= size(prog) and t.count("0") <= repr(prog).count("0"): continue
            seen.add(t)
            try:
                for x in c: render(x)
                for i in INPUTS: expected(c, i); expected(c, i, LOCALS)
            except (TooBig, KeyError, TypeError, ValueError, IndexError, AttributeError, RecursionError): continue
            cs.append(c)
        hit = None
        for g in range(0, len(cs), o.batch):
            part = cs[g:g + o.batch]
            ds = [d for d in run(part, kinds, prompt) if signature(d) & want]
            done |= {repr(p) for p in part}
            if ds: hit = part[min(d[0] for d in ds)]; break
        if not hit: break
        prog = hit
        print(size(prog), ". ".join(render(x) for x in prog), file=sys.stderr)
    print("\n" + ". ".join(render(x) for x in prog))
    for d in run([prog], o.kinds, o.kinds != "F")[:3]: print("  input", d[1], INPUTS[d[1]], "\n  expected", d[2], "\n  got", d[4])


if __name__ == "__main__": main()
