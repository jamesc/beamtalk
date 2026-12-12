#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Cross-layer test overlap report (BT-6068).

Reads the JSON-lines files `run.sh` writes into the output directory and
prints a markdown report:

  footprints-*.jsonl  one row per test (EUnit unit, BUnit method) or per suite
                      (layers that only have suite-level coverdata), with the
                      slice lines and compiled-class functions it executed
  mutants-*.jsonl     one row per mutant per layer, with the tests that
                      failed (killed it) and the tests that still passed

Sections: lines by layer (method 2), selector map (method 3, measured and
static), footprint containment across layers (method 1), mutation results per
pair and per layer (method 4), and the time the candidates cost.

Usage: report.py <out-dir> [--repo <repo-root>] [--pairs N]
"""

import argparse
import glob
import json
import os
import re
import sys
from collections import defaultdict

PER_TEST_LAYERS = ("eunit", "bunit")


def class_of_module(module):
    """`bt@stdlib@list` -> `List`. Only used for display."""
    tail = module.split("@")[-1]
    return "".join(part.capitalize() for part in tail.split("_"))


def selector_item(fun):
    """`bt@stdlib@list:at:/2` -> `List>>at:`.

    The driver records method functions only (overlap_driver:is_method_fun/1),
    so every name here is a method.
    """
    module, _, rest = fun.partition(":")
    name, _, _arity = rest.rpartition("/")
    cls = class_of_module(module)
    if name.startswith("class_"):
        return f"{cls} class>>{name[len('class_'):]}"
    return f"{cls}>>{name}"


def load_rows(out_dir, pattern):
    rows = []
    for path in sorted(glob.glob(os.path.join(out_dir, pattern))):
        with open(path, encoding="utf-8") as fh:
            for line in fh:
                line = line.strip()
                if line:
                    rows.append(json.loads(line))
    return rows


class Test:
    def __init__(self, row):
        self.layer = row["layer"]
        self.name = row["test"]
        self.file = row.get("file", row["test"])
        self.ms = row.get("ms", 0.0)
        self.ok = row.get("result") == "ok"
        self.lines = frozenset(
            f"{mod}:{line}" for mod, lines in row.get("lines", {}).items() for line in lines
        )
        self.selectors = frozenset(selector_item(f) for f in row.get("funs", []))
        self.items = self.lines | self.selectors

    @property
    def key(self):
        return (self.layer, self.name)


def md_table(headers, rows):
    out = ["| " + " | ".join(headers) + " |", "|" + "|".join("---" for _ in headers) + "|"]
    out += ["| " + " | ".join(str(c) for c in row) + " |" for row in rows]
    return "\n".join(out)


def pct(n, d):
    return f"{100.0 * n / d:.0f}%" if d else "n/a"


# --------------------------------------------------------------------------
# Where the time is
# --------------------------------------------------------------------------


def time_section(tests, modules):
    """Test-body time per layer, and how concentrated it is."""
    print("## Where the test time is\n")
    print(
        "Time inside test bodies as the driver measured it (serial, one node, no compile or "
        "boot time). EUnit is by module, from the whole-module pass; BUnit is by file.\n"
    )
    groups = {
        "eunit": {m["test"]: (m["ms"], m.get("units", 0)) for m in modules},
        "bunit": {},
    }
    for t in tests:
        if t.layer == "bunit":
            ms, n = groups["bunit"].get(t.file, (0.0, 0))
            groups["bunit"][t.file] = (ms + t.ms, n + 1)
    rows = []
    for layer in PER_TEST_LAYERS:
        g = sorted(groups[layer].values(), reverse=True)
        total = sum(ms for ms, _ in g)
        if not g:
            continue
        units = sum(n for _, n in g)
        cum, n_half = 0.0, 0
        for ms, _ in g:
            cum += ms
            n_half += 1
            if cum >= total / 2:
                break
        top10 = sum(ms for ms, _ in g[:10])
        rows.append(
            [
                layer,
                len(g),
                units,
                f"{total / 1000:.0f}",
                f"{total / units:.1f}" if units else "n/a",
                n_half,
                pct(top10, total),
            ]
        )
    print(
        md_table(
            [
                "layer",
                "files",
                "test units",
                "total (s)",
                "mean per unit (ms)",
                "files holding half the time",
                "share of the 10 slowest files",
            ],
            rows,
        )
    )
    print()
    for layer in PER_TEST_LAYERS:
        g = sorted(groups[layer].items(), key=lambda kv: -kv[1][0])[:10]
        total = sum(ms for ms, _ in groups[layer].values())
        if not g:
            continue
        print(f"Ten slowest {layer} files:\n")
        print(
            md_table(
                ["file", "units", "time (s)", "share"],
                [[f"`{name}`", n, f"{ms / 1000:.1f}", pct(ms, total)] for name, (ms, n) in g],
            )
        )
        print()


# --------------------------------------------------------------------------
# Method 2: lines by layer
# --------------------------------------------------------------------------


def lines_by_layer(meta, tests, suites):
    layer_lines = defaultdict(set)
    blind = defaultdict(set)  # layer -> modules its cover hook does not instrument
    for t in tests:
        layer_lines[t.layer] |= t.lines
    for row in suites:
        layer_lines[row["layer"]] |= set()
        blind[row["layer"]] |= set(row.get("not_instrumented", []))
        for mod, lines in row.get("lines", {}).items():
            layer_lines[row["layer"]] |= {f"{mod}:{line}" for line in lines}
    layers = sorted(layer_lines)
    print("## Lines by layer (method 2)\n")
    rows = []
    combos = defaultdict(lambda: defaultdict(int))
    for mod, lines in sorted(meta.get("lines", {}).items()):
        universe = {f"{mod}:{line}" for line in lines}
        counts = defaultdict(int)
        for item in universe:
            reached = tuple(layer for layer in layers if item in layer_lines[layer])
            counts[len(reached)] += 1
            combos[mod][reached] += 1
        rows.append(
            [f"`{mod}`", len(universe)]
            + [
                "not instrumented" if mod in blind[layer] else len(universe & layer_lines[layer])
                for layer in layers
            ]
            + [counts[0], counts[1], sum(v for k, v in counts.items() if k >= 2)]
        )
    print(
        md_table(
            ["module", "executable lines"] + layers + ["no layer", "one layer only", "two or more"],
            rows,
        )
    )
    print("\nLines by the exact set of layers that reach them:\n")
    rows = []
    for mod in sorted(combos):
        for reached, n in sorted(combos[mod].items(), key=lambda kv: -kv[1]):
            rows.append([f"`{mod}`", " + ".join(reached) if reached else "(none)", n])
    print(md_table(["module", "layers", "lines"], rows))
    print()


# --------------------------------------------------------------------------
# Method 3: selector map
# --------------------------------------------------------------------------

METHOD_HEAD = re.compile(r"^  (class\s+)?(.+?)\s*(->.*)?=>")
KEYWORD = re.compile(r"(?<![:\w])([A-Za-z_]\w*:)(?!:)")


def stdlib_selectors(repo, files):
    """Selectors defined in the given stdlib/src files: {class: {selector}}."""
    found = {}
    for cls, rel in files.items():
        selectors = set()
        path = os.path.join(repo, rel)
        if not os.path.exists(path):
            continue
        with open(path, encoding="utf-8") as fh:
            for line in fh:
                m = METHOD_HEAD.match(line)
                if not m or line.lstrip().startswith("//"):
                    continue
                head = m.group(2)
                keywords = KEYWORD.findall(head)
                if keywords:
                    selectors.add("".join(keywords))
                elif re.fullmatch(r"[A-Za-z_]\w*", head.strip()):
                    selectors.add(head.strip())
        found[cls] = selectors
    return found


BUNIT_METHOD = re.compile(r"^  (test\w*)\s*=>")
BUNIT_CLASS = re.compile(r"^\s*\w[\w ]*subclass:\s*(\w+)")


def static_bunit_sends(repo, selectors):
    """{`Class>>testX`: {selector names the method's text mentions}}.

    Deliberately naive, as method 3 in the issue describes it: a selector
    counts as sent when its keyword parts appear, in order, on one line (or
    its unary name appears as a word). The receiver's class is not known.
    """
    wanted = set().union(*selectors.values()) if selectors else set()
    patterns = {}
    for sel in wanted:
        parts = sel.split(":")[:-1] if ":" in sel else None
        if parts:
            patterns[sel] = re.compile(r"\b" + r":.*?\b".join(map(re.escape, parts)) + ":")
        else:
            patterns[sel] = re.compile(r"(?<![\w:#])" + re.escape(sel) + r"(?![\w:])")
    sends = {}
    for path in sorted(glob.glob(os.path.join(repo, "stdlib/test/*.bt"))):
        cls, method = None, None
        with open(path, encoding="utf-8") as fh:
            for line in fh:
                c = BUNIT_CLASS.match(line)
                if c and not line.startswith(" "):
                    cls, method = c.group(1), None
                    continue
                m = BUNIT_METHOD.match(line)
                if m:
                    method = m.group(1)
                    sends[f"{cls}>>{method}"] = set()
                    continue
                if cls and method and not line.lstrip().startswith("//"):
                    for sel, pat in patterns.items():
                        if pat.search(line):
                            sends[f"{cls}>>{method}"].add(sel)
    return sends


def selector_map(repo, meta, tests):
    print("## Selector map (method 3)\n")
    universe = sorted({selector_item(f) for f in meta.get("funs", [])})
    by_sel = defaultdict(lambda: defaultdict(list))
    for t in tests:
        for s in t.selectors:
            by_sel[s][t.layer].append(t)
    rows = []
    for s in universe:
        e, b = by_sel[s]["eunit"], by_sel[s]["bunit"]
        rows.append([f"`{s}`", len(e), len(b), len({t.file for t in b})])
    print(
        "Measured: tests in which the compiled class function for the selector was called "
        "(`call_count` on the `bt@stdlib@*` module).\n"
    )
    print(md_table(["selector", "EUnit tests", "BUnit tests", "BUnit files"], rows))
    never = [r[0] for r in rows if r[1] == 0 and r[2] == 0]
    both = [r for r in rows if r[1] and r[2]]
    print(
        f"\n{len(universe)} selectors; {len(both)} called from both layers, "
        f"{sum(1 for r in rows if r[1] and not r[2])} from EUnit only, "
        f"{sum(1 for r in rows if r[2] and not r[1])} from BUnit only, {len(never)} from neither"
        + (f" ({', '.join(never)})" if never else "")
        + ".\n"
    )

    # Static map against the measured one, BUnit only.
    selectors = stdlib_selectors(
        repo, {"List": "stdlib/src/list.bt", "Dictionary": "stdlib/src/dictionary.bt"}
    )
    static = static_bunit_sends(repo, selectors)
    measured = defaultdict(set)
    for t in tests:
        if t.layer == "bunit":
            measured[t.name] = {s.split(">>", 1)[1] for s in t.selectors if " class>>" not in s}
    tp = fp = fn = 0
    for name in set(static) | set(measured):
        st, me = static.get(name, set()), measured.get(name, set())
        tp += len(st & me)
        fp += len(st - me)
        fn += len(me - st)
    print(
        "Static map (selector name appears in the test method's text) against the measured "
        "one, over (BUnit test, selector) pairs for selectors defined in `list.bt` / "
        "`dictionary.bt`:\n"
    )
    print(
        md_table(
            ["", "pairs"],
            [
                ["static and measured", tp],
                ["static only (name sent, List/Dictionary method not reached)", fp],
                ["measured only (reached, name not in the test text)", fn],
            ],
        )
    )
    print(
        f"\nStatic precision {pct(tp, tp + fp)}, recall {pct(tp, tp + fn)}.\n"
    )


# --------------------------------------------------------------------------
# Method 1: containment
# --------------------------------------------------------------------------


def containment(tests, view):
    """Ordered cross-layer pairs (a, b) with view(a) non-empty and inside view(b)."""
    by_layer = defaultdict(list)
    for t in tests:
        if view(t):
            by_layer[t.layer].append(t)
    pairs = []
    for la in by_layer:
        for lb in by_layer:
            if la == lb:
                continue
            for a in by_layer[la]:
                va = view(a)
                for b in by_layer[lb]:
                    if va <= view(b):
                        pairs.append((a, b))
    return pairs


def footprint_section(tests):
    print("## Footprint containment across layers (method 1)\n")
    rows = []
    for layer in PER_TEST_LAYERS:
        ts = [t for t in tests if t.layer == layer]
        touching = [t for t in ts if t.items]
        rows.append(
            [
                layer,
                len(ts),
                len(touching),
                len([t for t in touching if t.lines]),
                len({t.file for t in touching}),
                f"{sum(t.ms for t in ts) / 1000:.1f}",
                f"{sum(t.ms for t in touching) / 1000:.1f}",
            ]
        )
    print(
        md_table(
            [
                "layer",
                "tests measured",
                "touch the slice",
                "touch slice lines",
                "files",
                "time, all measured (s)",
                "time, slice tests (s)",
            ],
            rows,
        )
    )
    print()
    results = {}
    for label, view in (("lines", lambda t: t.lines), ("lines + selectors", lambda t: t.items)):
        pairs = containment(tests, view)
        results[label] = pairs
        rows = []
        for layer in PER_TEST_LAYERS:
            other = next(l for l in PER_TEST_LAYERS if l != layer)
            mine = [t for t in tests if t.layer == layer and view(t)]
            inside_one = {a.key for a, b in pairs if a.layer == layer}
            union = set().union(*[view(t) for t in tests if t.layer == other] or [set()])
            inside_union = [t for t in mine if view(t) <= union]
            identical = {a.key for a, b in pairs if a.layer == layer and view(a) == view(b)}
            rows.append(
                [
                    layer,
                    len(mine),
                    f"{len(inside_one)} ({pct(len(inside_one), len(mine))})",
                    f"{len(identical)}",
                    f"{len(inside_union)} ({pct(len(inside_union), len(mine))})",
                    f"{sum(t.ms for t in mine if t.key in inside_one) / 1000:.2f}",
                ]
            )
        print(f"Footprint = {label}. {len(pairs)} ordered cross-layer pairs (a inside b).\n")
        print(
            md_table(
                [
                    "layer of a",
                    "tests with a footprint",
                    "inside one test of the other layer",
                    "identical to one",
                    "inside the other layer as a whole",
                    "time of the contained tests (s)",
                ],
                rows,
            )
        )
        print()
    return results


# --------------------------------------------------------------------------
# Method 4: mutation
# --------------------------------------------------------------------------


class Mutants:
    def __init__(self, rows):
        self.info = {}
        self.killed = defaultdict(set)  # (layer, test) -> {mutant}
        self.reached = defaultdict(set)
        self.killed_by_layer = defaultdict(lambda: defaultdict(set))  # mutant -> layer -> tests
        self.reached_by_layer = defaultdict(lambda: defaultdict(set))
        self.invalid = set()
        for row in rows:
            mid = (row["module"], row["mutant"])
            self.info[mid] = row
            if row["status"] == "invalid":
                self.invalid.add(mid)
                continue
            layer = row["layer"]
            for name in row["killed_by"]:
                self.killed[(layer, name)].add(mid)
                self.reached[(layer, name)].add(mid)
                self.killed_by_layer[mid][layer].add(name)
                self.reached_by_layer[mid][layer].add(name)
            for name in row["survived"]:
                self.reached[(layer, name)].add(mid)
                self.reached_by_layer[mid][layer].add(name)

    def valid(self):
        return [m for m in self.info if m not in self.invalid]


def mutation_layer_section(mut):
    print("## Mutation results by layer (method 4)\n")
    by_mod = defaultdict(lambda: defaultdict(int))
    for mid in mut.valid():
        k = mut.killed_by_layer[mid]
        r = mut.reached_by_layer[mid]
        e, b = bool(k["eunit"]), bool(k["bunit"])
        if not r["eunit"] and not r["bunit"]:
            cat = "not reached"
        elif e and b:
            cat = "killed by both"
        elif e:
            cat = "EUnit only" if r["bunit"] else "EUnit only (BUnit does not reach)"
        elif b:
            cat = "BUnit only" if r["eunit"] else "BUnit only (EUnit does not reach)"
        else:
            cat = "survived"
        by_mod[mid[0]][cat] += 1
    cats = [
        "killed by both",
        "EUnit only",
        "EUnit only (BUnit does not reach)",
        "BUnit only",
        "BUnit only (EUnit does not reach)",
        "survived",
        "not reached",
    ]
    rows = [
        [f"`{mod}`", sum(c.values())] + [c[cat] for cat in cats] for mod, c in sorted(by_mod.items())
    ]
    print(md_table(["module", "mutants"] + cats, rows))
    print(f"\n{len(mut.invalid)} mutants did not compile and are left out.\n")

    print("Mutants that both layers reach and only one kills, or neither kills:\n")
    rows = []
    for mid in sorted(mut.valid(), key=lambda m: (m[0], mut.info[m].get("line", 0), str(m[1]))):
        k, r = mut.killed_by_layer[mid], mut.reached_by_layer[mid]
        if not (r["eunit"] and r["bunit"]) or (k["eunit"] and k["bunit"]):
            continue
        who = "EUnit" if k["eunit"] else "BUnit" if k["bunit"] else "neither"
        info = mut.info[mid]
        rows.append(
            [
                f"`{mid[0]}:{info.get('function', '')}`",
                info.get("line", 0),
                f"`{info.get('op', '')}`",
                who,
                f"{len(r['eunit'])} / {len(r['bunit'])}",
            ]
        )
    print(
        md_table(["function", "line", "change", "killed by", "tests reaching it (EUnit / BUnit)"], rows)
    )
    print()


def verdict(a, b, mut):
    shared = mut.reached[a.key] & mut.reached[b.key]
    ka, kb = mut.killed[a.key] & shared, mut.killed[b.key] & shared
    if not shared:
        return "no shared mutants", shared, ka, kb
    if not ka:
        return "a kills none", shared, ka, kb
    if ka <= kb:
        return "confirmed", shared, ka, kb
    return "a kills more", shared, ka, kb


def mutation_pair_section(pairs, mut, limit):
    print("## Mutation check of the candidate pairs\n")
    print(
        "A pair is (a, b): a's slice lines are inside b's, and b is in the other layer. "
        "Mutants are those in functions both tests execute. `confirmed` = every such mutant "
        "a kills, b kills too, and a kills at least one. `a kills more` = a detects a fault b "
        "does not, so a is not redundant. `a kills none` = a executes the code but no mutant "
        "makes it fail.\n"
    )
    summary = defaultdict(lambda: defaultdict(int))
    detail = []
    for a, b in pairs:
        v, shared, ka, kb = verdict(a, b, mut)
        summary[a.layer][v] += 1
        detail.append((a, b, v, shared, ka, kb))
    verdicts = ["confirmed", "a kills more", "a kills none", "no shared mutants"]
    rows = [
        [layer, sum(summary[layer].values())] + [summary[layer][v] for v in verdicts]
        for layer in PER_TEST_LAYERS
    ]
    print(md_table(["layer of a", "pairs"] + verdicts, rows))

    # Per test: is there at least one b that confirms it?
    print("\nPer test a (a pair is only evidence about one b; a test is redundant on the slice "
          "when some b confirms it):\n")
    rows = []
    confirmed_tests = {}
    for layer in PER_TEST_LAYERS:
        mine = defaultdict(list)
        for a, b, v, shared, ka, kb in detail:
            if a.layer == layer:
                mine[a.key].append((v, a))
        conf = {k: v[0][1] for k, v in mine.items() if any(x[0] == "confirmed" for x in v)}
        none = [k for k, v in mine.items() if all(x[0] == "a kills none" for x in v)]
        confirmed_tests[layer] = conf
        rows.append(
            [
                layer,
                len(mine),
                len(conf),
                len(none),
                len(mine) - len(conf) - len(none),
                f"{sum(t.ms for t in conf.values()) / 1000:.2f}",
            ]
        )
    print(
        md_table(
            [
                "layer of a",
                "tests in some pair",
                "confirmed by some b",
                "kill nothing",
                "not confirmed",
                "time of confirmed tests (s)",
            ],
            rows,
        )
    )

    print(f"\nSample of pairs with shared mutants (first {limit}, tightest b per a):\n")
    best = {}
    for a, b, v, shared, ka, kb in detail:
        if not shared:
            continue
        cur = best.get(a.key)
        rank = (0 if v == "confirmed" else 1, len(b.lines))
        if cur is None or rank < cur[0]:
            best[a.key] = (rank, (a, b, v, shared, ka, kb))
    rows = []
    ordered = sorted(best.values(), key=lambda x: (x[1][0].layer, x[1][0].name))
    # Interleave layers so the sample is not all one layer.
    per_layer = defaultdict(list)
    for _, d in ordered:
        per_layer[d[0].layer].append(d)
    sample = []
    while len(sample) < limit and any(per_layer.values()):
        for layer in PER_TEST_LAYERS:
            if per_layer[layer] and len(sample) < limit:
                sample.append(per_layer[layer].pop(0))
    for a, b, v, shared, ka, kb in sample:
        rows.append(
            [
                f"{a.layer} `{a.name}`",
                f"{b.layer} `{b.name}`",
                len(a.lines),
                len(b.lines),
                len(shared),
                len(ka),
                len(kb),
                len(ka - kb),
                v,
            ]
        )
    print(
        md_table(
            [
                "a",
                "b",
                "lines a",
                "lines b",
                "shared mutants",
                "a kills",
                "b kills",
                "a only",
                "verdict",
            ],
            rows,
        )
    )
    print()
    return confirmed_tests


def greedy_cover(tests, mut):
    """Smallest set of tests (greedy) that kills every mutant any test kills."""
    print("## Smallest test set with the same mutant kills\n")
    print(
        "Greedy set cover over the kill matrix: how few tests kill every mutant that any "
        "measured test kills. The rest detect no slice fault the chosen ones miss. This is an "
        "upper bound on what the slice could lose, not a removal list: the mutants cover only "
        "the slice's Erlang modules, and a test may be there for another reason.\n"
    )
    rows = []
    for scope, layers in (("EUnit + BUnit", PER_TEST_LAYERS), ("EUnit alone", ("eunit",)), ("BUnit alone", ("bunit",))):
        pool = {t.key: t for t in tests if t.layer in layers and mut.killed.get(t.key)}
        target = set().union(*[mut.killed[k] for k in pool] or [set()])
        remaining, chosen = set(target), []
        while remaining:
            # Prefer the faster layer on ties: EUnit sorts before BUnit.
            key = max(pool, key=lambda k: (len(mut.killed[k] & remaining), k[0] == "eunit", k[1]))
            gain = mut.killed[key] & remaining
            if not gain:
                break
            chosen.append(key)
            remaining -= gain
        killers = len(pool)
        rows.append(
            [
                scope,
                len(target),
                killers,
                len(chosen),
                sum(1 for k in chosen if k[0] == "eunit"),
                sum(1 for k in chosen if k[0] == "bunit"),
                f"{sum(pool[k].ms for k in pool) / 1000:.2f}",
                f"{sum(pool[k].ms for k in chosen) / 1000:.2f}",
            ]
        )
    print(
        md_table(
            [
                "scope",
                "mutants killed",
                "tests that kill any",
                "tests needed",
                "of which EUnit",
                "of which BUnit",
                "time of killing tests (s)",
                "time of needed tests (s)",
            ],
            rows,
        )
    )
    print()


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawTextHelpFormatter)
    ap.add_argument("out_dir")
    ap.add_argument("--repo", default=os.path.join(os.path.dirname(__file__), "..", ".."))
    ap.add_argument("--pairs", type=int, default=40, help="pairs to list in the sample table")
    args = ap.parse_args()

    rows = load_rows(args.out_dir, "footprints-*.jsonl")
    if not rows:
        sys.exit(f"no footprints-*.jsonl in {args.out_dir}; run scripts/test-overlap/run.sh first")
    meta = {"lines": {}, "funs": []}
    for row in rows:
        if row.get("kind") == "meta":
            meta["lines"].update(row.get("lines", {}))
            meta["funs"] = sorted(set(meta["funs"]) | set(row.get("funs", [])))
    tests = [Test(r) for r in rows if r.get("kind") == "test"]
    suites = [r for r in rows if r.get("kind") == "suite"]
    modules = [r for r in rows if r.get("kind") == "module"]

    print("# Test overlap report for the slice\n")
    failed = [t for t in tests if not t.ok]
    print(
        f"{len(tests)} per-test footprints ({sum(1 for t in tests if t.layer == 'eunit')} EUnit, "
        f"{sum(1 for t in tests if t.layer == 'bunit')} BUnit); "
        f"{len(modules)} EUnit modules screened, "
        f"{sum(1 for m in modules if Test(m).items)} touch the slice; "
        f"{len(failed)} measured tests did not pass under the driver and are excluded.\n"
    )
    if failed:
        print("Excluded: " + ", ".join(f"`{t.name}`" for t in failed[:20]) + "\n")
    tests = [t for t in tests if t.ok]

    time_section(tests, modules)
    lines_by_layer(meta, tests, suites)
    selector_map(args.repo, meta, tests)
    results = footprint_section(tests)

    mrows = load_rows(args.out_dir, "mutants-*.jsonl")
    if mrows:
        mut = Mutants(mrows)
        mutation_layer_section(mut)
        mutation_pair_section(results["lines"], mut, args.pairs)
        greedy_cover(tests, mut)
    else:
        print("## Mutation\n\nNo mutants-*.jsonl found; run `run.sh mutate`.\n")


if __name__ == "__main__":
    main()
