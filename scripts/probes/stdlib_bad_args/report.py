# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Classify probe.py results and render the tables into the probe doc.

    python3 report.py results.json ../../../docs/development/stdlib-argument-checks-probe.md

Rewrites only the text between the GENERATED markers in the doc, so the prose
around it (recommendations) survives a re-run.
"""
import argparse
import collections
import json
import re
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent))
from coverage import CALL_SITE, CALLEE, coverage, exempt_reason  # noqa: E402
from probe import head, members  # noqa: E402
from signatures import all_methods  # noqa: E402

BEGIN, END = "<!-- BEGIN GENERATED (report.py) -->", "<!-- END GENERATED (report.py) -->"

# A reason that is a raw Erlang error term. A hand-written #beamtalk_error{} carries
# no `reason`; codegen's deliberate ordering error carries `beamtalk_ordering_type_error`
# and is NOT raw.
RAW = re.compile(
    r"^(#(function_clause|badarg|badarith|badfun|undef|if_clause|system_limit)\b"
    r"|\{#(badkey|badmap|case_clause|badmatch|try_clause|badfun|badrecord|undef|function_clause),)"
)
CLS = re.compile(r"\b[A-Z][A-Za-z]+\b")

# The reference wording (ADR 0160 decision 4), pinned: the compile-time argument message,
# `Argument N of 'sel' on Class expects Type, got Type`. A row is "correct" when it is a
# `type_error` in exactly this form; it does not depend on what the stdlib happens to say
# most often today, so a migrated row counts as correct the moment it is re-worded.
REFERENCE_SHOWN = "Argument N of '<sel>' on <Class> expects <Type>, got <Type>"
REFERENCE = re.compile(r"^Argument \d+ of '[^']+' on [A-Z]\w*(?: class)? expects [A-Z]\w*(?: \| [A-Z]\w*)*, got [A-Z]\w*")
LEGACY = "Type error in '<sel>' on <Class>"  # the old most-common wording, shown as its own count
LEGACY_TEMPLATE = "<Class> error in '<sel>' on <Class>"  # what `template()` makes of it (`Type`/`Error` look like class names)


def template(msg):
    m = re.sub(r"'[^']*'", "'<sel>'", msg)
    return CLS.sub("<Class>", m)


def raw_reason(reason):
    m = re.match(r"^#?\{?#?(\w+)", reason or "")
    return m.group(1) if m else "?"


def classify(row):
    x = row["result"]
    if x["status"] == "crash":
        return "crash"
    if x["status"] == "ok":
        return "accepted"
    if RAW.match(x.get("reason") or ""):
        return "raw"
    if x["kind"] == "#type_error" and REFERENCE.match(x["message"]):
        return "correct"
    return "inconsistent"


def cell(s, n=110):
    s = (s or "").replace("\n", " ").replace("|", "\\|")
    return s if len(s) <= n else s[: n - 1] + "…"


def param_facts(stdlib_src):
    """(class, selector, class_side, param) -> `unchecked` marker present, from the sources."""
    facts = {}
    for m in all_methods(stdlib_src):
        for p in m.params:
            facts[(m.cls, m.selector, m.class_side, p.name)] = m.unchecked
    return facts


# Classes ADR 0160 decision 10 step 1 (BT-6187, "non-block where a block is expected") names.
BT6187_CLASSES = {"List", "Collection", "Dictionary", "Interval", "Array", "Tuple", "Block", "Object", "UndefinedObject"}


def takes_block(t):
    return any(head(m) == "Block" for m in members(t))


def reconcile_6187(rows, skipped, stdlib_src):
    """Methods in the BT-6187 classes that take a Block, grouped by what the probe saw.

    The ADR counts 44 methods and 40 raw probe rows. Rows are per parameter and the probe
    skips some methods, so the two numbers are not the same unit; this table is the join.
    """
    by = collections.defaultdict(set)  # method -> outcomes
    for r in rows:
        if r["class"] in BT6187_CLASSES and takes_block(r["type"]):
            by[(r["class"], r["selector"], r["class_side"])].add(r["cat"] if r["cat"] != "inconsistent" else
                                                              ("does_not_understand" if r["result"].get("kind") == "#does_not_understand"
                                                               else "type_error"))
    skip = {(s["class"], s["selector"], s["class_side"]): s["reason"] for s in skipped
            if s["class"] in BT6187_CLASSES and takes_block(s["type"])}
    groups = collections.defaultdict(list)
    for m in all_methods(stdlib_src):
        k = (m.cls, m.selector, m.class_side)
        if m.cls not in BT6187_CLASSES or not any(takes_block(p.type) for p in m.params) or m.internal:
            continue
        outs = by.get(k)
        if outs:
            g = "raw" if "raw" in outs else ("does_not_understand" if "does_not_understand" in outs else
                                              ("accepted" if "accepted" in outs else "type_error"))
        elif k in skip:
            g = "not probed"
        else:
            continue
        groups[g].append((m.cls + (" class" if m.class_side else ""), m.selector, skip.get(k, "")))
    return groups


def render(data, facts, stdlib_src):
    rows = data["rows"]
    tc = collections.Counter(
        template(r["result"]["message"])
        for r in rows
        if r["result"]["status"] == "error" and not RAW.match(r["result"].get("reason") or "")
    )
    for r in rows:
        r["cat"] = classify(r)
        r["coverage"] = coverage(r["class"], r["selector"], r["class_side"])
        r["exempt"] = exempt_reason(facts.get((r["class"], r["selector"], r["class_side"], r["param"]), frozenset()), r["param"])
    cats = collections.Counter(r["cat"] for r in rows)
    legacy = sum(1 for r in rows if r["cat"] == "inconsistent" and template(r["result"].get("message", "")) == LEGACY_TEMPLATE
                 and r["result"].get("kind") == "#type_error")

    # skipped, de-duplicated per (class, selector, side, param)
    seen, skipped = set(), []
    for s in data["skipped"]:
        k = (s["class"], s["selector"], s["class_side"], s["param"])
        if k not in seen:
            seen.add(k)
            skipped.append(s)
    out = []
    w = out.append
    w(BEGIN)
    w("")
    w("## Counts")
    w("")
    w(f"Typed parameters probed: **{len(rows)}** (of {len(rows) + len(skipped)} typed parameters in `stdlib/src`).")
    w("")
    w("| Outcome | Count |")
    w("|---|---:|")
    w(f"| Correct: a `type_error` in the reference wording `{REFERENCE_SHOWN}` (ADR 0160 decision 4) | {cats['correct']} |")
    w(f"| Structured error, any other wording | {cats['inconsistent']} |")
    w(f"| &nbsp;&nbsp;of which a `type_error` in the old wording `{LEGACY}` (re-worded by the class PRs) | {legacy} |")
    w(f"| Raw Erlang error (surfaces wrapped, with the Erlang reason and a generic message) | {cats['raw']} |")
    w(f"| Silently accepted (a result came back) | {cats['accepted']} |")
    w(f"| Probe crashed / hung the node | {cats['crash']} |")
    w(f"| Skipped (parameters) | {len(skipped)} |")
    w("")
    # The reference wording is one wording whatever the argument number, so count it whole.
    total = sum(tc.values())
    ref_n = cats["correct"]
    others = collections.Counter({t: n for t, n in tc.items() if not (t.startswith("<Class> ") and " of '<sel>' on <Class> expects " in t)})
    common, common_n = (others.most_common(1) or [("", 0)])[0]
    if ref_n >= common_n:
        w(f"The reference wording is pinned to ADR 0160 decision 4 (`{REFERENCE_SHOWN}`), not to the most common wording. "
          f"It is now also the most common one: {ref_n} of the {total} structured errors; "
          f"every other wording counts as \"other wording\" until a class PR re-words it.")
    else:
        w(f"The reference wording is pinned to ADR 0160 decision 4 (`{REFERENCE_SHOWN}`), not to the most common wording. "
          f"The most common wording today is `{common.replace(LEGACY_TEMPLATE, LEGACY)}`, used by {common_n} of the "
          f"{total} structured errors; rows in it count as \"other wording\" until a class PR re-words them.")
    w("")
    w("### Coverage split and exemptions")
    w("")
    w(f"*{CALLEE}*: the check can live in the method's own prologue (dispatch, `perform:`, Erlang callers). "
      f"*{CALL_SITE}*: the send is lowered inline and never reaches a callee, so a call-site emitter has to carry the check "
      "(ADR 0160 decision 2a; the table is `coverage.py`). *Exempt*: the parameter is named by an `@unchecked(param)` marker "
      "or starts with `_` (Rule A), so no check is generated for it and its row is expected to stay as it is.")
    w("")
    order_cats = ["correct", "inconsistent", "raw", "accepted", "crash"]
    w(f"| Outcome | {CALLEE} | {CALL_SITE} | Exempt (of both) |")
    w("|---|---:|---:|---:|")
    for c in order_cats:
        rs = [r for r in rows if r["cat"] == c]
        w(f"| {c} | {sum(1 for r in rs if r['coverage'] == CALLEE)} | {sum(1 for r in rs if r['coverage'] == CALL_SITE)} "
          f"| {sum(1 for r in rs if r['exempt'])} |")
    w(f"| **all** | {sum(1 for r in rows if r['coverage'] == CALLEE)} | {sum(1 for r in rows if r['coverage'] == CALL_SITE)} "
      f"| {sum(1 for r in rows if r['exempt'])} |")
    w("")

    # raw errors grouped
    w("## Raw Erlang errors a user can reach")
    w("")
    w("`Exception>>reason` carries the Erlang term for each. Grouped by reason; every row is one (class, selector, parameter).")
    w("")
    groups = collections.defaultdict(list)
    for r in rows:
        if r["cat"] == "raw":
            groups[raw_reason(r["result"]["reason"])].append(r)
    for reason, rs in sorted(groups.items(), key=lambda kv: -len(kv[1])):
        kinds = collections.Counter(f"`{r['result']['kind']}` “{cell(r['result']['message'], 70)}”" for r in rs)
        w(f"### `{reason}` — {len(rs)}")
        w("")
        w("Surfaces as: " + "; ".join(f"{k} ×{v}" for k, v in kinds.most_common()))
        w("")
        w("| Class | Selector | Parameter | Declared | Passed |")
        w("|---|---|---|---|---|")
        for r in rs:
            w(f"| {r['class']}{' class' if r['class_side'] else ''} | `{r['selector']}` | {r['param']} | `{cell(r['type'])}` | {r['value']} |")
        w("")

    # silently accepted
    w("## Silently accepted")
    w("")
    w("A wrong-typed argument and a result came back. Two causes: the argument is never used on the receiver's path "
      "(`true or: 42`, `nil ifNotNil: 42` — laziness), or equality (`=:=`, `/=`) which accepts anything by design.")
    w("")
    w("| Class | Selector | Parameter | Declared | Passed | Result class | Receiver |")
    w("|---|---|---|---|---|---|---|")
    for r in rows:
        if r["cat"] == "accepted":
            w(f"| {r['class']}{' class' if r['class_side'] else ''} | `{r['selector']}` | {r['param']} | `{cell(r['type'])}` | {r['value']} | {r['result']['result']} | `{cell(r['recv'], 40)}` |")
    w("")

    # wording variants
    w("## Wording variants for a wrong-typed argument")
    w("")
    w("Structured errors, message normalised (quoted selectors → `'<sel>'`, class names → `<Class>`).")
    w("")
    w("| Count | Kind | Wording | Example (class selector) | Example message |")
    w("|---:|---|---|---|---|")
    wv = collections.defaultdict(list)
    for r in rows:
        if r["cat"] in ("correct", "inconsistent"):
            wv[(r["result"]["kind"], template(r["result"]["message"]))].append(r)
    for (kind, t), rs in sorted(wv.items(), key=lambda kv: -len(kv[1])):
        e = rs[0]
        w(f"| {len(rs)} | `{kind}` | `{cell(t, 80)}` | {e['class']} `{e['selector']}` | {cell(e['result']['message'], 80)} |")
    w("")
    w("Raw Erlang errors surface with these messages:")
    w("")
    w("| Count | Kind | Message |")
    w("|---:|---|---|")
    rw = collections.Counter((r["result"]["kind"], r["result"]["message"]) for r in rows if r["cat"] == "raw")
    for (k, m), n in rw.most_common():
        w(f"| {n} | `{k}` | {cell(m, 90)} |")
    w("")
    # selector named in message vs selector called
    mism = []
    for r in rows:
        if r["cat"] == "inconsistent":
            m = re.match(r"Type error in '([^']*)' on", r["result"]["message"])
            if m and m.group(1) != r["selector"]:
                mism.append((r["class"], r["selector"], m.group(1)))
    w(f"In {len(mism)} of the {legacy} `Type error in '…' on …` messages the quoted selector is not the selector the user "
      "called (it is the Erlang helper name, e.g. `from_bytes`, `string_to_binary`):")
    w("")
    w("| Class | Called | Message says |")
    w("|---|---|---|")
    for c, s, m in mism:
        w(f"| {c} | `{s}` | `{m}` |")
    w("")

    # BT-6187 reconciliation
    g = reconcile_6187(rows, skipped, stdlib_src)
    nraw_rows = sum(1 for r in rows if r["cat"] == "raw" and r["class"] in BT6187_CLASSES and takes_block(r["type"]))
    w("## BT-6187 reconciliation: methods versus probe rows")
    w("")
    w(f"The ADR counts 44 methods and 40 raw probe rows. The probe has **{nraw_rows} raw rows** for a `Block` parameter in "
      f"these classes ({', '.join(sorted(BT6187_CLASSES))}), and they belong to **{len(g['raw'])} distinct methods**: "
      "`Dictionary at:ifPresent:ifAbsent:` has two `Block` parameters and two raw rows. Every other group below is a method "
      "that takes a `Block` in the same classes but has no raw row.")
    w("")
    w("| Group | Methods | Meaning |")
    w("|---|---:|---|")
    meaning = {
        "raw": "a raw Erlang error today (the 40 rows)",
        "not probed": "skipped by the probe, so no row (`Block ensure:` and `Block on:do:` show `{badfun, 42}`, ADR 0160 decision 2a)",
        "does_not_understand": "a non-block reaches `value`: structured, but names the internal selector (counted as wording-inconsistent)",
        "accepted": "the argument is not evaluated on the probed path (lazy or unused `_` parameter)",
        "type_error": "already a `type_error` (wording only)",
    }
    for k in ("raw", "not probed", "does_not_understand", "accepted", "type_error"):
        w(f"| {k} | {len(g[k])} | {meaning[k]} |")
    w("")
    for k in ("not probed", "does_not_understand", "accepted"):
        if g[k]:
            w(f"**{k}** ({len(g[k])}): " + ", ".join(f"{c} `{sel}`" for c, sel, _ in sorted(g[k])))
            w("")
    w("")

    # full table
    w("## Full table")
    w("")
    w("Receiver is the fixture in `probe.py` (`FIXTURES_INSTANCE`; class-side methods use the class). "
      "`Kind`/message are what `on: Exception do:` sees.")
    w("")
    w("| Class | Selector | Parameter | Declared | Passed | Outcome | Coverage | Exempt | Kind | Message / reason |")
    w("|---|---|---|---|---|---|---|---|---|---|")
    order = {"raw": 0, "accepted": 1, "inconsistent": 2, "correct": 3, "crash": 4}
    for r in sorted(rows, key=lambda r: (order[r["cat"]], r["class"], r["selector"], r["param_index"])):
        x = r["result"]
        if r["cat"] == "accepted":
            msg, kind = f"result: {x['result']}", ""
        elif r["cat"] == "crash":
            msg, kind = cell(x["message"], 60), ""
        else:
            msg = cell(x["message"], 70) + (f" — reason `{cell(x['reason'], 30)}`" if x.get("reason") not in (None, "nil") else "")
            kind = f"`{x['kind']}`"
        w(f"| {r['class']}{' class' if r['class_side'] else ''} | `{r['selector']}` | {r['param']} | `{cell(r['type'], 40)}` | {r['value']} | {r['cat']} | {r['coverage']} | {r['exempt']} | {kind} | {msg} |")
    w("")

    # skipped
    w("## Skipped")
    w("")
    by = collections.defaultdict(list)
    for s in skipped:
        by[s["reason"]].append(s)
    w("| Parameters | Reason | Classes |")
    w("|---:|---|---|")
    for reason, ss in sorted(by.items(), key=lambda kv: -len(kv[1])):
        cl = sorted({s["class"] for s in ss})
        w(f"| {len(ss)} | {cell(reason, 90)} | {cell(', '.join(cl), 150)} |")
    w("")
    w(END)
    return "\n".join(out), cats


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("results")
    ap.add_argument("doc")
    ap.add_argument("--stdlib-src", default=str(Path(__file__).resolve().parents[3] / "stdlib" / "src"))
    args = ap.parse_args()
    data = json.loads(Path(args.results).read_text())
    text, cats = render(data, param_facts(args.stdlib_src), args.stdlib_src)
    doc = Path(args.doc)
    cur = doc.read_text() if doc.exists() else f"{BEGIN}\n{END}\n"
    if BEGIN in cur:
        a, b = cur.index(BEGIN), cur.index(END) + len(END)
        cur = cur[:a] + text + cur[b:]
    else:
        cur += "\n" + text + "\n"
    doc.write_text(cur)
    print(dict(cats), file=sys.stderr)


if __name__ == "__main__":
    main()
