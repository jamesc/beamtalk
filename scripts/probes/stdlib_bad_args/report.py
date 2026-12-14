# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Classify probe.py results and render the tables into the probe doc.

    python3 report.py results.json ../../../docs/development/stdlib-argument-checks-probe.md

Rewrites only the text between the GENERATED markers in the doc, so the prose
around it (recommendations) survives a re-run.
"""
import collections
import json
import re
import sys
from pathlib import Path

BEGIN, END = "<!-- BEGIN GENERATED (report.py) -->", "<!-- END GENERATED (report.py) -->"

# A reason that is a raw Erlang error term. A hand-written #beamtalk_error{} carries
# no `reason`; codegen's deliberate ordering error carries `beamtalk_ordering_type_error`
# and is NOT raw.
RAW = re.compile(
    r"^(#(function_clause|badarg|badarith|badfun|undef|if_clause|system_limit)\b"
    r"|\{#(badkey|badmap|case_clause|badmatch|try_clause|badfun|badrecord|undef|function_clause),)"
)
CLS = re.compile(r"\b[A-Z][A-Za-z]+\b")


def template(msg):
    m = re.sub(r"'[^']*'", "'<sel>'", msg)
    return CLS.sub("<Class>", m)


def raw_reason(reason):
    m = re.match(r"^#?\{?#?(\w+)", reason or "")
    return m.group(1) if m else "?"


def classify(row, dominant):
    x = row["result"]
    if x["status"] == "crash":
        return "crash"
    if x["status"] == "ok":
        return "accepted"
    if RAW.match(x.get("reason") or ""):
        return "raw"
    if x["kind"] == "#type_error" and template(x["message"]) == dominant:
        return "correct"
    return "inconsistent"


def cell(s, n=110):
    s = (s or "").replace("\n", " ").replace("|", "\\|")
    return s if len(s) <= n else s[: n - 1] + "…"


def render(data):
    rows = data["rows"]
    # Most common wording among structured errors (not raw) = the reference wording.
    tc = collections.Counter(
        template(r["result"]["message"])
        for r in rows
        if r["result"]["status"] == "error" and not RAW.match(r["result"].get("reason") or "")
    )
    dominant = tc.most_common(1)[0][0]
    shown = dominant.replace("<Class> error in", "Type error in", 1)  # `Type`/`Error` are class-shaped words
    for r in rows:
        r["cat"] = classify(r, dominant)
    cats = collections.Counter(r["cat"] for r in rows)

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
    w(f"| Correct structured error (`type_error`, wording `{shown}`, the most common one) | {cats['correct']} |")
    w(f"| Structured error, wording inconsistent with the most common wording | {cats['inconsistent']} |")
    w(f"| Raw Erlang error (surfaces wrapped, with the Erlang reason and a generic message) | {cats['raw']} |")
    w(f"| Silently accepted (a result came back) | {cats['accepted']} |")
    w(f"| Probe crashed / hung the node | {cats['crash']} |")
    w(f"| Skipped (parameters) | {len(skipped)} |")
    w("")
    w(f"The most common wording is `{shown}` (a `type_error` whose detail is in the hint), "
      f"used by {tc[dominant]} of the {sum(tc.values())} structured errors.")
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
        if r["cat"] == "correct":
            m = re.match(r"Type error in '([^']*)' on", r["result"]["message"])
            if m and m.group(1) != r["selector"]:
                mism.append((r["class"], r["selector"], m.group(1)))
    w(f"In {len(mism)} of the {cats['correct']} `Type error in '…' on …` messages the quoted selector is not the selector the user "
      "called (it is the Erlang helper name, e.g. `from_bytes`, `string_to_binary`):")
    w("")
    w("| Class | Called | Message says |")
    w("|---|---|---|")
    for c, s, m in mism:
        w(f"| {c} | `{s}` | `{m}` |")
    w("")

    # full table
    w("## Full table")
    w("")
    w("Receiver is the fixture in `probe.py` (`FIXTURES_INSTANCE`; class-side methods use the class). "
      "`Kind`/message are what `on: Exception do:` sees.")
    w("")
    w("| Class | Selector | Parameter | Declared | Passed | Outcome | Kind | Message / reason |")
    w("|---|---|---|---|---|---|---|---|")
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
        w(f"| {r['class']}{' class' if r['class_side'] else ''} | `{r['selector']}` | {r['param']} | `{cell(r['type'], 40)}` | {r['value']} | {r['cat']} | {kind} | {msg} |")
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
    return "\n".join(out), cats, dominant


def main():
    data = json.loads(Path(sys.argv[1]).read_text())
    text, cats, dominant = render(data)
    doc = Path(sys.argv[2])
    cur = doc.read_text() if doc.exists() else f"{BEGIN}\n{END}\n"
    if BEGIN in cur:
        a, b = cur.index(BEGIN), cur.index(END) + len(END)
        cur = cur[:a] + text + cur[b:]
    else:
        cur += "\n" + text + "\n"
    doc.write_text(cur)
    print(dict(cats), "dominant:", dominant, file=sys.stderr)


if __name__ == "__main__":
    main()
