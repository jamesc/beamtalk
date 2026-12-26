#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Nightly vs-elixir subset (BT-4844): parse a bench report, compare it with earlier nights.

  vs_elixir_nightly.py parse   REPORT.md --out results.json [--meta k=v ...] [--expect ID ...]
  vs_elixir_nightly.py compare results.json [--baseline base.json ...]
                               [--threshold 35] [--summary FILE]
                               [--defer --over-out FILE]
  vs_elixir_nightly.py confirm second.json --first first.json [--baseline base.json ...]
                               [--threshold 35] [--summary FILE] [--merged-out FILE]

`parse` reads the "Results" table `benchmarks/vs-elixir/run.sh bench` prints
and keeps, per row, Beamtalk ns/op, reductions/op and words/op (net of the
loop baseline) plus the Elixir ns/op measured in the same node as a control.
`run.sh --layouts N` prints one report per code layout (BT-6669); a row then
keeps each layout's two times, and its other figures are their medians.

`compare` prints a before/after table (to stdout and, with --summary, appended
to the GitHub job summary) of each row's best and median over the layouts.
Where the JIT places a module's code moves one layout's time by tens of percent
with no change to the code (BT-6661), so a row is over the threshold only when
both its best and its median BT/EX are more than THRESHOLD percent above the
baseline's: a slowdown in the code moves every layout, a layout swing does not
move both. Exit status 1 when any row is over; reductions and words are shown
but never gate (BT-4842: reductions stayed flat while latency rose 5x). With no
baseline it prints the current figures and exits 0. A baseline stored from one
layout has that one figure as both its best and its median.

`--baseline` takes the results of several earlier nights, newest first, and
compares with the median of their bests and the median of their medians. One
night is not a baseline: row 7c's BT/EX is anywhere from 1.9 to 3.6 for the same
code, depending on the runner, so a single lucky night made the next ones look
like regressions, and the second measurement below could not help, since it
compares with that same night. A row that fewer than `--min-nights` of them have
(a new branch, a new row) is reported and not gated, so that the night is stored:
a failing night is not, and a window of one lucky night would never grow.

Two measurements (BT-4853): runner speed is the noise source, so one slow
reading is not enough to fail a night. `compare --defer` reports the rows over
the threshold (and writes their ids to --over-out) but exits 0. The workflow
then measures again on a fresh runner and `confirm` fails only the rows that
are over the threshold in both measurements against the same baseline. It also
writes the results to store as tonight's baseline: a row that was not
confirmed keeps its baseline figures, so a slow drift cannot ratchet the
baseline up one unconfirmed night at a time.
"""
import argparse
import json
import re
import statistics
import sys

# Columns of the Results table, after the row id and the operation label.
COLS = ["bt_ns", "bt_red", "bt_words", "ex_ns", "ex_red", "ex_words"]
CELL_SPLIT = re.compile(r"(?<!\\)\|")
# Printed by benchmarks/layouts.sh before each report when there are several.
LAYOUT_MARK = re.compile(r"^# layout \d+/\d+.*$", re.MULTILINE)


def parse_report(text):
    """Return {row id: {label, bt_ns, ...}} from the `## Results` table only."""
    rows = {}
    in_results = False
    for line in text.splitlines():
        if line.startswith("## "):
            in_results = line.startswith("## Results")
            continue
        if not in_results or not line.startswith("|"):
            continue
        cells = [c.strip() for c in CELL_SPLIT.split(line)[1:-1]]
        if len(cells) < 2 + len(COLS) or cells[0] in ("Row", "") or cells[0].startswith("-"):
            continue
        try:
            vals = [float(c) for c in cells[2 : 2 + len(COLS)]]
        except ValueError:
            continue
        rows[cells[0]] = {"label": cells[1].replace("\\|", "|"), **dict(zip(COLS, vals))}
    return rows


def split_layouts(text):
    """The reports in `text`, one per code layout."""
    parts = LAYOUT_MARK.split(text)
    return parts[1:] if len(parts) > 1 else parts


def combine_layouts(reports):
    """Join the per-layout {row id: row} dicts into one.

    A row has to be in every layout's report: a best or median over fewer
    layouts is not comparable. Its figures are the medians; `layouts` keeps the
    two times of each layout for `stats`."""
    if len(reports) == 1:
        return reports[0]
    rows = {}
    for rid, first in reports[0].items():
        if not all(rid in r for r in reports):
            continue
        samples = [r[rid] for r in reports]
        row = {c: statistics.median(s[c] for s in samples) for c in COLS}
        row["label"] = first["label"]
        row["layouts"] = [{"bt_ns": s["bt_ns"], "ex_ns": s["ex_ns"]} for s in samples]
        rows[rid] = row
    return rows


def rel(bt_ns, ex_ns):
    """Beamtalk ns/op relative to the Elixir control timed in the same node and
    rounds. Shared runners vary by tens of percent from night to night
    (identical code measured -30% and +56% on the Elixir side alone), and that
    variation moves both sides; the ratio cancels it."""
    # Under 0.5 ns net the control is noise (the harness prints "-" for it too).
    return bt_ns / ex_ns if ex_ns >= 0.5 else None


def stats(row):
    """A row's best and median over its code layouts: {name: (BT ns, BT/EX)}.

    BT/EX is taken per layout first, since a layout's two sides share a node
    (and so whatever speed the runner had while it ran)."""
    if "stats" in row:  # a row of `pool_baselines`
        return {name: tuple(pair) for name, pair in row["stats"].items()}
    samples = row.get("layouts") or [row]
    ratios = [rel(s["bt_ns"], s["ex_ns"]) for s in samples]
    return {name: (pick(s["bt_ns"] for s in samples), None if None in ratios else pick(ratios))
            for name, pick in (("best", min), ("median", statistics.median))}


def median_or_none(values):
    values = [x for x in values if x is not None]
    return statistics.median(values) if values else None


def pool_baselines(nights):
    """Join earlier nights' results, newest first, into one baseline (None for none).

    A row's best and median, and its reductions and words, are the medians of the
    nights that have it, and `nights` is how many those are. The rows are the
    newest night's, so a row that was retired is not looked for."""
    if not nights:
        return None
    rows = {}
    for rid, newest in nights[0]["rows"].items():
        same = [n["rows"][rid] for n in nights if rid in n["rows"]]
        per_night = [stats(row) for row in same]
        row = {c: statistics.median(x[c] for x in same) for c in COLS}
        row["label"] = newest["label"]
        row["nights"] = len(same)
        row["stats"] = {name: [median_or_none(s[name][i] for s in per_night) for i in (0, 1)]
                        for name in per_night[0]}
        rows[rid] = row
    metas = [n.get("meta", {}) for n in nights]
    meta = dict(metas[0])
    if len(nights) > 1:
        meta["nights"] = [f"{m.get('sha', '?')} ({m.get('date', '?')})" for m in metas]
    return {"meta": meta, "rows": rows}


def pct(cur, base):
    if base is None or base <= 0:
        return None
    return (cur - base) / base * 100.0


THRESHOLD_DEFAULT = 35.0


HEAD = ["Row", "Operation",
        "best BT ns before", "after", "median BT ns before", "after",
        "best BT/EX before", "after", "best Δ",
        "median BT/EX before", "after", "median Δ",
        "red before", "red after", "words before", "words after", "verdict"]


def table_line(rid, label, c, b, delta, verdict):
    """One row of the comparison: `c` tonight, `b` the baseline; either may be None."""
    cs, bs = (stats(r) if r else {} for r in (c, b))

    def figure(side, name, i):
        return fmt(side[name][i]) if side else "-"

    def percent(name):
        return "-" if delta.get(name) is None else f"{delta[name]:+.0f}%"

    cells = [rid, label.replace("|", "\\|")]
    for name in ("best", "median"):
        cells += [figure(bs, name, 0), figure(cs, name, 0)]
    for name in ("best", "median"):
        cells += [figure(bs, name, 1), figure(cs, name, 1), percent(name)]
    for col in ("bt_red", "bt_words"):
        cells += [fmt(b and b[col]), fmt(c and c[col])]
    return "| " + " | ".join(cells + [verdict]) + " |"


def compare(current, baseline, threshold, min_nights=1):
    """Return (table lines, regressed row ids).

    A row over the threshold is not regressed when fewer than `min_nights` nights
    of the baseline have it; a row missing tonight always is."""
    cur_rows = current["rows"]
    base_rows = (baseline or {}).get("rows", {})
    lines = ["| " + " | ".join(HEAD) + " |",
             "|---|---|" + "--:|" * (len(HEAD) - 3) + "---|"]
    regressed = []
    # A baseline row absent tonight (errored, printed "-") must not pass
    # silently and then drop out of the next baseline.
    for rid in sorted(set(base_rows) - set(cur_rows), key=row_key):
        b = base_rows[rid]
        lines.append(table_line(rid, b["label"], None, b, {}, "**MISSING**"))
        regressed.append(rid)
    for rid in sorted(cur_rows, key=row_key):
        c = cur_rows[rid]
        b = base_rows.get(rid)
        delta = {}
        if b is None:
            verdict = "new" if baseline else "no baseline"
        else:
            cs, bs = stats(c), stats(b)
            delta = {n: pct(cs[n][1], bs[n][1]) if cs[n][1] is not None and bs[n][1] is not None else None
                     for n in cs}
            if None in delta.values():
                verdict = "no control"
            elif min(delta.values()) > threshold and b.get("nights", 1) < min_nights:
                verdict = f"over, not gated ({b.get('nights', 1)} of {min_nights} nights)"
            elif min(delta.values()) > threshold:
                verdict = "**REGRESSED**"
                regressed.append(rid)
            elif max(delta.values()) > threshold:
                verdict = "ok (layout)"
            else:
                verdict = "ok"
        lines.append(table_line(rid, c["label"], c, b, delta, verdict))
    return lines, regressed


def confirm_rows(first, second, baseline, threshold, min_nights=1):
    """Split the rows over the threshold in the first measurement.

    Returns (confirmed, unconfirmed, merged): a row is confirmed when the second
    measurement, against the same baseline, is over the threshold too (or the
    row is missing from both). `merged` is what to store as the next baseline:
    the first measurement, with every unconfirmed row put back to its baseline
    figures."""
    _, over_first = compare(first, baseline, threshold, min_nights)
    _, over_second = compare(second, baseline, threshold, min_nights)
    confirmed = [r for r in over_first if r in over_second]
    unconfirmed = [r for r in over_first if r not in over_second]
    rows = dict(first["rows"])
    base_rows = (baseline or {}).get("rows", {})
    for rid in unconfirmed:
        if rid in base_rows:
            rows[rid] = base_rows[rid]
    meta = dict(first.get("meta", {}))
    if unconfirmed:
        meta["held_at_baseline"] = ",".join(unconfirmed)
    return confirmed, unconfirmed, {"meta": meta, "rows": rows}


def row_key(rid):
    m = re.match(r"(\d+)(.*)", rid)
    return (int(m.group(1)), m.group(2)) if m else (10**9, rid)


def fmt(x):
    if x is None:
        return "-"
    return f"{x:.0f}" if abs(x) >= 100 else f"{x:.1f}"


def cmd_parse(args):
    with open(args.report, encoding="utf-8") as f:
        reports = [parse_report(part) for part in split_layouts(f.read())]
    rows = combine_layouts(reports)
    if not rows:
        print("error: no Results table rows found in " + args.report, file=sys.stderr)
        return 2
    missing = [r for r in args.expect if r not in rows]
    if missing:
        print("error: expected rows missing from the report: " + ", ".join(missing), file=sys.stderr)
        return 2
    meta = dict(kv.split("=", 1) for kv in args.meta)
    meta["layouts"] = str(len(reports))
    with open(args.out, "w", encoding="utf-8") as f:
        json.dump({"meta": meta, "rows": rows}, f, indent=2, sort_keys=True)
    print(f"parsed {len(rows)} rows over {len(reports)} layout(s) into {args.out}")
    return 0


def cmd_compare(args):
    current = load(args.current)
    baseline = pool_baselines([load(path) for path in args.baseline])
    lines, regressed = compare(current, baseline, args.threshold, args.min_nights)
    out = ["## vs-elixir nightly subset (time-gated: BT ns/op relative to the Elixir control)", ""]
    if baseline is None:
        out.append("No baseline (first run, or no earlier successful night): "
                   "nothing to compare, the check passes. Tonight's figures become the baseline.")
    else:
        bm, cm = baseline.get("meta", {}), current.get("meta", {})
        nights = bm.get("nights")
        base = (f"the median of the last {len(nights)} stored nights, {', '.join(nights)}" if nights
                else f"`{bm.get('sha', '?')}` ({bm.get('date', '?')}, {bm.get('layouts', '1')} layout(s))")
        out.append(f"Baseline: {base}; "
                   f"current: `{cm.get('sha', '?')}` ({cm.get('date', '?')}, {cm.get('layouts', '1')} layout(s), "
                   f"CPU: {cm.get('cpu', '?')}). "
                   f"A row fails when Beamtalk ns/op relative to the Elixir control (BT/EX) is more than "
                   f"{args.threshold:g}% above the baseline both at its best and at its median over the code "
                   "layouts (`ok (layout)`: only one of the two is); "
                   "reductions and words are shown, not gated.")
    out.append("")
    out += lines
    out.append("")
    if regressed and args.defer:
        out.append(f"**OVER THE THRESHOLD in the first measurement:** {', '.join(regressed)} "
                   f"(more than {args.threshold:g}% above the baseline, or missing). "
                   "Not failing yet: a second job measures again on a fresh runner.")
    elif regressed:
        out.append(f"**FAIL:** {', '.join(regressed)}: more than {args.threshold:g}% slower than the baseline, "
                   "or missing from tonight's results.")
    else:
        out.append("**PASS**")
    emit(out, args.summary)
    if args.over_out:
        with open(args.over_out, "w", encoding="utf-8") as f:
            f.write("".join(r + "\n" for r in regressed))
    return 1 if regressed and not args.defer else 0


def emit(out, summary):
    text = "\n".join(out) + "\n"
    print(text)
    if summary:
        with open(summary, "a", encoding="utf-8") as f:
            f.write(text)


def load(path):
    with open(path, encoding="utf-8") as f:
        return json.load(f)


def cmd_confirm(args):
    first, second = load(args.first), load(args.current)
    baseline = pool_baselines([load(path) for path in args.baseline])
    confirmed, unconfirmed, merged = confirm_rows(first, second, baseline, args.threshold, args.min_nights)
    lines, _ = compare(second, baseline, args.threshold, args.min_nights)
    fm, sm = first.get("meta", {}), second.get("meta", {})
    out = ["## vs-elixir nightly subset: second measurement on a fresh runner", "",
           f"The first measurement (`{fm.get('sha', '?')}`) had rows over the {args.threshold:g}% threshold. "
           f"This is the second one (`{sm.get('sha', '?')}`, CPU: {sm.get('cpu', '?')}; "
           f"the first ran on {fm.get('cpu', '?')}), compared with the same baseline. "
           "A row fails only when it is over the threshold in both.", ""]
    out += lines
    out.append("")
    if unconfirmed:
        out.append(f"**Not confirmed:** {', '.join(unconfirmed)}: over the threshold in the first measurement only, "
                   "so not a failure. These rows keep their baseline figures for the next night.")
    if confirmed:
        out.append(f"**FAIL (confirmed in both measurements):** {', '.join(confirmed)}.")
    else:
        out.append("**PASS**")
    emit(out, args.summary)
    if args.merged_out:
        with open(args.merged_out, "w", encoding="utf-8") as f:
            json.dump(merged, f, indent=2, sort_keys=True)
    return 1 if confirmed else 0


def main(argv=None):
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = p.add_subparsers(dest="cmd", required=True)
    pp = sub.add_parser("parse")
    pp.add_argument("report")
    pp.add_argument("--out", required=True)
    pp.add_argument("--meta", nargs="*", default=[])
    pp.add_argument("--expect", nargs="*", default=[], help="row ids that must be in the report")
    pp.set_defaults(fn=cmd_parse)
    pc = sub.add_parser("compare")
    pc.add_argument("current")
    pc.add_argument("--baseline", nargs="+", default=[], help="earlier nights' results, newest first")
    pc.add_argument("--threshold", type=float, default=THRESHOLD_DEFAULT)
    pc.add_argument("--min-nights", type=int, default=1,
                    help="report but do not gate a row that fewer --baseline files than this have")
    pc.add_argument("--summary")
    pc.add_argument("--defer", action="store_true",
                    help="report rows over the threshold but exit 0 (a second measurement decides)")
    pc.add_argument("--over-out", help="write the ids of the rows over the threshold, one per line")
    pc.set_defaults(fn=cmd_compare)
    pf = sub.add_parser("confirm")
    pf.add_argument("current", help="the second measurement")
    pf.add_argument("--first", required=True, help="results.json of the first measurement")
    pf.add_argument("--baseline", nargs="+", default=[], help="as for compare")
    pf.add_argument("--min-nights", type=int, default=1, help="as for compare")
    pf.add_argument("--threshold", type=float, default=THRESHOLD_DEFAULT)
    pf.add_argument("--summary")
    pf.add_argument("--merged-out", help="write the results to store as the next baseline")
    pf.set_defaults(fn=cmd_confirm)
    args = p.parse_args(argv)
    return args.fn(args)


if __name__ == "__main__":
    sys.exit(main())
