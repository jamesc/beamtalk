#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for vs_elixir_nightly.py (BT-4844, BT-4853)."""
import json
import os
import tempfile
import unittest

import vs_elixir_nightly as v

REPORT = """# vs-elixir bench
## Results (median of rounds, net of each side's loop baseline)

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | letrec |
| 7a | actor sync read: c count / GenServer.call | 3315 | 211 | 312 | 945 | 37.2 | 56.0 | 3.5 | 5.7 | 5.6 | 174 | 256 | send |
| 16a | async \\| start | 120.5 | 10.0 | 20.0 | 50.0 | 5.00 | 6.00 | 2.4 | 2.0 | 3.3 | 5 | 14 | x |

## Elixir alternates (net ns / red / words)

| Row | Elixir | ns | red | words |
|---|---|--:|--:|--:|
| 7a | `foo` | 1 | 2 | 3 |
"""


def results(**ns):
    """Rows with a constant Elixir control of 100 ns, so BT/EX moves with bt_ns."""
    return {"meta": {}, "rows": {k: {"label": k, "bt_ns": x, "bt_red": 1.0, "bt_words": 1.0,
                                      "ex_ns": 100.0, "ex_red": 1.0, "ex_words": 1.0}
                                  for k, x in ns.items()}}


class Parse(unittest.TestCase):
    def test_parses_results_table_only(self):
        rows = v.parse_report(REPORT)
        self.assertEqual(sorted(rows), ["0", "16a", "7a"])
        self.assertEqual(rows["7a"]["bt_ns"], 3315.0)
        self.assertEqual(rows["7a"]["bt_words"], 312.0)
        self.assertEqual(rows["7a"]["ex_ns"], 945.0)
        self.assertEqual(rows["16a"]["label"], "async | start")

    def test_expected_row_missing_is_an_error(self):
        with tempfile.TemporaryDirectory() as d:
            r, o = os.path.join(d, "r.md"), os.path.join(d, "o.json")
            with open(r, "w") as f:
                f.write(REPORT)
            self.assertEqual(v.main(["parse", r, "--out", o, "--expect", "7a", "16a"]), 0)
            self.assertEqual(v.main(["parse", r, "--out", o, "--expect", "7a", "7b"]), 2)

    def test_empty_report_is_an_error(self):
        with tempfile.TemporaryDirectory() as d:
            r, o = os.path.join(d, "r.md"), os.path.join(d, "o.json")
            open(r, "w").write("nothing\n")
            self.assertEqual(v.main(["parse", r, "--out", o]), 2)


class Compare(unittest.TestCase):
    def run_cmp(self, cur, base, threshold=25.0):
        with tempfile.TemporaryDirectory() as d:
            c = os.path.join(d, "c.json")
            json.dump(cur, open(c, "w"))
            argv = ["compare", c, "--threshold", str(threshold), "--summary", os.path.join(d, "s.md")]
            if base is not None:
                b = os.path.join(d, "b.json")
                json.dump(base, open(b, "w"))
                argv += ["--baseline", b]
            code = v.main(argv)
            return code, open(os.path.join(d, "s.md")).read()

    def test_first_run_passes(self):
        code, s = self.run_cmp(results(**{"7a": 100.0}), None)
        self.assertEqual(code, 0)
        self.assertIn("No baseline", s)

    def test_within_threshold_passes(self):
        code, s = self.run_cmp(results(**{"7a": 124.0}), results(**{"7a": 100.0}))
        self.assertEqual(code, 0)
        self.assertIn("PASS", s)

    def test_over_threshold_fails(self):
        code, s = self.run_cmp(results(**{"7a": 126.0, "7b": 100.0}),
                               results(**{"7a": 100.0, "7b": 100.0}))
        self.assertEqual(code, 1)
        self.assertIn("REGRESSED", s)
        self.assertIn("+26%", s)

    def test_faster_and_new_rows_pass(self):
        code, _ = self.run_cmp(results(**{"7a": 10.0, "16a": 500.0}), results(**{"7a": 100.0}))
        self.assertEqual(code, 0)

    def test_slow_runner_night_does_not_trip(self):
        # BT and the Elixir control both 50% slower: the ratio is unchanged.
        cur = results(**{"7a": 150.0})
        cur["rows"]["7a"]["ex_ns"] = 150.0
        base = results(**{"7a": 100.0})
        base["rows"]["7a"]["ex_ns"] = 100.0
        code, _ = self.run_cmp(cur, base)
        self.assertEqual(code, 0)

    def test_bt_only_slowdown_trips_even_on_a_fast_runner(self):
        cur = results(**{"7a": 90.0})      # BT 10% faster in absolute terms...
        cur["rows"]["7a"]["ex_ns"] = 60.0  # ...but the control is 40% faster
        code, s = self.run_cmp(cur, results(**{"7a": 100.0}))
        self.assertEqual(code, 1)
        self.assertIn("REGRESSED", s)

    def test_negligible_control_is_not_gated(self):
        cur = results(**{"7a": 1000.0})
        cur["rows"]["7a"]["ex_ns"] = 0.1
        code, s = self.run_cmp(cur, results(**{"7a": 100.0}))
        self.assertEqual(code, 0)
        self.assertIn("no control", s)

    def test_baseline_row_missing_tonight_fails(self):
        code, s = self.run_cmp(results(**{"7a": 100.0}), results(**{"7a": 100.0, "7b": 100.0}))
        self.assertEqual(code, 1)
        self.assertIn("MISSING", s)

    def test_reductions_do_not_gate(self):
        cur = results(**{"7a": 100.0})
        cur["rows"]["7a"]["bt_red"] = 1000.0
        code, _ = self.run_cmp(cur, results(**{"7a": 100.0}))
        self.assertEqual(code, 0)


def layout_results(*bt_ns, ex_ns=100.0):
    """One row, 7a, timed under one code layout per `bt_ns`."""
    samples = [{"bt_ns": x, "ex_ns": ex_ns} for x in bt_ns]
    row = dict(results(**{"7a": sorted(bt_ns)[len(bt_ns) // 2]})["rows"]["7a"], layouts=samples)
    return {"meta": {"layouts": str(len(bt_ns))}, "rows": {"7a": row}}


class Layouts(unittest.TestCase):
    """Several code layouts (BT-6669): a row is over only when best and median both are."""

    run_cmp = Compare.run_cmp

    def test_reports_are_split_and_joined_per_row(self):
        second = REPORT.replace("| 3315 |", "| 3000 |").replace("| 945 |", "| 900 |")
        third = REPORT.replace("| 3315 |", "| 5000 |")
        text = "".join(f"# layout {i + 1}/3 (pad {p})\n{r}"
                       for i, (p, r) in enumerate((("none", REPORT), ("1", second), ("3", third))))
        with tempfile.TemporaryDirectory() as d:
            r, o = os.path.join(d, "r.md"), os.path.join(d, "o.json")
            with open(r, "w") as f:
                f.write(text)
            self.assertEqual(v.main(["parse", r, "--out", o, "--expect", "7a", "16a"]), 0)
            out = v.load(o)
        row = out["rows"]["7a"]
        self.assertEqual(out["meta"]["layouts"], "3")
        self.assertEqual(row["bt_ns"], 3315.0)
        self.assertEqual(row["layouts"], [{"bt_ns": 3315.0, "ex_ns": 945.0},
                                          {"bt_ns": 3000.0, "ex_ns": 900.0},
                                          {"bt_ns": 5000.0, "ex_ns": 945.0}])
        self.assertEqual(v.stats(row)["best"], (3000.0, 3000.0 / 900.0))
        self.assertEqual(v.stats(row)["median"], (3315.0, 3315.0 / 945.0))

    def test_a_row_missing_from_one_layout_is_missing(self):
        text = "# layout 1/2 (pad none)\n" + REPORT + "# layout 2/2 (pad 1)\n" + REPORT.replace("| 7a |", "| 7z |")
        with tempfile.TemporaryDirectory() as d:
            r, o = os.path.join(d, "r.md"), os.path.join(d, "o.json")
            with open(r, "w") as f:
                f.write(text)
            self.assertEqual(v.main(["parse", r, "--out", o, "--expect", "7a"]), 2)

    def test_layout_swing_is_not_reported(self):
        # The same build: the slow layouts are others, up to 80% apart, so the
        # median moves 50% while the best does not.
        code, s = self.run_cmp(layout_results(100.0, 165.0, 170.0, 180.0, 105.0),
                               layout_results(102.0, 100.0, 110.0, 180.0, 115.0))
        self.assertEqual(code, 0)
        self.assertIn("| ok (layout) |", s)
        self.assertNotIn("REGRESSED", s)

    def test_one_fast_layout_in_the_baseline_is_not_reported(self):
        # The best moves 60%, the median does not.
        code, s = self.run_cmp(layout_results(160.0, 162.0, 165.0, 170.0, 175.0),
                               layout_results(100.0, 160.0, 165.0, 170.0, 175.0))
        self.assertEqual(code, 0)
        self.assertIn("| ok (layout) |", s)

    def test_slowdown_in_every_layout_is_reported(self):
        base = (100.0, 130.0, 110.0, 150.0, 120.0)
        code, s = self.run_cmp(layout_results(*(x * 1.5 for x in base)), layout_results(*base))
        self.assertEqual(code, 1)
        self.assertIn("REGRESSED", s)
        self.assertIn("+50%", s)

    def test_slow_runner_during_one_layout_cancels(self):
        cur = layout_results(100.0, 100.0, 100.0)
        cur["rows"]["7a"]["layouts"][0] = {"bt_ns": 300.0, "ex_ns": 300.0}
        code, s = self.run_cmp(cur, layout_results(100.0, 100.0, 100.0))
        self.assertEqual(code, 0)
        self.assertNotIn("| ok (layout) |", s)

    def test_baseline_from_one_layout_is_its_own_best_and_median(self):
        old = results(**{"7a": 100.0})
        self.assertEqual(self.run_cmp(layout_results(90.0, 120.0, 130.0), old)[0], 0)
        self.assertEqual(self.run_cmp(layout_results(150.0, 160.0, 170.0), old)[0], 1)


class Confirm(unittest.TestCase):
    """Two measurements (BT-4853): a row fails only when both are over the threshold."""

    def run_confirm(self, first, second, base, threshold=25.0):
        with tempfile.TemporaryDirectory() as d:
            paths = {}
            for name, data in (("first", first), ("second", second), ("base", base)):
                paths[name] = os.path.join(d, name + ".json")
                json.dump(data, open(paths[name], "w"))
            merged = os.path.join(d, "merged.json")
            code = v.main(["confirm", paths["second"], "--first", paths["first"],
                           "--baseline", paths["base"], "--threshold", str(threshold),
                           "--summary", os.path.join(d, "s.md"), "--merged-out", merged])
            return code, open(os.path.join(d, "s.md")).read(), json.load(open(merged))

    def test_over_in_both_fails(self):
        base = results(**{"7a": 100.0, "7b": 100.0})
        code, s, merged = self.run_confirm(results(**{"7a": 140.0, "7b": 100.0}),
                                           results(**{"7a": 130.0, "7b": 100.0}), base)
        self.assertEqual(code, 1)
        self.assertIn("FAIL (confirmed in both measurements):** 7a", s)
        self.assertNotIn("Not confirmed", s)

    def test_over_in_first_only_passes_and_is_reported(self):
        base = results(**{"7a": 100.0, "7b": 100.0})
        code, s, _ = self.run_confirm(results(**{"7a": 140.0, "7b": 100.0}),
                                      results(**{"7a": 110.0, "7b": 100.0}), base)
        self.assertEqual(code, 0)
        self.assertIn("Not confirmed:** 7a", s)
        self.assertIn("PASS", s)

    def test_over_in_neither_passes(self):
        base = results(**{"7a": 100.0})
        code, s, merged = self.run_confirm(results(**{"7a": 110.0}), results(**{"7a": 105.0}), base)
        self.assertEqual(code, 0)
        self.assertNotIn("Not confirmed", s)
        self.assertEqual(merged["rows"]["7a"]["bt_ns"], 110.0)
        self.assertNotIn("held_at_baseline", merged["meta"])

    def test_only_the_confirmed_row_fails(self):
        base = results(**{"7a": 100.0, "7b": 100.0})
        code, s, _ = self.run_confirm(results(**{"7a": 150.0, "7b": 150.0}),
                                      results(**{"7a": 150.0, "7b": 100.0}), base)
        self.assertEqual(code, 1)
        self.assertIn("confirmed in both measurements):** 7a.", s)
        self.assertIn("Not confirmed:** 7b", s)

    def test_unconfirmed_row_keeps_baseline_figures(self):
        # A slow drift must not ratchet the baseline up: 7a passes tonight only
        # because it was not confirmed, so the stored 7a stays at the old figure.
        base = results(**{"7a": 100.0, "7b": 100.0})
        first = results(**{"7a": 140.0, "7b": 105.0})
        code, _, merged = self.run_confirm(first, results(**{"7a": 110.0, "7b": 105.0}), base)
        self.assertEqual(code, 0)
        self.assertEqual(merged["rows"]["7a"]["bt_ns"], 100.0)
        self.assertEqual(merged["rows"]["7b"]["bt_ns"], 105.0)
        self.assertEqual(merged["meta"]["held_at_baseline"], "7a")

    def test_row_missing_in_both_is_confirmed(self):
        base = results(**{"7a": 100.0, "7b": 100.0})
        code, s, _ = self.run_confirm(results(**{"7a": 100.0}), results(**{"7a": 100.0}), base)
        self.assertEqual(code, 1)
        self.assertIn("7b", s)

    def test_row_missing_in_first_only_keeps_baseline_row(self):
        base = results(**{"7a": 100.0, "7b": 100.0})
        code, _, merged = self.run_confirm(results(**{"7a": 100.0}),
                                           results(**{"7a": 100.0, "7b": 100.0}), base)
        self.assertEqual(code, 0)
        self.assertEqual(merged["rows"]["7b"]["bt_ns"], 100.0)


# Row 7c on the nightly runners, 2026-12-23 to 2026-12-26: (best, median) BT/EX
# of eight stored nights, oldest first, then the two measurements of the night
# that failed. Its code is the same in all of them: the last stored night and
# the one before it are one commit (ab4c30977).
CAST_NIGHTS = [(2.11, 2.33), (2.84, 3.62), (2.43, 2.83), (3.06, 3.17),
               (2.99, 3.14), (3.01, 3.31), (3.03, 3.17), (1.73, 1.91)]
CAST_FAILED = [(2.89, 3.16), (2.61, 2.96)]


def night(best, median, row="7c"):
    """A night whose row has this best and median BT/EX, over three layouts."""
    data = layout_results(best * 100, median * 100, median * 110)
    return {"meta": data["meta"], "rows": {row: data["rows"]["7a"]}}


class Baseline(unittest.TestCase):
    """The baseline is the median of several nights, not one of them."""

    THRESHOLD = v.THRESHOLD_DEFAULT

    def newest_first(self):
        return [night(*x) for x in reversed(CAST_NIGHTS)][:7]

    def test_one_lucky_night_does_not_make_a_regression(self):
        lucky = night(*CAST_NIGHTS[-1])
        pooled = v.pool_baselines(self.newest_first())
        for figures in CAST_FAILED:
            self.assertEqual(v.compare(night(*figures), lucky, self.THRESHOLD)[1], ["7c"])
            self.assertEqual(v.compare(night(*figures), pooled, self.THRESHOLD)[1], [])

    def test_a_slowdown_on_an_ordinary_runner_is_still_reported(self):
        pooled = v.pool_baselines(self.newest_first())
        for best, median in CAST_FAILED:
            slower = night(best * 1.6, median * 1.6)
            self.assertEqual(v.compare(slower, pooled, self.THRESHOLD)[1], ["7c"])

    def test_one_slow_night_does_not_hide_a_slowdown(self):
        nights = [results(**{"7a": x}) for x in (200.0, 100.0, 100.0)]
        self.assertEqual(v.compare(results(**{"7a": 150.0}), nights[0], 35.0)[1], [])
        self.assertEqual(v.compare(results(**{"7a": 150.0}), v.pool_baselines(nights), 35.0)[1], ["7a"])

    def test_best_and_median_are_pooled_apart(self):
        pooled = v.pool_baselines([night(1.0, 5.0), night(2.0, 3.0), night(3.0, 4.0)])
        best, median = (v.stats(pooled["rows"]["7c"])[k][1] for k in ("best", "median"))
        self.assertAlmostEqual(best, 2.0)
        self.assertAlmostEqual(median, 4.0)

    def test_one_night_is_itself_and_none_is_no_baseline(self):
        one = results(**{"7a": 100.0})
        self.assertEqual(v.stats(v.pool_baselines([one])["rows"]["7a"]), v.stats(one["rows"]["7a"]))
        self.assertIsNone(v.pool_baselines([]))

    def test_the_rows_are_those_of_the_newest_night(self):
        pooled = v.pool_baselines([results(**{"7a": 1.0, "new": 1.0}), results(**{"7a": 1.0, "retired": 1.0})])
        self.assertEqual(sorted(pooled["rows"]), ["7a", "new"])

    def test_an_unconfirmed_row_is_stored_at_the_pooled_figures_and_pools_again(self):
        nights = [results(**{"7a": x}) for x in (100.0, 120.0, 110.0)]
        with tempfile.TemporaryDirectory() as d:
            paths = {}
            for name, data in (("first", results(**{"7a": 200.0})), ("second", results(**{"7a": 112.0})),
                               *((f"n{i}", n) for i, n in enumerate(nights))):
                paths[name] = os.path.join(d, name + ".json")
                with open(paths[name], "w") as f:
                    json.dump(data, f)
            merged = os.path.join(d, "merged.json")
            code = v.main(["confirm", paths["second"], "--first", paths["first"],
                           "--baseline", paths["n0"], paths["n1"], paths["n2"], "--merged-out", merged])
            stored = v.load(merged)
        self.assertEqual(code, 0)
        self.assertEqual(v.stats(stored["rows"]["7a"])["best"], (110.0, 1.1))
        again = v.pool_baselines([stored, *nights])
        self.assertAlmostEqual(v.stats(again["rows"]["7a"])["median"][1], 1.1)

    def test_too_few_nights_are_reported_and_not_gated(self):
        for nights, over in ((1, ""), (2, ""), (3, "7a\n")):
            with tempfile.TemporaryDirectory() as d:
                cur, out, summary = (os.path.join(d, n) for n in ("c.json", "over.txt", "s.md"))
                bases = [os.path.join(d, f"{i}.json") for i in range(nights)]
                for path, ns in [(cur, 200.0), *((b, 100.0) for b in bases)]:
                    with open(path, "w") as f:
                        json.dump(results(**{"7a": ns}), f)
                self.assertEqual(v.main(["compare", cur, "--baseline", *bases, "--min-nights", "3",
                                         "--defer", "--over-out", out, "--summary", summary]), 0)
                with open(out) as f, open(summary) as g:
                    self.assertEqual(f.read(), over)
                    text = g.read()
            self.assertEqual("REGRESSED" in text, nights == 3)
            self.assertEqual(f"over, not gated ({nights} of 3 nights)" in text, nights < 3)

    def test_a_row_newer_than_the_others_is_not_gated_alone(self):
        old = results(**{"7a": 100.0})
        pooled = v.pool_baselines([results(**{"7a": 100.0, "new": 100.0}), old, old])
        slow = results(**{"7a": 200.0, "new": 200.0})
        self.assertEqual(v.compare(slow, pooled, 35.0, 3)[1], ["7a"])
        self.assertEqual(v.confirm_rows(slow, slow, pooled, 35.0, 3)[0], ["7a"])

    def test_a_missing_row_fails_whatever_the_number_of_nights(self):
        pooled = v.pool_baselines([results(**{"7a": 100.0, "7b": 100.0})])
        self.assertEqual(v.compare(results(**{"7a": 100.0}), pooled, 35.0, 3)[1], ["7b"])

    def test_a_row_without_a_control_stays_ungated(self):
        nights = [results(**{"0": 0.0}), results(**{"0": 0.0})]
        for n in nights:
            n["rows"]["0"]["ex_ns"] = 0.0
        self.assertEqual(v.compare(nights[0], v.pool_baselines(nights), 35.0)[1], [])


class Defer(unittest.TestCase):
    def test_defer_reports_but_exits_zero_and_lists_rows(self):
        with tempfile.TemporaryDirectory() as d:
            c, b, o, s = (os.path.join(d, n) for n in ("c.json", "b.json", "o.txt", "s.md"))
            json.dump(results(**{"7a": 150.0, "7b": 100.0}), open(c, "w"))
            json.dump(results(**{"7a": 100.0, "7b": 100.0}), open(b, "w"))
            code = v.main(["compare", c, "--baseline", b, "--threshold", "25", "--defer",
                           "--over-out", o, "--summary", s])
            self.assertEqual(code, 0)
            self.assertEqual(open(o).read(), "7a\n")
            self.assertIn("OVER THE THRESHOLD", open(s).read())

    def test_defer_with_nothing_over_writes_an_empty_file(self):
        with tempfile.TemporaryDirectory() as d:
            c, b, o = (os.path.join(d, n) for n in ("c.json", "b.json", "o.txt"))
            json.dump(results(**{"7a": 100.0}), open(c, "w"))
            json.dump(results(**{"7a": 100.0}), open(b, "w"))
            self.assertEqual(v.main(["compare", c, "--baseline", b, "--defer", "--over-out", o]), 0)
            self.assertEqual(open(o).read(), "")


if __name__ == "__main__":
    unittest.main()
