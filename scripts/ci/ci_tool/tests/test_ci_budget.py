# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.ci_budget (BT-6087): the median, the threshold, the paging, recorded API responses, and ci.yml's timeouts against the budgets file."""

import copy
import json
import tempfile
import unittest
from pathlib import Path
from unittest import mock

from ci_tool import ci_budget as b
from ci_tool import core

FIXTURE = Path(__file__).parent / "fixtures/ci_budget/recorded.json"
RECORDED = json.loads(FIXTURE.read_text(encoding="utf-8"))
# What the recording holds: two first-attempt code runs and a re-run (attempt 2); a third code run is added below.
CODE_RUNS = [49132267199, 49131674430, 49128337062]
RERUN = 49132321912


class FakeApi:
    """Serves the recorded runs and jobs the way the REST API pages them, and logs every request."""

    def __init__(self, runs, jobs):
        self.runs, self.jobs, self.requests = runs, jobs, []

    def __call__(self, path, params):
        self.requests.append((path, dict(params)))
        per, page = params["per_page"], params["page"]
        window = slice((page - 1) * per, page * per)
        if path.endswith("/runs"):
            return {"workflow_runs": self.runs[window]}
        run_id = path.split("/")[-2]
        return {"jobs": self.jobs[run_id][window]}


def recorded_api():
    return FakeApi(copy.deepcopy(RECORDED["runs"]), copy.deepcopy(RECORDED["jobs"]))


class Statistics(unittest.TestCase):
    def test_median_of_odd_and_even_counts(self):
        self.assertEqual(b.median([5, 1, 3]), 3)
        self.assertEqual(b.median([4, 1, 3, 2]), 2.5)

    def test_median_of_nothing_is_an_error(self):
        with self.assertRaises(ValueError):
            b.median([])

    def test_percentile_is_nearest_rank(self):
        values = list(range(1, 21))  # 20 values: p90 is the 18th
        self.assertEqual(b.percentile(values, 90), 18)
        self.assertEqual(b.percentile([7], 90), 7)
        self.assertEqual(b.percentile(values, 100), 20)

    def test_job_family_drops_the_matrix_suffix(self):
        self.assertEqual(b.job_family("test-rust (3)"), "test-rust")
        self.assertEqual(b.job_family("test-beam (29)"), "test-beam")
        self.assertEqual(b.job_family("lint"), "lint")


class Threshold(unittest.TestCase):
    def test_at_or_under_target_is_ok(self):
        self.assertEqual(b.status(14.0, 14.0, 10), ("ok", False))
        self.assertEqual(b.status(10.0, 14.0, 10), ("ok", False))

    def test_over_target_within_tolerance_warns_but_passes(self):
        text, fails = b.status(15.0, 14.0, 10)  # +7%
        self.assertFalse(fails)
        self.assertIn("+7%", text)

    def test_exactly_the_tolerance_passes_and_past_it_fails(self):
        self.assertFalse(b.status(15.4, 14.0, 10)[1])  # +10.0%
        text, fails = b.status(15.6, 14.0, 10)  # the issue's example: +11%
        self.assertEqual((text, fails), ("OVER (+11%)", True))

    def test_render_reports_a_failure_per_median_over_tolerance(self):
        budget = {"targets": {"wall_clock_minutes": 14.0, "runner_minutes": 78.0, "tolerance_pct": 10},
                  "jobs": {"test-rust": {"budget": 6.0}}}
        stat = {"id": 1, "started": "2026-12-20T10:00:00Z", "wall": 15.6, "queue": 2.0, "runner": 73.2,
                "jobs": {"test-rust (2)": 9.8, "lint": 3.0}}
        lines, failures = b.render([stat], budget)
        self.assertEqual(failures, ["PR wall-clock median is 11% over target."])
        text = "\n".join(lines)
        self.assertIn("slowest job: test-rust (2)  9.8 min  (budget 6)", text)
        self.assertIn("runner-minutes", text)
        self.assertIn("over budget", text)
        stat["runner"] = 90.0
        self.assertEqual(len(b.render([stat], budget)[1]), 2)


def job(name, created, started, completed, conclusion="success"):
    """A job with its three stamps given as minutes after 10:00."""
    stamp = "2026-12-29T10:{:02d}:00Z".format
    return {"name": name, "conclusion": conclusion, "created_at": stamp(created), "started_at": stamp(started),
            "completed_at": stamp(completed)}


class Waiting(unittest.TestCase):
    """BT-6158: how much of a run's wall-clock was waiting for a runner."""

    RUN = [
        job("changes", 0, 1, 2),                  # waited 1
        job("build", 2, 4, 7),                    # beside the chain: ended before build-rust-tests
        job("build-rust-tests", 2, 5, 10),        # waited 3
        job("lint", 2, 20, 21),                   # waited 18, but nothing waited for it
        job("test-rust (1)", 10, 11, 18),
        job("test-rust (2)", 10, 16, 23),         # waited 6, ends last
        job("test-corpus", 2, 2, 2, "skipped"),
        job("ci-ok", 23, 25, 26),                 # waited 2
    ]

    def test_only_the_waits_of_the_chain_that_ended_last_count(self):
        self.assertAlmostEqual(b.queue_minutes(self.RUN), 1 + 3 + 6 + 2)

    def test_the_order_of_the_jobs_does_not_matter(self):
        self.assertAlmostEqual(b.queue_minutes(self.RUN[::-1]), 12)

    def test_a_run_that_never_waited(self):
        self.assertEqual(b.queue_minutes([job("changes", 0, 0, 1), job("test-rust (1)", 1, 1, 9)]), 0)

    def test_a_job_created_a_moment_before_its_predecessor_ended(self):
        first, last = job("build", 0, 3, 8), job("test-rust (1)", 8, 9, 15)
        last["created_at"] = "2026-12-29T10:07:58Z"
        self.assertAlmostEqual(b.queue_minutes([first, last]), 3 + 1 + 2 / 60)

    def test_the_report_shows_both_parts_and_the_verdict_stays_on_the_whole(self):
        budget = {"targets": {"wall_clock_minutes": 14.0, "runner_minutes": 78.0, "tolerance_pct": 10}, "jobs": {}}
        stat = {"id": 1, "started": "2026-12-29T10:00:00Z", "wall": 26.0, "queue": 12.0, "runner": 70.0, "jobs": {"lint": 3.0}}
        lines, failures = b.render([stat], budget)
        text = "\n".join(lines)
        self.assertRegex(text, r"waiting for runners +12\.0")
        self.assertRegex(text, r"without waiting +14\.0")
        self.assertEqual(failures, ["PR wall-clock median is 86% over target."])


class InterimTarget(unittest.TestCase):
    """BT-6158: a dated interim wall-clock target the check fails against, beside the real one."""

    def budget(self, interim=20.0):
        targets = {"wall_clock_minutes": 14.0, "runner_minutes": 78.0, "tolerance_pct": 10,
                   "interim_ends": "BT-0000 lowers it to 16"}
        if interim is not None:
            targets["interim_wall_clock_minutes"] = interim
        return {"targets": targets, "jobs": {}}

    def stat(self, wall, runner=70.0):
        return {"id": 1, "started": "2026-12-15T10:00:00Z", "wall": wall, "queue": 2.0, "runner": runner, "jobs": {"lint": 3.0}}

    def test_a_median_within_the_interim_tolerance_is_green(self):
        lines, failures = b.render([self.stat(20.6)], self.budget())  # the figure measured on 2026-12-15
        self.assertEqual(failures, [])
        text = "\n".join(lines)
        self.assertIn("wall-clock (interim)", text)
        self.assertIn("over, within 10% (+3%)", text)

    def test_a_median_past_the_interim_tolerance_fails_and_names_both_targets(self):
        lines, failures = b.render([self.stat(22.2)], self.budget())  # +11% over 20
        self.assertEqual(len(failures), 1)
        self.assertIn("over the interim target (20 min; the real target is 14, 8.2 min away)", failures[0])
        self.assertTrue(any("wall-clock (interim)" in line and "OVER (+11%)" in line for line in lines))

    def test_the_report_prints_both_targets_the_distance_and_the_end_condition(self):
        lines, _ = b.render([self.stat(19.4)], self.budget())
        text = "\n".join(lines)
        self.assertIn("wall-clock (interim)", text)
        self.assertRegex(text, r"wall-clock \(real\) +19\.4 +14\.0 +5\.4 min to go \(\+39%\)")
        self.assertIn("interim ends: BT-0000 lowers it to 16", text)

    def test_a_regression_past_the_old_median_is_red(self):
        # "green when nothing has regressed, red when something has": 19.4 is green, a 4-minute slip is not
        self.assertEqual(b.render([self.stat(19.4)], self.budget())[1], [])
        self.assertNotEqual(b.render([self.stat(23.4)], self.budget())[1], [])

    def test_without_an_interim_the_real_target_decides(self):
        lines, failures = b.render([self.stat(20.6)], self.budget(interim=None))
        self.assertEqual(failures, ["PR wall-clock median is 47% over target."])
        self.assertIn("wall-clock (min)", "\n".join(lines))
        self.assertNotIn("(real)", "\n".join(lines))

    def test_meeting_the_real_target_says_the_interim_can_go(self):
        lines, failures = b.render([self.stat(13.0)], self.budget())
        self.assertEqual(failures, [])
        self.assertIn("met: the interim target can go", "\n".join(lines))

    def test_the_interim_does_not_touch_the_runner_minutes_target(self):
        failures = b.render([self.stat(10.0, runner=90.0)], self.budget())[1]
        self.assertEqual(failures, ["PR runner-minutes median is 15% over target."])

    def test_an_interim_below_the_real_target_is_refused(self):
        with self.assertRaises(ValueError):
            b.render([self.stat(10.0)], self.budget(interim=12.0))

    def test_run_fails_against_the_interim_value_from_the_file(self):
        """`run` over a budget file: the same recorded runs pass or fail as the interim moves."""
        runs = [self.stat(w) for w in (19.0, 20.6, 21.0)]  # median 20.6
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "budget.toml"
            for interim, expected in ((20.0, 0), (17.0, 1)):
                path.write_text("[targets]\nwall_clock_minutes = 14.0\nrunner_minutes = 78.0\ntolerance_pct = 10\n"
                                f"interim_wall_clock_minutes = {interim}\n[jobs]\n", encoding="utf-8")
                args = b.argparse.Namespace(repo="o/r", runs=3, budget=str(path))
                with mock.patch.object(b, "collect", return_value=runs), mock.patch.object(core, "out"), \
                        mock.patch.object(core, "err"):
                    self.assertEqual(b.run(args), expected, interim)

    def test_run_refuses_a_file_whose_interim_is_below_the_real_target(self):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "budget.toml"
            path.write_text("[targets]\nwall_clock_minutes = 14.0\nrunner_minutes = 78.0\ntolerance_pct = 10\n"
                            "interim_wall_clock_minutes = 12.0\n[jobs]\n", encoding="utf-8")
            with mock.patch.object(b, "collect") as collect, mock.patch.object(core, "err") as err:
                self.assertEqual(b.run(b.argparse.Namespace(repo="o/r", runs=3, budget=str(path))), core.EXIT_FAIL)
            collect.assert_not_called()
            self.assertIn("below the real target", err.call_args.args[0])


class Paging(unittest.TestCase):
    def test_paged_follows_pages_until_a_short_one(self):
        api = FakeApi([{"id": n} for n in range(7)], {})
        got = list(b.paged(api, "repos/x/actions/workflows/ci.yml/runs", "workflow_runs", {}, per_page=3))
        self.assertEqual([r["id"] for r in got], list(range(7)))
        self.assertEqual([p["page"] for _, p in api.requests], [1, 2, 3])
        self.assertTrue(all(p["per_page"] == 3 for _, p in api.requests))

    def test_a_full_last_page_asks_for_one_more(self):
        api = FakeApi([{"id": n} for n in range(6)], {})
        list(b.paged(api, "x/runs", "workflow_runs", {}, per_page=3))
        self.assertEqual([p["page"] for _, p in api.requests], [1, 2, 3])

    def test_paged_stops_at_max_pages(self):
        api = FakeApi([{"id": n} for n in range(100)], {})
        list(b.paged(api, "x/runs", "workflow_runs", {}, per_page=3, max_pages=2))
        self.assertEqual(len(api.requests), 2)

    def test_collect_pages_over_runs_to_find_enough_code_runs(self):
        api = recorded_api()
        stats = b.collect(api, "o/r", 3, per_page=1)
        # per_page=1: the re-run (not counted) sits on its own page, and every request names its page.
        self.assertEqual([s["id"] for s in stats], CODE_RUNS)
        run_pages = [p["page"] for path, p in api.requests if path.endswith("/runs")]
        self.assertEqual(run_pages, [1, 2, 3])
        self.assertTrue(all("page" in p and "per_page" in p for _, p in api.requests))

    def test_the_jobs_of_a_run_are_paged_too(self):
        api = recorded_api()
        b.collect(api, "o/r", 1, per_page=5)
        job_pages = [p["page"] for path, p in api.requests if path.endswith("/jobs")]
        self.assertGreater(len(job_pages), 1)
        self.assertEqual(job_pages, list(range(1, len(job_pages) + 1)))


class RecordedResponses(unittest.TestCase):
    def test_a_rerun_is_not_counted(self):
        stats = b.collect(recorded_api(), "o/r", 20)
        self.assertNotIn(RERUN, [s["id"] for s in stats])
        self.assertEqual([s["id"] for s in stats], CODE_RUNS)

    def test_a_docs_only_run_is_not_counted(self):
        api = recorded_api()
        docs = copy.deepcopy(api.runs[0])
        docs["id"] = 1
        api.runs.insert(0, docs)
        api.jobs["1"] = [dict(j, conclusion="skipped", started_at=j["completed_at"]) if j["name"].startswith("test-rust") else j
                         for j in api.jobs[str(CODE_RUNS[0])]]
        stats = b.collect(api, "o/r", 20)
        self.assertNotIn(1, [s["id"] for s in stats])

    def test_the_run_is_measured_from_its_recording(self):
        stats = {s["id"]: s for s in b.collect(recorded_api(), "o/r", 20)}
        s = stats[49132267199]  # run started 16:09:57, last updated 16:44:23
        self.assertAlmostEqual(s["wall"], 34 + 26 / 60, places=2)
        self.assertAlmostEqual(s["jobs"]["test-rust (1)"], 15 + 21 / 60, places=2)  # 16:22:50 .. 16:38:11
        self.assertNotIn("test-corpus", s["jobs"])  # skipped: no runner
        self.assertAlmostEqual(s["runner"], sum(s["jobs"].values()))
        self.assertGreater(s["queue"], 3.5)  # `changes` alone waited 3 min 31 s
        self.assertLess(s["queue"], s["wall"])

    def test_medians_over_the_recording(self):
        stats = b.collect(recorded_api(), "o/r", 20)
        self.assertEqual(len(stats), 3)
        self.assertEqual(b.median([s["wall"] for s in stats]), sorted(s["wall"] for s in stats)[1])

    def test_a_run_wanted_count_is_honoured(self):
        self.assertEqual(len(b.collect(recorded_api(), "o/r", 2)), 2)

    def test_run_exit_code_follows_the_threshold(self):
        stats = b.collect(recorded_api(), "o/r", 20)
        with tempfile.TemporaryDirectory() as d:
            for wall_target, expected in ((1000.0, 0), (14.0, 1)):
                path = Path(d) / "budget.toml"
                path.write_text(f"[targets]\nwall_clock_minutes = {wall_target}\nrunner_minutes = 1000.0\n"
                                "tolerance_pct = 10\n[jobs]\n", encoding="utf-8")
                _, failures = b.render(stats, b.load_budget(path))
                self.assertEqual(1 if failures else 0, expected)


class BudgetsFile(unittest.TestCase):
    """scripts/ci/ci-budget.toml against .github/workflows/ci.yml."""

    @classmethod
    def setUpClass(cls):
        cls.budget = b.load_budget()
        cls.jobs = core.load_ci_jobs(core.REPO_ROOT / core.CI_WORKFLOW)

    def test_targets_are_the_adr_numbers(self):
        t = self.budget["targets"]
        self.assertEqual((t["wall_clock_minutes"], t["runner_minutes"], t["tolerance_pct"]), (14.0, 78.0, 10))

    def test_the_pull_request_is_held_to_the_real_target(self):
        # Reached on 2026-12-26 (BT-6158). An interim target needs its own decision, and this test changed with it.
        self.assertEqual([k for k in self.budget["targets"] if k.startswith("interim")], [])

    def test_every_ci_job_with_a_timeout_has_a_budget_and_back(self):
        in_ci = {name for name, job in self.jobs.items() if "timeout-minutes" in job}
        self.assertEqual(sorted(in_ci ^ set(self.budget["jobs"])), [])

    def test_a_2x_job_times_out_at_twice_its_budget(self):
        for name, entry in self.budget["jobs"].items():
            self.assertIn(entry["timeout"], ("2x", "generous"), name)
            if entry["timeout"] == "2x":
                self.assertEqual(self.jobs[name]["timeout-minutes"], 2 * entry["budget"], name)

    def test_the_combined_beam_job_keeps_the_limits_of_the_two_jobs_it_was(self):
        limits = [s["timeout-minutes"] for s in self.jobs["test-beam"]["steps"] if "beam-suite" in s.get("uses", "")]
        self.assertEqual(limits, [12, 20])

    def test_a_job_of_a_called_workflow_is_measured_under_its_own_name(self):
        self.assertEqual(b.job_family("by-path / test-desktop"), "test-desktop")
        self.assertEqual(b.job_family("test-rust (3)"), "test-rust")

    def test_every_test_job_is_2x_or_says_why_not(self):
        for name in self.jobs:
            if name.startswith("test-"):
                entry = self.budget["jobs"][name]
                if entry["timeout"] != "2x":
                    self.assertTrue(entry.get("reason"), f"{name} is not 2x and gives no reason")

    def test_a_generous_timeout_is_not_tighter_than_its_budget(self):
        for name, entry in self.budget["jobs"].items():
            if entry["timeout"] == "generous":
                self.assertGreater(self.jobs[name]["timeout-minutes"], entry["budget"], name)


if __name__ == "__main__":
    unittest.main()
