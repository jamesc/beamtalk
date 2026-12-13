# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.otp_window_green (ported from test_otp_window_green.py, BT-6082), and that the workflows name their jobs as it expects."""

import unittest
from pathlib import Path

from ci_tool import otp_window_green as g

ROOT = Path(__file__).resolve().parents[4]


def job(name, conclusion="success"):
    return {"name": name, "conclusion": conclusion}


def all_jobs(majors, prefix="otp-window", **override):
    return [
        job(f"{prefix}-{s} ({o})", override.get(f"{s}{o}", "success"))
        for o in majors
        for s in g.SUITES
    ]


class Cells(unittest.TestCase):
    def test_every_suite_on_every_major_is_green(self):
        self.assertEqual(g.missing([28, 29], g.green_cells(all_jobs([28, 29]))), [])

    def test_a_failed_leg_is_missing(self):
        jobs = all_jobs([28, 29], dialyzer28="failure")
        self.assertEqual(g.missing([28, 29], g.green_cells(jobs)), [("dialyzer", 28)])

    def test_skipped_and_cancelled_are_not_green(self):
        jobs = all_jobs([28, 29], runtime29="skipped", beam28="cancelled")
        self.assertEqual(g.missing([28, 29], g.green_cells(jobs)), [("beam", 28), ("runtime", 29)])

    def test_push_run_covers_only_the_newest(self):
        # What a push to main runs: test-<suite> (29) only.
        push = all_jobs([29], prefix="test")
        self.assertEqual(
            g.missing([28, 29], g.green_cells(push)),
            [("beam", 28), ("runtime", 28), ("dialyzer", 28)],
        )

    def test_runs_of_one_commit_add_up(self):
        jobs = all_jobs([29], prefix="test") + all_jobs([28])
        self.assertEqual(g.missing([28, 29], g.green_cells(jobs)), [])

    def test_a_reusable_workflow_caller_prefix(self):
        jobs = [job(f"otp-window / otp-window-{s} ({o})") for o in (28, 29) for s in g.SUITES]
        self.assertEqual(g.missing([28, 29], g.green_cells(jobs)), [])

    def test_unrelated_jobs_do_not_count(self):
        jobs = [job("test-rust (1)"), job("test-beam"), job("otp-matrix"), job("macos (rust)")]
        self.assertEqual(g.green_cells(jobs), set())

    def test_a_missing_suite_with_no_jobs_at_all(self):
        self.assertEqual(len(g.missing([28, 29], set())), 6)


class Runs(unittest.TestCase):
    def run_(self, path, event="push", status="completed"):
        return {"path": path, "event": event, "status": status}

    def test_counted_workflows(self):
        for wf in ("ci.yml", "nightly.yml", "otp-window.yml"):
            self.assertTrue(g.counts(self.run_(f".github/workflows/{wf}")))

    def test_a_pull_request_run_never_counts(self):
        self.assertFalse(g.counts(self.run_(".github/workflows/ci.yml", event="pull_request")))

    def test_an_unfinished_or_other_run_does_not(self):
        self.assertFalse(g.counts(self.run_(".github/workflows/ci.yml", status="in_progress")))
        self.assertFalse(g.counts(self.run_(".github/workflows/coverage.yml")))

    def test_path_with_a_ref_suffix(self):
        self.assertTrue(g.counts(self.run_(".github/workflows/nightly.yml@refs/heads/main")))


class Window(unittest.TestCase):
    def test_reads_the_declared_window(self):
        majors = g.window(ROOT / "otp-support.toml")
        self.assertEqual(majors, sorted(set(majors)))
        self.assertGreaterEqual(len(majors), 2)


class WorkflowsMatch(unittest.TestCase):
    """The job names the gate looks for are the ones the workflows produce."""

    def jobs(self, name):
        import yaml

        return yaml.safe_load((ROOT / ".github/workflows" / name).read_text())["jobs"]

    def test_ci_jobs_are_named_for_their_matrix_leg(self):
        jobs = self.jobs("ci.yml")
        for s in g.SUITES:
            j = jobs[f"test-{s}"]
            self.assertNotIn("name", j, "a custom name would break the `test-<suite> (<otp>)` default")
            self.assertIn("otp", j["strategy"]["matrix"])

    def test_the_window_workflow_names_its_legs(self):
        jobs = self.jobs("otp-window.yml")
        for s in g.SUITES:
            self.assertEqual(jobs[f"otp-window-{s}"]["name"], f"otp-window-{s} (${{{{ matrix.otp }}}})")

    def test_nightly_and_release_call_the_window_workflow(self):
        for wf in ("nightly.yml", "release.yml"):
            self.assertEqual(self.jobs(wf)["otp-window"]["uses"], "./.github/workflows/otp-window.yml")

    def test_publish_nightly_waits_for_the_window(self):
        self.assertIn("otp-window", self.jobs("nightly.yml")["publish-nightly"]["needs"])


if __name__ == "__main__":
    unittest.main()
