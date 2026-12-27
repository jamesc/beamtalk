# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.otp_window_green (ported from test_otp_window_green.py, BT-6082), and that the workflows name their jobs as it expects."""

import contextlib
import io
import os
import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest import mock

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
        for s in ("beam", "runtime"):  # Dialyzer is a step of test-beam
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


SHA = "a" * 40
NOT_GREEN_ANYWHERE = (f"{SHA}: not green for: beam on OTP 28, runtime on OTP 28, dialyzer on OTP 28, "
                      "beam on OTP 29, runtime on OTP 29, dialyzer on OTP 29\n")
NOT_GREEN_ON_28 = f"{SHA}: not green for: beam on OTP 28, runtime on OTP 28, dialyzer on OTP 28\n"


def wf_run(workflow, run_id, event="push", status="completed", conclusion="success"):
    return {"id": run_id, "path": f".github/workflows/{workflow}", "event": event, "status": status,
            "conclusion": conclusion}


class OtpWindowCommand(unittest.TestCase):
    """`otp_window_green.main` against a fake `gh` and a window of OTP 28 and 29: stdout, exit code and $GITHUB_OUTPUT (BT-6342)."""

    def drive(self, runs, jobs_by_run):
        """`jobs_by_run` None makes every `gh` call fail."""
        def fake_gh(*args):
            if jobs_by_run is None:
                raise subprocess.CalledProcessError(1, ["gh"], stderr="boom")
            if args[0].endswith("/actions/runs"):
                return {"workflow_runs": runs}
            return {"jobs": jobs_by_run[int(args[0].split("/")[-2])]}

        with tempfile.TemporaryDirectory() as d:
            toml, github_output = os.path.join(d, "otp-support.toml"), os.path.join(d, "out")
            Path(toml).write_text("min-major = 28\nmax-major = 29\n")
            out = io.StringIO()
            with mock.patch.object(g, "gh", fake_gh), mock.patch.dict(os.environ, {"GITHUB_OUTPUT": github_output}), \
                    contextlib.redirect_stdout(out):
                code = g.main(["otp-window-green", "o/r", SHA, toml])
            return code, out.getvalue(), Path(github_output).read_text()

    def assertDrive(self, runs, jobs_by_run, green, stdout, ci_passed=False):
        """`ci_passed`: a green ci.yml run is among `runs`, so the warning about its absence is not printed."""
        warning = "" if ci_passed or jobs_by_run is None else g.NO_CI_RUN.format(sha=SHA) + "\n"
        self.assertEqual(self.drive(runs, jobs_by_run), (0, warning + stdout, f"green={green}\n"))

    def test_a_push_run_a_newer_merge_replaced_is_not_a_tested_commit(self):
        # It ends as `cancelled` with no job: the warning says how to test the commit.
        self.assertDrive([wf_run("ci.yml", 1, conclusion="cancelled")], {1: []}, "false", NOT_GREEN_ANYWHERE)
        self.assertIn("gh workflow run ci.yml --ref", g.NO_CI_RUN)

    def test_every_suite_green_on_both_majors_from_one_run(self):
        self.assertDrive([wf_run("otp-window.yml", 1)], {1: all_jobs([28, 29])}, "true",
                         f"{SHA}: every suite is green on OTP 28, 29\n")

    def test_the_window_can_be_assembled_from_two_runs(self):
        runs = [wf_run("ci.yml", 1), wf_run("nightly.yml", 2)]
        jobs = {1: all_jobs([29], prefix="test"), 2: all_jobs([28], prefix="nightly / otp-window")}
        self.assertDrive(runs, jobs, "true", f"{SHA}: every suite is green on OTP 28, 29\n", ci_passed=True)

    def test_a_red_leg_is_named(self):
        self.assertDrive([wf_run("otp-window.yml", 1)], {1: all_jobs([28, 29], dialyzer28="failure")}, "false",
                         f"{SHA}: not green for: dialyzer on OTP 28\n")

    def test_a_push_run_alone_leaves_the_older_major_unproven(self):
        self.assertDrive([wf_run("ci.yml", 1)], {1: all_jobs([29], prefix="test")}, "false", NOT_GREEN_ON_28,
                         ci_passed=True)

    def test_runs_that_do_not_count_prove_nothing(self):
        every_leg = {1: all_jobs([28, 29], prefix="test")}
        cases = {
            "a pull request run": wf_run("ci.yml", 1, event="pull_request"),
            "a run still in progress": wf_run("ci.yml", 1, status="in_progress"),
            "a run of another workflow": wf_run("release.yml", 1),
        }
        for name, run in cases.items():
            with self.subTest(name):
                self.assertDrive([run], every_leg, "false", NOT_GREEN_ANYWHERE)

    def test_no_runs_at_all_is_not_green_anywhere(self):
        self.assertDrive([], {}, "false", NOT_GREEN_ANYWHERE)

    def test_runs_that_cannot_be_read_warn_and_count_as_not_green_and_still_exit_zero(self):
        # Python 3.15 words the message without the inner quotes, so ask Python for it.
        failed = subprocess.CalledProcessError(1, ["gh"])
        self.assertDrive([], None, "false",
                         f"::warning::cannot read the runs of {SHA}: {failed}; "
                         f"treating the window as not green\n{NOT_GREEN_ANYWHERE}")


if __name__ == "__main__":
    unittest.main()
