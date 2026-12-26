# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.ci_ok (ported from test_ci_ok.py, BT-5086)."""

import unittest
from pathlib import Path

from ci_tool import ci_ok as c, core
from ci_tool.tests.cli_run import run_cli

JOBS = {
    "changes": {"outputs": {"code": "x"}},
    "lint": {"needs": "changes", "if": "needs.changes.outputs.code == 'true'"},
    "test-rust": {"needs": "changes", "if": "${{ !cancelled() && needs.changes.outputs.code != 'false' }}"},
    "otp-matrix": {"needs": "changes", "if": "needs.changes.outputs.code == 'true'"},
    "test-beam": {"needs": "otp-matrix"},
    "test-vscode": {"needs": "changes", "if": "needs.changes.outputs.vscode == 'true'"},
    "test-dialyzer": {"needs": ["changes", "otp-matrix"], "if": "needs.changes.outputs.runtime == 'true'"},
    "test-corpus": {
        "needs": "changes",
        "if": "github.event_name == 'merge_group' && needs.changes.outputs.corpus == 'true'",
    },
}
CODE_JOBS = [
    "lint", "test-rust", "otp-matrix", "test-beam", "test-vscode", "test-dialyzer", "test-corpus",
]


def needs(code="true", **results):
    n = {k.replace("_", "-"): {"result": v} for k, v in results.items()}
    n["changes"] = {"result": results.get("changes", "success"), "outputs": {"code": code}}
    return n


def all_ok(code="true", **override):
    base = {j.replace("-", "_"): "success" for j in CODE_JOBS}
    base.update(override)
    return needs(code, **base)


class Verdict(unittest.TestCase):
    def test_all_success(self):
        self.assertEqual(c.verdict(all_ok(), JOBS), [])

    def test_path_gated_skip_is_fine_on_a_code_pr(self):
        self.assertEqual(c.verdict(all_ok(test_vscode="skipped", test_dialyzer="skipped"), JOBS), [])

    def test_corpus_skip_is_fine_but_a_corpus_failure_is_not(self):
        # BT-5915: a PR (or a queue entry the gate does not match) skips it; a
        # failed run blocks ci-ok, so a corpus break cannot reach main.
        self.assertEqual(c.verdict(all_ok(test_corpus="skipped"), JOBS), [])
        for bad in ("failure", "cancelled"):
            self.assertEqual(c.verdict(all_ok(test_corpus=bad), JOBS), [f"test-corpus: {bad}"])

    def test_failure_and_cancelled_fail(self):
        for bad in ("failure", "cancelled"):
            self.assertEqual(c.verdict(all_ok(lint=bad), JOBS), [f"lint: {bad}"])

    def test_code_job_skipped_while_code_is_true_fails(self):
        n = all_ok(lint="skipped", test_rust="skipped", otp_matrix="skipped", test_beam="skipped")
        self.assertEqual(
            c.verdict(n, JOBS),
            ["lint: skipped", "otp-matrix: skipped", "test-beam: skipped", "test-rust: skipped"],
        )

    def test_docs_only_pr_skips_every_code_job(self):
        n = needs("false", **{j.replace("-", "_"): "skipped" for j in CODE_JOBS})
        self.assertEqual(c.verdict(n, JOBS), [])

    def test_docs_only_pr_still_fails_on_a_failed_job(self):
        n = needs("false", **{j.replace("-", "_"): "skipped" for j in CODE_JOBS})
        n["lint"]["result"] = "failure"
        self.assertEqual(c.verdict(n, JOBS), ["lint: failure"])

    def test_skips_after_failed_changes_fail(self):
        n = needs("false", changes="failure", **{j.replace("-", "_"): "skipped" for j in CODE_JOBS})
        self.assertEqual(c.verdict(n, JOBS)[0], "changes: failure")
        self.assertEqual(len(c.verdict(n, JOBS)), 1 + len(CODE_JOBS))

    def test_missing_code_output_is_treated_as_code(self):
        n = all_ok(lint="skipped")
        del n["changes"]["outputs"]
        self.assertEqual(c.verdict(n, JOBS), ["lint: skipped"])


class Structure(unittest.TestCase):
    def ok_job(self, extra=()):
        return {"if": "${{ always() }}", "needs": list(JOBS) + list(extra)}

    def test_missing_job(self):
        self.assertEqual(c.structure(JOBS), ["no `ci-ok` job"])

    def test_needs_every_job_and_always(self):
        jobs = dict(JOBS, **{"ci-ok": self.ok_job()})
        self.assertEqual(c.structure(jobs), [])
        jobs["ci-ok"]["needs"].remove("test-beam")
        self.assertEqual(c.structure(jobs), ["ci-ok does not need: test-beam"])
        jobs["ci-ok"]["needs"].append("test-beam")
        jobs["ci-ok"]["if"] = None
        self.assertEqual(len(c.structure(jobs)), 1)

    def test_ungated_job_is_reported(self):
        jobs = dict(JOBS, extra={"runs-on": "x"}, **{"ci-ok": self.ok_job(["extra"])})
        self.assertEqual(c.structure(jobs), ["extra is not gated on a `changes` output (it would run on docs-only PRs)"])

    def test_changes_must_emit_code(self):
        jobs = dict(JOBS, **{"ci-ok": self.ok_job()})
        jobs["changes"] = {}
        self.assertEqual(c.structure(jobs), ["`changes` must emit a `code` output"])

    def test_a_called_workflow_cannot_hide_a_skipped_job(self):
        desktop = "needs.changes.outputs.desktop == 'true'"
        core_diff = "github.event_name == 'pull_request' && needs.changes.outputs.core == 'true'"
        call = {"needs": "changes", "if": f"{desktop} ||\n ({core_diff})",
                "with": {"desktop": "${{ %s }}" % desktop, "core": "${{ %s }}" % core_diff}}
        inner = {"app": {"if": "inputs.desktop"}, "diff": {"if": "inputs.core"}}
        self.assertEqual(c.called_problems("by-path", call, inner), [])
        self.assertEqual(len(c.called_problems("by-path", {**call, "if": desktop}, inner)), 1)  # not called for `core`
        for condition in (None, "inputs.typo", "inputs.desktop && false", desktop):
            with self.subTest(condition):
                self.assertEqual(len(c.called_problems("by-path", call, {**inner, "app": {"if": condition}})), 1)
        ungated = {**call, "with": {**call["with"], "desktop": True}}
        self.assertEqual(len(c.called_problems("by-path", ungated, inner)), 1)

    def test_real_workflow(self):
        path = core.REPO_ROOT / ".github/workflows/ci.yml"
        jobs = core.load_jobs(path)
        called = {name: inner for name, job in jobs.items() if (inner := core.called_jobs(path, job)) is not None}
        self.assertEqual({n: sorted(inner) for n, inner in called.items()},
                         {"by-path": ["core-diff-modes", "test-desktop", "test-macos-os"]})
        self.assertEqual(c.structure(jobs, called), [])

    def test_integration_halves_are_both_required_and_gated_alike(self):
        # BT-6077 (ADR 0159 step A): the integration suites run as two jobs.
        # Both must be needed by ci-ok and carry the same gate as each other, and
        # a skipped or failed half must be red on a code PR, so neither half can
        # be dropped or left ungated without this failing.
        jobs = core.load_jobs(core.REPO_ROOT / ".github/workflows/ci.yml")
        halves = ["test-integration-a", "test-integration-b"]
        self.assertNotIn("test-integration", jobs)
        for h in halves:
            self.assertIn(h, jobs)
            self.assertIn(h, c.needs_of(jobs["ci-ok"]))
        self.assertEqual(jobs[halves[0]].get("if"), jobs[halves[1]].get("if"))
        names = [j for j in jobs if j not in ("changes", "ci-ok")]
        code_pr = {j: {"result": "success"} for j in names}
        code_pr["changes"] = {"result": "success", "outputs": {"code": "true"}}
        for h in halves:
            for bad in ("skipped", "failure", "cancelled"):
                code_pr[h]["result"] = bad
                self.assertEqual(c.verdict(code_pr, jobs), [f"{h}: {bad}"])
            code_pr[h]["result"] = "success"

    def test_real_workflow_docs_only_is_green_and_code_job_skip_is_red(self):
        jobs = core.load_jobs(core.REPO_ROOT / ".github/workflows/ci.yml")
        names = [j for j in jobs if j not in ("changes", "ci-ok")]
        docs_only = {j: {"result": "skipped"} for j in names if j not in c.ALWAYS_RUN}
        docs_only.update({j: {"result": "success"} for j in c.ALWAYS_RUN})
        docs_only["changes"] = {"result": "success", "outputs": {"code": "false"}}
        self.assertEqual(c.verdict(docs_only, jobs), [])
        code_pr = {j: {"result": "success"} for j in names}
        code_pr["changes"] = {"result": "success", "outputs": {"code": "true"}}
        self.assertEqual(c.verdict(code_pr, jobs), [])
        code_pr["lint"]["result"] = "skipped"
        self.assertEqual(c.verdict(code_pr, jobs), ["lint: skipped"])
        code_pr["lint"]["result"] = "success"
        # BT-5915: the queue's corpus job is path-gated (skip ok) but must pass when it runs.
        code_pr["test-corpus"]["result"] = "skipped"
        self.assertEqual(c.verdict(code_pr, jobs), [])
        code_pr["test-corpus"]["result"] = "failure"
        self.assertEqual(c.verdict(code_pr, jobs), ["test-corpus: failure"])
        code_pr["test-corpus"]["result"] = "success"
        code_pr["lint"]["result"] = "skipped"
        # The docs checks run on a docs-only PR, so skipping them is red (BT-5137).
        docs_only["docs-checks"]["result"] = "skipped"
        self.assertEqual(c.verdict(docs_only, jobs), ["docs-checks: skipped"])


class BuildOnce(unittest.TestCase):
    """BT-6090 (ADR 0159 step B): `build`, and every job that tests a download needs it.

    BT-6158: `build-rust-tests` makes the nextest archive beside it, for the jobs that run it.
    """

    @classmethod
    def setUpClass(cls):
        cls.jobs = core.load_jobs(core.REPO_ROOT / ".github/workflows/ci.yml")
        cls.consumers = sorted(
            n for n, j in cls.jobs.items() if "build" in c.needs_of(j) and n not in ("ci-ok",)
        )
        cls.rust_consumers = [n for n in cls.consumers if "build-rust-tests" in c.needs_of(cls.jobs[n])]

    def test_build_is_needed_by_ci_ok_and_gated_on_code(self):
        for name in ("build", "build-rust-tests"):
            self.assertIn(name, c.needs_of(self.jobs["ci-ok"]))
            self.assertEqual(self.jobs[name]["if"], "needs.changes.outputs.code == 'true'")
            self.assertEqual(c.needs_of(self.jobs[name]), ["changes"])

    def test_the_jobs_that_test_a_download_are_the_expected_ones_and_ci_ok_needs_each(self):
        self.assertEqual(self.consumers, [
            "test-beam", "test-integration-a", "test-integration-b", "test-runtime", "test-rust",
        ])
        # The BEAM suites, the longest chain, do not wait for the Rust test targets.
        self.assertEqual(self.rust_consumers, ["test-integration-a", "test-integration-b", "test-rust"])
        for name in self.consumers:
            self.assertIn(name, c.needs_of(self.jobs["ci-ok"]), name)

    def test_a_consumer_is_skipped_by_a_failed_build_not_run_after_it(self):
        # A consumer's `if:` has no status function (`always()`, `!cancelled()`, `failure()`): GitHub
        # then adds the implicit `success()` over its `needs`, so a failed build skips it. With one
        # it would run, fail at the download, and bury the real failure.
        for name in self.consumers:
            self.assertNotRegex(str(self.jobs[name].get("if", "")), r"always\(\)|cancelled\(\)|failure\(\)", name)

    def test_a_failed_build_is_red_and_its_skipped_consumers_do_not_turn_it_green(self):
        names = [j for j in self.jobs if j not in ("changes", "ci-ok")]
        run = {j: {"result": "success"} for j in names}
        run["changes"] = {"result": "success", "outputs": {"code": "true"}}
        run["build"]["result"] = "failure"
        for name in self.consumers:
            run[name]["result"] = "skipped"
        red = ["build: failure"] + [f"{n}: skipped" for n in self.consumers]
        self.assertEqual(c.verdict(run, self.jobs), sorted(red))
        # Only the Rust test build failed: the BEAM suites ran, and the run is red all the same.
        half = {**run, "build": {"result": "success"}, "build-rust-tests": {"result": "failure"}}
        half.update({n: {"result": "skipped" if n in self.rust_consumers else "success"} for n in self.consumers})
        self.assertEqual(
            c.verdict(half, self.jobs),
            sorted(["build-rust-tests: failure"] + [f"{n}: skipped" for n in self.rust_consumers]),
        )
        # A cancelled build (a superseded run) is red the same way.
        run["build"]["result"] = "cancelled"
        self.assertIn("build: cancelled", c.verdict(run, self.jobs))

    def test_a_docs_only_pr_skips_build_and_its_consumers(self):
        names = [j for j in self.jobs if j not in ("changes", "ci-ok")]
        docs_only = {j: {"result": "skipped"} for j in names if j not in c.ALWAYS_RUN}
        docs_only.update({j: {"result": "success"} for j in c.ALWAYS_RUN})
        docs_only["changes"] = {"result": "success", "outputs": {"code": "false"}}
        self.assertEqual(c.verdict(docs_only, self.jobs), [])
        docs_only["build"]["result"] = "success"  # it must not have run
        self.assertEqual(c.verdict(docs_only, self.jobs), [])

    def test_a_consumer_skipped_while_the_build_ran_is_red(self):
        names = [j for j in self.jobs if j not in ("changes", "ci-ok")]
        run = {j: {"result": "success"} for j in names}
        run["changes"] = {"result": "success", "outputs": {"code": "true"}}
        for name in self.consumers:
            run[name]["result"] = "skipped"
            self.assertEqual(c.verdict(run, self.jobs), [f"{name}: skipped"], name)
            run[name]["result"] = "success"


ROOT = core.REPO_ROOT
FULL_ENV_JOBS = ("test-install", "test-cluster", "test-cli-slow")


class FullEnvironmentJobs(unittest.TestCase):
    """BT-6049: the full-environment jobs are not per-PR jobs and not required checks."""

    def setUp(self):
        self.ci = core.load_jobs(ROOT / ".github/workflows/ci.yml")
        self.full = core.load_jobs(ROOT / ".github/workflows/full-env.yml")

    def test_ci_yml_has_none_of_them_so_ci_ok_cannot_require_them(self):
        needed = set(c.needs_of(self.ci[c.JOB]))
        for name in FULL_ENV_JOBS:
            self.assertNotIn(name, self.ci, f"{name} is a per-PR job in ci.yml again")
            self.assertNotIn(name, needed, f"ci-ok requires {name}")

    def test_full_env_workflow_has_them_and_a_pr_starts_it_only_by_the_ci_uat_label(self):
        self.assertEqual(sorted(self.full), sorted(FULL_ENV_JOBS))
        self.assertNotIn("pull_request", core.on_block(core.load_workflow(ROOT / ".github/workflows/full-env.yml")))
        call = core.load_jobs(ROOT / ".github/workflows/by-label.yml")["full-env"]
        self.assertIn("'ci:uat'", call["if"])
        self.assertEqual(call["with"], {"skip_install": True, "skip_cluster": True})
        self.assertEqual({n: j.get("if") for n, j in self.full.items()},
                         {"test-install": "${{ !inputs.skip_install }}", "test-cluster": "${{ !inputs.skip_cluster }}",
                          "test-cli-slow": None})

    def test_nightly_runs_the_workflow_without_a_second_install_run(self):
        nightly = core.load_jobs(ROOT / ".github/workflows/nightly.yml")
        job = nightly["full-env"]
        self.assertEqual(job["uses"], "./.github/workflows/full-env.yml")
        self.assertIs(job["with"]["skip_install"], True)
        self.assertIn("skip_install", str(self.full["test-install"]["if"]))


FIXTURES = Path(__file__).resolve().parent / "fixtures" / "ci_ok"
GREEN = "ci-ok: every needed job succeeded or was skipped for a stated reason\n"


class CiOkCommand(unittest.TestCase):
    """`bt-ci ci-ok verdict|check` on the fixtures: exit code and the exact lines printed (BT-6342)."""

    def verdict(self, name):
        needs = (FIXTURES / "needs" / f"{name}.json").read_text()
        return run_cli("ci-ok", "verdict", str(FIXTURES / "check" / "good.yml"), env={"NEEDS": needs})

    def check(self, name):
        result = run_cli("ci-ok", "check", str(FIXTURES / "check" / f"{name}.yml"))
        result["stdout"] = result["stdout"].replace(str(FIXTURES / "check") + "/", "")
        return result

    def test_verdict_on_each_needs_map(self):
        err = "::error::ci-ok: "
        cases = {
            "all-success": (0, GREEN),
            "docs-only-green": (0, GREEN),  # every code job skipped, docs-checks ran
            "path-gated-skip": (0, GREEN),  # test-vscode skipped by its own path gate
            "code-skip-on-code-pr": (1, f"{err}lint: skipped\n{err}test-beam: skipped\n"),
            "docs-only-docs-checks-skipped": (1, f"{err}docs-checks: skipped\n"),
            "docs-only-failed-job": (1, f"{err}lint: failure\n"),
            "failure-and-cancelled": (1, f"{err}lint: failure\n{err}test-vscode: cancelled\n"),
            "missing-code-output": (1, f"{err}lint: skipped\n"),  # no `code` output reads as a code PR
            "changes-failed-with-skips": (1, f"{err}changes: failure\n{err}lint: skipped\n"
                                              f"{err}test-beam: skipped\n{err}test-vscode: skipped\n"),
        }
        self.assertEqual(sorted(cases), sorted(p.stem for p in (FIXTURES / "needs").glob("*.json")))
        for name, (code, stdout) in cases.items():
            with self.subTest(name):
                self.assertEqual(self.verdict(name), {"exit": code, "stdout": stdout, "stderr": ""})

    def test_check_of_each_workflow_names_the_problem_with_the_file(self):
        cases = {
            "good": (0, ""),
            "missing-need": (1, "missing-need.yml: ci-ok does not need: test-beam\n"),
            "no-ci-ok": (1, "no-ci-ok.yml: no `ci-ok` job\n"),
            "no-code-output": (1, "no-code-output.yml: `changes` must emit a `code` output\n"),
            "not-always": (1, "not-always.yml: ci-ok must run with `if: always()` (a skipped aggregate reads as green)\n"),
            "ungated": (1, "ungated.yml: extra is not gated on a `changes` output (it would run on docs-only PRs)\n"),
        }
        self.assertEqual(sorted(cases), sorted(p.stem for p in (FIXTURES / "check").glob("*.yml")))
        for name, (code, stdout) in cases.items():
            with self.subTest(name):
                self.assertEqual(self.check(name), {"exit": code, "stdout": stdout, "stderr": ""})

    def test_check_without_a_workflow_reads_the_repos_ci_yml_and_passes_silently(self):
        self.assertEqual(run_cli("ci-ok", "check"), {"exit": 0, "stdout": "", "stderr": ""})


if __name__ == "__main__":
    unittest.main()
