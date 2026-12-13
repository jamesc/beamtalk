# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Scenarios for the golden recording of the gates ported in BT-6054 batch 4.

`golden_gates.json` was recorded by driving the pre-port scripts (check_version_ahead.py,
otp_window_green.py, check_ci_recipes.py, check_dependabot.py, check_nextest_partition.py,
at d1b6624); test_golden_gates.py drives the ported modules on the same scenarios.
Each case is an exit code, stdout and stderr (and the $GITHUB_OUTPUT text for the OTP gate).
"""

import contextlib
import io
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any, Callable

from .test_ci_recipes import RECIPES, TABLE, WF, recipe, workflow
from .test_version_ahead import RELEASES, fake_gh, release

FIXTURES = Path(__file__).resolve().parent / "fixtures"


def _usage(text: str) -> str:
    """argparse prints the program name; the old scripts' was their path, the tool's is `bt-ci ...`."""
    text = re.sub(r"(?m)^usage: .*(\n  .*)*\n", "usage: <usage>\n", text)
    return re.sub(r"(?m)^[^\n]*?: error: ", "<prog>: error: ", text)


def _capture(fn: Callable[[], Any]) -> dict[str, Any]:
    out, err = io.StringIO(), io.StringIO()
    with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
        try:
            code = fn()
        except SystemExit as e:
            code = e.code
    return {"exit": code, "stdout": out.getvalue(), "stderr": _usage(err.getvalue())}


# ── version-ahead ────────────────────────────────────────────────────────────

VERSION_CASES: dict[str, tuple[str | None, list[str], Any]] = {
    "ahead": ("0.8.0", ["--highest-tag", "v0.7.0"], None),
    "equal": ("0.7.0", ["--highest-tag", "v0.7.0"], None),
    "behind": ("0.6.0", ["--highest-tag", "v0.7.0"], None),
    "prerelease-of-the-release": ("0.7.0-rc.1", ["--highest-tag", "v0.7.0"], None),
    "numeric-not-lexical": ("0.10.0", ["--highest-tag", "v0.9.0"], None),
    "bad-version": ("not-a-version", ["--highest-tag", "v0.7.0"], None),
    "bad-tag": ("0.8.0", ["--highest-tag", "edge"], None),
    "no-version-file": (None, ["--highest-tag", "v0.7.0"], None),
    "repo-ahead": ("0.8.0", ["--repo", "o/r"], lambda: fake_gh(RELEASES)),
    "repo-not-bumped": ("0.7.0", ["--repo", "o/r"], lambda: fake_gh(RELEASES)),
    "repo-release-prep": ("0.8.0", ["--repo", "o/r"], lambda: fake_gh([release("v0.8.0", prerelease=True), *RELEASES])),
    "repo-promoted-without-bump": ("0.8.0", ["--repo", "o/r"], lambda: fake_gh([release("v0.8.0"), *RELEASES])),
    "repo-no-releases": ("0.1.0", ["--repo", "o/r"], lambda: fake_gh([])),
    "repo-502": ("0.8.0", ["--repo", "o/r"], lambda: fake_gh(returncode=1, stderr="gh: Server Error (HTTP 502)\n")),
    "repo-404": ("0.8.0", ["--repo", "o/r"], lambda: fake_gh(returncode=1, stderr="gh: Not Found (HTTP 404)\n")),
    "no-source": ("0.8.0", [], None),
    "both-sources": ("0.8.0", ["--repo", "o/r", "--highest-tag", "v0.7.0"], None),
}


def version_ahead_cases(module: Any) -> dict[str, dict[str, Any]]:
    cases = {}
    for name, (version, argv, make_run) in VERSION_CASES.items():
        with tempfile.TemporaryDirectory() as d:
            vfile = os.path.join(d, "VERSION")
            if version is not None:
                with open(vfile, "w", encoding="utf-8") as f:
                    f.write(version + "\n")
            run = make_run() if make_run else fake_gh()
            result = _capture(lambda: module.main([*argv, "--version-file", vfile], run=run))
            result["stderr"] = result["stderr"].replace(d, "<tmp>")
        result["gh_calls"] = len(run.calls)
        cases[f"version-ahead/{name}"] = result
    return cases


# ── otp-window-green ─────────────────────────────────────────────────────────

SHA = "a" * 40
TOML = 'min-major = 28\nmax-major = 29\n'


def _job(name: str, conclusion: str = "success") -> dict[str, str]:
    return {"name": name, "conclusion": conclusion}


def _window_jobs(majors: list[int], prefix: str = "otp-window", **override: str) -> list[dict[str, str]]:
    return [_job(f"{prefix}-{s} ({o})", override.get(f"{s}{o}", "success"))
            for o in majors for s in ("beam", "runtime", "dialyzer")]


def _run(workflow_path: str, run_id: int, event: str = "push", status: str = "completed") -> dict[str, Any]:
    return {"id": run_id, "path": workflow_path, "event": event, "status": status}


OTP_CASES: dict[str, tuple[list[dict[str, Any]], dict[int, list[dict[str, str]]] | None]] = {
    "all-green-from-one-run": ([_run(".github/workflows/otp-window.yml", 1)], {1: _window_jobs([28, 29])}),
    "window-from-two-runs": (
        [_run(".github/workflows/ci.yml", 1), _run(".github/workflows/nightly.yml", 2)],
        {1: _window_jobs([29], prefix="test"), 2: _window_jobs([28], prefix="nightly / otp-window")}),
    "dialyzer-red-on-28": ([_run(".github/workflows/otp-window.yml", 1)],
                           {1: _window_jobs([28, 29], dialyzer28="failure")}),
    "only-newest-major": ([_run(".github/workflows/ci.yml", 1)], {1: _window_jobs([29], prefix="test")}),
    "pull-request-run-does-not-count": ([_run(".github/workflows/ci.yml", 1, event="pull_request")],
                                        {1: _window_jobs([28, 29], prefix="test")}),
    "unfinished-run-does-not-count": ([_run(".github/workflows/ci.yml", 1, status="in_progress")],
                                      {1: _window_jobs([28, 29], prefix="test")}),
    "other-workflow-does-not-count": ([_run(".github/workflows/release.yml", 1)],
                                      {1: _window_jobs([28, 29], prefix="test")}),
    "no-runs": ([], {}),
    "unreadable": ([], None),
}


def otp_cases(module: Any, script_name: str) -> dict[str, dict[str, Any]]:
    cases = {}
    for name, (runs, jobs) in OTP_CASES.items():
        def fake(*args: str, runs: Any = runs, jobs: Any = jobs) -> Any:
            if jobs is None:
                raise subprocess.CalledProcessError(1, ["gh"], stderr="boom")
            if args[0].endswith("/actions/runs"):
                return {"workflow_runs": runs}
            run_id = int(args[0].split("/")[-2])
            return {"jobs": jobs[run_id]}
        with tempfile.TemporaryDirectory() as d:
            toml, out = os.path.join(d, "otp-support.toml"), os.path.join(d, "out")
            with open(toml, "w") as f:
                f.write(TOML)
            original, env = module.gh, os.environ.get("GITHUB_OUTPUT")
            module.gh, os.environ["GITHUB_OUTPUT"] = fake, out
            try:
                result = _capture(lambda: module.main([script_name, "o/r", SHA, toml]))
            finally:
                module.gh = original
                if env is None:
                    os.environ.pop("GITHUB_OUTPUT", None)
                else:
                    os.environ["GITHUB_OUTPUT"] = env
            result["github_output"] = None
            if os.path.exists(out):
                with open(out) as f:
                    result["github_output"] = f.read()
        cases[f"otp-window-green/{name}"] = result
    return cases


# ── ci-recipes ───────────────────────────────────────────────────────────────

def _recipes_with(**changes: Any) -> dict[str, Any]:
    return dict(RECIPES, **changes)


_CHI = recipe(body=["just build", "just test-a", "just lint"])
RECIPE_CASES: dict[str, Callable[[], tuple[Any, ...]]] = {
    "consistent": lambda: (RECIPES, WF, TABLE),
    "unreached-not-ci-only": lambda: (
        RECIPES, workflow(t=["test-a", "test-b", "fmt"], d=["test-desktop", "test-extra"]),
        {"jobs": {"t": ["test-a", "test-b", "fmt"], "d": ["test-desktop", "test-extra"]},
         "ci_only": {"test-desktop": "r"}}),
    "job-row-differs": lambda: (RECIPES, WF, {"jobs": {"t": ["test-a", "fmt"], "d": ["test-desktop"]},
                                              "ci_only": TABLE["ci_only"]}),
    "missing-job-row": lambda: (RECIPES, WF, {"jobs": {"t": ["test-a", "test-b", "fmt"]}, "ci_only": TABLE["ci_only"]}),
    "row-without-job": lambda: (RECIPES, WF, {"jobs": {**TABLE["jobs"], "ghost": ["test-a"]}, "ci_only": TABLE["ci_only"]}),
    "ci-only-without-reason": lambda: (RECIPES, WF, {"jobs": TABLE["jobs"], "ci_only": {"test-desktop": " "}}),
    "ci-only-stale": lambda: (RECIPES, WF, {"jobs": TABLE["jobs"], "ci_only": {"test-desktop": "r", "test-a": "r"}}),
    "ci-only-not-a-recipe": lambda: (RECIPES, WF, {"jobs": TABLE["jobs"], "ci_only": {"test-desktop": "r", "nope": "r"}}),
    "ci-changed-misses-a-recipe": lambda: (_recipes_with(**{"ci-changed": _CHI}), WF, TABLE),
    "ci-changed-skip-ok": lambda: (_recipes_with(**{"ci-changed": _CHI}), WF,
                                   dict(TABLE, ci_changed_skips={"test-b": "gated by path elsewhere"})),
    "ci-changed-skip-no-reason": lambda: (_recipes_with(**{"ci-changed": _CHI}), WF,
                                          dict(TABLE, ci_changed_skips={"test-b": ""})),
    "ci-changed-skip-is-named": lambda: (_recipes_with(**{"ci-changed": _CHI}), WF,
                                         dict(TABLE, ci_changed_skips={"test-a": "r", "test-b": "r"})),
    "windows-ok": lambda: (RECIPES, WF, dict(TABLE, windows_ci_skips=[{"reason": "Linux only", "recipes": ["test-b"]}]),
                           None, ["build", "lint", "test-a", "fmt"]),
    "windows-unlisted-difference": lambda: (RECIPES, WF, dict(TABLE, windows_ci_skips=[]), None,
                                            ["build", "lint", "test-a", "fmt"]),
    "windows-skip-no-reason": lambda: (RECIPES, WF, dict(TABLE, windows_ci_skips=[{"reason": " ", "recipes": ["test-b"]}]),
                                       None, ["build", "lint", "test-a", "fmt"]),
    "windows-stale-skips": lambda: (RECIPES, WF, dict(TABLE, windows_ci_skips=[{"reason": "r", "recipes": ["test-b", "nope", "test-extra"]}]),
                                    None, ["build", "lint", "test-a", "test-b", "fmt"]),
    "windows-runs-more": lambda: (RECIPES, WF, dict(TABLE, windows_ci_skips=[]), None,
                                  ["build", "lint", "test-a", "test-b", "fmt", "test-extra"]),
    "windows-no-recipe": lambda: (RECIPES, WF, dict(TABLE, windows_ci_skips=[]), None, []),
}


def recipes_cases(module: Any) -> dict[str, Any]:
    cases: dict[str, Any] = {f"ci-recipes/{n}": module.check(*make()) for n, make in RECIPE_CASES.items()}
    known = set(RECIPES)
    text = "# just test-b\njust test-a count:1/2\njust --no-deps build lint\nci_group ci-group-a 4380\nfoo && just fmt"
    cases["ci-recipes/recipes-called"] = sorted(module.recipes_called(text, known))
    cases["ci-recipes/windows-roots"] = [
        module.windows_ci_roots("[unix]\nci: build\n\n[windows]\nci: build lint test-a\n\n[windows]\nci-changed: ci\n"),
        module.windows_ci_roots("[unix]\nci: build\n"),
    ]
    return cases


# ── dependabot and nextest-partition: whole-process runs ─────────────────────

def _process(cmd: list[str], cwd: str | None = None) -> dict[str, Any]:
    p = subprocess.run(cmd, capture_output=True, text=True, cwd=cwd)
    return {"exit": p.returncode, "stdout": p.stdout, "stderr": _usage(p.stderr)}


def dependabot_cases(invoke: Callable[[Path], dict[str, Any]]) -> dict[str, dict[str, Any]]:
    """`invoke(root)` runs the checker on a repository root and returns its result."""
    cases = {}
    for name in sorted(p.name for p in (FIXTURES / "dependabot").iterdir()):
        with tempfile.TemporaryDirectory() as d:
            root = Path(d) / "repo"
            shutil.copytree(FIXTURES / "dependabot" / name, root)
            cases[f"dependabot/{name}"] = invoke(root)
    return cases


PARTITION_CASES: dict[str, list[str]] = {
    "good": ["full", "shard-1-good", "shard-2-good"],
    "overlap": ["full", "shard-1-good", "shard-2-overlap"],
    "missing": ["full", "shard-1-good", "shard-2-missing"],
    "extra": ["full", "shard-1-good", "shard-2-extra"],
    "empty-full": ["empty", "empty"],
    "one-shard": ["full", "full"],
    "non-matching-filtered-out": ["full-with-excluded", "shard-of-excluded"],
    "only-full": ["full"],
}


def partition_cases(invoke: Callable[[list[str]], dict[str, Any]]) -> dict[str, dict[str, Any]]:
    cases = {}
    for name, files in PARTITION_CASES.items():
        result = invoke([str(FIXTURES / "nextest_partition" / f"{f}.json") for f in files])
        result["stdout"] = result["stdout"].replace(str(FIXTURES / "nextest_partition") + "/", "")
        if result["exit"] == 2:  # a usage error: the wording is argparse's now, the code is the same
            result["stderr"] = "<usage error>"
        cases[f"nextest-partition/{name}"] = result
    return cases
