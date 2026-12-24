# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci otp-window-green`: has a commit passed the BEAM suites on every OTP in the support window? (BT-6082)

ADR 0159 decision 2: a push to `main` runs the BEAM suites (beam,
runtime, dialyzer) on the newest OTP only; the whole window runs
nightly. ADR 0125 §3.3 relies on Dialyzer running on every supported major
before a release claims both, so release.yml cuts a release only from a commit
whose full window is green, and runs the window itself when it is not.

A commit is green when, for each major in otp-support.toml and each of the three
suites, some successful job on that commit is named for it. The jobs may come
from any run of the workflows below, so a nightly run, a manual otp-window.yml
run and the push-to-main run (which covers the newest major) can add up to the
whole window. A pull-request run never counts: its head is not the commit that
was merged, and it skips Dialyzer's spec check. ci.yml's Dialyzer never counts either: it
is a step of `test-beam`, whose name doesn't say that it ran.

  bt-ci otp-window-green <repo> <sha> [otp-support.toml]
      prints the missing (suite, major) pairs; writes `green=true|false` to
      $GITHUB_OUTPUT; exit 0 either way (1 only when the runs cannot be read,
      which release.yml treats as "not green" and runs the window).
"""

import argparse
import json
import os
import re
import subprocess
import tomllib
from pathlib import Path
from typing import Any, Sequence

from . import core

# The workflows whose jobs count, by file name, and the jobs' names for a suite.
WORKFLOWS = {"ci.yml", "nightly.yml", "otp-window.yml"}
SUITES = ("beam", "runtime", "dialyzer")
# ci.yml names its jobs `test-<suite> (<otp>)` (beam and runtime; until 2026-12-24 dialyzer); otp-window.yml names them
# `otp-window-<suite> (<otp>)`, and a caller prefixes `<caller> / `.
JOB = re.compile(r"(?:^|/ )(?:test|otp-window)-(beam|runtime|dialyzer) \((\d+)\)$")

NO_CI_RUN = (
    "::warning::{sha} has no green ci.yml run: on main only the newest merge is tested, and a newer one may "
    "have replaced this commit's run. This gate covers the BEAM suites only; to test the rest, run "
    "`gh workflow run ci.yml --ref <tag or branch at this commit>`"
)


def window(toml_path: Path | str) -> list[int]:
    data = tomllib.loads(Path(toml_path).read_text(encoding="utf-8"))
    return list(range(int(data["min-major"]), int(data["max-major"]) + 1))


def green_cells(jobs: Sequence[dict[str, Any]]) -> set[tuple[str, int]]:
    """The (suite, major) pairs with a successful job among `jobs` (API job dicts)."""
    cells: set[tuple[str, int]] = set()
    for job in jobs:
        m = JOB.search(job.get("name", ""))
        if m and job.get("conclusion") == "success":
            cells.add((m.group(1), int(m.group(2))))
    return cells


def missing(majors: Sequence[int], cells: set[tuple[str, int]]) -> list[tuple[str, int]]:
    return [(s, o) for o in majors for s in SUITES if (s, o) not in cells]


def counts(run: dict[str, Any]) -> bool:
    """A run whose jobs may count: a finished run of a listed workflow, not a PR's."""
    return (
        Path(run.get("path", "").split("@")[0]).name in WORKFLOWS
        and run.get("event") != "pull_request"
        and run.get("status") == "completed"
    )


def gh(*args: str) -> Any:
    out = subprocess.run(["gh", "api", "-X", "GET", *args], check=True, capture_output=True, text=True)
    return json.loads(out.stdout)


def ci_passed(runs: Sequence[dict[str, Any]]) -> bool:
    """A successful full run of ci.yml on the commit. A push to main that a newer merge
    replaced while it waited ends as `cancelled` and tested nothing."""
    return any(
        counts(r) and Path(r["path"].split("@")[0]).name == "ci.yml" and r.get("conclusion") == "success"
        for r in runs
    )


def fetch_runs(repo: str, sha: str) -> list[dict[str, Any]]:
    runs: list[dict[str, Any]] = gh(
        f"repos/{repo}/actions/runs", "-f", f"head_sha={sha}", "-f", "per_page=100")["workflow_runs"]
    return runs


def fetch_jobs(repo: str, runs: Sequence[dict[str, Any]]) -> list[dict[str, Any]]:
    jobs: list[dict[str, Any]] = []
    for run in filter(counts, runs):
        page = 1
        while True:
            # filter=latest: a re-run's newest attempt, not the failed first one.
            got = gh(f"repos/{repo}/actions/runs/{run['id']}/jobs", "-f", "filter=latest",
                     "-f", "per_page=100", "-f", f"page={page}")["jobs"]
            jobs += got
            if len(got) < 100:
                break
            page += 1
    return jobs


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("repo")
    parser.add_argument("sha")
    parser.add_argument("toml", nargs="?", help="otp-support.toml (default: the repository's)")


def run(args: argparse.Namespace) -> int:
    repo, sha = args.repo, args.sha
    toml_path = args.toml or str(core.REPO_ROOT / "otp-support.toml")
    majors = window(toml_path)
    try:
        runs = fetch_runs(repo, sha)
        if not ci_passed(runs):
            print(NO_CI_RUN.format(sha=sha))
        gap = missing(majors, green_cells(fetch_jobs(repo, runs)))
    except (subprocess.CalledProcessError, OSError, KeyError, ValueError) as e:
        print(f"::warning::cannot read the runs of {sha}: {e}; treating the window as not green")
        gap = [(s, o) for o in majors for s in SUITES]
    green = not gap
    if green:
        print(f"{sha}: every suite is green on OTP {', '.join(map(str, majors))}")
    else:
        print(f"{sha}: not green for: " + ", ".join(f"{s} on OTP {o}" for s, o in gap))
    if os.environ.get("GITHUB_OUTPUT"):
        with open(os.environ["GITHUB_OUTPUT"], "a", encoding="utf-8") as f:
            f.write(f"green={'true' if green else 'false'}\n")
    return core.EXIT_OK


def main(argv: Sequence[str]) -> int:
    """Parse and run on their own: argv is `<repo> <sha> [toml]`, as the script took it."""
    parser = argparse.ArgumentParser(prog="bt-ci otp-window-green")
    add_arguments(parser)
    return run(parser.parse_args(argv[1:]))
