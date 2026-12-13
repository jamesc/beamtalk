#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Has a commit passed the BEAM suites on every OTP in the support window? (BT-6082)

ADR 0159 decision 2: a push to `main` runs the BEAM suites (test-beam,
test-runtime, test-dialyzer) on the newest OTP only; the whole window runs
nightly. ADR 0125 §3.3 relies on Dialyzer running on every supported major
before a release claims both, so release.yml cuts a release only from a commit
whose full window is green, and runs the window itself when it is not.

A commit is green when, for each major in otp-support.toml and each of the three
suites, some successful job on that commit is named for it. The jobs may come
from any run of the workflows below, so a nightly run, a manual otp-window.yml
run and the push-to-main run (which covers the newest major) can add up to the
whole window. A pull-request run never counts: its head is not the commit that
was merged, and its test-dialyzer skips the spec check.

  otp_window_green.py <repo> <sha> [otp-support.toml]
      prints the missing (suite, major) pairs; writes `green=true|false` to
      $GITHUB_OUTPUT; exit 0 either way (1 only when the runs cannot be read,
      which release.yml treats as "not green" and runs the window).
"""

import json
import os
import re
import subprocess
import sys
import tomllib
from pathlib import Path

# The workflows whose jobs count, by file name, and the jobs' names for a suite.
WORKFLOWS = {"ci.yml", "nightly.yml", "otp-window.yml"}
SUITES = ("beam", "runtime", "dialyzer")
# ci.yml names its jobs `test-<suite> (<otp>)`; otp-window.yml names them
# `otp-window-<suite> (<otp>)`, and a caller prefixes `<caller> / `.
JOB = re.compile(r"(?:^|/ )(?:test|otp-window)-(beam|runtime|dialyzer) \((\d+)\)$")


def window(toml_path):
    data = tomllib.loads(Path(toml_path).read_text(encoding="utf-8"))
    return list(range(int(data["min-major"]), int(data["max-major"]) + 1))


def green_cells(jobs):
    """The (suite, major) pairs with a successful job among `jobs` (API job dicts)."""
    cells = set()
    for job in jobs:
        m = JOB.search(job.get("name", ""))
        if m and job.get("conclusion") == "success":
            cells.add((m.group(1), int(m.group(2))))
    return cells


def missing(majors, cells):
    return [(s, o) for o in majors for s in SUITES if (s, o) not in cells]


def counts(run):
    """A run whose jobs may count: a finished run of a listed workflow, not a PR's."""
    return (
        Path(run.get("path", "").split("@")[0]).name in WORKFLOWS
        and run.get("event") != "pull_request"
        and run.get("status") == "completed"
    )


def gh(*args):
    out = subprocess.run(["gh", "api", "-X", "GET", *args], check=True, capture_output=True, text=True)
    return json.loads(out.stdout)


def fetch_jobs(repo, sha):
    jobs = []
    runs = gh(f"repos/{repo}/actions/runs", "-f", f"head_sha={sha}", "-f", "per_page=100")["workflow_runs"]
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


def main(argv):
    repo, sha = argv[1], argv[2]
    toml_path = argv[3] if len(argv) > 3 else str(Path(__file__).resolve().parents[2] / "otp-support.toml")
    majors = window(toml_path)
    try:
        gap = missing(majors, green_cells(fetch_jobs(repo, sha)))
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
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
