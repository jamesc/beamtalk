# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci ci-budget`: how long do pull requests take, against the target? (BT-6087)

ADR 0159 decision 9: a pull request that touches code should take 14 minutes of
wall-clock and 78 runner-minutes. Once a day `ci-budget.yml` runs this over the last
20 successful pull-request runs of `ci.yml` that touched code, prints the table to
the job summary, and exits 1 when either median is more than 10% over target.
It reports; it is not a required check and not a `needs` of `ci-ok`.

Interim target (BT-6158): `[targets] interim_wall_clock_minutes`, when present, is the wall-clock
figure the check fails against (with the same tolerance) until the changes that reach the real
14 minutes land. The report prints both, and the distance to the real target; the real target
is never replaced, and the runner-minutes target has no interim.

The targets, the tolerance and the per-job budgets live in one file,
`scripts/ci/ci-budget.toml`, changed by pull request. A job's `timeout-minutes` in
`ci.yml` is twice its budget (`timeout = "2x"`) or generous (`timeout = "generous"`
for a job that can build cold); `tests/test_ci_budget.py` checks the workflow
against the file.

A run counts when it is a pull-request run of `ci.yml` that succeeded on its first
attempt (a re-run's timings span attempts) and touched code (a `test-rust` job ran:
the `changes` job skips it for a docs-only change). Wall-clock is the run's start to
its last update; runner-minutes are the sum of its jobs' durations (every job runs
on Linux in `ci.yml`; a macOS or Windows runner would be excluded here).

The report splits the wall-clock in two (`queue_minutes`): the time the jobs that set it waited
for a runner, and the rest, which is what the jobs themselves take. On a day with many open pull
requests only the first grows. The split changes no verdict: the check compares the whole
wall-clock with the target.

  bt-ci ci-budget [--repo OWNER/NAME] [--runs 20] [--budget FILE]
"""

import argparse
import json
import math
import os
import subprocess
import tomllib
from datetime import datetime
from pathlib import Path
from typing import Any, Callable, Mapping, Sequence

from . import core

BUDGET_FILE = core.REPO_ROOT / "scripts/ci/ci-budget.toml"
WORKFLOW = "ci.yml"
PER_PAGE = 100
MAX_PAGES = 10  # a hard stop: 1,000 runs back is not "the last 20"
# A run touched code when one of these jobs ran (not skipped) in it.
CODE_JOB_PREFIX = "test-rust"
CREATED_SLACK_MINUTES = 0.1  # see `queue_minutes`

Get = Callable[[str, Mapping[str, Any]], Any]


# ─── Data ───────────────────────────────────────────────────────────────────


def parse_time(stamp: str) -> datetime:
    return datetime.fromisoformat(stamp.replace("Z", "+00:00"))


def minutes_between(start: str, end: str) -> float:
    return (parse_time(end) - parse_time(start)).total_seconds() / 60


def job_family(name: str) -> str:
    """The job id a budget is listed under: `test-rust (3)` without its matrix suffix, and `by-path / test-desktop`,
    a job of a called workflow, without its caller."""
    return name.split(" (")[0].split(" / ")[-1]


def median(values: Sequence[float]) -> float:
    ordered = sorted(values)
    n = len(ordered)
    if n == 0:
        raise ValueError("median of no values")
    mid = n // 2
    return ordered[mid] if n % 2 else (ordered[mid - 1] + ordered[mid]) / 2


def percentile(values: Sequence[float], pct: float) -> float:
    """Nearest-rank percentile (no interpolation: with 20 runs p90 is the 18th value)."""
    ordered = sorted(values)
    if not ordered:
        raise ValueError("percentile of no values")
    return ordered[max(0, math.ceil(pct / 100 * len(ordered)) - 1)]


def ran(job: Mapping[str, Any]) -> bool:
    """A job that used a runner: finished, and not skipped or cancelled before it started."""
    return bool(job.get("started_at") and job.get("completed_at")) and job.get("conclusion") not in ("skipped",)


def touched_code(jobs: Sequence[Mapping[str, Any]]) -> bool:
    return any(j["name"].startswith(CODE_JOB_PREFIX) and ran(j) for j in jobs)


def queue_minutes(jobs: Sequence[Mapping[str, Any]]) -> float:
    """How long the jobs that set the run's wall-clock waited for a runner.

    The chain is followed back from the job that ended last: GitHub creates a job when the last job it
    `needs` has ended, so the one before it is the last to end by then. Each job of the chain
    waited from `created_at` to `started_at`. Waits beside the chain delayed nothing and don't count.
    """
    rest = sorted((j for j in jobs if ran(j)), key=lambda j: parse_time(j["completed_at"]))
    waited = 0.0
    while rest:
        job = rest.pop()
        waited += max(0.0, minutes_between(job["created_at"], job["started_at"]))
        # The stamps are whole seconds from two clocks: a job can seem to be created just before the end it waited for.
        rest = [j for j in rest if minutes_between(j["completed_at"], job["created_at"]) > -CREATED_SLACK_MINUTES]
    return waited


def run_stats(run: Mapping[str, Any], jobs: Sequence[Mapping[str, Any]]) -> dict[str, Any]:
    """One run's wall-clock, runner-minutes and per-job minutes (jobs that ran)."""
    durations = {j["name"]: minutes_between(j["started_at"], j["completed_at"]) for j in jobs if ran(j)}
    return {
        "id": run["id"],
        "started": run["run_started_at"],
        "wall": minutes_between(run["run_started_at"], run["updated_at"]),
        "queue": queue_minutes(jobs),
        "runner": sum(durations.values()),
        "jobs": durations,
    }


# ─── GitHub API (explicit paging) ──────────────────────────────────────────


def paged(get: Get, path: str, key: str, params: Mapping[str, Any], per_page: int = PER_PAGE,
          max_pages: int = MAX_PAGES) -> Any:
    """Yield the items under `key` of every page of `path`, `per_page=N&page=P`, until a short page."""
    for page in range(1, max_pages + 1):
        items = get(path, {**params, "per_page": per_page, "page": page})[key]
        yield from items
        if len(items) < per_page:
            return


def collect(get: Get, repo: str, want: int, per_page: int = PER_PAGE, max_pages: int = MAX_PAGES) -> list[dict[str, Any]]:
    """Stats of the newest `want` successful first-attempt PR runs of ci.yml that touched code."""
    stats: list[dict[str, Any]] = []
    runs = paged(get, f"repos/{repo}/actions/workflows/{WORKFLOW}/runs", "workflow_runs",
                 {"event": "pull_request", "status": "success"}, per_page, max_pages)
    for run in runs:
        if run.get("run_attempt", 1) != 1 or run.get("conclusion") != "success":
            continue
        jobs = list(paged(get, f"repos/{repo}/actions/runs/{run['id']}/jobs", "jobs", {"filter": "latest"},
                          per_page, max_pages))
        if not touched_code(jobs):
            continue
        stats.append(run_stats(run, jobs))
        if len(stats) == want:
            break
    return stats


def gh_get(path: str, params: Mapping[str, Any]) -> Any:
    args = ["gh", "api", "-X", "GET", path]
    for k, v in params.items():
        args += ["-f", f"{k}={v}"]
    return json.loads(subprocess.run(args, check=True, capture_output=True, text=True).stdout)


# ─── Budgets and the report ────────────────────────────────────────────────


def load_budget(path: Path | str = BUDGET_FILE) -> dict[str, Any]:
    data: dict[str, Any] = tomllib.loads(Path(path).read_text(encoding="utf-8"))
    return data


def over_pct(value: float, target: float) -> float:
    # Rounded so exactly the tolerance (15.4 against 14.0 is +10%) is not pushed over by float error.
    return round((value / target - 1) * 100, 9)


def status(value: float, target: float, tolerance: float) -> tuple[str, bool]:
    """The table's status cell and whether it fails: over target is a warning; past the tolerance it fails."""
    pct = over_pct(value, target)
    if pct > tolerance:
        return f"OVER ({pct:+.0f}%)", True
    if pct > 0:
        return f"over, within {tolerance:g}% ({pct:+.0f}%)", False
    return "ok", False


def per_job(stats: Sequence[Mapping[str, Any]]) -> dict[str, list[float]]:
    """Each job name's minutes across the runs it ran in."""
    out: dict[str, list[float]] = {}
    for s in stats:
        for name, minutes in s["jobs"].items():
            out.setdefault(name, []).append(minutes)
    return out


def job_rows(stats: Sequence[Mapping[str, Any]], budgets: Mapping[str, Any]) -> list[tuple[str, float, float, float | None]]:
    """(job, median, p90, budget) for every job, slowest median first."""
    rows = []
    for name, minutes in per_job(stats).items():
        entry = budgets.get(job_family(name))
        rows.append((name, median(minutes), percentile(minutes, 90), entry["budget"] if entry else None))
    return sorted(rows, key=lambda r: -r[1])


def wall_clock_target(targets: Mapping[str, Any]) -> tuple[float, float | None]:
    """(the figure the check fails against, the interim figure or None). The interim one is dated
    and may not be below the real target: a typo cannot make the check stricter than ADR 0159."""
    real = float(targets["wall_clock_minutes"])
    interim = targets.get("interim_wall_clock_minutes")
    if interim is None:
        return real, None
    if float(interim) < real:
        raise ValueError(f"interim_wall_clock_minutes {interim} is below the real target {real:g}")
    return float(interim), float(interim)


def render(stats: Sequence[Mapping[str, Any]], budget: Mapping[str, Any]) -> tuple[list[str], list[str]]:
    """The report's lines and the failures (one message each)."""
    targets, tol = budget["targets"], float(budget["targets"]["tolerance_pct"])
    real_wall = float(targets["wall_clock_minutes"])
    wall_target, interim = wall_clock_target(targets)
    wall, runner = median([s["wall"] for s in stats]), median([s["runner"] for s in stats])
    first, last = min(s["started"] for s in stats)[:10], max(s["started"] for s in stats)[:10]
    wall_status, wall_fail = status(wall, wall_target, tol)
    run_status, run_fail = status(runner, targets["runner_minutes"], tol)
    rows = job_rows(stats, budget["jobs"])
    label = "wall-clock (min)" if interim is None else "wall-clock (interim)"
    lines = [
        f"PR runs: {len(stats)} ({first} .. {last})",
        f"{'':20} {'median':>8} {'target':>8}   status",
        f"{label:20} {wall:8.1f} {wall_target:8.1f}   {wall_status}",
    ]
    if interim is not None:
        gap = wall - real_wall
        distance = f"{gap:.1f} min to go ({over_pct(wall, real_wall):+.0f}%)" if gap > 0 else "met: the interim target can go"
        lines.append(f"{'wall-clock (real)':20} {wall:8.1f} {real_wall:8.1f}   {distance}")
        if budget["targets"].get("interim_ends"):
            lines.append(f"  interim ends: {budget['targets']['interim_ends']}")
    lines.append(f"{'  waiting for runners':20} {median([s['queue'] for s in stats]):7.1f}")
    lines.append(f"{'  without waiting':20} {median([s['wall'] - s['queue'] for s in stats]):8.1f}")
    lines.append(f"{'runner-minutes':20} {runner:8.1f} {targets['runner_minutes']:8.1f}   {run_status}")
    name, med, _, jb = rows[0]
    lines.append(f"slowest job: {name}  {med:.1f} min  (budget {jb:g})" if jb is not None
                 else f"slowest job: {name}  {med:.1f} min  (no budget)")
    lines += ["", f"{'job':28} {'median':>7} {'p90':>7} {'budget':>7}"]
    for name, med, p90, jb in rows:
        flag = "  over budget" if jb is not None and med > jb else ""
        lines.append(f"{name:28} {med:7.1f} {p90:7.1f} {('-' if jb is None else format(jb, 'g')):>7}{flag}")
    failures = []
    if wall_fail:
        if interim is None:
            failures.append(f"PR wall-clock median is {over_pct(wall, wall_target):.0f}% over target.")
        else:
            failures.append(f"PR wall-clock median is {over_pct(wall, wall_target):.0f}% over the interim target "
                            f"({wall_target:g} min; the real target is {real_wall:g}, {wall - real_wall:.1f} min away).")
    if run_fail:
        failures.append(f"PR runner-minutes median is {over_pct(runner, targets['runner_minutes']):.0f}% over target.")
    return lines, failures


def write_summary(lines: Sequence[str]) -> None:
    path = os.environ.get("GITHUB_STEP_SUMMARY")
    if path:
        with open(path, "a", encoding="utf-8") as f:
            f.write("### CI budget (ADR 0159)\n\n```\n" + "\n".join(lines) + "\n```\n")


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--repo", default=os.environ.get("GITHUB_REPOSITORY", "jamesc/beamtalk"))
    parser.add_argument("--runs", type=int, default=20, help="how many runs to take the median of (default 20)")
    parser.add_argument("--budget", default=str(BUDGET_FILE), help="the targets and budgets file")


def run(args: argparse.Namespace) -> int:
    budget = load_budget(args.budget)
    try:
        wall_clock_target(budget["targets"])
    except (KeyError, ValueError) as e:
        core.err(f"error: {args.budget}: {e}")
        return core.EXIT_FAIL
    try:
        stats = collect(gh_get, args.repo, args.runs)
    except (subprocess.CalledProcessError, OSError, KeyError, ValueError) as e:
        core.err(f"error: cannot read the pull-request runs of {args.repo}: {e}")
        return core.EXIT_FAIL
    if not stats:
        core.err(f"error: no successful pull-request run of {WORKFLOW} that touched code was found")
        return core.EXIT_FAIL
    lines, failures = render(stats, budget)
    core.out(*lines)
    write_summary(lines)
    for failure in failures:
        core.err(f"error: {failure}")
    return core.EXIT_FAIL if failures else core.EXIT_OK
