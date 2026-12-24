# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci ci-ok`: verdict for ci.yml's `ci-ok` aggregate job, and a structural check of it (BT-5086).

`ci-ok` is the one check branch protection should require. ci.yml runs on every
pull_request; its `changes` job decides which jobs have work (`code` for a PR
that touches anything but docs, plus one output per path gate). Each job `ci-ok`
needs must have succeeded, except that a job may be *skipped* while `changes`
succeeded when ci.yml itself explains the skip:

* it has a path gate (`if:` reading `needs.changes.outputs.<gate>`), or
* it is a code job (gated on `needs.changes.outputs.code`, directly or through a
  `needs` chain) and `changes` reported `code=false` (a docs-only PR).

Everything else is a failure: failed, cancelled, or skipped without such a
reason. In particular a code job skipped while `code` is true reads as red, and
so does any skip after a failed `changes` job.

The skippable set is read from ci.yml, not listed here, so adding a gated job
needs no change to this script.

  bt-ci ci-ok verdict <ci.yml>     NEEDS_JSON in $NEEDS; exit 1 on a bad verdict
  bt-ci ci-ok check   [ci.yml]     fail unless ci-ok needs every other job and every
                                   job is gated on a `changes` output
"""

import argparse
import json
import os
import re
from typing import Any, Mapping

from . import core

JOB = "ci-ok"

# Jobs that deliberately run on every PR, docs-only included (BT-5137): the docs
# checks exist for the PR that touches only docs. They may never be skipped.
ALWAYS_RUN = {"docs-checks"}


OUTPUT = re.compile(r"needs\.changes\.outputs\.(\w+)")

Jobs = Mapping[str, Any]


def gates(job: Mapping[str, Any]) -> set[str]:
    return set(OUTPUT.findall(str(job.get("if", ""))))


def needs_of(job: Mapping[str, Any]) -> list[str]:
    needs = job.get("needs", [])
    return [needs] if isinstance(needs, str) else list(needs)


def path_gated(job: Mapping[str, Any]) -> bool:
    """A path gate: `if:` reads a `changes` output other than `code`."""
    return bool(gates(job) - {"code"})


def code_gated(name: str, jobs: Jobs, seen: tuple[str, ...] = ()) -> bool:
    """Gated on `code` directly, or because a job it needs is."""
    job = jobs.get(name, {})
    if "code" in gates(job):
        return True
    return any(code_gated(n, jobs, seen + (name,)) for n in needs_of(job) if n not in seen)


def verdict(needs: Mapping[str, Any], jobs: Jobs) -> list[str]:
    """Return a list of problems for `needs` (the `toJSON(needs)` map)."""
    problems = []
    changes = needs.get("changes", {})
    changes_ok = changes.get("result") == "success"
    docs_only = changes_ok and changes.get("outputs", {}).get("code") == "false"
    for name, info in sorted(needs.items()):
        result = info.get("result")
        if result == "success":
            continue
        if result == "skipped" and changes_ok:
            if path_gated(jobs.get(name, {})) or (docs_only and code_gated(name, jobs)):
                continue
        problems.append(f"{name}: {result}")
    return problems


def _text(expression: Any) -> str:
    return " ".join(str(expression).replace("${{", "").replace("}}", "").split())


def called_problems(name: str, job: Mapping[str, Any], inner: Jobs) -> list[str]:
    """A called workflow's result says nothing about a job inside that was skipped. So each may be skipped only by
    an input that is a path gate, and the caller must run whenever one of those inputs is true."""
    problems = []
    for inner_name, body in sorted(inner.items()):
        given = _text(job.get("with", {}).get(str(body.get("if", "")).removeprefix("inputs."), ""))
        if not str(body.get("if", "")).startswith("inputs.") or not OUTPUT.search(given):
            problems.append(f"{name} / {inner_name}: its `if:` must be one input, `inputs.<gate>`, that {name} sets from a `changes` output")
        elif given not in _text(job.get("if", "")):
            problems.append(f"{name}: its `if:` must also be true when `{given}` is, or {inner_name} is skipped unseen")
    return problems


def structure(jobs: Jobs, called: Mapping[str, Jobs] | None = None) -> list[str]:
    """ci-ok must exist, run always, and need every other job. `called`: the jobs of the workflow a job calls."""
    if JOB not in jobs:
        return [f"no `{JOB}` job"]
    ok = jobs[JOB]
    problems = []
    if "always()" not in str(ok.get("if", "")):
        problems.append(f"{JOB} must run with `if: always()` (a skipped aggregate reads as green)")
    needs = ok.get("needs", [])
    needs = [needs] if isinstance(needs, str) else list(needs)
    missing = sorted(set(jobs) - {JOB} - set(needs))
    if missing:
        problems.append(f"{JOB} does not need: {', '.join(missing)}")
    if "code" not in jobs.get("changes", {}).get("outputs", {}):
        problems.append("`changes` must emit a `code` output")
    # Every job but the two must be skippable for a stated reason; otherwise it
    # would run (and cost a runner) on a docs-only PR.
    for name, job in sorted(jobs.items()):
        if name in ("changes", JOB) or name in ALWAYS_RUN:
            continue
        if not (path_gated(job) or code_gated(name, jobs)):
            problems.append(f"{name} is not gated on a `changes` output (it would run on docs-only PRs)")
        if called and name in called:
            problems += called_problems(name, job, called[name])
    return problems


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("mode", nargs="?", choices=("verdict", "check"), default="check",
                        help="verdict: judge $NEEDS; check: structural check (default)")
    parser.add_argument("workflow", nargs="?", help="workflow to read (default: ci.yml)")


def run(args: argparse.Namespace) -> int:
    path = args.workflow or str(core.REPO_ROOT / core.CI_WORKFLOW)
    jobs = core.load_jobs(path)
    if args.mode == "verdict":
        problems = verdict(json.loads(os.environ["NEEDS"]), jobs)
        for p in problems:
            core.out(f"::error::ci-ok: {p}")
        if problems:
            return core.EXIT_FAIL
        core.out("ci-ok: every needed job succeeded or was skipped for a stated reason")
        return core.EXIT_OK
    called = {name: inner for name, job in jobs.items() if (inner := core.called_jobs(path, job)) is not None}
    problems = structure(jobs, called)
    for p in problems:
        core.out(f"{path}: {p}")
    return core.EXIT_FAIL if problems else core.EXIT_OK
