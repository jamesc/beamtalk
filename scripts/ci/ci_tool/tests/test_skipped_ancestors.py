# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""No job is skipped because of an ancestor that another job was written to survive.

GitHub puts `success()` in front of an `if:` without a status function, and in place of a
missing one. `success()` is false when ANY ancestor was skipped, not only a job in `needs`. So
in `gate? -> window (if:) -> prepare (if: !cancelled() && ...) -> build (needs: prepare)`
a skipped `window` leaves `prepare` running and skips `build`, and the run is green. The
first release run of v0.10.0 built nothing that way.

A job in the workflow another job calls is checked as if it needed the calling job: whether
GitHub looks past the call is not documented, so nothing here depends on it.

The other direction is assumed: a job skipped INSIDE a call that succeeded does not skip the
caller's later jobs. `promote.yml` relies on it, and the v0.9.0 promotion shows it (run
50135812785: the inner `build` jobs were skipped, `make-latest` ran).
"""

import re
import unittest
from collections.abc import Mapping
from typing import Any

from ci_tool import ci_ok, core

# `success()` is what GitHub adds, so writing it changes nothing.
OWN_STATUS = re.compile(r"\b(always|cancelled|failure)\s*\(\s*\)")

WORKFLOWS = core.workflow_files(core.REPO_ROOT)


def has_own_status(job: Mapping[str, Any]) -> bool:
    return bool(OWN_STATUS.search(str(job.get("if", ""))))


def flatten(path: Any, jobs: Mapping[str, Any]) -> dict[str, dict[str, Any]]:
    """The jobs of a workflow and, as `caller / job`, those of the workflows they call."""
    flat = {}
    for name, job in jobs.items():
        flat[name] = {**job, "needs": ci_ok.needs_of(job)}
        inner = core.called_jobs(path, job)
        if inner is None:
            continue
        for inner_name, body in flatten(path, inner).items():
            needs = [f"{name} / {n}" for n in body["needs"]] or [name]
            flat[f"{name} / {inner_name}"] = {**body, "needs": needs}
    return flat


def lost_jobs(jobs: Mapping[str, Mapping[str, Any]]) -> dict[str, str]:
    """{job: why} for every job a skipped ancestor skips although a job between them runs."""

    def survived(name: str, past_a_survivor: bool) -> str | None:
        """An ancestor with an `if:` that a job between it and the start of the walk survives."""
        for need in jobs[name]["needs"]:
            if past_a_survivor and "if" in jobs[need]:
                return need
            found = survived(need, past_a_survivor or has_own_status(jobs[need]))
            if found:
                return found
        return None

    lost = {}
    for name, job in jobs.items():
        if not has_own_status(job) and (ancestor := survived(name, False)):
            lost[name] = f"skipped when `{ancestor}` is; give it an `if:` with `!cancelled()` and the results it needs"
    return lost


def job(needs=(), condition=None, **keys):
    return {"needs": list(needs), **({} if condition is None else {"if": condition}), **keys}


class Rule(unittest.TestCase):
    GATE = {
        "gate": job(),
        "window": job(["gate"], "needs.gate.outputs.green != 'true'"),
        "prepare": job(["gate", "window"], "${{ !cancelled() && needs.gate.result == 'success' }}"),
    }

    def lost(self, **more):
        return sorted(lost_jobs({**self.GATE, **more}))

    def test_a_bare_needs_after_a_survivor_is_found(self):
        self.assertEqual(self.lost(build=job(["prepare"])), ["build"])

    def test_a_condition_without_a_status_function_does_not_help(self):
        for condition in ("needs.prepare.result == 'success'", "success()", "inputs.x"):
            self.assertEqual(self.lost(build=job(["prepare"], condition)), ["build"], condition)

    def test_an_own_status_condition_is_enough(self):
        for condition in ("${{ !cancelled() && needs.prepare.result == 'success' }}", "always()"):
            self.assertEqual(self.lost(build=job(["prepare"], condition)), [], condition)

    def test_every_later_job_needs_one(self):
        ok = job(["prepare"], "!cancelled()")
        self.assertEqual(self.lost(build=ok, attach=job(["build"])), ["attach"])

    def test_a_job_skipped_with_all_that_leads_to_it_is_meant(self):
        # Nothing between them runs either: `changes` said no.
        self.assertEqual(lost_jobs({"a": job(), "b": job(["a"], "x"), "c": job(["b"]), "d": job(["c"])}), {})


class Workflows(unittest.TestCase):
    def test_no_workflow_loses_a_job(self):
        found = {
            f"{path.name}: {name}": why
            for path in WORKFLOWS
            for name, why in lost_jobs(flatten(path, core.load_jobs(path))).items()
        }
        self.assertEqual(found, {})

    def test_the_first_v0_10_0_release_is_found(self):
        # release.yml as that run had it: no condition of their own on the jobs after `prepare`.
        path = core.REPO_ROOT / ".github/workflows/release.yml"
        jobs = core.load_jobs(path)
        after = [n for n, j in jobs.items() if ci_ok.needs_of(j) in (["prepare"], ["prepare", "linux"])]
        # It had nine: the Windows one went with BT-7532.
        self.assertEqual(len(after), 8)
        for name in after:
            jobs[name] = {k: v for k, v in jobs[name].items() if k != "if"}
        found = {n for n in lost_jobs(flatten(path, jobs)) if " / " not in n}
        self.assertEqual(found, set(after))

    def test_a_release_that_left_a_job_out_is_red(self):
        jobs = core.load_jobs(core.REPO_ROOT / ".github/workflows/release.yml")
        last = jobs["release-complete"]
        self.assertEqual(last["if"], "${{ !cancelled() }}")
        # `otp-window` may be skipped, and `prepare` needs the gate; `discard` is a dry run's.
        expected = set(jobs) - {"window-gate", "otp-window", "discard", "release-complete"}
        self.assertEqual(set(ci_ok.needs_of(last)), expected)
