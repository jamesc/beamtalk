# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci ci-recipes` (BT-6047): `just ci` runs what CI runs.

scripts/ci/ci-table.toml (BT-6086) maps each ci.yml job to the `just` recipes it runs
(and holds its shards, `needs` and path gates, which `bt-ci ci-table check` checks);
scripts/ci/ci-recipes.toml has the explicit "CI-only" list: recipes ci.yml calls
that `just ci` deliberately does not reach, each with a reason.

This check fails when:
  * (BT-6339) any workflow or composite action under .github/ runs `just X` where X is not
    a recipe (a deleted or renamed recipe a workflow still calls; ci.yml is not the only
    caller: nightly.yml, release.yml, coverage.yml and the actions call recipes too);
  * a job's recipes (parsed from ci.yml and the composite actions it uses)
    differ from the table row for that job;
  * ci.yml calls a recipe that is neither reachable from `ci` nor CI-only;
  * a CI-only entry has no reason, names a recipe ci.yml no longer calls, or
    is in fact reachable from `ci` (a stale entry);
  * (BT-6048) the Windows `ci` (the `[windows] ci:` dependency list in the Justfile)
    and the Unix `ci` differ without saying so: every recipe the Unix `ci` reaches
    must be reached by the Windows one or sit in a [[windows_ci_skips]] group with a
    reason; a skip entry that Windows runs after all, that Unix `ci` no longer reaches
    or that is not a recipe is stale; and the Windows `ci` may not run anything the
    Unix one does not;
  * `ci-changed` does not name every recipe `ci` reaches (it may skip some by
    path, but a recipe added to `ci` has to be added there too). The `ci-*`
    orchestration recipes are exempt, and so is anything under
    [ci_changed_skips] with a reason;
  * (BT-7246) a recipe exists on Linux or on macOS only. `just --dump` and `--summary`
    leave out the recipes of another system, so this check and `lint-docs-refs` would call
    it missing on the other one, and a `[unix]` recipe that runs it would fail there.

Run as `python3 scripts/ci/bt-ci ci-recipes`; `just check-ci-recipes` does.
"""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import tomllib
from pathlib import Path
from typing import Any

from . import core

ROOT = core.REPO_ROOT
TABLE = ROOT / "scripts/ci/ci-recipes.toml"
# BT-6086: the job rows (recipes per ci.yml job, with shards, needs and gates) are the shard
# table's; this file keeps the CI-only list and the skips.
JOB_TABLE = ROOT / "scripts/ci/ci-table.toml"
WORKFLOW = ROOT / core.CI_WORKFLOW

_JUST_CALL = re.compile(r"(?<![\w./-])(?:just|ci_group)\s+(?:--[\w-]+\s+)*((?:[A-Za-z][\w-]*[ \t]*)+)")


def recipes_called(text: str, known: set[str]) -> set[str]:
    """Recipes named by `just a b c` invocations in a shell snippet.

    Comment lines are ignored. Only words that are real recipes count, so
    arguments (`just test-corpus count:1/2`) do not.
    """
    found: set[str] = set()
    for line in text.splitlines():
        if line.lstrip().startswith("#"):
            continue
        for m in _JUST_CALL.finditer(line):
            for word in m.group(1).split():
                if word in known:
                    found.add(word)
    return found


_JUST_FIRST = re.compile(r"(?<![\w./-])just\s+(?:--[\w-]+(?:=\S+)?\s+)*([A-Za-z][\w-]*)")


def unknown_calls(text: str, known: set[str]) -> set[str]:
    """Words a `just <word>` in a shell snippet names as the recipe that are not recipes.

    Only the first word after `just` (and its `--flags`) is the recipe; the rest are
    arguments or further recipes, which `recipes_called` handles. Comment lines are skipped.
    """
    unknown: set[str] = set()
    for line in text.splitlines():
        if line.lstrip().startswith("#"):
            continue
        for m in _JUST_FIRST.finditer(line):
            if m.group(1) not in known:
                unknown.add(m.group(1))
    return unknown


def step_texts(doc: dict[str, Any]) -> list[str]:
    """Every `run:` body in a workflow's jobs or a composite action's steps."""
    steps: list[Any] = []
    for spec in (doc.get("jobs") or {}).values():
        steps += spec.get("steps") or []
    steps += (doc.get("runs") or {}).get("steps") or []
    return [str(step["run"]) for step in steps if isinstance(step, dict) and "run" in step]


def unknown_recipe_errors(recipes: dict[str, Any], docs: dict[str, dict[str, Any]]) -> list[str]:
    """`just X` calls, in any workflow or action, that name no recipe."""
    known = set(recipes)
    errors: list[str] = []
    for name, doc in sorted(docs.items()):
        called: set[str] = set()
        for text in step_texts(doc):
            called |= unknown_calls(text, known)
        for word in sorted(called):
            errors.append(f"{name} runs `just {word}`, which is not a recipe in the Justfile")
    return errors


def load_recipes() -> dict[str, Any]:
    out = subprocess.run(
        ["just", "--dump", "--dump-format", "json"],
        cwd=ROOT,
        check=True,
        capture_output=True,
        text=True,
    ).stdout
    recipes: dict[str, Any] = json.loads(out)["recipes"]
    return recipes


def body_text(recipe: dict[str, Any]) -> str:
    lines = []
    for line in recipe["body"]:
        lines.append("".join(p for p in line if isinstance(p, str)))
    return "\n".join(lines)


def reachable(recipes: dict[str, Any], root: str) -> set[str]:
    """Recipes `root` runs: its dependencies and the `just X` calls in bodies."""
    known = set(recipes)
    seen: set[str] = set()
    todo = [root]
    while todo:
        name = todo.pop()
        if name in seen or name not in recipes:
            continue
        seen.add(name)
        r = recipes[name]
        todo += [d["recipe"] for d in r["dependencies"]]
        todo += sorted(recipes_called(body_text(r), known))
    return seen - {root}


def covered(recipes: dict[str, Any], root: str) -> set[str]:
    """`reachable`, plus the pure aggregates whose every dependency is reachable.

    `fmt-check` is `fmt-check-rust fmt-check-erlang ...` with no body of its own;
    `just ci` runs each of those through `lint`, so the aggregate is covered even
    though nothing names it.
    """
    reach = reachable(recipes, root)
    # BT-6089: a recipe is "build, then its run-only form", so reaching `run-X` after a shared
    # build is running `X`: ci.yml's `X` is covered by a `just ci` that runs `run-X`.
    reach |= {name for name in recipes if f"run-{name}" in reach}
    changed = True
    while changed:
        changed = False
        for name, r in recipes.items():
            deps = [d["recipe"] for d in r["dependencies"]]
            if name not in reach and not body_text(r).strip() and deps and all(d in reach for d in deps):
                reach.add(name)
                changed = True
    return reach


INPUT_TEST = re.compile(r"inputs\.([\w-]+)\s*(==|!=)\s*'([^']*)'")
INPUT_REF = re.compile(r"^\$\{\{\s*inputs\.([\w-]+)\s*\}\}$")


def action_inputs(action: dict[str, Any], given: dict[str, Any], outer: dict[str, str]) -> dict[str, str]:
    """The values of a composite action's inputs for one `uses:`: `with:` (an `${{ inputs.X }}`
    from the caller resolved to the caller's value), else the action's default."""
    values: dict[str, str] = {}
    for name, spec in (action.get("inputs") or {}).items():
        value = given.get(name, (spec or {}).get("default", ""))
        ref = INPUT_REF.match(str(value).strip())
        values[name] = outer.get(ref.group(1), "") if ref else str(value)
    return values


def step_enabled(step: dict[str, Any], inputs: dict[str, str]) -> bool:
    """False when a step's `if:` tests an input against a literal and the input's value fails it
    (BT-6090: setup-beamtalk's `from-build` steps belong to a job only when it sets it). Any other
    condition is assumed true, so a job is never credited with fewer recipes than it can run."""
    for name, op, literal in INPUT_TEST.findall(str(step.get("if", ""))):
        if name in inputs and ((inputs[name] == literal) != (op == "==")):
            return False
    return True


def action_recipes(uses: str, given: dict[str, Any], outer: dict[str, str], known: set[str]) -> set[str]:
    action = core.load_yaml(ROOT / uses[2:] / "action.yml")
    inputs = action_inputs(action, given, outer)
    found: set[str] = set()
    for sub in action.get("runs", {}).get("steps", []):
        if not step_enabled(sub, inputs):
            continue
        if "run" in sub:
            found |= recipes_called(sub["run"], known)
        if str(sub.get("uses", "")).startswith("./.github/actions/"):
            found |= action_recipes(sub["uses"], sub.get("with") or {}, inputs, known)
    return found


def job_recipes(workflow: dict[str, Any], known: set[str]) -> dict[str, set[str]]:
    jobs: dict[str, set[str]] = {}
    for job, spec in workflow["jobs"].items():
        found: set[str] = set()
        for step in spec.get("steps") or []:
            if "run" in step:
                found |= recipes_called(step["run"], known)
            uses = step.get("uses", "")
            if uses.startswith("./.github/actions/"):
                found |= action_recipes(uses, step.get("with") or {}, {}, known)
        if found:
            jobs[job] = found
    return jobs


def windows_ci_roots(justfile_text: str) -> list[str]:
    """The dependencies of the `[windows]` `ci` recipe, read from the Justfile text."""
    m = re.search(r"^\[windows\]\n(?:\[[^\n]*\]\n)*ci:([^\n]*)$", justfile_text, re.MULTILINE)
    return m.group(1).split() if m else []


_ATTRIBUTE = re.compile(r"^\[([^\]\n]*)\]\s*(?:#.*)?$")
_RECIPE_NAME = re.compile(r"^@?([A-Za-z_][\w-]*)\b.*:(?!=)")


def one_system_errors(just_files: dict[str, str]) -> list[str]:
    """Recipes marked `[linux]` without a `[macos]` twin, or the other way round (BT-7246).

    Read from the text, because `just --dump` shows only the recipes of the system it runs on.
    """
    systems: dict[str, set[str]] = {}
    where: dict[str, str] = {}
    for file, text in just_files.items():
        marks: set[str] = set()
        for line in text.splitlines():
            if m := _ATTRIBUTE.match(line):
                marks |= {word.strip() for word in m.group(1).split(",")}
            elif (m := _RECIPE_NAME.match(line)) and marks:
                systems.setdefault(m.group(1), set()).update(marks & {"linux", "macos", "unix"})
                where[m.group(1)] = file
                marks = set()
            elif not line.startswith("#"):
                marks = set()
    return [
        f"{where[name]}: `{name}` is a recipe on {next(iter(found))} only: mark it `[unix]`, or add a twin "
        f"for the other system (`just --dump` leaves it out there, so this check fails)"
        for name, found in sorted(systems.items())
        if found in ({"linux"}, {"macos"})
    ]


def windows_ci_errors(recipes: dict[str, Any], roots: list[str], table: dict[str, Any], unix_reach: set[str]) -> list[str]:
    """Differences between the Unix and Windows `ci` that nobody wrote down (BT-6048)."""
    errors: list[str] = []
    if not roots:
        return ["no `[windows]` `ci:` recipe found in the Justfile (the Windows `ci` list)"]
    win_reach = set(roots)
    for root in roots:
        if root not in recipes:
            errors.append(f"the Windows `ci` depends on `{root}`, which is not a recipe")
        win_reach |= reachable(recipes, root)
    skipped: dict[str, str] = {}
    for group in table.get("windows_ci_skips", []):
        reason = str(group.get("reason", "")).strip()
        if not reason:
            errors.append(f"[[windows_ci_skips]] group {sorted(group.get('recipes', []))[:3]} has no reason")
        for name in group.get("recipes", []):
            if name in skipped:
                errors.append(f"[[windows_ci_skips]] lists `{name}` twice")
            skipped[name] = reason
    for name in sorted(skipped):
        if name not in recipes:
            errors.append(f"[[windows_ci_skips]] `{name}` is not a recipe")
        elif name not in unix_reach:
            errors.append(f"[[windows_ci_skips]] `{name}` is not reached by the Unix `ci`; remove the entry")
        if name in win_reach:
            errors.append(f"[[windows_ci_skips]] `{name}` is reached by the Windows `ci`; remove the entry")
    for name in sorted(n for n in unix_reach - win_reach - set(skipped) if not n.startswith("ci-")):
        errors.append(
            f"the Unix `ci` reaches `{name}` but the Windows `ci` neither runs it nor lists it "
            f"under [[windows_ci_skips]] with a reason"
        )
    # An aggregate with no body of its own (`test`) counts when everything it depends on is reached.
    unix_covered = covered(recipes, "ci")
    for name in sorted(win_reach - unix_covered):
        errors.append(f"the Windows `ci` runs `{name}`, which the Unix `ci` does not reach")
    return errors


def check(
    recipes: dict[str, Any],
    workflow: dict[str, Any],
    table: dict[str, Any],
    ci_changed_text: str | None = None,
    windows_roots: list[str] | None = None,
) -> list[str]:
    errors: list[str] = []
    known = set(recipes)
    parsed = job_recipes(workflow, known)
    rows = {j: set(r) for j, r in table.get("jobs", {}).items()}
    ci_only: dict[str, str] = table.get("ci_only", {})
    reach = covered(recipes, "ci")

    for job in sorted(set(parsed) | set(rows)):
        if job not in rows:
            errors.append(f"ci.yml job `{job}` runs {sorted(parsed[job])} but has no row in the table")
        elif job not in parsed:
            errors.append(f"table row `{job}` names no job that runs a just recipe in ci.yml")
        elif parsed[job] != rows[job]:
            errors.append(
                f"job `{job}`: ci.yml runs {sorted(parsed[job])}, table says {sorted(rows[job])}"
            )

    called = set().union(*parsed.values()) if parsed else set()
    for name in sorted(called):
        if name not in reach and name not in ci_only:
            errors.append(
                f"ci.yml calls `just {name}`, which `just ci` does not reach and is not on the "
                f"[ci_only] list: add it to `ci` or list it with a reason"
            )
    for name, reason in sorted(ci_only.items()):
        if not str(reason).strip():
            errors.append(f"[ci_only] `{name}` has no reason")
        if name not in recipes:
            errors.append(f"[ci_only] `{name}` is not a recipe")
        elif name not in called:
            errors.append(f"[ci_only] `{name}` is not called by ci.yml any more; remove the entry")
        if name in reach:
            errors.append(f"[ci_only] `{name}` is reachable from `just ci`; remove the entry")

    if windows_roots is not None:
        errors += windows_ci_errors(recipes, windows_roots, table, reachable(recipes, "ci"))

    if "ci-changed" in recipes:
        text = ci_changed_text if ci_changed_text is not None else body_text(recipes["ci-changed"])
        named = recipes_called(text, known) | {
            d["recipe"] for d in recipes["ci-changed"]["dependencies"]
        }
        covered_by = set(named)
        for n in named:
            covered_by |= reachable(recipes, n) | {n}
        skips = table.get("ci_changed_skips", {})
        for name in sorted(skips):
            if not str(skips[name]).strip():
                errors.append(f"[ci_changed_skips] `{name}` has no reason")
            if name in named:
                errors.append(f"[ci_changed_skips] `{name}` is named by `ci-changed`; remove the entry")
        for name in sorted(
            n
            for n in reachable(recipes, "ci") - covered_by - set(skips)
            if not n.startswith("ci-")
        ):
            errors.append(
                f"`just ci` reaches `{name}` but `ci-changed` never names it "
                f"(it may skip it by path, but it has to say so)"
            )
    return errors


def add_arguments(parser: argparse.ArgumentParser) -> None:
    """No arguments: the repository's Justfile, ci.yml and table are read."""


def run(args: argparse.Namespace) -> int:
    recipes = load_recipes()
    workflow = {"jobs": core.load_ci_jobs(WORKFLOW)}
    table = tomllib.loads(TABLE.read_text(encoding="utf-8"))
    # A job with no recipe has a row in the shard table but nothing to check here.
    table["jobs"] = {
        job: row["recipes"]
        for job, row in tomllib.loads(JOB_TABLE.read_text(encoding="utf-8"))["job"].items()
        if row["recipes"]
    }
    justfile = (ROOT / "Justfile").read_text(encoding="utf-8")
    errors = check(recipes, workflow, table, windows_roots=windows_ci_roots(justfile))
    docs = {
        str(path.relative_to(ROOT)): doc
        for path in core.github_yaml_files(ROOT)
        if isinstance(doc := core.load_yaml(path), dict)
    }
    errors += unknown_recipe_errors(recipes, docs)
    just_files = [ROOT / "Justfile", *sorted((ROOT / "scripts/ci").glob("*.just"))]
    errors += one_system_errors({str(p.relative_to(ROOT)): p.read_text(encoding="utf-8") for p in just_files})
    for e in errors:
        core.err(f"❌ {e}")
    if errors:
        return core.EXIT_FAIL
    core.out("✅ ci-recipes: every recipe ci.yml calls is reachable from `just ci` or listed CI-only, and every `just X` in any workflow or action is a recipe")
    return core.EXIT_OK
