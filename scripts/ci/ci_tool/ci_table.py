# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci ci-table`: the one table of what CI runs, and its readers (BT-6086, ADR 0159 decision 8).

scripts/ci/ci-table.toml holds, per ci.yml job, its group, `needs`, the `changes`
outputs that gate it, its shard count and its `just` recipes, and the path gates
(`[gate.*]`) a diff is matched against. Everything that needs one of those reads it
here:

  bt-ci ci-table shards          JSON {job: [1..N]} for each sharded job (ci.yml's
                                 `changes` job emits it; the matrices are fromJSON of it)
  bt-ci ci-table count JOB       a job's shard count (the Justfile's `linux_rust_shards`)
  bt-ci ci-table gates           changed paths on stdin -> `name=true|false` per `ci` path gate,
                                 and `erlang_order=both|runtime|stdlib|none` (`--all`: every
                                 gate true; `--set NAME=VALUE` overrides)
  bt-ci ci-table match GATE      changed paths on stdin -> true|false for one gate (`just
                                 ci-changed`'s skips; a failure prints nothing and exits non-zero)
  bt-ci ci-table check [ROOT]    the table agrees with ci.yml, the other workflows that run
                                 the same shards, the Justfile (its `run-` recipes included)
                                 and the composite actions
"""

import argparse
import fnmatch
import json
import re
import sys
import tomllib
from pathlib import Path
from typing import Any, Iterable, Mapping

from . import ci_ok, core

TABLE = Path("scripts/ci/ci-table.toml")
# The jobs that are plumbing: `changes` computes the gates and the shard matrices, `ci-ok`
# judges the rest. Neither has a row.
PLUMBING = {"changes", ci_ok.JOB}
# `changes` outputs the table does not compute: `code` is `bt-ci code-filter`'s, `corpus` is
# scripts/ci/corpus-gate.sh's, `erlang_order` is `gates`' combination of the `internal`
# gates, `shards` is the matrix table itself.
OTHER_OUTPUTS = {"code", "corpus", "erlang_order", "shards"}
SCOPES = {"ci", "internal", "local"}
SHARDS_OUTPUT = "shards"
BUILD_JOB = "build"

Table = Mapping[str, Any]


def load(root: Path = core.REPO_ROOT) -> dict[str, Any]:
    table: dict[str, Any] = tomllib.loads((root / TABLE).read_text(encoding="utf-8"))
    return table


def shard_count(table: Table, job: str) -> int:
    count: int = table["job"][job]["shards"]
    return count


def shard_matrix(table: Table) -> dict[str, list[int]]:
    """{job: [1..N]} for every job with more than one shard."""
    return {
        name: list(range(1, row["shards"] + 1))
        for name, row in table["job"].items()
        if row["shards"] > 1
    }


def matrix_expression(job: str) -> str:
    return f"${{{{ fromJSON(needs.changes.outputs.{SHARDS_OUTPUT})['{job}'] }}}}"


def gate_matches(table: Table, gate: str, paths: Iterable[str]) -> bool:
    """True when any path matches any pattern of `gate` (shell glob, `*` crosses `/`)."""
    patterns = table["gate"][gate]["patterns"]
    return any(fnmatch.fnmatchcase(p, pat) for p in paths for pat in patterns)


def erlang_order(table: Table, paths: list[str] | None) -> str:
    """Which part of the EUnit suite `test-runtime-order` runs (BT-6051): `both`, `runtime`,
    `stdlib` or `none`. The harness gate runs both; otherwise the part the diff touches."""
    if paths is None or gate_matches(table, "order_harness", paths):
        return "both"
    runtime = gate_matches(table, "order_runtime", paths)
    stdlib = gate_matches(table, "order_stdlib", paths)
    if runtime and stdlib:
        return "both"
    return "runtime" if runtime else "stdlib" if stdlib else "none"


def gate_values(table: Table, paths: Iterable[str] | None, overrides: Mapping[str, str]) -> dict[str, str]:
    """`name -> value` for every `ci` gate (`"true"|"false"`) and `erlang_order`; `paths=None`
    means every gate true (`erlang_order`: both)."""
    listed = list(paths) if paths is not None else None
    values = {
        name: "true" if listed is None or gate_matches(table, name, listed) else "false"
        for name, gate in table["gate"].items()
        if gate["scope"] == "ci"
    }
    values["erlang_order"] = erlang_order(table, listed)
    values.update(overrides)
    return values


def gate_patterns(table: Table) -> list[tuple[str, str]]:
    """(gate, pattern) for every pattern of every gate, in file order."""
    return [(name, pat) for name, gate in table["gate"].items() for pat in gate["patterns"]]


def _matrix_shards(job: Mapping[str, Any]) -> Any:
    return (job.get("strategy") or {}).get("matrix", {}).get("shard")


def _outputs(jobs: Mapping[str, Any]) -> set[str]:
    return set(jobs.get("changes", {}).get("outputs", {}))


def check(table: Table, jobs: Mapping[str, Any], root: Path = core.REPO_ROOT) -> list[str]:
    """Problems with the table against ci.yml's `jobs` and the files that read the same shards."""
    problems: list[str] = []
    rows = table["job"]
    for name in sorted(set(jobs) - PLUMBING - set(rows)):
        problems.append(f"{name}: a ci.yml job with no row in {TABLE}")
    for name in sorted(set(rows) - set(jobs)):
        problems.append(f"{name}: a row in {TABLE} for a job ci.yml does not have")
    outputs = _outputs(jobs)
    for name, row in sorted(rows.items()):
        job = jobs.get(name)
        if job is None:
            continue
        if ci_ok.needs_of(job) != row["needs"]:
            problems.append(f"{name}: needs {ci_ok.needs_of(job)} in ci.yml, {row['needs']} in the table")
        if sorted(ci_ok.gates(job)) != sorted(row["gates"]):
            problems.append(
                f"{name}: its `if:` reads {sorted(ci_ok.gates(job))} of `changes`, the table says {sorted(row['gates'])}"
            )
        for gate in row["gates"]:
            if gate not in outputs:
                problems.append(f"{name}: gate `{gate}` is not an output of the `changes` job")
        matrix = _matrix_shards(job)
        if row["shards"] > 1:
            if matrix != matrix_expression(name):
                problems.append(f"{name}: matrix `shard` must be `{matrix_expression(name)}` (the table has {row['shards']} shards), found {matrix!r}")
        elif matrix is not None:
            problems.append(f"{name}: has a `shard` matrix but the table says 1 shard")
    for name, gate in sorted(table["gate"].items()):
        if gate["scope"] not in SCOPES:
            problems.append(f"gate {name}: scope {gate['scope']!r} is not one of {sorted(SCOPES)}")
        if not gate["patterns"]:
            problems.append(f"gate {name}: no patterns")
        if gate["scope"] == "ci" and name not in outputs:
            problems.append(f"gate {name}: scope ci but `changes` has no output `{name}`")
    for name in sorted(outputs - set(table["gate"]) - OTHER_OUTPUTS):
        problems.append(f"`changes` output `{name}` is no gate in the table")
    if SHARDS_OUTPUT not in outputs:
        problems.append(f"the `changes` job must emit a `{SHARDS_OUTPUT}` output")
    problems += check_other_workflows(table, root)
    problems += check_readers(table, root)
    problems += check_run_only(table, root)
    return problems


def check_run_only(table: Table, root: Path) -> list[str]:
    """BT-6089/BT-6090: a job that `needs` the build job calls run-only recipes, never one that builds.

    Every `run-` recipe a row names is defined in the Justfile, and a row that needs `build`
    names no recipe that has a `run-` form (the plain recipe builds what the job downloaded).
    """
    justfile = root / "Justfile"
    if not justfile.exists():
        return []
    defined = set(re.findall(r"^(run-[\w-]+)(?=[ :])(?!\s*:=)", justfile.read_text(encoding="utf-8"), re.M))
    problems = []
    for name, row in sorted(table["job"].items()):
        consumer = BUILD_JOB in row["needs"]
        for recipe in row["recipes"]:
            if recipe.startswith("run-") and recipe not in defined:
                problems.append(f"{name}: `{recipe}` is not a recipe in the Justfile")
            if consumer and f"run-{recipe}" in defined:
                problems.append(f"{name}: needs `{BUILD_JOB}` but calls `{recipe}`, which builds; call `run-{recipe}`")
    return problems


def check_other_workflows(table: Table, root: Path) -> list[str]:
    """The workflows that run the same shards without a `changes` job use the table's numbers."""
    problems = []
    for key, other in sorted(table.get("other", {}).items()):
        path = root / other["file"]
        if not path.exists():
            continue  # a fixture root without the workflow
        job = core.load_jobs(path).get(other["job"])
        if job is None:
            problems.append(f"{other['file']}: no job `{other['job']}` (table entry `{key}`)")
            continue
        count = other["shards"] if "shards" in other else shard_count(table, other["shards_of"])
        if "matrix" in (job.get("strategy") or {}) and "include" in job["strategy"]["matrix"]:
            by_os: dict[str, list[Any]] = {}
            for entry in job["strategy"]["matrix"]["include"]:
                by_os.setdefault(str(entry["os"]), []).append(entry)
            for os_name, entries in sorted(by_os.items()):
                found = sorted(e.get("shard", 0) for e in entries)
                counts = {e.get("shards", 0) for e in entries}
                if found != list(range(1, count + 1)) or counts != {count}:
                    problems.append(f"{other['file']}: {os_name} shards {found} of {sorted(counts)}, the table says {count}")
        else:
            found = _matrix_shards(job)
            if found != list(range(1, count + 1)):
                problems.append(f"{other['file']}: job `{other['job']}` matrix shard is {found!r}, the table says {count}")
    return problems


def check_readers(table: Table, root: Path) -> list[str]:
    """The Justfile's shard count and the corpus action read the table, not a literal."""
    problems = []
    justfile = root / "Justfile"
    if justfile.exists():
        text = justfile.read_text(encoding="utf-8")
        defs = re.findall(r"^linux_rust_shards :=.*$", text, re.M)
        if len(defs) != 1 or "ci-table count test-rust" not in defs[0]:
            problems.append("Justfile: `linux_rust_shards` must be set once, from `bt-ci ci-table count test-rust`")
    action = root / ".github/actions/corpus-tier/action.yml"
    if action.exists():
        run = action.read_text(encoding="utf-8")
        if not re.search(r"ci-table count test-corpus", run) or re.search(r'count:\$\{?SHARD\}?/\d', run):
            problems.append("corpus-tier action: the shard count must come from `bt-ci ci-table count test-corpus`")
    return problems


def add_arguments(parser: argparse.ArgumentParser) -> None:
    sub = parser.add_subparsers(dest="mode", required=True, metavar="mode")
    sub.add_parser("shards", help="JSON {job: [1..N]} for every sharded job")
    count = sub.add_parser("count", help="a job's shard count")
    count.add_argument("job")
    gates = sub.add_parser("gates", help="changed paths on stdin -> name=value per ci path gate")
    gates.add_argument("--all", action="store_true", help="every gate true (a push to main)")
    gates.add_argument("--set", action="append", default=[], metavar="NAME=VALUE", help="override a gate")
    match = sub.add_parser("match", help="changed paths on stdin -> true|false for GATE")
    match.add_argument("gate")
    chk = sub.add_parser("check", help="the table agrees with ci.yml and the files that read it")
    chk.add_argument("root", nargs="?", type=Path, default=core.REPO_ROOT, help="repository root")


def run(args: argparse.Namespace) -> int:
    root = core.REPO_ROOT if args.mode != "check" else args.root.resolve()
    table = load(root)
    if args.mode == "shards":
        core.out(json.dumps(shard_matrix(table), separators=(",", ":")))
    elif args.mode == "count":
        if args.job not in table["job"]:
            core.err(f"no job `{args.job}` in {TABLE}")
            return core.EXIT_USAGE
        core.out(str(shard_count(table, args.job)))
    elif args.mode == "gates":
        overrides = dict(kv.split("=", 1) for kv in args.set)
        paths = None if args.all else core.parse_changed_paths(sys.stdin)
        for name, value in gate_values(table, paths, overrides).items():
            core.out(f"{name}={value}")
    elif args.mode == "match":
        if args.gate not in table["gate"]:
            core.err(f"no gate `{args.gate}` in {TABLE}")
            return core.EXIT_USAGE
        core.out("true" if gate_matches(table, args.gate, core.parse_changed_paths(sys.stdin)) else "false")
    else:
        problems = check(table, core.load_jobs(root / core.CI_WORKFLOW), root)
        for p in problems:
            core.out(f"{TABLE}: {p}")
        return core.EXIT_FAIL if problems else core.EXIT_OK
    return core.EXIT_OK
