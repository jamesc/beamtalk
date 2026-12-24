# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Code every `bt-ci` subcommand shares: exit codes, output, repo and workflow access."""

import re
import subprocess
import sys
from pathlib import Path
from typing import Any, Callable, Iterable, Mapping

EXIT_OK = 0
EXIT_FAIL = 1  # the check found a problem
EXIT_USAGE = 2  # argparse's own code for a bad command line

# scripts/ci/ci_tool/core.py -> the repository root.
REPO_ROOT = Path(__file__).resolve().parents[3]
CI_WORKFLOW = Path(".github/workflows/ci.yml")


HTTP_STATUS_RE = re.compile(r"\bHTTP (\d{3})\b")


def gh_http_status(stderr: str | None) -> int | None:
    """The HTTP status `gh api` reports on stderr (`gh: Not Found (HTTP 404)`), or None."""
    m = HTTP_STATUS_RE.search(stderr or "")
    return int(m.group(1)) if m else None


GhRunner = Callable[..., Any]  # subprocess.run, or a stand-in for it


class GhError(Exception):
    """GitHub could not be asked."""


def gh_api(run: GhRunner, path: str, jq: str, *options: str) -> str | None:
    """What `gh api path --jq jq` prints; None for a 404. `options` are more arguments for gh, for a write."""
    result = run(["gh", "api", path, "--jq", jq, *options], capture_output=True, text=True)
    if result.returncode == 0:
        return str(result.stdout).strip()
    status = gh_http_status(result.stderr)
    if status == 404:
        return None
    raise GhError(f"gh api {path} failed (HTTP {status}): {(result.stderr or '').strip() or 'no output'}")


def out(*lines: str) -> None:
    """Print lines on stdout."""
    for line in lines:
        print(line)


def err(*lines: str) -> None:
    """Print lines on stderr."""
    for line in lines:
        print(line, file=sys.stderr)


def github_dir(root: Path) -> Path:
    return root / ".github"


def github_yaml_files(root: Path) -> list[Path]:
    """Every `.yml` under `.github/` (workflows, composite actions), sorted."""
    return sorted(github_dir(root).rglob("*.yml"))


def workflow_files(root: Path) -> list[Path]:
    """The workflow files, sorted: `.github/workflows/*.yml` and `*.yaml`."""
    return sorted((github_dir(root) / "workflows").glob("*.y*ml"))


def load_yaml(path: Path | str) -> dict[Any, Any]:
    """Parse a YAML file with PyYAML (imported here so text-only checks need none)."""
    import yaml  # type: ignore[import-untyped]  # no stubs on CI runners

    doc: dict[Any, Any] = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    return doc


def load_workflow(path: Path | str) -> dict[Any, Any]:
    """Parse a workflow file."""
    return load_yaml(path)


def load_jobs(path: Path | str) -> dict[str, Any]:
    """The `jobs:` mapping of a workflow."""
    jobs: dict[str, Any] = load_workflow(Path(path))["jobs"]
    return jobs


LOCAL_WORKFLOW = "./.github/workflows/"


def called_jobs(path: Path | str, job: Mapping[str, Any]) -> dict[str, Any] | None:
    """The jobs of the workflow in this repository that `job` (of the workflow at `path`) calls; None if it calls none."""
    uses = str(job.get("uses", ""))
    return load_jobs(Path(path).parent / uses.removeprefix(LOCAL_WORKFLOW)) if uses.startswith(LOCAL_WORKFLOW) else None


def load_ci_jobs(path: Path | str) -> dict[str, Any]:
    """`load_jobs`, with a job that calls a workflow here replaced by the jobs of that workflow, as if they
    stood in the caller: their `if:` has the inputs' values in it and their `needs` are the caller's."""
    jobs: dict[str, Any] = {}
    for name, job in load_jobs(path).items():
        inner = called_jobs(path, job)
        if inner is None:
            jobs[name] = job
            continue
        given = {k: str(v).strip().removeprefix("${{").removesuffix("}}").strip() for k, v in job.get("with", {}).items()}
        for inner_name, body in inner.items():
            condition = re.sub(r"\binputs\.(\w+)", lambda m: f"({given[m[1]]})", str(body.get("if", "")))
            jobs[inner_name] = {**body, "if": condition, "needs": job.get("needs", [])}
    return jobs


def on_block(doc: Mapping[Any, Any]) -> dict[str, Any]:
    """The `on:` mapping; YAML 1.1 reads the bare key `on` as the boolean True."""
    block: dict[str, Any] = doc.get("on") or doc.get(True) or {}
    return block


def tracked_files(root: Path) -> set[str]:
    """Repo-relative paths git tracks under `root`."""
    listing = subprocess.run(
        ["git", "-C", str(root), "ls-files"], capture_output=True, text=True, check=True
    ).stdout
    return set(listing.splitlines())


def parse_changed_paths(lines: Iterable[str]) -> list[str]:
    """Changed-file list as `git diff --name-only` prints it: one path a line, blanks dropped."""
    return [stripped for line in lines if (stripped := line.strip())]
