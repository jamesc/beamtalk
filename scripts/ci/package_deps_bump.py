#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Open one bump PR per outdated registry dependency of a Beamtalk package (BT-6217).

Called by `.github/workflows/package-deps-bump.yml` from a package repo's checkout.
Input is the JSON array `beamtalk deps outdated --format json` prints. For each
dependency whose status is `outdated` it:

  1. skips it when a bump PR for that version, or a newer one, is already open;
  2. branches `deps/<name>-<version>` from the base branch, rewrites the exact pin
     in `beamtalk.toml`, runs `beamtalk deps update <name>` to refresh
     `beamtalk.lock`, commits and pushes;
  3. opens a PR (never merges it);
  4. closes the older open bump PRs for the same dependency, with a comment.

Pins stay exact: the version written is validated as `major.minor.patch`, and
only a bare-string entry in `[dependencies]` is ever edited.

Every external effect (git, beamtalk, the GitHub REST API) goes through one
`Runner`, so the tests drive the whole flow against a fixture project with a
recording fake: no registry and no GitHub write is reachable from a test.
"""

import argparse
import json
import os
import re
import subprocess
import sys
from pathlib import Path

VERSION_RE = re.compile(r"^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$")
NAME_RE = re.compile(r"^[a-z][a-z0-9_]*$")
BRANCH_PREFIX = "deps/"


class BumpError(Exception):
    """One dependency could not be bumped; the others still are."""


def version_key(v):
    return tuple(int(p) for p in v.split("."))


def branch_for(name, version):
    return f"{BRANCH_PREFIX}{name}-{version}"


def parse_bump_branch(branch):
    """`deps/yaml-0.3.0` -> ("yaml", "0.3.0"); None for any other branch."""
    if not branch.startswith(BRANCH_PREFIX):
        return None
    m = re.fullmatch(r"([a-z][a-z0-9_]*)-([0-9]+\.[0-9]+\.[0-9]+)", branch[len(BRANCH_PREFIX):])
    return (m.group(1), m.group(2)) if m else None


def outdated_deps(report):
    """The `outdated` rows of a `deps outdated --format json` array."""
    rows = []
    for row in report:
        if row.get("status") != "outdated":
            continue
        name, latest = row.get("name"), row.get("latest")
        if not isinstance(name, str) or not NAME_RE.match(name):
            raise BumpError(f"refusing a dependency with an invalid name: {name!r}")
        if not isinstance(latest, str) or not VERSION_RE.match(latest):
            raise BumpError(f"{name}: latest version {latest!r} is not an exact major.minor.patch")
        rows.append({"name": name, "pinned": row.get("pinned"), "latest": latest})
    return rows


def plan(dep, open_prs):
    """Decide what to do for one outdated dependency.

    `open_prs` are `{"number", "branch"}` for the open PRs. Returns
    `(action, detail, stale)`: `action` is `"skip"` (a bump PR for this version or a
    newer one is open; `detail` says which) or `"open"`; `stale` are the open PRs for
    older versions, to close. They are returned on the skip path too, so a run that
    failed after opening the new PR but before closing the old one heals next time.
    """
    same_dep = []
    for pr in open_prs:
        parsed = parse_bump_branch(pr["branch"])
        if parsed and parsed[0] == dep["name"]:
            same_dep.append((parsed[1], pr))
    current = [pr for v, pr in same_dep if version_key(v) >= version_key(dep["latest"])]
    stale = [pr for v, pr in same_dep if version_key(v) < version_key(dep["latest"])]
    if current:
        return "skip", f"PR #{current[0]['number']} ({current[0]['branch']}) is already open", stale
    return "open", None, stale


def edit_manifest(text, name, new_version):
    """Return `text` with `name`'s exact pin in `[dependencies]` set to `new_version`.

    Only a bare-string entry (`name = "1.2.3"`) is rewritten, and only inside the
    `[dependencies]` table; the rest of the file is byte-for-byte unchanged.
    """
    if not VERSION_RE.match(new_version):
        raise BumpError(f"{name}: {new_version!r} is not an exact major.minor.patch version")
    out, in_deps, changed = [], False, 0
    entry = re.compile(r'^(\s*' + re.escape(name) + r'\s*=\s*)"([^"]*)"(\s*(?:#.*)?)$')
    for line in text.splitlines(keepends=True):
        body = line.rstrip("\r\n")
        eol = line[len(body):]
        header = re.match(r"^\s*\[([^\]]+)\]\s*(?:#.*)?$", body)
        if header:
            in_deps = header.group(1).strip() == "dependencies"
        elif in_deps:
            m = entry.match(body)
            if m:
                body = f'{m.group(1)}"{new_version}"{m.group(3)}'
                changed += 1
        out.append(body + eol)
    if changed != 1:
        raise BumpError(
            f"{name}: expected one bare-string entry in [dependencies], found {changed}"
        )
    return "".join(out)


class Runner:
    """The only place an external command runs."""

    def run(self, argv, check=True):
        proc = subprocess.run(argv, capture_output=True, text=True)
        if check and proc.returncode != 0:
            raise BumpError(f"`{' '.join(argv)}` failed ({proc.returncode}): {proc.stderr.strip()}")
        return proc.stdout


def list_open_bump_prs(runner, repo):
    out = runner.run(
        ["gh", "api", "--paginate", "--slurp", f"repos/{repo}/pulls?state=open&per_page=100"]
    )
    prs = []
    for page in json.loads(out or "[]"):
        for pr in page:
            head = pr.get("head", {})
            if head.get("repo", {}).get("full_name") == repo and parse_bump_branch(head["ref"]):
                prs.append({"number": pr["number"], "branch": head["ref"]})
    return prs


def supersede(runner, repo, name, new, stale, current):
    """Close the older bump PRs for `name`, each with a comment pointing at `current`."""
    for old in stale:
        runner.run(
            ["gh", "api", "-X", "POST", f"repos/{repo}/issues/{old['number']}/comments",
             "-f", f"body=Superseded by {current} (`{name}` {new})."]
        )
        runner.run(["gh", "api", "-X", "PATCH", f"repos/{repo}/pulls/{old['number']}", "-f", "state=closed"])
        # Best effort: the PR is already closed, a missing branch is not an error.
        runner.run(["gh", "api", "-X", "DELETE", f"repos/{repo}/git/refs/heads/{old['branch']}"], check=False)


def bump(runner, repo, base, project, dep, open_prs, dry_run=False):
    """Open the bump PR for `dep` and close the superseded ones; returns a log line."""
    action, detail, stale = plan(dep, open_prs)
    name, new = dep["name"], dep["latest"]
    if action == "skip":
        if stale and not dry_run:
            supersede(runner, repo, name, new, stale, current=detail)
        return f"skip {name} {new}: {detail}"
    if dry_run:
        return f"would open {branch_for(name, new)} ({dep['pinned']} -> {new})"

    branch = branch_for(name, new)
    manifest = Path(project) / "beamtalk.toml"
    runner.run(["git", "checkout", "-q", "-B", branch, f"origin/{base}"])
    manifest.write_text(edit_manifest(manifest.read_text(), name, new))
    runner.run(["beamtalk", "deps", "update", name])
    files = ["beamtalk.toml"] + (["beamtalk.lock"] if (Path(project) / "beamtalk.lock").exists() else [])
    runner.run(["git", "add", "--", *files])
    runner.run(["git", "commit", "-q", "-m", f"Bump {name} from {dep['pinned']} to {new}"])
    # The branch lives in the bot's own `deps/` namespace, so a stale one from an
    # earlier closed PR is replaced, never someone else's work.
    runner.run(["git", "push", "--force", "origin", branch])
    body = (
        f"Bumps the registry dependency `{name}` from `{dep['pinned']}` to `{new}`.\n\n"
        "Opened by the package dependency bump workflow. The pin stays exact and "
        "`beamtalk.lock` was refreshed with `beamtalk deps update "
        f"{name}`. Review the dependency's changes, then merge when CI is green. "
        "This bot never merges."
    )
    created = json.loads(
        runner.run(
            [
                "gh", "api", "-X", "POST", f"repos/{repo}/pulls",
                "-f", f"title=Bump {name} from {dep['pinned']} to {new}",
                "-f", f"head={branch}", "-f", f"base={base}", "-f", f"body={body}",
            ]
        )
    )
    supersede(runner, repo, name, new, stale, current=f"#{created['number']}")
    return f"opened #{created['number']} for {name} {dep['pinned']} -> {new}"


def run(report, runner, repo, base, project, dry_run=False, log=print):
    """Bump every outdated dependency in `report`; returns the process exit status."""
    failures = 0
    try:
        deps = outdated_deps(report)
    except BumpError as e:
        log(f"error: {e}")
        return 1
    if not deps:
        log("No outdated registry dependencies.")
        return 0
    open_prs = list_open_bump_prs(runner, repo)
    for dep in deps:
        try:
            log(bump(runner, repo, base, project, dep, open_prs, dry_run))
        except BumpError as e:
            failures += 1
            log(f"error: {dep['name']}: {e}")
        finally:
            if not dry_run:
                # Leave the checkout clean for the next dependency.
                runner.run(["git", "checkout", "-q", "--detach", f"origin/{base}"], check=False)
                runner.run(["git", "reset", "-q", "--hard"], check=False)
    return 1 if failures else 0


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--report", required=True, help="file holding `beamtalk deps outdated --format json`")
    ap.add_argument("--repo", required=True, help="owner/name of the package repo")
    ap.add_argument("--base", required=True, help="base branch the PRs target")
    ap.add_argument("--project", default=".", help="directory holding beamtalk.toml")
    ap.add_argument("--dry-run", action="store_true", help="print what would be opened, change nothing")
    args = ap.parse_args(argv)
    report = json.loads(Path(args.report).read_text() or "[]")
    # `beamtalk deps update` and the git pathspecs below run from the project.
    os.chdir(args.project)
    return run(report, Runner(), args.repo, args.base, ".", args.dry_run)


if __name__ == "__main__":
    sys.exit(main())
