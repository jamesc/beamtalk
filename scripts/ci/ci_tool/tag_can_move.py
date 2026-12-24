# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Will GitHub let this run move a rolling release's tag to its commit? (BT-5742)

A workflow's GITHUB_TOKEN may not bring in changes under .github/workflows/, and no `permissions:` key allows it.
GitHub accepts a changed workflow file all the same while the same file (path and contents) is on a branch
(https://docs.github.com/en/apps/oauth-apps/building-oauth-apps/scopes-for-oauth-apps, scope `workflow`). A run on
main's newest commit is fine. When main changes such a file again before the run publishes, its version is on no
branch any more and moving the tag is refused. The tag moves last, so the release then has the new files under the
old tag (edge run 51502662120). This check comes before any file is touched.

A deleted workflow file needs nothing: the nightly of 2026-12-14 (run 49248931276) moved its tag across one.

Looks at main first, then at the branch that holds this channel's files (`bt-ci hold-workflow-files`), and at the
other branches only for files that neither has, so it is a few API calls.

`--superseded-ok` is for a channel whose next run publishes anyway (edge): when main has a newer commit, a refusal is
a notice and exit 0. `can-move=true|false` goes to $GITHUB_OUTPUT, for the steps after it.

Usage: bt-ci tag-can-move --repo OWNER/NAME --tag edge --sha SHA [--superseded-ok]
"""

import argparse
import os
import subprocess
import sys
from typing import Iterable, Iterator, Sequence
from urllib.parse import quote

from . import core
from .core import GhError, GhRunner, gh_api

WORKFLOWS = ".github/workflows"
MAIN = "main"
PER_PAGE = 100


def holding_branch(tag: str) -> str:
    """The branch that keeps the workflow files of the build that `tag` moves to next."""
    return f"rolling-{tag}"


def missing(new: dict[str, str], old: dict[str, str], branches: Iterable[dict[str, str]]) -> list[str]:
    """The files of `new` that differ from `old` and are in none of `branches` ({path: blob sha} each)."""
    need = {path: blob for path, blob in new.items() if old.get(path) != blob}
    if need:
        for files in branches:  # lazy: each one costs an API call
            need = {path: blob for path, blob in need.items() if files.get(path) != blob}
            if not need:
                break
    return sorted(need)


def _workflows(run: GhRunner, repo: str, ref: str) -> dict[str, str]:
    listing = gh_api(run, f"repos/{repo}/contents/{WORKFLOWS}?ref={quote(ref, safe='')}", r'.[] | "\(.sha) \(.path)"')
    return {path: blob for blob, path in (line.split(" ", 1) for line in (listing or "").splitlines())}


def _branches(run: GhRunner, repo: str, first: Sequence[str]) -> Iterator[dict[str, str]]:
    for name in first:
        yield _workflows(run, repo, f"refs/heads/{name}")
    page = 1
    while True:
        names = (gh_api(run, f"repos/{repo}/branches?per_page={PER_PAGE}&page={page}", ".[].name") or "").splitlines()
        for name in names:
            if name not in first:
                yield _workflows(run, repo, f"refs/heads/{name}")
        if len(names) < PER_PAGE:
            return
        page += 1


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--repo", required=True, help="OWNER/NAME")
    parser.add_argument("--tag", required=True, help="the rolling release's tag")
    parser.add_argument("--sha", required=True, help="the commit about to be published")
    parser.add_argument("--superseded-ok", action="store_true", help="exit 0 if main has a newer commit to publish")


def _output(can_move: bool) -> None:
    path = os.environ.get("GITHUB_OUTPUT")
    if path:
        with open(path, "a", encoding="utf-8") as f:
            f.write(f"can-move={str(can_move).lower()}\n")


def _execute(args: argparse.Namespace, run: GhRunner) -> int:
    try:
        new = _workflows(run, args.repo, args.sha)
        if not new:
            raise GhError(f"{args.sha} has no files under {WORKFLOWS}")
        old_sha = gh_api(run, f"repos/{args.repo}/git/ref/tags/{args.tag}", ".object.sha")
        old = _workflows(run, args.repo, old_sha) if old_sha else {}
        files = missing(new, old, _branches(run, args.repo, (MAIN, holding_branch(args.tag))))
        superseded = bool(files) and args.superseded_ok and gh_api(
            run, f"repos/{args.repo}/compare/{MAIN}...{args.sha}", ".status") == "behind"
    except GhError as e:
        print(f"::error::could not tell whether `{args.tag}` can move to {args.sha}: {e}", file=sys.stderr)
        return core.EXIT_FAIL
    _output(not files)
    if not files:
        print(f"`{args.tag}` can move to {args.sha}.")
        return core.EXIT_OK
    why = (f"`{args.tag}` cannot move to {args.sha}: GitHub refuses it because these workflow files changed again since "
           f"and are on no branch any more: {', '.join(files)}. Nothing was published, the release is as it was.")
    if superseded:
        print(f"::notice::{why} {MAIN} has a newer commit, whose own run publishes.")
        return core.EXIT_OK
    print(f"::error::{why} To publish `{args.tag}`, start its workflow on {MAIN} again, and merge no workflow change "
          "until it is done (docs/development/releasing.md).", file=sys.stderr)
    return core.EXIT_FAIL


def run(args: argparse.Namespace) -> int:
    return _execute(args, subprocess.run)


def main(argv: Sequence[str] | None = None, run: GhRunner = subprocess.run) -> int:
    """Parse and run on their own, with `gh` injectable (the tests drive this)."""
    parser = argparse.ArgumentParser(prog="bt-ci tag-can-move", description=__doc__.split("\n\n", 1)[0])
    add_arguments(parser)
    return _execute(parser.parse_args(argv), run)
