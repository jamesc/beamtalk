# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci rolling-not-older`: refuse to replace a rolling release with an older build (BT-7043).

A re-run of an old edge.yml or nightly.yml run publishes that run's commit. That would put an older build
back as `edge` or `nightly`, which the packages' CI and beamtalk-uat install. So the commit must not be an ancestor of
the one the tag points to. The same commit may be published again, and so may one that is no ancestor
(newer, or on another line of history). No tag yet passes; a failing `gh api` call does not.

A publish moves the tag last, after the assets, so the tag names the last build that was published completely. When
one fails in between, a build older than the failed one but newer than the tag still passes. That is on purpose: it
replaces a half-published release with a complete one, and the failed build can be published again after it.

`--same` is for a job that adds to a published release or reports its files: the tag must point to that very commit,
and the release must not carry the title of an unfinished publish, whose files may already be on it.

Usage: bt-ci rolling-not-older --repo OWNER/NAME --tag edge --sha SHA [--same]
"""

import argparse
import subprocess
import sys
from typing import Any, Callable, Sequence

from . import core
from .core import gh_http_status

Runner = Callable[..., Any]  # subprocess.run, or a stand-in for it


# publish-rolling-release.sh gives the release this title, with the new commit, until it is done.
PUBLISHING = "Publishing "


class CheckError(Exception):
    """GitHub could not be asked."""


def _gh(run: Runner, path: str, jq: str) -> str | None:
    """What `gh api path --jq jq` prints; None for a 404."""
    out = run(["gh", "api", path, "--jq", jq], capture_output=True, text=True)
    if out.returncode == 0:
        return str(out.stdout).strip()
    status = gh_http_status(out.stderr)
    if status == 404:
        return None
    raise CheckError(f"gh api {path} failed (HTTP {status}): {(out.stderr or '').strip() or 'no output'}")


def check(status: str, tag: str, sha: str, published: str) -> tuple[bool, str]:
    """(ok, message) for `status`, GitHub's word for `sha` as seen from `published`, the tag's commit."""
    if status == "behind":
        return False, (
            f"{sha} is older than {published}, which `{tag}` has now, so publishing it would put an older build "
            f"back. Don't re-run an old run: to publish `{tag}` again, start its workflow on main instead.")
    if status in ("ahead", "identical", "diverged"):
        return True, f"{sha} is {status} compared with {published}, which `{tag}` has now."
    raise CheckError(f"unknown compare status {status!r}")


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--repo", required=True, help="OWNER/NAME")
    parser.add_argument("--tag", required=True, help="the rolling release's tag")
    parser.add_argument("--sha", required=True, help="the commit about to be published")
    parser.add_argument("--same", action="store_true", help="the release must have this very commit")


def _execute(args: argparse.Namespace, run: Runner) -> int:
    try:
        published = _gh(run, f"repos/{args.repo}/git/ref/tags/{args.tag}", ".object.sha")
        if args.same and published != args.sha:
            print(f"::error::`{args.tag}` has {published or 'no build'}, not {args.sha}, which this job belongs to. "
                  f"The run that published it sends its own files; to publish `{args.tag}` again, start its workflow "
                  "on main.", file=sys.stderr)
            return core.EXIT_FAIL
        if args.same:
            title = _gh(run, f"repos/{args.repo}/releases/tags/{args.tag}", ".name")
            if title is None or title.startswith(PUBLISHING):
                print(f"::error::`{args.tag}` is not a complete release (title: {title or 'no release'}): a newer publish "
                      f"stopped halfway, so its files may be another build's. To publish `{args.tag}` again, start its "
                      "workflow on main.", file=sys.stderr)
                return core.EXIT_FAIL
        if published is None:
            print(f"`{args.tag}` does not exist yet, nothing to be older than.")
            return core.EXIT_OK
        status = _gh(run, f"repos/{args.repo}/compare/{published}...{args.sha}", ".status")
        if status is None:
            raise CheckError(f"GitHub cannot compare {published} with {args.sha}")
        ok, message = check(status, args.tag, args.sha, published)
    except CheckError as e:
        print(f"::error::could not tell whether the build is older: {e}", file=sys.stderr)
        return core.EXIT_FAIL
    if ok:
        print(message)
        return core.EXIT_OK
    print(f"::error::{message}", file=sys.stderr)
    return core.EXIT_FAIL


def run(args: argparse.Namespace) -> int:
    return _execute(args, subprocess.run)


def main(argv: Sequence[str] | None = None, run: Runner = subprocess.run) -> int:
    """Parse and run on their own, with `gh` injectable (the tests drive this)."""
    parser = argparse.ArgumentParser(prog="bt-ci rolling-not-older", description=__doc__.split("\n\n", 1)[0])
    add_arguments(parser)
    return _execute(parser.parse_args(argv), run)
