# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Keep a rolling build's workflow files on a branch of their own until its tag has moved. (BT-5742)

GitHub lets a workflow's GITHUB_TOKEN move a tag to changed workflow files only while those files are on a branch
(see tag_can_move.py). This points the branch `rolling-<tag>` to the commit, so the files stay on one when main
changes them again before the publish. nightly.yml does it as it starts, when its commit is still main's; edge.yml
right before it publishes. The branches are permanent, belong to the workflows and are moved by force.

A refusal by GitHub is a warning and exit 0: the files were on no branch any more, and `bt-ci tag-can-move` decides
what that means. Anything else that goes wrong is an error.

Usage: bt-ci hold-workflow-files --repo OWNER/NAME --tag nightly --sha SHA
"""

import argparse
import subprocess
import sys
from typing import Sequence

from . import core
from .core import GhError, GhRunner, gh_api
from .tag_can_move import holding_branch

REFUSED = "Resource not accessible by integration"


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--repo", required=True, help="OWNER/NAME")
    parser.add_argument("--tag", required=True, help="the rolling release's tag")
    parser.add_argument("--sha", required=True, help="the commit whose workflow files are held")


def _execute(args: argparse.Namespace, run: GhRunner) -> int:
    branch = holding_branch(args.tag)
    refs = f"repos/{args.repo}/git/refs"
    try:
        if gh_api(run, f"repos/{args.repo}/git/ref/heads/{branch}", ".object.sha") is None:
            write = [refs, "-X", "POST", "-f", f"ref=refs/heads/{branch}", "-f", f"sha={args.sha}"]
        else:
            write = [f"{refs}/heads/{branch}", "-X", "PATCH", "-f", f"sha={args.sha}", "-F", "force=true"]
        path, *options = write
        if gh_api(run, path, ".object.sha", *options) is None:
            raise GhError(f"GitHub does not know {path}")
    except GhError as e:
        if REFUSED in str(e):
            print(f"::warning::`{branch}` could not be moved to {args.sha}: {e}")
            return core.EXIT_OK
        print(f"::error::`{branch}` could not be moved to {args.sha}: {e}", file=sys.stderr)
        return core.EXIT_FAIL
    print(f"`{branch}` holds the workflow files of {args.sha}.")
    return core.EXIT_OK


def run(args: argparse.Namespace) -> int:
    return _execute(args, subprocess.run)


def main(argv: Sequence[str] | None = None, run: GhRunner = subprocess.run) -> int:
    """Parse and run on their own, with `gh` injectable (the tests drive this)."""
    parser = argparse.ArgumentParser(prog="bt-ci hold-workflow-files", description=__doc__.split("\n\n", 1)[0])
    add_arguments(parser)
    return _execute(parser.parse_args(argv), run)
