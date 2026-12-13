# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci version-ahead`: check that main's VERSION is ahead of every published release (BT-5767).

Nightly and edge builds report `<VERSION>-<channel>+<sha>`, a semver
pre-release of VERSION. If VERSION is not bumped after a release is promoted,
those builds sort *before* the release they follow (0.7.0-nightly+abc < 0.7.0),
and anything that picks "the newest version" (install.sh, uat's J8 upgrade
journey) picks the wrong one. docs/development/releasing.md step 6 is the bump;
this check notices when it is missed.

Passes when VERSION is strictly greater (semver precedence) than the highest
published release: the highest version tag among `gh api repos/<repo>/releases`
that is neither a pre-release nor a draft. The highest, not GitHub's `latest`:
promote.yml marks every promoted release `latest`, so a patch for an older
minor (v0.7.1 promoted after v0.8.0) would hide an unbumped 0.8.0. So:

* a release-prep commit that sets VERSION to the version being released passes:
  that release is a pre-release until promotion, so it is not counted yet;
* after promotion that release equals VERSION, and the check fails until main
  is bumped to the next development version;
* a patch for an older minor (v0.7.1 while main is at 0.8.0) passes.

Releases whose tag is not a version are skipped (none are published today;
the rolling `edge` and `nightly` releases are pre-releases). No published
release at all passes. A `gh api` failure (a 404 for a wrong repo included)
fails: an unreadable release list is not evidence that VERSION is ahead.

Usage:
    bt-ci version-ahead --repo OWNER/NAME [--version-file VERSION]
    bt-ci version-ahead --highest-tag v0.7.0 [--version-file VERSION]
"""

import argparse
import json
import re
import subprocess
import sys
from pathlib import Path
from typing import Any, Callable, Sequence

from . import core
from .core import gh_http_status

PER_PAGE = 100

Runner = Callable[..., Any]  # subprocess.run, or a stand-in for it

FIX = ("bump main to the next development version: "
       "docs/development/releasing.md, \"Cutting a release\" step 6")

SEMVER_RE = re.compile(
    r"^v?(0|[1-9]\d*)\.(0|[1-9]\d*)\.(0|[1-9]\d*)"
    r"(?:-([0-9A-Za-z-]+(?:\.[0-9A-Za-z-]+)*))?"
    r"(?:\+[0-9A-Za-z-]+(?:\.[0-9A-Za-z-]+)*)?$")


class CheckError(Exception):
    """The check cannot run (bad input, unreadable release)."""


def semver_key(text: str) -> tuple[Any, ...]:
    """A sort key with semver 2.0.0 precedence for `text` (`v` prefix allowed).

    Build metadata is ignored; a version without a pre-release sorts after every
    pre-release of it; numeric identifiers compare numerically and sort before
    alphanumeric ones.
    """
    m = SEMVER_RE.match(text)
    if not m:
        raise CheckError(f"'{text}' is not a semver version (expected e.g. 0.8.0 or v0.7.0)")
    core = tuple(int(g) for g in m.group(1, 2, 3))
    pre = m.group(4)
    if pre is None:
        return core, (1,)
    idents = tuple((0, int(i), "") if i.isdigit() else (1, 0, i) for i in pre.split("."))
    return core, (0, idents)


def highest_release_tag(repo: str, run: Runner = subprocess.run) -> str | None:
    """The highest version tag among `repo`'s published releases, or None when it has none."""
    tags = []
    page = 1
    while True:
        path = f"repos/{repo}/releases?per_page={PER_PAGE}&page={page}"
        out = run(["gh", "api", path], capture_output=True, text=True)
        if out.returncode != 0:
            status = gh_http_status(out.stderr)
            raise CheckError(f"gh api {path} failed (HTTP {status}): "
                             f"{(out.stderr or '').strip() or 'no output'}")
        try:
            releases = json.loads(out.stdout)
        except json.JSONDecodeError as e:
            raise CheckError(f"gh api {path} returned unreadable JSON: {e}") from e
        tags += [r["tag_name"] for r in releases
                 if not r.get("prerelease") and not r.get("draft") and SEMVER_RE.match(r["tag_name"])]
        if len(releases) < PER_PAGE:
            break
        page += 1
    return max(tags, key=semver_key, default=None)


def check(version: str, highest_tag: str | None) -> tuple[bool, str]:
    """(ok, message) for VERSION `version` against the highest published release `highest_tag` (None: no release)."""
    if highest_tag is None:
        semver_key(version)
        return True, f"VERSION {version}: no published release yet, nothing to be ahead of."
    if semver_key(version) > semver_key(highest_tag):
        return True, f"VERSION {version} is ahead of the highest published release {highest_tag}."
    return False, (
        f"VERSION is {version}, but the highest published release is {highest_tag}. "
        f"main's VERSION must be strictly greater, or nightly and edge builds "
        f"({version}-nightly+<sha>) sort before the release they follow. Fix: {FIX}.")


def add_arguments(parser: argparse.ArgumentParser) -> None:
    source = parser.add_mutually_exclusive_group(required=True)
    source.add_argument("--repo", help="OWNER/NAME whose releases to read with `gh api`")
    source.add_argument("--highest-tag", help="the highest release tag, instead of asking GitHub")
    parser.add_argument("--version-file", default=str(core.REPO_ROOT / "VERSION"))


def _execute(args: argparse.Namespace, run: Runner) -> int:
    try:
        with open(args.version_file, encoding="utf-8") as f:
            version = f.read().strip()
        highest = args.highest_tag if args.repo is None else highest_release_tag(args.repo, run)
        ok, message = check(version, highest)
    except (CheckError, OSError) as e:
        print(f"::error::version check could not run: {e}", file=sys.stderr)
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
    parser = argparse.ArgumentParser(prog="bt-ci version-ahead", description=__doc__.split("\n\n", 1)[0])
    add_arguments(parser)
    return _execute(parser.parse_args(argv), run)
