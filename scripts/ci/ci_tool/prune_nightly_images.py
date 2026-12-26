# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci prune-nightly-images`: delete the oldest nightly IDE images from ghcr (BT-7006).

nightly.yml pushes one `beamtalk-ide:nightly-<sha>` a night for beamtalk-uat. Nobody installs them, so the newest
KEEP stay (to reproduce what a recent uat run saw) and the older ones go. A package version is deleted only if it has
tags and EVERY one starts with `nightly-`: a release (`<version>`, `latest`), a candidate (`rc-<sha>`), a dry run and
an untagged version are never touched, not even when one shares its digest with a nightly.
So one leftover stays: a second push for the same commit moves `nightly-<sha>`, and the first version is then untagged.

Usage: bt-ci prune-nightly-images --owner OWNER --package beamtalk-ide [--keep N]
Needs: gh authenticated (GH_TOKEN) with `packages: write`.
"""

import argparse
import json
import subprocess
import sys
from typing import Any, Iterable, Mapping, Sequence

from . import core
from .core import GhError, GhRunner, gh_api

PREFIX = "nightly-"
KEEP = 14


def to_delete(versions: Iterable[Mapping[str, Any]], keep: int) -> list[Mapping[str, Any]]:
    """The nightly-only versions after the newest `keep`; each is {id, created_at, tags}."""
    nightly = [v for v in versions if v["tags"] and all(t.startswith(PREFIX) for t in v["tags"])]
    # ISO 8601 in UTC, so the text sorts by time.
    return sorted(nightly, key=lambda v: str(v["created_at"]), reverse=True)[keep:]


def positive(text: str) -> int:
    value = int(text)
    if value < 1:
        raise argparse.ArgumentTypeError("must be at least 1: tonight's image is one of them")
    return value


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--owner", required=True, help="the user or organization that owns the package")
    parser.add_argument("--package", required=True, help="the container package's name")
    parser.add_argument("--keep", type=positive, default=KEEP, help=f"how many nightly images stay (default {KEEP})")


def _execute(args: argparse.Namespace, run: GhRunner) -> int:
    try:
        kind = gh_api(run, f"users/{args.owner}", ".type")
        if kind is None:
            raise GhError(f"no user or organization {args.owner}")
        base = f"{'orgs' if kind == 'Organization' else 'users'}/{args.owner}/packages/container/{args.package}/versions"
        listing = gh_api(run, f"{base}?per_page=100", ".[] | {id, created_at, tags: .metadata.container.tags}", "--paginate")
        if listing is None:
            raise GhError(f"no package {args.package}, or no access to it")
        old = to_delete([json.loads(line) for line in listing.splitlines()], args.keep)
    except GhError as e:
        print(f"::warning::could not delete old nightly images: {e}", file=sys.stderr)
        return core.EXIT_FAIL
    failed = 0
    for version in old:
        name = f"{args.package}:{', '.join(version['tags'])} ({version['created_at']})"
        try:
            # A 404 means that it is gone already.
            gh_api(run, f"{base}/{version['id']}", ".", "-X", "DELETE")
            print(f"Deleted {name}.")
        except GhError as e:
            # The others still go: one that GitHub never lets go must not keep every older one.
            failed += 1
            print(f"::warning::could not delete {name}: {e}", file=sys.stderr)
    print(f"{len(old) - failed} nightly images deleted; the newest {args.keep} stay.")
    return core.EXIT_FAIL if failed else core.EXIT_OK


def run(args: argparse.Namespace) -> int:
    return _execute(args, subprocess.run)


def main(argv: Sequence[str] | None = None, run: GhRunner = subprocess.run) -> int:
    """Parse and run on their own, with `gh` injectable (the tests drive this)."""
    parser = argparse.ArgumentParser(prog="bt-ci prune-nightly-images", description=__doc__.split("\n\n", 1)[0])
    add_arguments(parser)
    return _execute(parser.parse_args(argv), run)
