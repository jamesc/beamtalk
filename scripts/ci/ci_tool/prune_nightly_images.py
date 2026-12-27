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
import subprocess
from typing import Any, Iterable, Mapping, Sequence

from .core import GhRunner
from .ghcr import delete_versions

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
    return delete_versions(run, args.owner, args.package, lambda versions: to_delete(versions, args.keep),
                           "nightly images", f"the newest {args.keep} stay")


def run(args: argparse.Namespace) -> int:
    return _execute(args, subprocess.run)


def main(argv: Sequence[str] | None = None, run: GhRunner = subprocess.run) -> int:
    """Parse and run on their own, with `gh` injectable (the tests drive this)."""
    parser = argparse.ArgumentParser(prog="bt-ci prune-nightly-images", description=__doc__.split("\n\n", 1)[0])
    add_arguments(parser)
    return _execute(parser.parse_args(argv), run)
