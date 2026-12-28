# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci prune-dev-images`: delete old images of the tools, `beamtalk-dev`, from ghcr (BT-7273).

Users pin a digest, and an open task of beamtalk-factory keeps the image it began with. So an image goes by its age
alone, once it is older than DAYS: also one without a tag, which a second build of the same commit leaves behind.
The one that is `latest` stays however old it is.

Usage: bt-ci prune-dev-images --owner OWNER --package beamtalk-dev [--days N]
Needs: gh authenticated (GH_TOKEN) with `packages: write`.
"""

import argparse
import subprocess
from datetime import datetime, timedelta, timezone
from typing import Sequence

from .core import GhRunner
from .ghcr import Version, delete_versions

DAYS = 92


def to_delete(versions: Sequence[Version], days: int, now: datetime) -> list[Version]:
    """The versions older than `days` that aren't `latest`; each is {id, created_at, tags}."""
    limit = now - timedelta(days=days)
    return [v for v in versions if "latest" not in v["tags"] and datetime.fromisoformat(str(v["created_at"])) < limit]


def at_least_three_months(text: str) -> int:
    value = int(text)
    if value < DAYS:
        raise argparse.ArgumentTypeError(f"must be at least {DAYS}: an open task may still use a younger image")
    return value


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--owner", required=True, help="the user or organization that owns the package")
    parser.add_argument("--package", required=True, help="the container package's name")
    parser.add_argument("--days", type=at_least_three_months, default=DAYS, help=f"how old an image may get (default {DAYS})")


def _execute(args: argparse.Namespace, run: GhRunner, now: datetime) -> int:
    return delete_versions(run, args.owner, args.package, lambda versions: to_delete(versions, args.days, now),
                           "images of the tools", f"those of the last {args.days} days and `latest` stay")


def run(args: argparse.Namespace) -> int:
    return _execute(args, subprocess.run, datetime.now(timezone.utc))


def main(argv: Sequence[str], run: GhRunner, now: datetime) -> int:
    """Parse and run on their own, with `gh` and the time injectable (the tests drive this)."""
    parser = argparse.ArgumentParser(prog="bt-ci prune-dev-images", description=__doc__.split("\n\n", 1)[0])
    add_arguments(parser)
    return _execute(parser.parse_args(argv), run, now)
