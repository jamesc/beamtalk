# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci dependabot`: fail when a composite action directory is not listed in dependabot.yml (BT-5137).

Dependabot finds workflows under `.github/workflows` from `/`, but each composite
action (`.github/actions/<name>/action.yml`) is a separate directory that must be
listed, or the action SHAs pinned there never get bumped.
"""

import argparse
from pathlib import Path
from typing import Any

from . import core


def listed(config: dict[str, Any]) -> set[str]:
    dirs: set[str] = set()
    for u in config["updates"]:
        if u["package-ecosystem"] == "github-actions":
            dirs.update(u.get("directories", []) + ([u["directory"]] if "directory" in u else []))
    return dirs


def missing(root: Path = core.REPO_ROOT) -> list[str]:
    config = core.load_yaml(root / ".github/dependabot.yml")
    have = listed(config)
    want = {"/" + str(p.parent.relative_to(root)) for p in (root / ".github/actions").glob("*/action.y*ml")}
    return sorted(want - have)


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("root", nargs="?", type=Path, default=core.REPO_ROOT, help="repository root")


def run(args: argparse.Namespace) -> int:
    bad = missing(args.root)
    for d in bad:
        core.out(f"dependabot.yml: github-actions directories does not list {d}")
    return core.EXIT_FAIL if bad else core.EXIT_OK
