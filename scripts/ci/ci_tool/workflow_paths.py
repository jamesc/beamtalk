# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci workflow-paths`: fail when a path literal in a workflow gate matches nothing in the repo (BT-5032).

Two kinds of gate are read:

* every positive `paths:` list item in `.github/workflows/*.yml`;
* every argument of a `matches` / `flag matches` call in a workflow's shell;
* every pattern of every `[gate.*]` in scripts/ci/ci-table.toml (BT-6086: ci.yml's
  `changes` job and `just ci-changed` decide what runs from those).

A gate whose literal no longer names anything (a file became a directory, a
module moved) silently stops enabling its job. Patterns are shell-style globs
where `*` crosses `/`, as in the `matches` helper and, for our purposes, in
GitHub's `**`. Exclusions (`!pattern`, `paths-ignore:`) are not checked: a stale
one excludes nothing, so it cannot turn a job off. Tracked files come from `git ls-files`.

Usage: bt-ci workflow-paths [repo-root]
"""

import argparse
import fnmatch
import re
import shlex
from pathlib import Path
from typing import Collection, Iterator

from . import ci_table, core

PATHS_KEY = re.compile(r"^\s*paths:\s*$")
LIST_ITEM = re.compile(r"""^\s*-\s+(['"]?)(.+?)\1\s*(#.*)?$""")


def filter_patterns(text: str) -> Iterator[tuple[int, str]]:
    """Yield (line_no, pattern) for each `paths:` list item."""
    in_paths, indent = False, 0
    for no, line in enumerate(text.splitlines(), 1):
        if PATHS_KEY.match(line):
            in_paths, indent = True, len(line) - len(line.lstrip())
            continue
        if not in_paths:
            continue
        if not line.strip() or line.lstrip().startswith("#"):
            continue
        m = LIST_ITEM.match(line)
        if m and len(line) - len(line.lstrip()) >= indent:
            yield no, m.group(2)
        else:
            in_paths = False


def matches_patterns(text: str) -> Iterator[tuple[int, str]]:
    """Yield (line_no, pattern) for each argument of a shell `matches` call."""
    lines = text.splitlines()
    i = 0
    while i < len(lines):
        m = re.search(r"(?:^|[\s$(])(?:flag\s+)?matches\s+(?=\S)", lines[i])
        stripped = lines[i].lstrip()
        if not m or stripped.startswith("#") or stripped.startswith("matches()"):
            i += 1
            continue
        start = i
        stmt = lines[i][m.end():]
        while stmt.rstrip().endswith("\\") and i + 1 < len(lines):
            stmt = stmt.rstrip()[:-1] + " " + lines[i + 1].strip()
            i += 1
        stmt = re.sub(r"\)\s*$", "", stmt)
        try:
            tokens = shlex.split(stmt, comments=True)
        except ValueError:
            tokens = []
        for tok in tokens:
            yield start + 1, tok
        i += 1


def has_match(pattern: str, files: Collection[str]) -> bool:
    pattern = pattern.lstrip("!")
    if pattern in files:
        return True
    return any(fnmatch.fnmatchcase(f, pattern.replace("**", "*")) for f in files)


def find_stale(root: Path, files: Collection[str]) -> list[str]:
    stale = []
    for wf in core.workflow_files(root):
        text = wf.read_text()
        found = list(filter_patterns(text)) + list(matches_patterns(text))
        for no, pat in found:
            # Only repo-path-looking literals; skip shell variables and flags.
            if pat.startswith(("-", "!")) or "$" in pat or not pat.strip():
                continue
            if not has_match(pat, files):
                stale.append(f"{wf.relative_to(root)}:{no}: '{pat}' matches nothing in the repo")
    if (root / ci_table.TABLE).exists():
        for gate, pat in ci_table.gate_patterns(ci_table.load(root)):
            if not has_match(pat, files):
                stale.append(f"{ci_table.TABLE}: gate {gate}: '{pat}' matches nothing in the repo")
    return stale


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("root", nargs="?", type=Path, default=Path("."), help="repository root (default: .)")


def run(args: argparse.Namespace) -> int:
    root = args.root.resolve()
    stale = find_stale(root, core.tracked_files(root))
    if stale:
        core.err("❌ workflow path gates naming nothing (renamed or deleted?):", *("  " + s for s in stale))
        return core.EXIT_FAIL
    core.out("✅ every workflow path gate matches something in the repo")
    return core.EXIT_OK
