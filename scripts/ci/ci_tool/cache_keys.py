# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci cache-keys`: fail when a cache `restore-keys` entry is not a prefix of its step's `key` (BT-5086).

`actions/cache` restores the newest entry whose key *starts with* a restore key.
An entry that is not a prefix of the primary key can never match a sibling of
that key, so a miss on the exact key always starts cold. The check compares the
raw template text (a `${{ ... }}` expression is an opaque token): a restore key
that is a textual prefix of the key template is a prefix of every rendered key.

Usage: bt-ci cache-keys [repo-root]
"""

import argparse
import re
from pathlib import Path

from . import core

KEY = re.compile(r"^(\s*)key:\s*(.+?)\s*$")
RESTORE = re.compile(r"^(\s*)restore-keys:\s*(\|[-+]?|>[-+]?)?\s*(.*?)\s*$")


def indent_of(line: str) -> int:
    return len(line) - len(line.lstrip())


def check_text(text: str) -> list[tuple[int, str, str]]:
    """Return a list of (line_no, restore_key, key) for every non-prefix restore key."""
    problems = []
    lines = text.splitlines()
    key, key_indent = None, -1
    i = 0
    while i < len(lines):
        line = lines[i]
        m = KEY.match(line)
        if m:
            key, key_indent = m.group(2).strip("'\""), len(m.group(1))
        m = RESTORE.match(line)
        if m and key is not None and len(m.group(1)) == key_indent:
            entries = []
            if m.group(2):  # block scalar: following, more-indented lines
                j = i + 1
                while j < len(lines) and (not lines[j].strip() or indent_of(lines[j]) > key_indent):
                    if lines[j].strip():
                        entries.append((j + 1, lines[j].strip()))
                    j += 1
                i = j - 1
            elif m.group(3):
                entries.append((i + 1, m.group(3).strip("'\"")))
            for no, entry in entries:
                if not key.startswith(entry):
                    problems.append((no, entry, key))
        i += 1
    return problems


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("root", nargs="?", type=Path, default=core.REPO_ROOT, help="repository root")


def run(args: argparse.Namespace) -> int:
    root: Path = args.root
    bad = 0
    for f in core.github_yaml_files(root):
        for no, entry, key in check_text(f.read_text()):
            bad += 1
            core.out(
                f"{f.relative_to(root)}:{no}: restore-key is not a prefix of the key",
                f"    restore-key: {entry}",
                f"    key:         {key}",
            )
    if bad:
        core.err(f"check_cache_keys: {bad} restore-key(s) can never match")
        return core.EXIT_FAIL
    return core.EXIT_OK
