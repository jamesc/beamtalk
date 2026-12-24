#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""The binaries a release ships have one source: scripts/ci/release-binaries.txt (BT-6334).

just_recipes.py (`install`, `dist`, `pack-build`), `just uninstall` and
`just test-install` read it. scripts/install.sh is downloaded alone and cannot,
so its `OWNED_BINS` line must equal the file; this fails when it does not. It
also fails when a file that must read the list (package-release.sh, the
Justfile, the workflows) names a binary other than `beamtalk` itself again.
"""
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIST = "scripts/ci/release-binaries.txt"
# Files that used to carry their own copy; none may name a helper binary again.
NO_COPY = ["scripts/ci/package-release.sh", "Justfile", "scripts/ci/core-diff.just", ".github/workflows/release.yml",
           ".github/workflows/nightly.yml", ".github/workflows/windows-bundle-ctrl-c.yml"]


def listed(root):
    lines = (root / LIST).read_text().splitlines()
    return [l.strip() for l in lines if l.strip() and not l.lstrip().startswith("#")]


def check(root):
    root = Path(root)
    want = listed(root)
    problems = []
    if len(set(want)) != len(want) or not want:
        problems.append(f"{LIST}: empty or has a duplicate")
    m = re.search(r'^OWNED_BINS="([^"]*)"', (root / "scripts/install.sh").read_text(), re.M)
    if not m:
        problems.append("scripts/install.sh: no OWNED_BINS=\"...\" line")
    elif sorted(m.group(1).split()) != sorted(want):
        problems.append(f"scripts/install.sh: OWNED_BINS is `{m.group(1)}`, {LIST} says `{' '.join(want)}`")
    helpers = [b for b in want if b != "beamtalk"]
    for path in NO_COPY:
        for n, line in enumerate((root / path).read_text().splitlines(), 1):
            # Two names can be a subset a step needs (coverage-build checks the two
            # port binaries); three or more is the shipped set again.
            if sum(b in line for b in helpers) >= 3:
                problems.append(f"{path}:{n}: names several shipped binaries; read {LIST} instead")
    return problems


def main():
    problems = check(ROOT)
    for p in problems:
        print(f"❌ {p}")
    if not problems:
        print("✅ the shipped-binaries list agrees everywhere")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main())
