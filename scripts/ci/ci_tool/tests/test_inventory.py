# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Every entry of scripts/ci is accounted for in testing-strategy.md (BT-6054).

The "What stays in `scripts/ci`" section says why each script that did not move into
`ci_tool` stays. This test fails when an entry is missing from it, or when it names a
script that no longer exists, so the list cannot drift from the directory.
"""

import re
import subprocess
import unittest

from ci_tool import core

DOC = core.REPO_ROOT / "docs/development/testing-strategy.md"
HEADING = "### What stays in `scripts/ci`"
NAMEY = re.compile(r"^[\w.-]+\.(sh|py|escript|txt|toml)$")


def entries() -> set[str]:
    out = subprocess.run(["git", "-C", str(core.REPO_ROOT), "ls-files", "scripts/ci"],
                         capture_output=True, text=True, check=True).stdout
    return {line.split("/")[2] for line in out.splitlines()}


def named() -> set[str]:
    text = DOC.read_text(encoding="utf-8")
    start = text.index(HEADING)
    end = text.index("\n### ", start + 1)
    return set(re.findall(r"`([^`\s,]+)`", text[start:end]))


class Inventory(unittest.TestCase):
    def test_every_entry_is_named(self):
        self.assertEqual(sorted(entries() - named()), [], "scripts/ci entries the doc does not account for")

    def test_every_named_script_exists(self):
        stale = sorted(n for n in named() if NAMEY.match(n) and n not in entries())
        self.assertEqual(stale, [], "the doc names scripts that are gone")


if __name__ == "__main__":
    unittest.main()
