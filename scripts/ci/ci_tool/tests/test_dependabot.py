# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for `bt-ci dependabot` (BT-6342): every composite action directory is listed in dependabot.yml."""

import shutil
import tempfile
import unittest
from pathlib import Path

from ci_tool.tests.cli_run import run_cli

FIXTURES = Path(__file__).resolve().parent / "fixtures" / "dependabot"
MISSING_B = "dependabot.yml: github-actions directories does not list /.github/actions/b\n"


class DependabotCommand(unittest.TestCase):
    """`bt-ci dependabot <root>` on a copy of each fixture repository: exit code and the exact report."""

    def run_on(self, fixture):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "repo"
            shutil.copytree(FIXTURES / fixture, root)
            return run_cli("dependabot", str(root))

    def test_each_fixture(self):
        cases = {
            "good": (0, ""),  # every action directory is listed
            "single-dir": (0, ""),  # one `directory:` entry covers the actions it names
            "missing": (1, MISSING_B),  # action b is listed nowhere
            "multi-dir": (1, MISSING_B),  # `directories:` lists a but not b
        }
        self.assertEqual(sorted(cases), sorted(p.name for p in FIXTURES.iterdir()))
        for name, (code, stdout) in cases.items():
            with self.subTest(name):
                self.assertEqual(self.run_on(name), {"exit": code, "stdout": stdout, "stderr": ""})

    def test_the_repos_own_dependabot_yml_lists_every_action(self):
        self.assertEqual(run_cli("dependabot"), {"exit": 0, "stdout": "", "stderr": ""})


if __name__ == "__main__":
    unittest.main()
