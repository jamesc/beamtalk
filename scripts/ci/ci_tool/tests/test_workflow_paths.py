# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.workflow_paths (ported from test_check_workflow_paths.py, BT-5032)."""

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from ci_tool import workflow_paths as c
from ci_tool.tests.cli_run import run_cli

FILES = {
    "crates/x/src/build_stdlib/mod.rs",
    "docs/a.md",
    "Justfile",
    ".github/workflows/ci.yml",
}

WORKFLOW = """\
on:
  push:
    paths:
      - '**'
      - '!docs/**'
      - 'crates/x/src/build_stdlib.rs'
      - docs/a.md   # trailing comment
    branches: [main]
jobs:
  changes:
    steps:
      - run: |
          core=$(flag matches \\
            crates/x/src/build_stdlib.rs \\
            'crates/x/src/build_stdlib/*' \\
            Justfile)
          matches() {
            local path
          }
"""


class CheckWorkflowPaths(unittest.TestCase):
    def test_filter_patterns_read_the_paths_list_only(self):
        pats = [p for _, p in c.filter_patterns(WORKFLOW)]
        self.assertEqual(pats, ["**", "!docs/**", "crates/x/src/build_stdlib.rs", "docs/a.md"])

    def test_matches_patterns_read_continued_arguments(self):
        pats = [p for _, p in c.matches_patterns(WORKFLOW)]
        self.assertEqual(
            pats, ["crates/x/src/build_stdlib.rs", "crates/x/src/build_stdlib/*", "Justfile"]
        )

    def test_a_file_that_became_a_directory_is_stale(self):
        self.assertFalse(c.has_match("crates/x/src/build_stdlib.rs", FILES))
        self.assertTrue(c.has_match("crates/x/src/build_stdlib/*", FILES))

    def test_globs_and_negations(self):
        self.assertTrue(c.has_match("**", FILES))
        self.assertTrue(c.has_match("!docs/**", FILES))
        self.assertTrue(c.has_match("*.md", FILES))
        self.assertFalse(c.has_match("gone/**", FILES))


FIXTURES = Path(__file__).resolve().parent / "fixtures" / "workflow_paths"


class WorkflowPathsCommand(unittest.TestCase):
    """`bt-ci workflow-paths <root>` on a git repository made from each fixture: exit code and exact report (BT-6342)."""

    def run_on(self, fixture):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "repo"
            shutil.copytree(FIXTURES / fixture, root)
            subprocess.run(["git", "-C", str(root), "init", "-q", "."], check=True)
            subprocess.run(["git", "-C", str(root), "add", "-A"], check=True)
            return run_cli("workflow-paths", str(root))

    def test_a_repository_where_every_gate_matches_passes(self):
        self.assertEqual(self.run_on("clean"), {
            "exit": 0, "stdout": "\u2705 every workflow path gate matches something in the repo\n", "stderr": ""})

    def test_gates_that_match_nothing_are_listed_with_file_line_and_pattern(self):
        self.assertEqual(self.run_on("stale"), {
            "exit": 1,
            "stdout": "",
            "stderr": (
                "\u274c workflow path gates naming nothing (renamed or deleted?):\n"
                "  .github/workflows/ci.yml:8: 'gone/thing.txt' matches nothing in the repo\n"
                "  .github/workflows/ci.yml:22: 'crates/x/src/build_stdlib.rs' matches nothing in the repo\n"
                "  .github/workflows/ci.yml:22: 'gone/**' matches nothing in the repo\n"
            ),
        })


if __name__ == "__main__":
    unittest.main()
