# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.core: the code every subcommand shares (BT-6054)."""

import io
import subprocess
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path

from ci_tool import core


class Core(unittest.TestCase):
    def test_repo_root_holds_the_workflows(self):
        self.assertTrue((core.REPO_ROOT / core.CI_WORKFLOW).is_file())

    def test_out_and_err_use_their_own_stream(self):
        o, e = io.StringIO(), io.StringIO()
        with redirect_stdout(o), redirect_stderr(e):
            core.out("a", "b")
            core.err("c")
        self.assertEqual((o.getvalue(), e.getvalue()), ("a\nb\n", "c\n"))

    def test_exit_codes_are_distinct(self):
        self.assertEqual(len({core.EXIT_OK, core.EXIT_FAIL, core.EXIT_USAGE}), 3)

    def test_parse_changed_paths_drops_blank_lines_and_whitespace(self):
        self.assertEqual(core.parse_changed_paths(["a/b\n", "\n", "  \n", " c "]), ["a/b", "c"])
        self.assertEqual(core.parse_changed_paths([]), [])

    def test_on_block_accepts_the_yaml_1_1_boolean_key(self):
        self.assertEqual(core.on_block({True: {"push": 1}}), {"push": 1})
        self.assertEqual(core.on_block({"on": {"push": 2}}), {"push": 2})

    def test_workflow_and_yaml_listings(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / ".github/workflows").mkdir(parents=True)
            (root / ".github/actions/a").mkdir(parents=True)
            for rel in (".github/workflows/b.yml", ".github/workflows/a.yaml",
                        ".github/workflows/notes.txt", ".github/actions/a/action.yml"):
                (root / rel).write_text("on: {push: {paths: [x]}}\n")
            names = lambda files: [str(f.relative_to(root)) for f in files]
            self.assertEqual(names(core.workflow_files(root)),
                             [".github/workflows/a.yaml", ".github/workflows/b.yml"])
            self.assertEqual(names(core.github_yaml_files(root)),
                             [".github/actions/a/action.yml", ".github/workflows/b.yml"])
            self.assertEqual(core.on_block(core.load_workflow(root / ".github/workflows/b.yml")),
                             {"push": {"paths": ["x"]}})

    def test_tracked_files_lists_only_what_git_tracks(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            subprocess.run(["git", "-C", tmp, "init", "-q", "."], check=True)
            (root / "kept.txt").write_text("x")
            (root / "untracked.txt").write_text("x")
            subprocess.run(["git", "-C", tmp, "add", "kept.txt"], check=True)
            self.assertEqual(core.tracked_files(root), {"kept.txt"})


if __name__ == "__main__":
    unittest.main()
