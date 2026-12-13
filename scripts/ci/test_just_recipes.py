# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for just_recipes (BT-6048): the path-sensitive EUnit module convention."""

import tempfile
import unittest
from pathlib import Path
from unittest import mock

import just_recipes as j


class PathModules(unittest.TestCase):
    def write(self, root, name, text):
        d = Path(root) / "runtime" / "apps" / "app" / "test"
        d.mkdir(parents=True, exist_ok=True)
        (d / f"{name}.erl").write_text(text, encoding="utf-8")

    def scan(self, files):
        with tempfile.TemporaryDirectory() as root:
            for name, text in files.items():
                self.write(root, name, text)
            with mock.patch.object(j, "RUNTIME", Path(root) / "runtime"), \
                    mock.patch.object(j, "ROOT", Path(root)):
                return j.path_modules()

    def test_marked_true_is_selected(self):
        sel, unmarked = self.scan({"a_paths_tests": "-module(a).\n-beamtalk_path_sensitive(true).\n"})
        self.assertEqual((sel, unmarked), (["a_paths_tests"], []))

    def test_name_match_without_mark_is_reported(self):
        sel, unmarked = self.scan({"beamtalk_git_tests": "-module(x).\n"})
        self.assertEqual(sel, [])
        self.assertEqual(len(unmarked), 1)

    def test_false_opts_out(self):
        sel, unmarked = self.scan({"beamtalk_git_tests": "-beamtalk_path_sensitive(false).\n"})
        self.assertEqual((sel, unmarked), ([], []))

    def test_unrelated_name_needs_no_mark(self):
        self.assertEqual(self.scan({"beamtalk_list_tests": "-module(x).\n"}), ([], []))

    def test_name_heuristic(self):
        for name in ("beamtalk_source_path_tests", "beamtalk_repl_paths_tests", "beamtalk_git_tests",
                     "beamtalk_workspace_staging_tests", "beamtalk_workspace_file_tests"):
            self.assertTrue(j.NAME_RE.search(name), name)
        for name in ("beamtalk_digit_tests", "beamtalk_pathological_tests", "beamtalk_file_tests"):
            self.assertFalse(j.NAME_RE.search(name), name)


class RepoState(unittest.TestCase):
    def test_every_path_named_module_in_the_repo_is_marked(self):
        sel, unmarked = j.path_modules()
        self.assertEqual(unmarked, [])
        self.assertIn("beamtalk_repl_paths_tests", sel)


class RustDoctests(unittest.TestCase):
    """`_test-rust` runs the doctests only in shard 1 (nextest cannot partition them)."""

    def doc_runs(self, partition):
        calls = []
        args = j.argparse.Namespace(crate="", filterset="all()", skip_cargo_args="",
                                    partition=partition, lib_kinds="^lib$")
        with mock.patch.object(j, "have", return_value=True), \
                mock.patch.object(j, "run", return_value=0), \
                mock.patch.object(j, "cargo_summary", side_effect=lambda c: calls.append(c) or 0), \
                mock.patch.object(j, "out"):
            self.assertEqual(j.cmd_rust(args), 0)
        return sum("--doc" in c for c in calls)

    def test_only_shard_one_runs_the_doctests(self):
        self.assertEqual(self.doc_runs("slice:1/4"), 1)
        for n in (2, 3, 4):
            self.assertEqual(self.doc_runs(f"slice:{n}/4"), 0)

    def test_an_unpartitioned_run_runs_them(self):
        self.assertEqual(self.doc_runs(""), 1)


class Resolve(unittest.TestCase):
    def test_program_resolved_through_which(self):
        with mock.patch.object(j.shutil, "which", return_value="C:/x/rebar3.CMD"):
            self.assertEqual(j.resolve(["rebar3", "eunit"]), ["C:/x/rebar3.CMD", "eunit"])

    def test_unfound_program_is_left_as_written(self):
        with mock.patch.object(j.shutil, "which", return_value=None):
            self.assertEqual(j.resolve(["nope", "a"]), ["nope", "a"])


class Summary(unittest.TestCase):
    def test_summary_lines_match(self):
        for line in ("test result: ok. 3 passed", "test x ... FAILED", "error[E0061]: x"):
            self.assertTrue(j.CARGO_SUMMARY.search(line), line)
        self.assertFalse(j.CARGO_SUMMARY.search("   Compiling foo"))


if __name__ == "__main__":
    unittest.main()
