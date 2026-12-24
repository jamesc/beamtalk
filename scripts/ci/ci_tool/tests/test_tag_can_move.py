# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.tag_can_move (BT-5742)."""

import io
import os
import subprocess
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from unittest import mock
from urllib.parse import unquote

from ci_tool import tag_can_move

NIGHTLY, CI = ".github/workflows/nightly.yml", ".github/workflows/ci.yml"
OLD = {CI: "c1", NIGHTLY: "n1"}
NEW = {CI: "c1", NIGHTLY: "n2"}
NEWER = {CI: "c1", NIGHTLY: "n3"}


def ask(*options, main, branches=None, tag="old", compare="behind", new=NEW, broken=None):
    """Run the check for commit `new`; `main` and `branches` are the workflow files there."""
    trees = {"new": new, "old": OLD, "refs/heads/main": main}
    trees |= {f"refs/heads/{name}": files for name, files in (branches or {}).items()}
    names = ["main", *(branches or {})]
    paths = []

    def gh(cmd, **_kwargs):
        path = cmd[2]
        paths.append(path)
        code, text, err = 0, "", ""
        if broken and broken in path:
            code, err = 1, "gh: Server Error (HTTP 502)"
        elif "/contents/" in path:
            ref = unquote(path.split("?ref=")[1])
            if ref not in trees and ref == "refs/heads/rolling-edge":
                return subprocess.CompletedProcess(cmd, 1, "", "gh: Not Found (HTTP 404)")
            text = "".join(f"{blob} {p}\n" for p, blob in trees[ref].items())
        elif "/git/ref/" in path:
            code, text, err = (0, tag, "") if tag else (1, "", "gh: Not Found (HTTP 404)")
        elif "/branches?" in path:
            page = int(path.rsplit("=", 1)[1])
            text = "\n".join(names[(page - 1) * tag_can_move.PER_PAGE:page * tag_can_move.PER_PAGE])
        elif "/compare/main...new" in path:
            text = compare
        return subprocess.CompletedProcess(cmd, code, text, err)

    said = io.StringIO()
    with tempfile.TemporaryDirectory() as d:
        output = os.path.join(d, "out")
        with mock.patch.dict(os.environ, {"GITHUB_OUTPUT": output}), redirect_stdout(said), redirect_stderr(said):
            code = tag_can_move.main(["--repo", "o/r", "--tag", "edge", "--sha", "new", *options], run=gh)
        written = open(output, encoding="utf-8").read() if os.path.exists(output) else ""
    return code, said.getvalue(), written, paths


class TagCanMove(unittest.TestCase):
    def test_files_that_main_still_has_can_move_without_a_look_at_other_branches(self):
        code, _, written, paths = ask(main=NEW, branches={"b": OLD})
        self.assertEqual((code, written), (0, "can-move=true\n"))
        self.assertFalse([p for p in paths if "/branches?" in p])

    def test_a_file_that_main_changed_again_is_refused_before_anything_is_published(self):
        # Edge run 51502662120: nightly.yml had changed again on main and was on no other branch.
        code, text, written, _ = ask(main=NEWER, branches={"b": OLD})
        self.assertEqual((code, written), (1, "can-move=false\n"))
        self.assertIn(NIGHTLY, text)
        self.assertNotIn(CI, text)
        self.assertIn("start its workflow on main again", text)

    def test_any_branch_with_the_same_file_will_do(self):
        # The nightly of 2026-12-22 (run 51122296511): only an open PR's branch still had its files.
        self.assertEqual(ask(main=NEWER, branches={"a": OLD, "claude/x": NEW})[0], 0)
        many = {f"b{i}": OLD for i in range(tag_can_move.PER_PAGE)}
        self.assertEqual(ask(main=NEWER, branches={**many, "last": NEW})[0], 0)

    def test_the_branch_that_holds_the_files_is_asked_before_the_others(self):
        code, _, _, paths = ask(main=NEWER, branches={"a": OLD, "rolling-edge": NEW})
        self.assertEqual(code, 0)
        self.assertFalse([p for p in paths if "/branches?" in p])

    def test_a_workflow_that_the_move_does_not_change_is_not_asked_for(self):
        self.assertEqual(ask(main=NEWER, new=OLD)[0], 0)

    def test_a_refusal_is_a_notice_only_when_a_newer_commit_will_publish(self):
        code, text, written, _ = ask("--superseded-ok", main=NEWER)
        self.assertEqual((code, written), (0, "can-move=false\n"))
        self.assertIn("::notice::", text)
        for compare in ("diverged", "ahead", "identical"):
            with self.subTest(compare):
                self.assertEqual(ask("--superseded-ok", main=NEWER, compare=compare)[0], 1)

    def test_a_first_publish_needs_all_its_files_on_a_branch(self):
        self.assertEqual(ask(main=NEW, tag=None)[0], 0)
        self.assertEqual(ask(main=NEWER, tag=None)[0], 1)

    def test_no_answer_is_no_permission(self):
        for broken in ("/contents/", "/git/ref/", "/branches?", "/compare/"):
            with self.subTest(broken):
                code, text, written, _ = ask("--superseded-ok", main=NEWER, broken=broken)
                self.assertEqual((code, written), (1, ""))
                self.assertIn("could not tell", text)
        self.assertEqual(ask(main=NEW, new={})[0], 1)


if __name__ == "__main__":
    unittest.main()
