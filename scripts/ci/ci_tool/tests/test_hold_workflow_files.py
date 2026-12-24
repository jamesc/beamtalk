# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.hold_workflow_files (BT-5742)."""

import io
import subprocess
import unittest
from contextlib import redirect_stderr, redirect_stdout

from ci_tool import hold_workflow_files

DONE = (0, "new\n", "")
NOT_FOUND = (1, "", "gh: Not Found (HTTP 404)")
REFUSED = (1, "", "gh: Resource not accessible by integration (HTTP 403)")


def hold(exists, write=DONE):
    """Run it with `gh`'s (exit code, stdout, stderr) for the branch lookup and for the write; also returns the writes."""
    writes = []

    def gh(cmd, **_kwargs):
        if "-X" in cmd:
            writes.append(" ".join(cmd[2:]))
            return subprocess.CompletedProcess(cmd, *write)
        assert cmd[2] == "repos/o/r/git/ref/heads/rolling-nightly", cmd
        return subprocess.CompletedProcess(cmd, *exists)

    said = io.StringIO()
    with redirect_stdout(said), redirect_stderr(said):
        code = hold_workflow_files.main(["--repo", "o/r", "--tag", "nightly", "--sha", "new"], run=gh)
    return code, said.getvalue(), writes


class HoldWorkflowFiles(unittest.TestCase):
    def test_an_existing_branch_is_moved_and_a_missing_one_created(self):
        code, _, (write,) = hold((0, "old\n", ""))
        self.assertEqual(code, 0)
        self.assertIn("repos/o/r/git/refs/heads/rolling-nightly", write)
        self.assertIn("-X PATCH -f sha=new -F force=true", write)
        code, _, (write,) = hold(NOT_FOUND)
        self.assertEqual(code, 0)
        self.assertIn("-X POST -f ref=refs/heads/rolling-nightly -f sha=new", write)

    def test_a_refusal_is_a_warning_because_tag_can_move_decides(self):
        code, text, _ = hold((0, "old\n", ""), REFUSED)
        self.assertEqual(code, 0)
        self.assertIn("::warning::", text)

    def test_any_other_failure_is_an_error(self):
        broken = (1, "", "gh: Server Error (HTTP 502)")
        for exists, write in ((broken, DONE), ((0, "old\n", ""), broken), ((0, "old\n", ""), NOT_FOUND)):
            with self.subTest(exists=exists, write=write):
                code, text, _ = hold(exists, write)
                self.assertEqual(code, 1)
                self.assertIn("::error::", text)


if __name__ == "__main__":
    unittest.main()
