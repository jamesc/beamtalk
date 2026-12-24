# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.rolling_not_older (BT-7043)."""

import io
import subprocess
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path

from ci_tool import rolling_not_older

NOT_FOUND = (1, "", "gh: Not Found (HTTP 404)")
DENIED = (1, "", "gh: Server Error (HTTP 502)")


def publish(ref, compare=None, *options, title=None):
    """Run the check for commit `new`, with `gh`'s (exit code, stdout, stderr) for the tag and the comparison."""
    paths = []

    def gh(cmd, **_kwargs):
        paths.append(cmd[2])
        answer = ref if "/git/ref/" in cmd[2] else title if "/releases/" in cmd[2] else compare
        return subprocess.CompletedProcess(cmd, *answer)

    out, err = io.StringIO(), io.StringIO()
    with redirect_stdout(out), redirect_stderr(err):
        code = rolling_not_older.main(["--repo", "o/r", "--tag", "edge", "--sha", "new", *options], run=gh)
    return code, out.getvalue() + err.getvalue(), paths


class RollingNotOlder(unittest.TestCase):
    def test_an_older_commit_is_refused_with_what_to_do_instead(self):
        code, text, paths = publish((0, "old\n", ""), (0, "behind\n", ""))
        self.assertNotEqual(code, 0)
        self.assertIn("start its workflow on main instead", text)
        # The order decides who is "behind": the published commit is the base.
        self.assertEqual(paths, ["repos/o/r/git/ref/tags/edge", "repos/o/r/compare/old...new"])

    def test_the_same_a_newer_and_an_unrelated_commit_are_published(self):
        for status in ("identical", "ahead", "diverged"):
            with self.subTest(status):
                self.assertEqual(publish((0, "old\n", ""), (0, status + "\n", ""))[0], 0)

    def test_a_first_publish_has_no_tag(self):
        self.assertEqual(publish(NOT_FOUND)[0], 0)

    def test_a_job_that_adds_to_a_release_needs_its_very_commit(self):
        done = (0, "Nightly Build (2026-12-24, new)\n", "")
        self.assertEqual(publish((0, "new\n", ""), (0, "identical\n", ""), "--same", title=done)[0], 0)
        for ref in ((0, "other\n", ""), NOT_FOUND):
            with self.subTest(ref=ref):
                # Newer or older makes no difference, so it is not asked.
                code, text, paths = publish(ref, None, "--same")
                self.assertNotEqual(code, 0)
                self.assertIn("not new, which this job belongs to", text)
                self.assertEqual(paths, ["repos/o/r/git/ref/tags/edge"])
        self.assertNotEqual(publish(DENIED, None, "--same")[0], 0)

    def test_nothing_is_added_to_a_release_that_a_newer_publish_left_half_done(self):
        # The tag moves last, so it still names this job's commit; the files may be the newer build's.
        for title in ((0, "Publishing newer\n", ""), NOT_FOUND):
            with self.subTest(title=title):
                code, text, _ = publish((0, "new\n", ""), None, "--same", title=title)
                self.assertNotEqual(code, 0)
                self.assertIn("not a complete release", text)
        code, text, _ = publish((0, "new\n", ""), None, "--same", title=DENIED)
        self.assertNotEqual(code, 0)
        self.assertIn("could not tell", text)

    def test_the_publish_script_sets_the_title_the_check_looks_for(self):
        script = (Path(__file__).resolve().parents[2] / "publish-rolling-release.sh").read_text()
        self.assertIn(f'gh release edit "${{TAG}}" --title "{rolling_not_older.PUBLISHING}${{SHA}}"', script)

    def test_no_answer_is_no_permission(self):
        for ref, compare in ((DENIED, None), ((0, "old", ""), DENIED), ((0, "old", ""), NOT_FOUND),
                             ((0, "old", ""), (0, "", ""))):
            with self.subTest(ref=ref, compare=compare):
                code, text, _ = publish(ref, compare)
                self.assertNotEqual(code, 0)
                self.assertIn("could not tell", text)


if __name__ == "__main__":
    unittest.main()
