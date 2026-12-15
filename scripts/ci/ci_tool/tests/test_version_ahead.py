# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.version_ahead (ported from test_check_version_ahead.py, BT-5767).

The bad case is the one that shipped: v0.7.0 promoted while main's VERSION
stayed at 0.7.0. The good cases include the release-prep commit (VERSION set to
the version being released while it is still a pre-release) and a patch for an
older minor.
"""

import io
import json
import os
import re
import subprocess
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout

from ci_tool import version_ahead as cva


def release(tag, prerelease=False, draft=False):
    return {"tag_name": tag, "prerelease": prerelease, "draft": draft}


# GitHub's release list as of v0.7.0's promotion (newest first).
RELEASES = [release("edge", prerelease=True), release("v0.7.0"), release("nightly", prerelease=True),
            release("v0.6.0"), release("v0.5.0")]


def fake_gh(releases=(), returncode=0, stderr=""):
    """A `gh api repos/<repo>/releases?per_page=N&page=P` that serves `releases` in pages."""
    calls = []

    def run(cmd, **_kwargs):
        calls.append(cmd)
        if returncode != 0:
            return subprocess.CompletedProcess(cmd, returncode, "", stderr)
        m = re.search(r"per_page=(\d+)&page=(\d+)$", cmd[2])
        per_page, page = int(m.group(1)), int(m.group(2))
        chunk = list(releases)[(page - 1) * per_page:page * per_page]
        return subprocess.CompletedProcess(cmd, 0, json.dumps(chunk), "")

    run.calls = calls
    return run


class CheckTest(unittest.TestCase):
    def test_version_not_bumped_after_promotion_fails(self):
        ok, message = cva.check("0.7.0", "v0.7.0")
        self.assertFalse(ok)
        self.assertIn("VERSION is 0.7.0, but the highest published release is v0.7.0", message)
        self.assertIn("releasing.md", message)
        self.assertIn("step 6", message)

    def test_version_behind_fails(self):
        self.assertFalse(cva.check("0.6.0", "v0.7.0")[0])

    def test_next_minor_passes(self):
        self.assertTrue(cva.check("0.8.0", "v0.7.0")[0])

    def test_numeric_not_lexicographic(self):
        self.assertTrue(cva.check("0.10.0", "v0.9.0")[0])
        self.assertFalse(cva.check("0.9.0", "v0.10.0")[0])

    def test_prerelease_of_highest_is_not_ahead(self):
        self.assertFalse(cva.check("0.7.0-rc.1", "v0.7.0")[0])
        self.assertTrue(cva.check("0.8.0-rc.1", "v0.7.0")[0])

    def test_build_metadata_ignored(self):
        self.assertFalse(cva.check("0.7.0+build.5", "v0.7.0")[0])

    def test_no_release_passes(self):
        self.assertTrue(cva.check("0.1.0", None)[0])

    def test_bad_versions_raise(self):
        for bad in ("nightly", "0.7", "v0.07.0", ""):
            with self.assertRaises(cva.CheckError, msg=bad):
                cva.check(bad, "v0.7.0")
        with self.assertRaises(cva.CheckError):
            cva.check("0.8.0", "edge")


class SemverKeyTest(unittest.TestCase):
    def test_precedence_matches_semver_spec_example(self):
        # semver.org § 11 ordering.
        ordered = ["1.0.0-alpha", "1.0.0-alpha.1", "1.0.0-alpha.beta", "1.0.0-beta",
                   "1.0.0-beta.2", "1.0.0-beta.11", "1.0.0-rc.1", "1.0.0"]
        keys = [cva.semver_key(v) for v in ordered]
        self.assertEqual(keys, sorted(keys))
        self.assertEqual(len(set(keys)), len(keys))


class HighestReleaseTagTest(unittest.TestCase):
    def test_skips_rolling_prereleases(self):
        run = fake_gh(RELEASES)
        self.assertEqual(cva.highest_release_tag("o/r", run), "v0.7.0")
        self.assertEqual(run.calls, [["gh", "api", "repos/o/r/releases?per_page=100&page=1"]])

    def test_release_prep_candidate_is_not_counted(self):
        # v0.8.0 tagged and attached, not yet promoted: still a pre-release.
        run = fake_gh([release("v0.8.0", prerelease=True), *RELEASES])
        self.assertEqual(cva.highest_release_tag("o/r", run), "v0.7.0")

    def test_drafts_are_not_counted(self):
        self.assertEqual(cva.highest_release_tag("o/r", fake_gh([release("v0.9.0", draft=True), *RELEASES])),
                         "v0.7.0")

    def test_promoted_older_minor_patch_does_not_hide_the_highest(self):
        # promote.yml marks v0.7.1 `latest`; v0.8.0 is still the highest.
        run = fake_gh([release("v0.7.1"), release("v0.8.0"), *RELEASES])
        self.assertEqual(cva.highest_release_tag("o/r", run), "v0.8.0")

    def test_reads_every_page(self):
        many = [release(f"v0.0.{i}") for i in range(150)] + [release("v0.7.0")]
        run = fake_gh(many)
        self.assertEqual(cva.highest_release_tag("o/r", run), "v0.7.0")
        self.assertEqual(len(run.calls), 2)

    def test_non_version_tag_skipped(self):
        self.assertEqual(cva.highest_release_tag("o/r", fake_gh([release("latest-docs"), *RELEASES])),
                         "v0.7.0")

    def test_no_releases(self):
        self.assertIsNone(cva.highest_release_tag("o/r", fake_gh([])))

    def test_404_fails(self):
        # A wrong repo or a token that cannot see it, not "no releases".
        with self.assertRaisesRegex(cva.CheckError, "HTTP 404"):
            cva.highest_release_tag("o/r", fake_gh(returncode=1, stderr="gh: Not Found (HTTP 404)\n"))

    def test_other_failure_fails(self):
        with self.assertRaisesRegex(cva.CheckError, "HTTP 401"):
            cva.highest_release_tag("o/r", fake_gh(returncode=1, stderr="gh: Bad credentials (HTTP 401)\n"))


class MainTest(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        self.version_file = os.path.join(self.dir.name, "VERSION")

    def run_main(self, version, argv, run=None):
        with open(self.version_file, "w", encoding="utf-8") as f:
            f.write(version + "\n")
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            rc = cva.main([*argv, "--version-file", self.version_file], run=run or fake_gh())
        return rc, out.getvalue(), err.getvalue()

    def test_bad_case_exits_1_with_error_annotation(self):
        rc, _out, err = self.run_main("0.7.0", ["--repo", "o/r"], fake_gh(RELEASES))
        self.assertEqual(rc, 1)
        self.assertTrue(err.startswith("::error::VERSION is 0.7.0"))

    def test_good_case_exits_0(self):
        rc, out, _err = self.run_main("0.8.0", ["--repo", "o/r"], fake_gh(RELEASES))
        self.assertEqual(rc, 0)
        self.assertIn("ahead of the highest published release v0.7.0", out)

    def test_release_prep_exits_0(self):
        # Step 1 sets VERSION to the release; its tag is a pre-release until promoted.
        run = fake_gh([release("v0.8.0", prerelease=True), *RELEASES])
        self.assertEqual(self.run_main("0.8.0", ["--repo", "o/r"], run)[0], 0)

    def test_after_promotion_without_bump_exits_1(self):
        self.assertEqual(self.run_main("0.8.0", ["--repo", "o/r"], fake_gh([release("v0.8.0"), *RELEASES]))[0], 1)

    def test_highest_tag_argument_skips_github(self):
        run = fake_gh()
        rc, _out, _err = self.run_main("0.8.0", ["--highest-tag", "v0.7.0"], run)
        self.assertEqual(rc, 0)
        self.assertEqual(run.calls, [])

    def test_unreadable_releases_fail(self):
        rc, _out, err = self.run_main("0.8.0", ["--repo", "o/r"],
                                      fake_gh(returncode=1, stderr="gh: Server Error (HTTP 502)\n"))
        self.assertEqual(rc, 1)
        self.assertIn("could not run", err)

    def test_repo_version_parses(self):
        # The real VERSION file is a plain semver the check can compare.
        repo_version = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "..", "..", "VERSION")
        with open(repo_version, encoding="utf-8") as f:
            cva.semver_key(f.read().strip())


def not_ahead(version, tag):
    return (f"::error::VERSION is {version}, but the highest published release is {tag}. main's VERSION must be "
            f"strictly greater, or nightly and edge builds ({version}-nightly+<sha>) sort before the release they "
            'follow. Fix: bump main to the next development version: docs/development/releasing.md, "Cutting a '
            'release" step 6.\n')


def ahead(version, tag):
    return f"VERSION {version} is ahead of the highest published release {tag}.\n"


def could_not_run(why):
    return f"::error::version check could not run: {why}\n"


class VersionAheadCommand(unittest.TestCase):
    """`bt-ci version-ahead` end to end through `main`: exit code, stdout, stderr and the number of `gh` calls (BT-6342).

    Each case is (VERSION file text or None for no file, arguments, fake `gh` or None, expected).
    """

    def run_case(self, version, argv, run):
        with tempfile.TemporaryDirectory() as d:
            vfile = os.path.join(d, "VERSION")
            if version is not None:
                with open(vfile, "w", encoding="utf-8") as f:
                    f.write(version + "\n")
            run = run or fake_gh()
            out, err = io.StringIO(), io.StringIO()
            with redirect_stdout(out), redirect_stderr(err):
                try:
                    code = cva.main([*argv, "--version-file", vfile], run=run)
                except SystemExit as e:
                    code = e.code
        return code, out.getvalue(), err.getvalue().replace(d, "<tmp>"), len(run.calls)

    def test_a_given_highest_tag_is_compared_without_calling_github(self):
        cases = {
            "ahead": ("0.8.0", "v0.7.0", 0, ahead("0.8.0", "v0.7.0"), ""),
            "numeric, not lexical": ("0.10.0", "v0.9.0", 0, ahead("0.10.0", "v0.9.0"), ""),
            "equal": ("0.7.0", "v0.7.0", 1, "", not_ahead("0.7.0", "v0.7.0")),
            "behind": ("0.6.0", "v0.7.0", 1, "", not_ahead("0.6.0", "v0.7.0")),
            "a pre-release of the release": ("0.7.0-rc.1", "v0.7.0", 1, "", not_ahead("0.7.0-rc.1", "v0.7.0")),
            "a VERSION that is not semver": ("not-a-version", "v0.7.0", 1, "", could_not_run(
                "'not-a-version' is not a semver version (expected e.g. 0.8.0 or v0.7.0)")),
            "a tag that is not semver": ("0.8.0", "edge", 1, "", could_not_run(
                "'edge' is not a semver version (expected e.g. 0.8.0 or v0.7.0)")),
        }
        for name, (version, tag, code, out, err) in cases.items():
            with self.subTest(name):
                self.assertEqual(self.run_case(version, ["--highest-tag", tag], None), (code, out, err, 0))

    def test_a_missing_version_file_is_reported_as_could_not_run(self):
        self.assertEqual(self.run_case(None, ["--highest-tag", "v0.7.0"], None), (
            1, "", could_not_run("[Errno 2] No such file or directory: '<tmp>/VERSION'"), 0))

    def test_the_releases_of_a_repo_are_read_with_one_gh_call(self):
        prep = fake_gh([release("v0.8.0", prerelease=True), *RELEASES])
        promoted = fake_gh([release("v0.8.0"), *RELEASES])
        url = "gh api repos/o/r/releases?per_page=100&page=1"
        cases = {
            "ahead of the highest release": ("0.8.0", fake_gh(RELEASES), 0, ahead("0.8.0", "v0.7.0"), ""),
            "not bumped after v0.7.0": ("0.7.0", fake_gh(RELEASES), 1, "", not_ahead("0.7.0", "v0.7.0")),
            "release prep: its tag is still a pre-release": ("0.8.0", prep, 0, ahead("0.8.0", "v0.7.0"), ""),
            "promoted without the bump": ("0.8.0", promoted, 1, "", not_ahead("0.8.0", "v0.8.0")),
            "no release yet": ("0.1.0", fake_gh([]), 0, "VERSION 0.1.0: no published release yet, nothing to be ahead of.\n", ""),
            "a 502": ("0.8.0", fake_gh(returncode=1, stderr="gh: Server Error (HTTP 502)\n"), 1, "",
                      could_not_run(f"{url} failed (HTTP 502): gh: Server Error (HTTP 502)")),
            "a 404": ("0.8.0", fake_gh(returncode=1, stderr="gh: Not Found (HTTP 404)\n"), 1, "",
                      could_not_run(f"{url} failed (HTTP 404): gh: Not Found (HTTP 404)")),
        }
        for name, (version, run, code, out, err) in cases.items():
            with self.subTest(name):
                self.assertEqual(self.run_case(version, ["--repo", "o/r"], run), (code, out, err, 1))

    def test_exactly_one_of_repo_and_highest_tag_is_required(self):
        usage = {
            "neither": ([], "one of the arguments --repo --highest-tag is required"),
            "both": (["--repo", "o/r", "--highest-tag", "v0.7.0"], "argument --highest-tag: not allowed with argument --repo"),
        }
        for name, (argv, message) in usage.items():
            with self.subTest(name):
                code, out, err, calls = self.run_case("0.8.0", argv, None)
                self.assertEqual((code, out, calls), (2, "", 0))
                self.assertTrue(err.startswith("usage: "), err)
                self.assertTrue(err.endswith(f": error: {message}\n"), err)


if __name__ == "__main__":
    unittest.main()
