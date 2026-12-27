# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.prune_dev_images (BT-7273). What it shares with the nightly images is tested there."""

import io
import json
import subprocess
import unittest
from contextlib import redirect_stderr, redirect_stdout
from datetime import datetime, timedelta, timezone

from ci_tool import prune_dev_images

NOW = datetime(2027, 6, 1, 12, tzinfo=timezone.utc)


def image(number, days, *tags):
    return {"id": number, "created_at": f"{NOW - timedelta(days=days):%Y-%m-%dT%H:%M:%SZ}", "tags": list(tags)}


def prune(versions, *options):
    """The ids deleted, with `gh` answering from `versions`."""
    deleted = []

    def gh(cmd, **_kwargs):
        if cmd[2] == "users/o":
            answer = "User\n"
        elif "DELETE" in cmd:
            deleted.append(int(cmd[2].rsplit("/", 1)[1]))
            answer = ""
        else:
            answer = "\n".join(json.dumps(v) for v in versions) + "\n"
        return subprocess.CompletedProcess(cmd, 0, answer, "")

    with redirect_stdout(io.StringIO()), redirect_stderr(io.StringIO()):
        code = prune_dev_images.main(["--owner", "o", "--package", "p", *options], gh, NOW)
    assert code == 0, code
    return deleted


class PruneDevImages(unittest.TestCase):
    def test_only_the_age_counts(self):
        self.assertEqual(prune([image(1, 91, "sha-a"), image(2, 93, "sha-b"), image(3, 400, "sha-c")]), [2, 3])

    def test_the_latest_stays_however_old(self):
        self.assertEqual(prune([image(1, 400, "sha-a", "latest"), image(2, 300, "sha-b")]), [2])

    def test_one_without_a_tag_goes_by_its_age_too(self):
        self.assertEqual(prune([image(1, 10), image(2, 100)]), [2])

    def test_a_young_one_cannot_be_asked_away(self):
        with self.assertRaises(SystemExit):
            prune([], "--days", "30")
        self.assertEqual(prune([image(1, 100, "sha-a")], "--days", "120"), [])


if __name__ == "__main__":
    unittest.main()
