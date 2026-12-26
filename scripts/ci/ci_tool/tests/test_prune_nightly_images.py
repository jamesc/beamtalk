# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.prune_nightly_images (BT-7006)."""

import io
import json
import subprocess
import unittest
from contextlib import redirect_stderr, redirect_stdout

from ci_tool import prune_nightly_images

DENIED = (1, "", "gh: Forbidden (HTTP 403)")


def image(number, *tags):
    return {"id": number, "created_at": f"2026-12-{number:02}T07:00:00Z", "tags": list(tags)}


def prune(versions, *options, kind=(0, "User\n", ""), delete=(0, "", ""), listing=None):
    """(exit code, output, paths deleted, path listed) with `gh` answering from `versions`."""
    deleted, listed = [], []

    def gh(cmd, **_kwargs):
        path = cmd[2]
        if path == "users/o":
            answer = kind
        elif "DELETE" in cmd:
            deleted.append(path)
            answer = delete
        else:
            listed.append(path)
            answer = listing or (0, "\n".join(json.dumps(v) for v in versions) + "\n", "")
        return subprocess.CompletedProcess(cmd, *answer)

    out, err = io.StringIO(), io.StringIO()
    with redirect_stdout(out), redirect_stderr(err):
        code = prune_nightly_images.main(["--owner", "o", "--package", "p", *options], run=gh)
    return code, out.getvalue() + err.getvalue(), deleted, listed


class PruneNightlyImages(unittest.TestCase):
    def test_the_newest_stay_whatever_the_order_of_the_list(self):
        versions = [image(n, f"nightly-{n}") for n in (3, 1, 4, 2)]
        code, _, deleted, _ = prune(versions, "--keep", "2")
        self.assertEqual(code, 0)
        self.assertEqual(deleted, [f"users/o/packages/container/p/versions/{n}" for n in (2, 1)])

    def test_only_a_version_whose_every_tag_is_a_nightly_one_goes(self):
        kept = [image(1, "latest", "0.10.0", "rc-a"), image(2, "rc-b"), image(3, "dryrun-c"), image(4),
                image(5, "nightly-d", "rc-d"), image(6, "nightly"), image(9, "nightly-f")]
        _, _, deleted, _ = prune([*kept, image(7, "nightly-e")], "--keep", "1")
        self.assertEqual(deleted, ["users/o/packages/container/p/versions/7"])

    def test_nothing_goes_while_there_are_few(self):
        versions = [image(n, f"nightly-{n}") for n in range(1, prune_nightly_images.KEEP + 1)]
        self.assertEqual(prune(versions)[2], [])

    def test_tonights_image_cannot_be_asked_away(self):
        with self.assertRaises(SystemExit):
            prune([image(1, "nightly-a")], "--keep", "0")

    def test_an_organization_has_its_own_path(self):
        self.assertEqual(prune([], kind=(0, "Organization\n", ""))[3], ["orgs/o/packages/container/p/versions?per_page=100"])

    def test_a_refusal_is_said_and_fails(self):
        one = [image(1, "nightly-a"), image(2, "nightly-b")]
        for answers in ({"kind": DENIED}, {"listing": DENIED}):
            with self.subTest(answers):
                code, text, _, _ = prune(one, "--keep", "1", **answers)
                self.assertNotEqual(code, 0)
                self.assertIn("::warning::could not delete old nightly images", text)

    def test_one_that_cannot_be_deleted_does_not_keep_the_others(self):
        code, text, deleted, _ = prune([image(n, f"nightly-{n}") for n in (1, 2, 3)], "--keep", "1", delete=DENIED)
        self.assertNotEqual(code, 0)
        self.assertEqual([path.rsplit("/", 1)[1] for path in deleted], ["2", "1"])
        self.assertEqual(text.count("::warning::could not delete p:nightly-"), 2)

    def test_one_that_is_gone_already_is_fine(self):
        one = [image(1, "nightly-a"), image(2, "nightly-b")]
        self.assertEqual(prune(one, "--keep", "1", delete=(1, "", "gh: Not Found (HTTP 404)"))[0], 0)


if __name__ == "__main__":
    unittest.main()
