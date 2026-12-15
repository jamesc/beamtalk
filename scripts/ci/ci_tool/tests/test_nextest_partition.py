# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for `bt-ci nextest-partition` (BT-6342): the shards together run every test exactly once."""

import unittest
from pathlib import Path

from ci_tool.tests.cli_run import run_cli

FIXTURES = Path(__file__).resolve().parent / "fixtures" / "nextest_partition"
SHARDS_2 = "❌ 2 shards (2 + 3 = 5) do not partition the 4 tests\n"


def partition(*listings):
    return run_cli("nextest-partition", *(str(FIXTURES / f"{name}.json") for name in listings))


class NextestPartitionCommand(unittest.TestCase):
    """Each listing is `cargo nextest list --message-format json`; the first is the unsharded run."""

    def test_shards_that_cover_every_test_once_pass(self):
        self.assertEqual(partition("full", "shard-1-good", "shard-2-good"), {
            "exit": 0, "stdout": "✅ 2 shards (2 + 2) partition all 4 tests exactly once\n", "stderr": ""})

    def test_one_shard_that_is_the_whole_run_passes(self):
        self.assertEqual(partition("full", "full"), {
            "exit": 0, "stdout": "✅ 1 shards (4) partition all 4 tests exactly once\n", "stderr": ""})

    def test_a_test_in_two_shards_is_named(self):
        self.assertEqual(partition("full", "shard-1-good", "shard-2-overlap"), {
            "exit": 1, "stdout": "::error::a t1: in shard 1 and shard 2\n" + SHARDS_2, "stderr": ""})

    def test_a_test_in_no_shard_is_named(self):
        self.assertEqual(partition("full", "shard-1-good", "shard-2-missing"), {
            "exit": 1, "stdout": "::error::b t4: in no shard\n❌ 2 shards (2 + 1 = 3) do not partition the 4 tests\n",
            "stderr": ""})

    def test_a_test_in_a_shard_but_not_the_full_run_is_named(self):
        self.assertEqual(partition("full", "shard-1-good", "shard-2-extra"), {
            "exit": 1, "stdout": "::error::c t9: in a shard but not the unsharded run\n" + SHARDS_2, "stderr": ""})

    def test_an_unsharded_listing_that_selects_no_tests_fails(self):
        self.assertEqual(partition("empty", "empty"), {
            "exit": 1, "stdout": "❌ the unsharded listing selects no tests\n", "stderr": ""})

    def test_tests_the_filter_excludes_are_not_counted(self):
        self.assertEqual(partition("full-with-excluded", "shard-of-excluded"), {
            "exit": 0, "stdout": "✅ 1 shards (1) partition all 1 tests exactly once\n", "stderr": ""})

    def test_a_listing_without_any_shard_is_a_usage_error(self):
        result = partition("full")
        self.assertEqual((result["exit"], result["stdout"]), (2, ""))
        self.assertIn("error: the following arguments are required: shards", result["stderr"])


if __name__ == "__main__":
    unittest.main()
