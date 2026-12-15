# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.cache_keys (ported from test_check_cache_keys.py, BT-5086)."""

import shutil
import tempfile
import unittest
from pathlib import Path

from ci_tool import cache_keys as c
from ci_tool.tests.cli_run import run_cli

GOOD = """\
        with:
          key: ${{ runner.os }}-erlang-beam-${{ hashFiles('a') }}-src-${{ hashFiles('b') }}
          restore-keys: |
            ${{ runner.os }}-erlang-beam-${{ hashFiles('a') }}-
"""

BAD = """\
        with:
          key: ${{ runner.os }}-erlang-${{ hashFiles('a', 'b') }}-beam-${{ hashFiles('t') }}
          restore-keys: |
            ${{ runner.os }}-erlang-${{ hashFiles('a') }}-beam-${{ hashFiles('t') }}
            ${{ runner.os }}-erlang-beam-${{ hashFiles('t') }}-
"""


class CheckCacheKeys(unittest.TestCase):
    def test_prefix_is_accepted(self):
        self.assertEqual(c.check_text(GOOD), [])

    def test_non_prefix_is_reported(self):
        self.assertEqual([p[0] for p in c.check_text(BAD)], [4, 5])

    def test_single_line_restore_key(self):
        text = "          key: a-b-c\n          restore-keys: a-x\n"
        self.assertEqual(len(c.check_text(text)), 1)
        text = "          key: a-b-c\n          restore-keys: a-b\n"
        self.assertEqual(c.check_text(text), [])

    def test_unrelated_key_at_other_indent_is_ignored(self):
        text = "key: a\n  restore-keys: |\n    zzz\n"
        self.assertEqual(c.check_text(text), [])


FIXTURES = Path(__file__).resolve().parent / "fixtures" / "cache_keys"


class CacheKeysCommand(unittest.TestCase):
    """`bt-ci cache-keys <root>` on the fixture repositories: exit code and the exact report (BT-6342)."""

    def run_on(self, fixture):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "repo"
            shutil.copytree(FIXTURES / fixture, root)
            return run_cli("cache-keys", str(root))

    def test_a_repository_whose_restore_keys_are_prefixes_is_silent_and_passes(self):
        self.assertEqual(self.run_on("good"), {"exit": 0, "stdout": "", "stderr": ""})

    def test_every_restore_key_that_is_not_a_prefix_is_reported_with_its_line_and_the_count(self):
        key = "${{ runner.os }}-erlang-${{ hashFiles('a', 'b') }}-beam-${{ hashFiles('t') }}"
        self.assertEqual(self.run_on("bad"), {
            "exit": 1,
            "stdout": (
                ".github/workflows/w.yml:8: restore-key is not a prefix of the key\n"
                "    restore-key: ${{ runner.os }}-erlang-${{ hashFiles('a') }}-beam-${{ hashFiles('t') }}\n"
                f"    key:         {key}\n"
                ".github/workflows/w.yml:9: restore-key is not a prefix of the key\n"
                "    restore-key: ${{ runner.os }}-erlang-beam-${{ hashFiles('t') }}-\n"
                f"    key:         {key}\n"
                ".github/workflows/w.yml:13: restore-key is not a prefix of the key\n"
                "    restore-key: a-x\n"
                "    key:         a-b-c\n"
            ),
            "stderr": "check_cache_keys: 3 restore-key(s) can never match\n",
        })


if __name__ == "__main__":
    unittest.main()
