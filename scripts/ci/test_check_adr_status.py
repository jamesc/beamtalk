# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for check_adr_status.py (BT-6180)."""

import os
import tempfile
import unittest

import check_adr_status as c

INDEX = """| ADR | Title | Status | Date |
|---|---|---|---|
| [0001](0001-a.md) | A | Implemented (2026-01-01) | 2026-01-01 |
| [0002](0002-b.md) | B | Accepted | 2026-01-02 |
"""


class StatusWord(unittest.TestCase):
    def test_first_word_of_first_line(self):
        self.assertEqual(c.status_word("# T\n\n## Status\nImplemented (2026-01-01) - epic\n\n## Context\n"), "Implemented")

    def test_skips_blank_lines_and_bold(self):
        self.assertEqual(c.status_word("## Status\n\n**Deferred** (x)\n## Context\n"), "Deferred")

    def test_missing_section(self):
        self.assertIsNone(c.status_word("# T\n## Context\n"))


class Check(unittest.TestCase):
    def adrs(self, a="Implemented", b="Accepted"):
        return {"0001-a.md": f"## Status\n{a} (d)\n", "0002-b.md": f"## Status\n{b}\n"}

    def test_agreement_passes(self):
        self.assertEqual(c.check(INDEX, self.adrs()), [])

    def test_mismatch_fails_naming_both(self):
        p = c.check(INDEX, self.adrs(a="Accepted"))
        self.assertEqual(len(p), 1)
        self.assertIn("ADR 0001", p[0])
        self.assertIn("'Accepted'", p[0])
        self.assertIn("'Implemented'", p[0])

    def test_allowlisted_adr_is_skipped(self):
        self.assertEqual(c.check(INDEX, self.adrs(a="Accepted"), allow={"0001"}), [])

    def test_adr_missing_from_index_fails(self):
        adrs = self.adrs()
        adrs["0003-c.md"] = "## Status\nProposed\n"
        self.assertIn("0003", c.check(INDEX, adrs)[0])

    def test_row_with_missing_file_fails(self):
        self.assertIn("does not exist", c.check(INDEX, {"0001-a.md": "## Status\nImplemented\n"})[0])


class Allowlist(unittest.TestCase):
    def test_missing_file_is_empty(self):
        self.assertEqual(c.load_allowlist("/nonexistent/adr-allow.txt"), {})

    def test_parses_entries_and_skips_comments(self):
        with tempfile.TemporaryDirectory() as d:
            p = os.path.join(d, "allow.txt")
            with open(p, "w", encoding="utf-8") as f:
                f.write("# header\n\n0001: kept on purpose\n")
            self.assertEqual(c.load_allowlist(p), {"0001": "kept on purpose"})

    def test_checked_in_allowlist_exists_and_loads(self):
        root = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
        path = os.path.join(root, c.ALLOWLIST)
        self.assertTrue(os.path.exists(path))
        self.assertIsInstance(c.load_allowlist(path), dict)

    def test_stale_entry_for_unknown_adr(self):
        rows = c.index_rows(INDEX)
        p = c.stale_allowlist_problems({"0099": "x"}, rows, {})
        self.assertEqual(len(p), 1)
        self.assertIn("0099", p[0])

    def test_stale_entry_when_status_now_matches(self):
        rows = c.index_rows(INDEX)
        adrs = {"0001-a.md": "## Status\nImplemented\n"}
        self.assertIn("now matches", c.stale_allowlist_problems({"0001": "x"}, rows, adrs)[0])

    def test_live_entry_is_not_stale(self):
        rows = c.index_rows(INDEX)
        adrs = {"0001-a.md": "## Status\nAccepted\n"}
        self.assertEqual(c.stale_allowlist_problems({"0001": "x"}, rows, adrs), [])


if __name__ == "__main__":
    unittest.main()
