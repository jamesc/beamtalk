# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for check_release_binaries.py (BT-6334)."""
import tempfile
import unittest
from pathlib import Path

import check_release_binaries as C


class Check(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.root = Path(self._tmp.name)
        self.put(C.LIST, "# comment\nbeamtalk\nbeamtalk-lsp\nbeamtalk-exec\nbeamtalk-mcp\n")
        self.put("scripts/install.sh", 'OWNED_BINS="beamtalk beamtalk-exec beamtalk-lsp beamtalk-mcp"\n')
        for f in C.NO_COPY:
            self.put(f, "echo nothing listed here\n")

    def put(self, rel, text):
        p = self.root / rel
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(text)

    def test_agreeing_copies_pass_in_any_order(self):
        self.assertEqual(C.check(self.root), [])

    def test_install_script_missing_a_binary_fails(self):
        self.put("scripts/install.sh", 'OWNED_BINS="beamtalk beamtalk-lsp beamtalk-exec"\n')
        problems = C.check(self.root)
        self.assertEqual(len(problems), 1)
        self.assertIn("OWNED_BINS", problems[0])

    def test_install_script_with_an_extra_binary_fails(self):
        self.put("scripts/install.sh", 'OWNED_BINS="beamtalk beamtalk-lsp beamtalk-exec beamtalk-mcp beamtalk-new"\n')
        self.assertEqual(len(C.check(self.root)), 1)

    def test_a_hand_kept_list_in_the_packaging_script_fails(self):
        self.put("scripts/ci/package-release.sh", "BINARIES=(beamtalk beamtalk-lsp beamtalk-exec beamtalk-mcp)\n")
        problems = C.check(self.root)
        self.assertEqual(len(problems), 1)
        self.assertIn("package-release.sh:1", problems[0])

    def test_the_real_tree_agrees(self):
        self.assertEqual(C.check(C.ROOT), [])


if __name__ == "__main__":
    unittest.main()
