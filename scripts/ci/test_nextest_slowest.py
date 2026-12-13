# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for nextest_slowest.py: the slowest-test report shared by Rust, EUnit and BUnit (BT-6080)."""

import os
import tempfile
import unittest

import nextest_slowest

SUITE_A = """<testsuites><testsuite name="mod_a" tests="2">
<testcase classname="mod_a" name="fast" time="0.010"/>
<testcase classname="mod_a" name="slow" time="2.500"/>
</testsuite></testsuites>"""
SUITE_B = """<testsuite name="mod_b" tests="1">
<testcase classname="mod_b" name="mid" time="0.700"/>
</testsuite>"""


class SlowestTests(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        for name, body in (("a.xml", SUITE_A), ("b.xml", SUITE_B)):
            with open(os.path.join(self.dir.name, name), "w") as f:
                f.write(body)

    def test_a_directory_is_every_xml_file_in_it(self):
        binaries, tests = nextest_slowest.rows([self.dir.name])
        self.assertEqual([b[1] for b in binaries], ["mod_a", "mod_b"])
        self.assertEqual([t[2] for t in tests], ["slow", "mid", "fast"])

    def test_without_budgets_the_format_is_the_original_one(self):
        out = nextest_slowest.render([self.dir.name], "T", 5, 5)
        self.assertIn("Slowest test binaries (summed test time, not wall-clock):", out)
        self.assertIn("| Binary | Tests | Summed time (s) |", out)
        self.assertIn("| Binary | Test | Time (s) |", out)
        self.assertNotIn("Budget", out)

    def test_budgets_mark_only_the_rows_over_them(self):
        out = nextest_slowest.render(
            [self.dir.name], "T", 5, 5, unit="module", test_budget=1.0, binary_budget=2.0
        )
        self.assertIn("| mod_a | `slow` | 2.5 | over 1 s |", out)
        self.assertIn("| mod_b | `mid` | 0.7 |  |", out)
        self.assertIn("| mod_a | 2 | 3 | over 2 s |", out)
        self.assertIn("Slowest test modules", out)
        self.assertIn("Over budget: 1 of 3 tests, 1 of 2 modules.", out)

    def test_footer_names_only_the_budgets_given(self):
        out = nextest_slowest.render([self.dir.name], "T", 0, 5, test_budget=1.0)
        self.assertIn("Over budget: 1 of 3 tests. A budget", out)

    def test_a_suites_own_time_counts_its_fixtures(self):
        path = os.path.join(self.dir.name, "c.xml")
        with open(path, "w") as f:
            f.write('<testsuite name="mod_c" time="12.0"><testcase name="t" time="0.1"/></testsuite>')
        binaries, _ = nextest_slowest.rows([path])
        self.assertEqual(binaries[0][0], 12.0)

    def test_a_truncated_report_is_skipped_not_fatal(self):
        with open(os.path.join(self.dir.name, "bad.xml"), "w") as f:
            f.write("<testsuite name=")
        binaries, _ = nextest_slowest.rows([self.dir.name])
        self.assertEqual({b[1] for b in binaries}, {"mod_a", "mod_b"})

    def test_an_app_suite_is_regrouped_by_module(self):
        path = os.path.join(self.dir.name, "app.xml")
        with open(path, "w") as f:
            f.write(
                '<testsuite name="file &quot;x.app&quot;" time="30.0">'
                '<testcase name="mod_p:0 a_test" time="2.0"/>'
                '<testcase name="mod_p:0 b_test" time="3.0"/>'
                '<testcase name="mod_q:0 c_test" time="1.0"/></testsuite>'
            )
        binaries, tests = nextest_slowest.rows([path])
        self.assertEqual(binaries, [(5.0, "module 'mod_p'", 2), (1.0, "module 'mod_q'", 1)])
        self.assertEqual(tests[0], (3.0, "module 'mod_p'", "mod_p:0 b_test"))

    def test_plurals(self):
        out = nextest_slowest.render([self.dir.name], "T", 5, 0, unit="class")
        self.assertIn("Slowest test classes", out)

    def test_over_budget_never_fails(self):
        path = os.path.join(self.dir.name, "a.xml")
        self.assertEqual(nextest_slowest.main([path, "T", "--tests", "5", "--test-budget", "0.001"]), 0)


if __name__ == "__main__":
    unittest.main()
