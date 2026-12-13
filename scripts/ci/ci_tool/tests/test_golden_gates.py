# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Behaviour pinned by recording (BT-6054 batch 4): the gates ported in this batch.

golden_gates.json was recorded by driving the pre-port scripts on the scenarios in
gate_scenarios.py: check_version_ahead.py, otp_window_green.py, check_ci_recipes.py,
check_dependabot.py and check_nextest_partition.py. The ported modules must reproduce
every case. Normalised differences: argparse's program name and wording in usage errors.
"""

import json
import sys
import unittest
from pathlib import Path

from ci_tool import ci_recipes, dependabot, nextest_partition, otp_window_green, version_ahead
from ci_tool.tests import gate_scenarios as g

HERE = Path(__file__).resolve().parent
CI = HERE.parents[1]
GOLDEN = json.loads((HERE / "golden_gates.json").read_text())


def bt_ci(*args):
    return g._process([sys.executable, str(CI / "bt-ci"), *args])


class GoldenGates(unittest.TestCase):
    def check(self, actual):
        for name, result in actual.items():
            self.assertEqual(result, GOLDEN[name], name)
        return set(actual)

    def test_every_gate_reproduces_its_recording(self):
        exercised = set()
        exercised |= self.check(g.version_ahead_cases(version_ahead))
        exercised |= self.check(g.otp_cases(otp_window_green, "otp_window_green.py"))
        exercised |= self.check(g.recipes_cases(ci_recipes))
        exercised |= self.check(g.dependabot_cases(lambda root: bt_ci("dependabot", str(root))))
        exercised |= self.check(g.partition_cases(lambda files: bt_ci("nextest-partition", *files)))
        self.assertEqual(exercised, set(GOLDEN))

    def test_the_modules_are_registered_as_subcommands(self):
        for name in ("version-ahead", "otp-window-green", "ci-recipes", "dependabot", "nextest-partition"):
            self.assertEqual(bt_ci(name, "--help")["exit"], 0, name)


if __name__ == "__main__":
    unittest.main()
