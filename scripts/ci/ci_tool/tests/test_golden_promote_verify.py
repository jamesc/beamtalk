# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Behaviour pinned by recording (BT-6054 batch 3): the old promote_verify.py's CLI.

golden_promote_verify.json was recorded by driving the pre-port script's `main` on the
scenarios in promote_scenarios.py (exit code, stdout, stderr, the $GITHUB_OUTPUT it
wrote and the assets it downloaded). The ported module must reproduce every case.
The only normalised difference is argparse's program name in usage errors.
"""

import json
import unittest
from pathlib import Path

from ci_tool import promote_verify
from ci_tool.tests import promote_scenarios as ps

GOLDEN = json.loads((Path(__file__).resolve().parent / "golden_promote_verify.json").read_text())


class GoldenPromoteVerify(unittest.TestCase):
    def test_verify_scenarios(self):
        for name in ps.SCENARIOS:
            self.assertEqual(ps.drive(promote_verify, ps.verify_argv, name), GOLDEN[f"verify/{name}"], name)

    def test_other_subcommands(self):
        for name, actual in ps.other_cases(promote_verify).items():
            self.assertEqual(actual, GOLDEN[f"other/{name}"], name)

    def test_every_recorded_case_is_exercised(self):
        recorded = {f"verify/{n}" for n in ps.SCENARIOS} | {f"other/{n}" for n in ps.other_cases(promote_verify)}
        self.assertEqual(recorded, set(GOLDEN))

    def test_the_scenarios_cover_both_outcomes(self):
        self.assertIn("refused<<", GOLDEN["verify/accepted"]["github_output"])
        self.assertIn("\nfalse\n", GOLDEN["verify/accepted"]["github_output"])
        self.assertIn("\ntrue\n", GOLDEN["verify/asset-tampered"]["github_output"])


if __name__ == "__main__":
    unittest.main()
