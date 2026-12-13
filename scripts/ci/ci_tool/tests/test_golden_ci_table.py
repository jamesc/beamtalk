# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Behaviour pinned by recording (BT-6086): the path gates of ci.yml's old `changes` job.

golden_ci_table.json was recorded by running the shell of that job's `Compute path
gates` step (the `matches` / `flag` calls and the `erlang_order` ladder, at 47eb8ed,
before the gates moved into scripts/ci/ci-table.toml) on each list of changed paths
in it. `bt-ci ci-table gates` must print the same value for every gate the old step
set, on every list.
"""

import json
import subprocess
import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
CI = HERE.parents[1]
GOLDEN = json.loads((HERE / "golden_ci_table.json").read_text())


def gates(paths):
    p = subprocess.run([sys.executable, str(CI / "bt-ci"), "ci-table", "gates"],
                       input="\n".join(paths) + "\n", capture_output=True, text=True, check=True)
    return dict(line.split("=", 1) for line in p.stdout.splitlines())


class GoldenGates(unittest.TestCase):
    def test_every_recorded_case_gives_the_old_gates(self):
        for name, case in sorted(GOLDEN.items()):
            new = gates(case["paths"])
            for gate, old in sorted(case["old"].items()):
                self.assertEqual(new[gate], old, f"{name}: {gate}")

    def test_the_cases_reach_every_value_of_every_gate(self):
        # A gate that is never true (or never false) in the corpus is not pinned.
        seen = {}
        for case in GOLDEN.values():
            for gate, value in case["old"].items():
                seen.setdefault(gate, set()).add(value)
        for gate, values in sorted(seen.items()):
            wanted = {"both", "runtime", "stdlib", "none"} if gate == "erlang_order" else {"true", "false"}
            self.assertEqual(values, wanted, gate)

    def test_the_new_step_sets_no_gate_the_old_one_did_not_and_vice_versa(self):
        old = set(next(iter(GOLDEN.values()))["old"])
        self.assertEqual(set(gates([])), old)


if __name__ == "__main__":
    unittest.main()
