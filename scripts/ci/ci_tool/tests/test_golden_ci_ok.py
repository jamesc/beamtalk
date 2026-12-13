# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Behaviour pinned by recording (BT-6054 batch 2): output of the old `ci_ok.py`.

golden_ci_ok.json was recorded by running ci_ok.py (at 542939e) on the NEEDS maps
in fixtures/ci_ok/needs/ (`verdict`) and the workflows in fixtures/ci_ok/check/
(`check`). Each case holds the exit code, stdout and stderr; `bt-ci ci-ok` must
reproduce them byte for byte.
"""

import json
import os
import subprocess
import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
CI = HERE.parents[1]
FIXTURES = HERE / "fixtures" / "ci_ok"
GOLDEN = json.loads((HERE / "golden_ci_ok.json").read_text())


def bt_ci(*args, needs=None):
    env = {k: v for k, v in os.environ.items() if k != "NEEDS"}
    if needs is not None:
        env["NEEDS"] = needs
    p = subprocess.run([sys.executable, str(CI / "bt-ci"), "ci-ok", *args], capture_output=True,
                       text=True, check=False, env=env)
    return {"exit": p.returncode, "stdout": p.stdout.replace(str(FIXTURES) + "/", ""), "stderr": p.stderr}


class GoldenCiOk(unittest.TestCase):
    def test_verdict(self):
        workflow = str(FIXTURES / "check" / "good.yml")
        for needs in sorted((FIXTURES / "needs").glob("*.json")):
            name = f"verdict/{needs.stem}"
            self.assertEqual(bt_ci("verdict", workflow, needs=needs.read_text()), GOLDEN[name], name)

    def test_check(self):
        for workflow in sorted((FIXTURES / "check").glob("*.yml")):
            name = f"check/{workflow.stem}"
            self.assertEqual(bt_ci("check", str(workflow)), GOLDEN[name], name)

    def test_check_defaults_to_the_repos_ci_yml(self):
        self.assertEqual(bt_ci("check"), GOLDEN["check/default-real-ci-yml"])
        self.assertEqual(GOLDEN["check/default-real-ci-yml"]["exit"], 0)

    def test_every_recorded_case_is_exercised(self):
        exercised = ({f"verdict/{p.stem}" for p in (FIXTURES / "needs").glob("*.json")}
                     | {f"check/{p.stem}" for p in (FIXTURES / "check").glob("*.yml")}
                     | {"check/default-real-ci-yml"})
        self.assertEqual(exercised, set(GOLDEN))


if __name__ == "__main__":
    unittest.main()
