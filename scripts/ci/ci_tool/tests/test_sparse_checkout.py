# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci` runs from a sparse checkout (BT-6054).

Several jobs check out only what they need (`release.yml`'s window gate, `promote.yml`,
`nightly.yml`'s version check, `ci.yml`'s `ci-ok`). So: a workflow job that runs `bt-ci`
after a sparse checkout must check out `scripts/ci/bt-ci` and `scripts/ci/ci_tool/`, and
importing `ci_tool` must read nothing outside it and need no third-party module.
"""

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from ci_tool import core

CI_DIR = core.REPO_ROOT / "scripts/ci"


def sparse_copy(dest: Path) -> Path:
    """Only what a sparse checkout of bt-ci and ci_tool/ holds (the tests are not needed)."""
    target = dest / "scripts/ci"
    target.mkdir(parents=True)
    shutil.copy2(CI_DIR / "bt-ci", target / "bt-ci")
    shutil.copytree(CI_DIR / "ci_tool", target / "ci_tool", ignore=shutil.ignore_patterns("tests", "__pycache__"))
    return target / "bt-ci"


class SparseTree(unittest.TestCase):
    def test_a_subcommand_runs_in_a_tree_with_only_bt_ci_and_ci_tool(self):
        with tempfile.TemporaryDirectory() as d:
            launcher = sparse_copy(Path(d))
            (Path(d) / "VERSION").write_text("0.8.0\n")
            p = subprocess.run([sys.executable, "-I", str(launcher), "version-ahead", "--highest-tag", "v0.7.0"],
                               cwd=d, capture_output=True, text=True, check=False)
            self.assertEqual((p.returncode, p.stderr), (0, ""), p.stdout)
            self.assertIn("ahead of the highest published release v0.7.0", p.stdout)

    def test_importing_the_tool_needs_no_third_party_module(self):
        probe = (
            "import builtins, sys\n"
            "real = builtins.__import__\n"
            "def guard(name, *a, **k):\n"
            "    if name.split('.')[0] == 'yaml':\n"
            "        raise ImportError('yaml is imported at import time')\n"
            "    return real(name, *a, **k)\n"
            "builtins.__import__ = guard\n"
            "sys.path.insert(0, 'scripts/ci')\n"
            "import ci_tool.cli\n"
        )
        with tempfile.TemporaryDirectory() as d:
            sparse_copy(Path(d))
            p = subprocess.run([sys.executable, "-I", "-c", probe], cwd=d, capture_output=True, text=True, check=False)
            self.assertEqual((p.returncode, p.stderr), (0, ""))


class WorkflowCheckouts(unittest.TestCase):
    def test_a_job_that_runs_bt_ci_after_a_sparse_checkout_checks_out_the_tool(self):
        checked = 0
        for wf in core.workflow_files(core.REPO_ROOT):
            for job_name, job in (core.load_workflow(wf).get("jobs") or {}).items():
                steps = job.get("steps") or []
                sparse = [str(s.get("with", {}).get("sparse-checkout", "")) for s in steps
                          if str(s.get("uses", "")).startswith("actions/checkout@") and s.get("with", {}).get("sparse-checkout")]
                runs_tool = any("scripts/ci/bt-ci" in str(s.get("run", "")) for s in steps)
                if not (sparse and runs_tool):
                    continue
                checked += 1
                listed = {line.strip() for text in sparse for line in text.splitlines()}
                where = f"{wf.name}:{job_name}"
                self.assertIn("scripts/ci/bt-ci", listed, where)
                self.assertTrue({"scripts/ci/ci_tool", "scripts/ci/ci_tool/"} & listed, where)
        self.assertGreaterEqual(checked, 5, "expected the ci-ok, window-gate, promote and version-ahead jobs")


if __name__ == "__main__":
    unittest.main()
