# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Behaviour pinned by recording (BT-6054): output of the scripts this tool replaced.

golden.json was recorded by running the pre-port scripts (check_cache_keys.py,
check_workflow_paths.py, ci_code_filter.py at e7221f9) on the inputs under
fixtures/. Each case holds the exit code, stdout and stderr. The same inputs run
through `bt-ci` must reproduce them byte for byte.
"""

import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
CI = HERE.parents[1]
FIXTURES = HERE / "fixtures"
GOLDEN = json.loads((HERE / "golden.json").read_text())

CODE_FILTER_INPUTS = {
    "docs-only": ["docs/a.md", "README.md", "LICENSE"],
    "empty": [],
    "blank-line": [""],
    "one-code": ["docs/a.md", "crates/x/src/lib.rs"],
    "learning": ["docs/learning/ch1.md"],
    "nested-md": ["crates/x/README.md"],
    "root-md": ["README.md"],
    "workflow": [".github/workflows/ci.yml"],
}


def bt_ci(*args, stdin=None):
    p = subprocess.run([sys.executable, str(CI / "bt-ci"), *args], input=stdin,
                       capture_output=True, text=True, check=False)
    return {"exit": p.returncode, "stdout": p.stdout, "stderr": p.stderr}


def materialise(fixture, tmp, git):
    root = Path(tmp) / "repo"
    shutil.copytree(fixture, root)
    if git:
        subprocess.run(["git", "-C", str(root), "init", "-q", "."], check=True)
        subprocess.run(["git", "-C", str(root), "add", "-A"], check=True)
    return root


class Golden(unittest.TestCase):
    def check(self, case, actual):
        self.assertEqual(actual, GOLDEN[case], case)

    def test_cache_keys(self):
        for name in ("good", "bad"):
            with tempfile.TemporaryDirectory() as tmp:
                root = materialise(FIXTURES / "cache_keys" / name, tmp, git=False)
                self.check(f"cache-keys/{name}", bt_ci("cache-keys", str(root)))

    def test_workflow_paths(self):
        for name in ("clean", "stale"):
            with tempfile.TemporaryDirectory() as tmp:
                root = materialise(FIXTURES / "workflow_paths" / name, tmp, git=True)
                self.check(f"workflow-paths/{name}", bt_ci("workflow-paths", str(root)))

    def test_code_filter(self):
        workflow = str(FIXTURES / "code_filter" / "ci.yml")
        for name, paths in CODE_FILTER_INPUTS.items():
            stdin = "\n".join(paths) + ("\n" if paths else "")
            self.check(f"code-filter/{name}", bt_ci("code-filter", workflow, stdin=stdin))

    def test_code_filter_defaults_to_the_repos_ci_yml(self):
        self.check("code-filter/default-workflow", bt_ci("code-filter", stdin="crates/x/a.rs\n"))

    def test_every_recorded_case_is_exercised(self):
        exercised = ({"cache-keys/good", "cache-keys/bad", "workflow-paths/clean", "workflow-paths/stale",
                      "code-filter/default-workflow"}
                     | {f"code-filter/{n}" for n in CODE_FILTER_INPUTS})
        self.assertEqual(exercised, set(GOLDEN))


if __name__ == "__main__":
    unittest.main()
