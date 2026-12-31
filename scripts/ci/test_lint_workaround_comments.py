# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""lint-workaround-comments.sh takes a tracking issue in both forms (BT-7559)."""

import subprocess
import tempfile
import unittest
from pathlib import Path

LINT = Path(__file__).resolve().parent / "lint-workaround-comments.sh"

GOOD = ["BT-12", "jamesc/beamtalk#12", "see jamesc/beamtalk-uat#7.", "(jamesc/beamtalk#1)"]
BAD = ["", "BT-XXX", "#12", "erlang/otp#9030", "jamesc/beamtalk", "notjamesc/beamtalk#1", "not-jamesc/beamtalk#1"]


class TrackingIssue(unittest.TestCase):
    def test_both_forms_of_our_own_issues_and_nothing_else(self):
        with tempfile.TemporaryDirectory() as d:
            root = Path(d)
            subprocess.run(["git", "init", "-q", d], check=True)
            (root / "scripts/ci").mkdir(parents=True)
            (root / "scripts/ci/workaround-comments-allowlist.txt").write_text("")
            for n, ref in enumerate(GOOD + BAD):
                (root / f"f{n:02}.rs").write_text(f"// A workaround {ref}\n")
            done = subprocess.run(["bash", str(LINT)], cwd=d, capture_output=True, text=True, check=False)
        self.assertEqual(done.returncode, 1, done.stderr)
        flagged = [line.split(":")[0].strip() for line in done.stderr.splitlines() if ".rs:" in line]
        self.assertEqual(flagged, [f"f{n:02}.rs" for n in range(len(GOOD), len(GOOD) + len(BAD))])


if __name__ == "__main__":
    unittest.main()
