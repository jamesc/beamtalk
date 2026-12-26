# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Every release channel attaches install.sh and install.sh.sha256 (BT-5375).

beamtalk-uat's J1 fetches `install.sh` from the release under test and checks it
against its `.sha256`, so edge, nightly and tagged releases must all carry the
pair. The three workflows share scripts/ci/stage-installer.sh so they cannot drift.
"""

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
WORKFLOWS = ROOT / ".github/workflows"
STAGE = ROOT / "scripts/ci/stage-installer.sh"
CHANNELS = ["edge.yml", "nightly.yml", "release.yml"]


def run_steps(name):
    doc = yaml.safe_load((WORKFLOWS / name).read_text())
    for job_id, job in doc["jobs"].items():
        for step in job.get("steps", []):
            if "run" in step:
                yield job_id, step["run"]


class StageInstaller(unittest.TestCase):
    def test_stages_installer_with_a_verifiable_checksum(self):
        self.assertTrue(STAGE.exists(), "scripts/ci/stage-installer.sh is missing")
        with tempfile.TemporaryDirectory() as out:
            subprocess.run(["bash", str(STAGE), out], check=True, cwd=ROOT)
            self.assertEqual((Path(out) / "install.sh").read_bytes(), (ROOT / "scripts/install.sh").read_bytes())
            tool = ["sha256sum"] if shutil.which("sha256sum") else ["shasum", "-a", "256"]  # macOS before 15
            subprocess.run([*tool, "-c", "install.sh.sha256"], check=True, cwd=out)


class Channels(unittest.TestCase):
    def test_every_channel_stages_and_attaches_the_installer(self):
        for name in CHANNELS:
            with self.subTest(workflow=name):
                runs = list(run_steps(name))
                self.assertTrue(any("scripts/ci/stage-installer.sh" in r for _, r in runs),
                                f"{name} never runs stage-installer.sh")
                attach = [r for _, r in runs if "install.sh.sha256" in r and "install.sh" in r.replace("install.sh.sha256", "")]
                # The staged pair must reach the upload, not just be built.
                self.assertTrue(any(("publish-rolling-release.sh" in r or "gh release upload" in r) and "install.sh.sha256" in r
                                    for r in attach),
                                f"{name} does not upload install.sh and install.sh.sha256")

    def test_release_uat_payload_waits_for_the_installer(self):
        doc = yaml.safe_load((WORKFLOWS / "release.yml").read_text())
        installer_jobs = [j for j, job in doc["jobs"].items()
                          if any("stage-installer.sh" in s.get("run", "") for s in job.get("steps", []))]
        self.assertEqual(len(installer_jobs), 1, installer_jobs)
        job = installer_jobs[0]
        for gated in ("notify-uat",):
            self.assertIn(job, doc["jobs"][gated]["needs"], gated)
            self.assertIn(f"needs.{job}.result == 'success'", doc["jobs"][gated]["if"], gated)


if __name__ == "__main__":
    unittest.main()
