# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""dependabot-auto.yml is safe and only handles patch/minor dependabot PRs (BT-5254).

It runs on `pull_request` (GitHub blocks `pull_request_target` on public repos by
default), and its job raises dependabot's token to write, so these tests pin that it
never checks out or runs PR code, that every job is keyed on the dependabot
author and actor, that untrusted values stay out of `run:` text, and that the
patch/minor filter really rejects majors. They also pin the other half of the
design: claude-review.yml skips dependabot (a skipped job passes the required
"Claude BeamTalk Review" check), so no stand-in review job is needed.
"""

import json
import re
import shutil
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
AUTO = ROOT / ".github/workflows/dependabot-auto.yml"
REVIEW = ROOT / ".github/workflows/claude-review.yml"


def load(path):
    return yaml.safe_load(path.read_text())


def triggers(doc):
    on = doc.get("on", doc.get(True))
    return set(on if isinstance(on, (list, dict)) else [on])


class DependabotAuto(unittest.TestCase):
    def setUp(self):
        self.doc = load(AUTO)
        self.job = self.doc["jobs"]["auto-merge"]

    def test_trigger_is_pull_request_only(self):
        # Not pull_request_target: GitHub blocks it on public repos by default.
        self.assertEqual(triggers(self.doc), {"pull_request"})

    def test_no_checkout_or_pr_code(self):
        for step in self.job["steps"]:
            uses = step.get("uses", "")
            self.assertNotIn("checkout", uses, step)
            self.assertNotIn("setup-", uses, step)
        text = AUTO.read_text()
        self.assertNotIn("head.sha", text)
        self.assertNotIn("head.ref", text)

    def test_job_is_keyed_on_dependabot_author_actor_and_same_repo(self):
        cond = self.job["if"]
        for needle in ("pull_request.user.login == 'dependabot[bot]'",
                       "github.actor == 'dependabot[bot]'",
                       "head.repo.full_name == github.repository",
                       "draft == false"):
            self.assertIn(needle, cond)

    def test_least_privilege_permissions(self):
        self.assertEqual(self.doc["permissions"], {})
        self.assertEqual(self.job["permissions"], {"contents": "write", "pull-requests": "write"})

    def test_actions_are_sha_pinned(self):
        for step in self.job["steps"]:
            if "uses" in step:
                self.assertRegex(step["uses"], r"@[0-9a-f]{40}$", step)
        fm = [s for s in self.job["steps"] if s.get("uses", "").startswith("dependabot/fetch-metadata@")]
        self.assertEqual(len(fm), 1)

    def test_no_expression_inside_run_scripts(self):
        for step in self.job["steps"]:
            self.assertNotIn("${{", step.get("run", ""), step)

    def test_approve_and_merge_only_when_eligible_and_never_admin(self):
        gated = [s for s in self.job["steps"] if s.get("name") in ("Approve", "Enable squash auto-merge")]
        self.assertEqual(len(gated), 2)
        for s in gated:
            self.assertEqual(s["if"], "steps.classify.outputs.eligible == 'true'")
        text = AUTO.read_text()
        self.assertIn("gh pr merge --auto --squash", text)
        self.assertNotIn("--admin", text)

    @unittest.skipUnless(shutil.which("jq"), "jq not installed")
    def test_classifier_accepts_patch_minor_and_rejects_the_rest(self):
        (step,) = [s for s in self.job["steps"] if s.get("id") == "classify"]
        script = step["run"]
        cases = {
            "patch": ([{"updateType": "version-update:semver-patch"}], "true"),
            "minor+patch group": ([{"updateType": "version-update:semver-minor"},
                                   {"updateType": "version-update:semver-patch"}], "true"),
            "major": ([{"updateType": "version-update:semver-major"}], "false"),
            "group with one major": ([{"updateType": "version-update:semver-minor"},
                                      {"updateType": "version-update:semver-major"}], "false"),
            "no update type": ([{"updateType": None}], "false"),
            "empty": ([], "false"),
        }
        for name, (deps, want) in cases.items():
            with tempfile.TemporaryDirectory() as tmp:
                out = Path(tmp) / "out"
                out.touch()
                subprocess.run(["bash", "-e", "-c", script], check=True, capture_output=True,
                               env={"PATH": os.environ["PATH"], "UPDATED": json.dumps(deps),
                                    "GITHUB_OUTPUT": str(out)})
                self.assertEqual(out.read_text().strip(), f"eligible={want}", name)

    def test_concurrency_is_on_the_job_so_a_skipped_run_cannot_cancel_it(self):
        self.assertNotIn("concurrency", self.doc)
        self.assertTrue(self.job["concurrency"]["cancel-in-progress"])


class ReviewCheckForDependabot(unittest.TestCase):
    def test_review_skips_dependabot_so_the_required_check_is_a_skip_not_a_run(self):
        job = load(REVIEW)["jobs"]["review"]
        self.assertEqual(job["name"], "Claude BeamTalk Review")
        m = re.search(r"fromJSON\('(\[.*?\])'\)", job["if"])
        self.assertIsNotNone(m, "claude-review.yml's trusted-author list changed shape: update this test")
        self.assertNotIn("dependabot", json.loads(m.group(1)))

    def test_auto_workflow_has_no_job_named_like_the_required_review(self):
        for job in load(AUTO)["jobs"].values():
            self.assertNotEqual(job.get("name"), "Claude BeamTalk Review")


if __name__ == "__main__":
    unittest.main()
