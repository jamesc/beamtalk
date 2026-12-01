# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Fixture tests for promote_verify.py (BT-5315).

A fake GitHub stands in for `gh api` and ghcr. Each test starts from a candidate
that promotes and breaks one thing: the verifier must refuse for that reason
and no other. The payload shape is uat's UatGatePayload (beamtalk-uat
schemas/dispatch.ts, lib/handshake.ts).
"""

import copy
import hashlib
import json
import os
import tempfile
import unittest

import promote_verify as pv

REPO = "jamesc/beamtalk"
IMAGE_REPO = "ghcr.io/jamesc/beamtalk-ide"
SHA = "a" * 40
OTHER_SHA = "b" * 40
RUN_ID = 4242
DIGEST = "sha256:" + "c" * 64

BYTES = {
    "beamtalk-0.6.0-linux-x86_64.tar.gz": b"linux bundle",
    "beamtalk-0.6.0-windows-x86_64.zip": b"windows bundle",
    "install.sh": b"#!/bin/sh\n",
    "beamtalk-vscode-0.6.0.vsix": b"vsix",
    "beamtalk-ide-0.6.0-linux-x86_64.tar.gz": b"ide archive",
}


def sha256(data):
    return hashlib.sha256(data).hexdigest()


class FakeGitHub:
    """The candidate as GitHub and ghcr report it. Tests mutate it."""

    def __init__(self):
        self.tags = {"v0.6.0": SHA}
        self.releases = {"v0.6.0": {"id": 7, "prerelease": True, "draft": False, "created_at": "2026-11-28T09:00:00Z",
                                     "published_at": "2026-11-30T10:00:00Z"}}
        self.files = dict(BYTES)
        self.sidecars = True
        self.images = {SHA: DIGEST}
        self.runs = {RUN_ID: {
            "id": RUN_ID,
            "path": ".github/workflows/gate.yml",
            "repository": {"full_name": "jamesc/beamtalk-uat"},
            "head_repository": {"full_name": "jamesc/beamtalk-uat"},
            "head_branch": "main",
            "event": "repository_dispatch",
            "status": "completed",
            "conclusion": "success",
            "display_title": "Gate · release · 0.6.0",
            "created_at": "2026-11-30T11:00:00Z",
        }}
        self.digests = {}  # name -> digest GitHub reports, if it differs from the bytes
        self.downloads = []

    def tag_commit(self, tag):
        return self.tags.get(tag)

    def release(self, tag):
        return self.releases.get(tag)

    def release_assets(self, release_id):
        assets = []
        for i, (name, data) in enumerate(sorted(self.files.items())):
            assets.append({"id": i, "name": name, "digest": self.digests.get(name, "sha256:" + sha256(data))})
            if self.sidecars:
                assets.append({"id": 100 + i, "name": name + ".sha256", "digest": None})
        return assets

    def asset_sha256(self, asset):
        self.downloads.append(asset["name"])
        return sha256(self.files[asset["name"]])

    def rc_image_digest(self, sha):
        return self.images.get(sha)

    def gate_run(self, run_id):
        return self.runs.get(run_id)


def good_payload():
    return {
        "tag": "v0.6.0",
        "sha": SHA,
        "version": "0.6.0",
        "assets": {name: sha256(data) for name, data in BYTES.items()},
        "ide_image": f"{IMAGE_REPO}@{DIGEST}",
        "result": "success",
        "run_id": RUN_ID,
    }


class VerifyTest(unittest.TestCase):
    def setUp(self):
        self.gh = FakeGitHub()
        self.payload = good_payload()

    def verify(self, waiver=False):
        return pv.verify(self.payload, self.gh, IMAGE_REPO, waiver=waiver)

    def assertRefused(self, fragment):
        problems = self.verify()
        self.assertTrue(problems, "expected a refusal")
        self.assertTrue(any(fragment in p for p in problems), f"no problem mentions {fragment!r}: {problems}")
        return problems

    def test_good_candidate_promotes_and_rehashes_every_asset(self):
        self.assertEqual(self.verify(), [])
        self.assertEqual(sorted(self.gh.downloads), sorted(BYTES))

    # ── the fixture cases the issue names ──

    def test_hash_mismatch_refuses(self):
        self.gh.files["beamtalk-0.6.0-linux-x86_64.tar.gz"] = b"clobbered after uat"
        self.assertRefused("beamtalk-0.6.0-linux-x86_64.tar.gz hashes to")

    def test_hash_mismatch_refuses_even_when_github_reports_the_tested_digest(self):
        # The re-download, not GitHub's metadata, is what is trusted.
        name = "beamtalk-vscode-0.6.0.vsix"
        self.gh.digests[name] = "sha256:" + self.payload["assets"][name]
        self.gh.files[name] = b"other bytes"
        self.assertRefused(f"{name} hashes to")

    def test_moved_tag_refuses(self):
        self.gh.tags["v0.6.0"] = OTHER_SHA
        self.assertRefused("now resolves to " + OTHER_SHA)

    def test_deleted_tag_refuses(self):
        del self.gh.tags["v0.6.0"]
        self.assertRefused("no longer exists")

    def test_wrong_run_id_refuses(self):
        self.payload["run_id"] = RUN_ID + 1
        self.assertRefused("uat run not found")

    def test_run_of_another_workflow_refuses(self):
        self.gh.runs[RUN_ID]["path"] = ".github/workflows/edge-fast.yml"
        self.assertRefused("not .github/workflows/gate.yml")

    def test_run_for_another_version_refuses(self):
        self.gh.runs[RUN_ID]["display_title"] = "Gate · release · 0.5.9"
        self.assertRefused("it gated another version")

    def test_run_in_another_repo_refuses(self):
        self.gh.runs[RUN_ID]["head_repository"] = {"full_name": "someone/beamtalk-uat"}
        self.assertRefused("not jamesc/beamtalk-uat")

    def test_run_off_main_refuses(self):
        self.gh.runs[RUN_ID]["head_branch"] = "feature"
        self.assertRefused("not uat's main")

    def test_run_not_from_a_dispatch_refuses(self):
        self.gh.runs[RUN_ID]["event"] = "workflow_dispatch"
        self.assertRefused("not a repository_dispatch")

    def test_run_still_in_progress_refuses(self):
        self.gh.runs[RUN_ID].update(status="in_progress", conclusion=None)
        self.assertRefused("not completed")

    def test_failed_run_refuses_even_with_a_success_result(self):
        self.gh.runs[RUN_ID]["conclusion"] = "failure"
        self.assertRefused("concluded 'failure'")

    def test_run_older_than_the_prerelease_refuses(self):
        # After the commit date (the release's created_at) but before it was published.
        self.gh.runs[RUN_ID]["created_at"] = "2026-11-29T00:00:00Z"
        self.assertRefused("before the pre-release was created")

    def test_non_success_results_refuse(self):
        for result in ("failure", "inconclusive"):
            with self.subTest(result=result):
                self.payload["result"] = result
                self.assertRefused(f"gate result is {result!r}")

    def test_unknown_result_refuses(self):
        self.payload["result"] = "waived"
        self.assertRefused("result must be one of")

    def test_non_success_result_downloads_nothing(self):
        self.payload["result"] = "failure"
        self.verify()
        self.assertEqual(self.gh.downloads, [])

    # ── ide_image: a digest, null, or missing ──

    def test_null_ide_image_skips_the_image_check(self):
        self.payload["ide_image"] = None
        self.gh.images.clear()
        self.assertEqual(self.verify(), [])

    def test_missing_ide_image_refuses(self):
        del self.payload["ide_image"]
        self.assertRefused("ide_image is missing")

    def test_retagged_image_refuses(self):
        self.gh.images[SHA] = "sha256:" + "d" * 64
        self.assertRefused("not the tested sha256:" + "c" * 64)

    def test_missing_rc_image_refuses(self):
        self.gh.images.clear()
        self.assertRefused(f"rc-{SHA} does not resolve")

    def test_image_from_another_repository_refuses(self):
        self.payload["ide_image"] = f"ghcr.io/someone/beamtalk-ide@{DIGEST}"
        self.assertRefused("ide_image must be null or")

    # ── shape and the asset set ──

    def test_run_id_must_be_a_number(self):
        for bad in ("4242", True, 0, None):
            with self.subTest(run_id=bad):
                self.payload["run_id"] = bad
                self.assertRefused("run_id must be a positive JSON number")

    def test_version_must_match_the_tag(self):
        self.payload["version"] = "0.6.1"
        self.assertRefused("version must be the tag without its v")

    def test_short_sha_refuses(self):
        self.payload["sha"] = "abc1234"
        self.assertRefused("sha must be a full")

    def test_asset_added_after_uat_refuses(self):
        self.gh.files["beamtalk-extra.tar.gz"] = b"untested"
        self.assertRefused("beamtalk-extra.tar.gz is on the release but uat never tested it")

    def test_asset_removed_after_uat_refuses(self):
        del self.gh.files["beamtalk-0.6.0-windows-x86_64.zip"]
        self.assertRefused("is in the payload but not on the release")

    def test_payload_without_a_vsix_refuses(self):
        del self.payload["assets"]["beamtalk-vscode-0.6.0.vsix"]
        self.assertRefused("exactly one beamtalk-vscode-*.vsix")

    def test_already_promoted_release_refuses(self):
        self.gh.releases["v0.6.0"]["prerelease"] = False
        self.assertRefused("not a published pre-release")

    def test_missing_release_refuses(self):
        self.gh.releases.clear()
        self.assertRefused("there is no release for v0.6.0")

    def test_every_reason_is_reported(self):
        self.gh.tags["v0.6.0"] = OTHER_SHA
        self.payload["run_id"] = RUN_ID + 1
        problems = self.verify()
        self.assertTrue(any("resolves to" in p for p in problems))
        self.assertTrue(any("uat run not found" in p for p in problems))

    # ── waiver ──

    def test_waiver_skips_result_and_run_but_not_the_bytes(self):
        payload = pv.waiver_payload("v0.6.0", SHA, self.gh, IMAGE_REPO)
        self.assertEqual(payload["ide_image"], f"{IMAGE_REPO}@{DIGEST}")
        self.assertNotIn("result", payload)
        self.assertEqual(pv.verify(payload, self.gh, IMAGE_REPO, waiver=True), [])
        self.gh.tags["v0.6.0"] = OTHER_SHA
        self.assertTrue(pv.verify(payload, self.gh, IMAGE_REPO, waiver=True))

    def test_waiver_without_an_rc_image_has_null_ide_image(self):
        self.gh.images.clear()
        payload = pv.waiver_payload("v0.6.0", SHA, self.gh, IMAGE_REPO)
        self.assertIsNone(payload["ide_image"])
        self.assertEqual(pv.verify(payload, self.gh, IMAGE_REPO, waiver=True), [])

    def test_waiver_catches_bytes_that_differ_from_githubs_digest(self):
        name = "beamtalk-0.6.0-linux-x86_64.tar.gz"
        payload = pv.waiver_payload("v0.6.0", SHA, self.gh, IMAGE_REPO)
        self.gh.files[name] = b"replaced"
        self.assertTrue(any(name in p for p in pv.verify(payload, self.gh, IMAGE_REPO, waiver=True)))


class RecheckTest(unittest.TestCase):
    def test_unchanged_release_passes(self):
        self.assertEqual(pv.recheck(good_payload(), FakeGitHub()), [])

    def test_replaced_asset_fails_by_digest(self):
        gh = FakeGitHub()
        gh.digests["beamtalk-vscode-0.6.0.vsix"] = "sha256:" + "e" * 64
        self.assertTrue(any("was replaced" in p for p in pv.recheck(good_payload(), gh)))
        self.assertEqual(gh.downloads, [])

    def test_asset_without_digest_is_downloaded(self):
        gh = FakeGitHub()
        gh.digests["beamtalk-vscode-0.6.0.vsix"] = None
        self.assertEqual(pv.recheck(good_payload(), gh), [])
        self.assertEqual(gh.downloads, ["beamtalk-vscode-0.6.0.vsix"])

    def test_moved_tag_fails(self):
        gh = FakeGitHub()
        gh.tags["v0.6.0"] = OTHER_SHA
        self.assertTrue(any("was moved" in p for p in pv.recheck(good_payload(), gh)))

    def test_release_promoted_meanwhile_fails(self):
        gh = FakeGitHub()
        gh.releases["v0.6.0"]["prerelease"] = False
        self.assertTrue(any("not a published pre-release" in p for p in pv.recheck(good_payload(), gh)))

    def test_added_asset_fails(self):
        gh = FakeGitHub()
        gh.files["late.zip"] = b"x"
        self.assertTrue(pv.recheck(good_payload(), gh))


class OutputsTest(unittest.TestCase):
    def test_cli_writes_refusal_and_exits_zero(self):
        payload = good_payload()
        payload["result"] = "failure"
        with tempfile.TemporaryDirectory() as d:
            pfile, out = os.path.join(d, "p.json"), os.path.join(d, "out")
            with open(pfile, "w") as f:
                json.dump(payload, f)
            orig = pv.GitHub
            pv.GitHub = lambda repo, image_repo: FakeGitHub()
            try:
                rc = pv.main(["verify", "--repo", REPO, "--image-repo", IMAGE_REPO, "--payload", pfile, "--github-output", out])
            finally:
                pv.GitHub = orig
            with open(out) as f:
                text = f.read()
        self.assertEqual(rc, 0)
        self.assertIn("refused<<", text)
        self.assertIn("\ntrue\n", text)
        self.assertNotIn("vsix_sha256", text)

    def test_accepted_outputs(self):
        out = pv.accepted_outputs(good_payload())
        self.assertEqual(out["vsix_sha256"], sha256(b"vsix"))
        self.assertEqual(json.loads(out["payload"]), good_payload())
        payload = good_payload()
        payload["ide_image"] = None
        self.assertEqual(pv.accepted_outputs(payload)["ide_image"], "")


class GitHubTagTest(unittest.TestCase):
    """GitHub.tag_commit over canned `gh api` answers (git/ref answers 404 for a missing tag)."""

    def gh(self, answers):
        g = pv.GitHub(REPO, IMAGE_REPO)
        g._api = lambda path, *extra: answers.get(path)
        return g

    def test_lightweight_tag(self):
        g = self.gh({f"repos/{REPO}/git/ref/tags/v0.6.0": json.dumps({"object": {"type": "commit", "sha": SHA}})})
        self.assertEqual(g.tag_commit("v0.6.0"), SHA)

    def test_annotated_tag_is_followed_to_its_commit(self):
        g = self.gh({
            f"repos/{REPO}/git/ref/tags/v0.6.0": json.dumps({"object": {"type": "tag", "sha": "t" * 40}}),
            f"repos/{REPO}/git/tags/{'t' * 40}": json.dumps({"object": {"type": "commit", "sha": SHA}}),
        })
        self.assertEqual(g.tag_commit("v0.6.0"), SHA)

    def test_missing_tag_is_none(self):
        self.assertIsNone(self.gh({}).tag_commit("v0.6.0"))


class FileBugTest(unittest.TestCase):
    def fake(self, existing):
        calls = []

        def gql(query, variables):
            calls.append((query, copy.deepcopy(variables)))
            if query.startswith("query($k:String!,$m:String!)"):
                return {"issues": {"nodes": existing}}
            if "teams(" in query:
                return {"teams": {"nodes": [{"id": "team"}]}}
            if "issueLabels(" in query:
                return {"issueLabels": {"nodes": [{"id": "bug"}]}}
            if "issueCreate" in query:
                return {"issueCreate": {"issue": {"identifier": "BT-1"}}}
            return {"commentCreate": {"success": True}}
        return gql, calls

    def test_files_a_bug_with_every_reason(self):
        gql, calls = self.fake([])
        self.assertEqual(pv.file_bug("v0.6.0", "https://run", ["tag moved", "hash differs"], gql), "BT-1")
        create = calls[-1][1]["i"]
        self.assertEqual(create["labelIds"], ["bug"])
        self.assertIn("tag moved", create["title"])
        self.assertIn("- hash differs", create["description"])
        self.assertIn("promote-refusal:v0.6.0;", create["description"])
        self.assertNotIn("<!--", create["description"])
        label_query = next(q for q, _ in calls if "issueLabels(" in q)
        self.assertIn("$t:ID!", label_query)

    def test_marker_of_a_tag_is_not_inside_a_longer_tag(self):
        self.assertNotIn(pv.bug_marker("v0.6.0"), pv.bug_report("v0.6.0-rc.1", "u", ["x"])[1])

    def test_comments_on_the_open_bug_for_the_same_tag(self):
        gql, calls = self.fake([{"id": "i1", "identifier": "BT-9"}])
        self.assertEqual(pv.file_bug("v0.6.0", "https://run", ["again"], gql), "BT-9")
        self.assertIn("commentCreate", calls[-1][0])


if __name__ == "__main__":
    unittest.main()
