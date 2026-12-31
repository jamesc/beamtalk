# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Fixture tests for ci_tool.promote_verify (ported from test_promote_verify.py, BT-5315, BT-5713).

A fake GitHub stands in for `gh api` and ghcr. Each test starts from a candidate
that promotes and breaks one thing: the verifier must refuse for that reason
and no other. The payload shape is uat's UatGatePayload (beamtalk-uat
schemas/dispatch.ts, lib/handshake.ts).
"""

import copy
import hashlib
import io
import json
import contextlib
import os
import re
import subprocess
import tempfile
import unittest
import zipfile
from unittest import mock

from ci_tool import promote_verify as pv
from ci_tool.tests.fake_github import BOT, EVE, issue
from ci_tool.tests.fake_github import FakeGitHub as FakeIssues
from ci_tool.tests.fake_github import REPO as ISSUE_REPO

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
            "run_attempt": 1,
        }}
        self.digests = {}  # name -> digest GitHub reports, if it differs from the bytes
        self.downloads = []
        # uat's run artifacts; the resolve artifact holds what the run tested.
        self.artifacts = {RUN_ID: [
            {"id": 900, "name": f"beamtalk-artifact-{RUN_ID}-1", "expired": False, "workflow_run": {"id": RUN_ID}},
            {"id": 901, "name": "handshake-input-1", "expired": False, "workflow_run": {"id": RUN_ID}},
        ]}
        # artifact id -> its manifest.json (a dict), or (None, why) for an unreadable one
        self.manifests = {900: good_manifest()}
        self.manifest_reads = []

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

    def gate_artifacts(self, run_id):
        return self.artifacts.get(run_id, [])

    def gate_manifest(self, artifact):
        self.manifest_reads.append(artifact["name"])
        m = self.manifests.get(artifact["id"], (None, "the artifact has no manifest.json"))
        return m if isinstance(m, tuple) else (copy.deepcopy(m), None)


def good_manifest():
    """uat's resolve manifest for the good candidate (beamtalk-uat schemas/manifest.ts)."""
    return {
        "schemaVersion": 1,
        "source": "payload",
        "channel": "release",
        "version": "0.6.0",
        "tag": "v0.6.0",
        "sha": SHA,
        "otp": {"min-major": 27, "max-major": 28},
        "assets": {name: {"sha256": sha256(data), "size": len(data)} for name, data in BYTES.items()},
        "toolchains": {"linux-x86_64": "beamtalk-0.6.0-linux-x86_64.tar.gz",
                       "windows-x86_64": "beamtalk-0.6.0-windows-x86_64.zip"},
        "unverified": [],
        "ide_image": f"{IMAGE_REPO}@{DIGEST}",
    }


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

    def verify(self, waiver=False, record=None):
        return pv.verify(self.payload, self.gh, IMAGE_REPO, waiver=waiver, record=record)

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
        del self.gh.manifests[900]["ide_image"]  # uat's manifest omits it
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

    # ── the Gate run's own manifest (BT-5713) ──

    def manifest(self):
        return self.gh.manifests[900]

    def forge(self, name, data):
        """Scenario 1 of BT-5713: replace an asset after uat passed and send a
        uat-gate payload carrying the new hash and the real run_id."""
        self.gh.files[name] = data
        self.payload["assets"][name] = sha256(data)

    def test_good_candidate_reads_the_runs_manifest_and_records_the_attempt(self):
        record = {}
        self.assertEqual(self.verify(record=record), [])
        self.assertEqual(self.gh.manifest_reads, [f"beamtalk-artifact-{RUN_ID}-1"])
        self.assertEqual(record, {"gate_attempt": "1", "gate_artifact": f"beamtalk-artifact-{RUN_ID}-1"})

    def test_forged_payload_hashes_refuse(self):
        # The release and the payload agree with each other, not with what uat tested.
        name = "beamtalk-0.6.0-linux-x86_64.tar.gz"
        self.forge(name, b"swapped after the gate passed")
        problems = self.assertRefused(f"asset {name}: the uat run tested {sha256(BYTES[name])}")
        self.assertEqual(self.gh.downloads, [], "nothing is re-hashed once the manifest refuses")
        self.assertEqual(len(problems), 1, problems)

    def test_forged_vsix_refuses(self):
        name = "beamtalk-vscode-0.6.0.vsix"
        self.forge(name, b"another extension")
        self.assertRefused(f"asset {name}: the uat run tested")

    def test_manifest_hash_differs_from_the_release_refuses(self):
        # A run that tested other bytes under this title (scenario 2): the payload
        # copies the release, the manifest records what was really tested.
        name = "beamtalk-0.6.0-windows-x86_64.zip"
        self.manifest()["assets"][name]["sha256"] = "f" * 64
        self.assertRefused(f"asset {name}: the uat run tested {'f' * 64}")

    def test_manifest_for_another_tag_refuses(self):
        self.manifest()["tag"] = "v0.5.9"
        self.assertRefused("records tag 'v0.5.9', not the payload's 'v0.6.0'")

    def test_manifest_for_another_version_refuses(self):
        self.manifest()["version"] = "0.5.9"
        self.assertRefused("records version '0.5.9'")

    def test_manifest_for_another_commit_refuses(self):
        self.manifest()["sha"] = OTHER_SHA
        self.assertRefused(f"records sha {OTHER_SHA!r}")

    def test_manifest_without_a_sha_refuses(self):
        del self.manifest()["sha"]
        self.assertRefused("records sha None")

    def test_manifest_for_another_image_refuses(self):
        self.manifest()["ide_image"] = f"{IMAGE_REPO}@sha256:{'d' * 64}"
        self.assertRefused("records ide_image")

    def test_manifest_from_a_selector_run_refuses(self):
        self.manifest()["source"] = "selector"
        self.assertRefused("not a beamtalk-artifact payload")

    def test_manifest_for_another_channel_refuses(self):
        self.manifest()["channel"] = "nightly"
        self.assertRefused("channel 'nightly', not release")

    def test_manifest_with_unverified_assets_refuses(self):
        self.manifest()["unverified"] = ["install.sh"]
        self.assertRefused("lists unverified assets")

    def test_manifest_missing_an_asset_refuses(self):
        del self.manifest()["assets"]["install.sh"]
        self.assertRefused("asset install.sh is in the payload but the uat run never tested it")

    def test_manifest_with_an_extra_asset_refuses(self):
        self.manifest()["assets"]["beamtalk-extra.tar.gz"] = {"sha256": "1" * 64, "size": 1}
        self.assertRefused("beamtalk-extra.tar.gz was tested by the uat run but is not in the payload")

    def test_manifest_with_a_bad_hash_refuses(self):
        self.manifest()["assets"]["install.sh"] = {"sha256": "ABC", "size": 1}
        self.assertRefused("assets['install.sh'] has no lowercase hex sha256")

    def test_manifest_of_another_schema_refuses(self):
        self.manifest()["schemaVersion"] = 2
        self.assertRefused("schemaVersion 2")

    def test_malformed_manifests_refuse(self):
        for bad in ([], "manifest", None, {"schemaVersion": 1}):
            with self.subTest(manifest=bad):
                self.gh.manifests[900] = bad
                self.assertTrue(self.verify(), f"{bad!r} was accepted")

    def test_unreadable_manifest_refuses(self):
        self.gh.manifests[900] = (None, "manifest.json is not JSON")
        self.assertRefused("has no readable manifest.json: manifest.json is not JSON")

    def test_missing_artifact_refuses(self):
        self.gh.artifacts[RUN_ID] = [a for a in self.gh.artifacts[RUN_ID] if not a["name"].startswith("beamtalk-artifact-")]
        self.assertRefused("there is no record of what it tested")

    def test_expired_artifact_refuses(self):
        self.gh.artifacts[RUN_ID][0]["expired"] = True
        self.assertRefused("has expired")

    def test_artifact_of_another_run_is_ignored(self):
        self.gh.artifacts[RUN_ID][0]["name"] = f"beamtalk-artifact-{RUN_ID + 1}-1"
        self.assertRefused("there is no record of what it tested")

    def test_artifact_listed_under_another_run_is_ignored(self):
        self.gh.artifacts[RUN_ID][0]["workflow_run"] = {"id": RUN_ID + 1}
        self.assertRefused("there is no record of what it tested")

    def test_newest_attempt_is_used(self):
        # A full re-run resolved again; attempt 2's manifest is what the run tested.
        self.gh.runs[RUN_ID]["run_attempt"] = 2
        self.gh.artifacts[RUN_ID].append(
            {"id": 902, "name": f"beamtalk-artifact-{RUN_ID}-2", "expired": False, "workflow_run": {"id": RUN_ID}})
        stale = good_manifest()
        stale["assets"]["install.sh"]["sha256"] = "0" * 64
        self.gh.manifests[900] = stale
        self.gh.manifests[902] = good_manifest()
        record = {}
        self.assertEqual(self.verify(record=record), [])
        self.assertEqual(record["gate_attempt"], "2")
        # ... and a bad newest attempt refuses even when an older one matches.
        self.gh.manifests[900], self.gh.manifests[902] = good_manifest(), stale
        self.assertRefused("asset install.sh: the uat run tested " + "0" * 64)

    def test_rerun_of_failed_jobs_keeps_resolves_artifact(self):
        # Attempt 3 re-ran failed legs only: resolve's artifact is still attempt 1's.
        self.gh.runs[RUN_ID]["run_attempt"] = 3
        record = {}
        self.assertEqual(self.verify(record=record), [])
        # The passing attempt is 3; it tested attempt 1's resolve artifact.
        self.assertEqual(record, {"gate_attempt": "3", "gate_artifact": f"beamtalk-artifact-{RUN_ID}-1"})

    def test_artifact_of_a_later_attempt_than_the_run_reports_is_ignored(self):
        self.gh.artifacts[RUN_ID][0]["name"] = f"beamtalk-artifact-{RUN_ID}-2"
        self.assertRefused("there is no record of what it tested")

    def test_run_without_an_attempt_refuses(self):
        del self.gh.runs[RUN_ID]["run_attempt"]
        self.assertRefused("reports no run_attempt")

    def test_unacceptable_run_reads_no_artifact(self):
        self.gh.runs[RUN_ID]["head_branch"] = "feature"
        self.verify()
        self.assertEqual(self.gh.manifest_reads, [])

    # ── the manifest-only artifact (BT-5759, beamtalk-uat #109) ──

    def add_manifest_artifact(self, attempt=1, manifest=None, aid=None):
        aid = aid or 910 + attempt
        name = f"beamtalk-manifest-{RUN_ID}-{attempt}"
        self.gh.artifacts[RUN_ID].append({"id": aid, "name": name, "expired": False, "workflow_run": {"id": RUN_ID}})
        self.gh.manifests[aid] = good_manifest() if manifest is None else manifest
        return name

    def test_manifest_artifact_is_preferred_over_the_bundle(self):
        # The bundle's manifest is made stale to prove it is not what was read.
        name = self.add_manifest_artifact()
        self.gh.manifests[900] = {"schemaVersion": 1}
        record = {}
        self.assertEqual(self.verify(record=record), [])
        self.assertEqual(self.gh.manifest_reads, [name], "only the small artifact is downloaded")
        self.assertEqual(record, {"gate_attempt": "1", "gate_artifact": name})

    def test_manifest_artifact_is_held_to_the_payload(self):
        bad = good_manifest()
        bad["assets"]["install.sh"]["sha256"] = "0" * 64
        name = self.add_manifest_artifact(manifest=bad)
        self.assertRefused(f"asset install.sh: the uat run tested {'0' * 64}")
        self.assertEqual(self.gh.manifest_reads, [name])

    def test_bundle_is_read_when_there_is_no_manifest_artifact(self):
        # A gate run from before uat #109: the bundle's manifest.json, as before.
        record = {}
        self.assertEqual(self.verify(record=record), [])
        self.assertEqual(self.gh.manifest_reads, [f"beamtalk-artifact-{RUN_ID}-1"])
        self.assertEqual(record["gate_artifact"], f"beamtalk-artifact-{RUN_ID}-1")
        # With neither, the refusal names both artifacts it looked for.
        self.gh.artifacts[RUN_ID] = []
        self.assertRefused(f"has no beamtalk-manifest-{RUN_ID}-<attempt> or beamtalk-artifact-{RUN_ID}-<attempt> artifact")

    def test_manifest_artifact_download_failure_refuses_without_fallback(self):
        name = self.add_manifest_artifact()
        self.gh.manifests[911] = (None, "reading it failed with HTTP 503: GitHub failed on its side")
        self.assertRefused(f"{name} has no readable manifest.json: reading it failed with HTTP 503")
        self.assertEqual(self.gh.manifest_reads, [name], "the bundle is not a fallback for a manifest that exists")

    def test_unparseable_manifest_artifact_refuses_without_fallback(self):
        name = self.add_manifest_artifact()
        self.gh.manifests[911] = (None, "manifest.json is not JSON")
        self.assertRefused(f"{name} has no readable manifest.json: manifest.json is not JSON")
        self.assertEqual(self.gh.manifest_reads, [name])

    def test_expired_manifest_artifact_refuses_without_fallback(self):
        name = self.add_manifest_artifact()
        self.gh.artifacts[RUN_ID][-1]["expired"] = True
        self.assertRefused(f"{name} has expired")
        self.assertEqual(self.gh.manifest_reads, [])

    def test_manifest_artifact_of_the_newest_attempt_is_used(self):
        self.gh.runs[RUN_ID]["run_attempt"] = 2
        stale = good_manifest()
        stale["assets"]["install.sh"]["sha256"] = "0" * 64
        self.add_manifest_artifact(1, manifest=stale)
        self.gh.artifacts[RUN_ID].append(
            {"id": 902, "name": f"beamtalk-artifact-{RUN_ID}-2", "expired": False, "workflow_run": {"id": RUN_ID}})
        self.gh.manifests[902] = stale
        name = self.add_manifest_artifact(2)
        self.assertEqual(self.verify(), [])
        self.assertEqual(self.gh.manifest_reads, [name])

    def test_older_manifest_artifact_never_stands_in_for_a_newer_attempt(self):
        # Attempt 2 resolved again but left no manifest artifact: its bundle is read,
        # not attempt 1's manifest artifact.
        self.gh.runs[RUN_ID]["run_attempt"] = 2
        stale = good_manifest()
        stale["assets"]["install.sh"]["sha256"] = "0" * 64
        self.add_manifest_artifact(1, manifest=stale)
        self.gh.artifacts[RUN_ID].append(
            {"id": 902, "name": f"beamtalk-artifact-{RUN_ID}-2", "expired": False, "workflow_run": {"id": RUN_ID}})
        self.gh.manifests[902] = good_manifest()
        self.assertEqual(self.verify(), [])
        self.assertEqual(self.gh.manifest_reads, [f"beamtalk-artifact-{RUN_ID}-2"])

    def test_manifest_artifact_of_another_run_is_ignored(self):
        self.gh.artifacts[RUN_ID].append({"id": 920, "name": f"beamtalk-manifest-{RUN_ID + 1}-1", "expired": False,
                                          "workflow_run": {"id": RUN_ID}})
        self.gh.manifests[920] = {"schemaVersion": 1}
        self.assertEqual(self.verify(), [])
        self.assertEqual(self.gh.manifest_reads, [f"beamtalk-artifact-{RUN_ID}-1"])

    # ── a failed `gh api` read is a refusal with a reason (BT-5758, BT-5759) ──

    def live(self, failures, uat_token="bad-token"):
        """A real GitHub source whose `gh` fails, for each path fragment in `failures`,
        with that stderr. Its uat reads stand in for the fake's."""
        def run(cmd, **kw):
            path = next(a for a in cmd[2:] if a.startswith("repos/"))
            for fragment, stderr in failures.items():
                if fragment in path:
                    return subprocess.CompletedProcess(cmd, 1, stdout="", stderr=stderr if kw.get("text") else stderr.encode())
            raise AssertionError(f"unexpected gh call {cmd}")
        patcher = mock.patch.object(pv.subprocess, "run", run)
        patcher.start()
        self.addCleanup(patcher.stop)
        return pv.GitHub(REPO, IMAGE_REPO, uat_token)

    def test_unauthorized_gate_run_read_is_a_refusal_with_a_reason(self):
        g = self.live({"actions/runs/": "gh: Bad credentials (HTTP 401)"})
        self.gh.gate_run = g.gate_run
        problems = self.assertRefused(f"reading uat run {RUN_ID} (gh api repos/jamesc/beamtalk-uat/actions/runs/{RUN_ID}) "
                                      "failed with HTTP 401: UAT_ACTIONS_READ_TOKEN is bad")
        self.assertEqual(len(problems), 1, problems)
        self.assertEqual(self.gh.downloads, [])

    def test_forbidden_gate_run_read_without_a_uat_token_says_it_is_unset(self):
        g = self.live({"actions/runs/": "gh: Resource not accessible by integration (HTTP 403)"}, uat_token=None)
        self.gh.gate_run = g.gate_run
        self.assertRefused("failed with HTTP 403: UAT_ACTIONS_READ_TOKEN is not set")

    def test_gate_run_404_is_a_refusal_naming_the_token(self):
        g = self.live({"actions/runs/": "gh: Not Found (HTTP 404)"})
        self.gh.gate_run = g.gate_run
        self.assertRefused("failed with HTTP 404: it does not exist, or the token cannot see it "
                           "(UAT_ACTIONS_READ_TOKEN needs Actions: Read on jamesc/beamtalk-uat)")

    def test_artifact_listing_503_is_a_refusal(self):
        g = self.live({"/artifacts": "gh: HTTP 503"})
        self.gh.gate_artifacts = g.gate_artifacts
        self.assertRefused(f"reading uat run {RUN_ID}'s artifact list")
        self.assertRefused("failed with HTTP 503: GitHub failed on its side")

    def test_manifest_artifact_zip_failure_names_the_status_and_artifact(self):
        name = self.add_manifest_artifact()
        g = self.live({"/zip": "gh: Server Error: Egress is over the account limit (HTTP 503)"})
        self.gh.gate_manifest = g.gate_manifest
        self.assertRefused(f"{name} has no readable manifest.json: reading {name} "
                           "(gh api repos/jamesc/beamtalk-uat/actions/artifacts/911/zip) failed with HTTP 503")

    def test_manifest_artifact_zip_401_names_the_token(self):
        self.add_manifest_artifact()
        g = self.live({"/zip": "gh: Bad credentials (HTTP 401)"})
        self.gh.gate_manifest = g.gate_manifest
        self.assertRefused("failed with HTTP 401: UAT_ACTIONS_READ_TOKEN is bad")

    def test_release_asset_download_failure_is_a_refusal(self):
        g = self.live({"releases/assets/": "gh: Forbidden (HTTP 403)"})
        self.gh.asset_sha256 = g.asset_sha256
        self.assertRefused("failed with HTTP 403: GH_TOKEN (github.token) is bad or lacks permission")

    def test_waiver_reads_no_manifest(self):
        payload = pv.waiver_payload("v0.6.0", SHA, self.gh, IMAGE_REPO)
        self.assertEqual(pv.verify(payload, self.gh, IMAGE_REPO, waiver=True), [])
        self.assertEqual(self.gh.manifest_reads, [])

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
            pv.GitHub = lambda repo, image_repo, uat_token=None: FakeGitHub()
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

    def test_cli_writes_the_gate_attempt_when_accepted(self):
        with tempfile.TemporaryDirectory() as d:
            pfile, out = os.path.join(d, "p.json"), os.path.join(d, "out")
            with open(pfile, "w") as f:
                json.dump(good_payload(), f)
            orig = pv.GitHub
            pv.GitHub = lambda repo, image_repo, uat_token=None: FakeGitHub()
            try:
                rc = pv.main(["verify", "--repo", REPO, "--image-repo", IMAGE_REPO, "--payload", pfile, "--github-output", out])
            finally:
                pv.GitHub = orig
            with open(out) as f:
                text = f.read()
        self.assertEqual(rc, 0)
        self.assertIn("gate_attempt<<", text)
        self.assertIn(f"\nbeamtalk-artifact-{RUN_ID}-1\n", text)

    def test_cli_records_a_401_as_the_refusal(self):
        # BT-5758: a 401 on the gate run killed the verifier before it wrote `refusal`.
        def run(cmd, **kw):
            return subprocess.CompletedProcess(cmd, 1, stdout="", stderr="gh: Bad credentials (HTTP 401)")

        real = pv.GitHub

        def source(repo, image_repo, uat_token=None):
            fake, live = FakeGitHub(), real(repo, image_repo, uat_token)
            fake.gate_run = live.gate_run
            return fake
        with tempfile.TemporaryDirectory() as d:
            pfile, out = os.path.join(d, "p.json"), os.path.join(d, "out")
            with open(pfile, "w") as f:
                json.dump(good_payload(), f)
            with mock.patch.object(pv, "GitHub", source), mock.patch.object(pv.subprocess, "run", run), \
                    mock.patch.dict(os.environ, {"UAT_ACTIONS_READ_TOKEN": "bad"}):
                rc = pv.main(["verify", "--repo", REPO, "--image-repo", IMAGE_REPO, "--payload", pfile, "--github-output", out])
            with open(out) as f:
                text = f.read()
        self.assertEqual(rc, 0)
        self.assertIn("refused<<", text)
        refusal = text.split("refusal<<", 1)[1].split("\n")[1]
        self.assertIn("HTTP 401", refusal)
        self.assertIn("UAT_ACTIONS_READ_TOKEN is bad", refusal)

    def test_accepted_outputs(self):
        out = pv.accepted_outputs(good_payload())
        self.assertEqual(out["vsix_sha256"], sha256(b"vsix"))
        self.assertEqual(json.loads(out["payload"]), good_payload())
        payload = good_payload()
        payload["ide_image"] = None
        self.assertEqual(pv.accepted_outputs(payload)["ide_image"], "")


class CommandTest(unittest.TestCase):
    """`pv.main` end to end against the fake GitHub: exit code, stdout, stderr, $GITHUB_OUTPUT and downloads (BT-6342).

    The reasons themselves are pinned one by one by VerifyTest and ManifestTest above; these tests pin what the
    command prints and writes for them, and the cases those tests reach only through the fake's internals.
    """

    def drive(self, argv_for, gh=None, payload=None, drop_env=()):
        """Run `main(argv_for(payload_file, output_file))`; return (exit, stdout, stderr, outputs, downloads)."""
        gh = gh or FakeGitHub()
        out, err = io.StringIO(), io.StringIO()
        with tempfile.TemporaryDirectory() as d:
            pfile, ofile = os.path.join(d, "p.json"), os.path.join(d, "out")
            if payload is not None:
                with open(pfile, "w") as f:
                    json.dump(payload, f)
            env = {k: v for k, v in os.environ.items() if k not in drop_env}
            with mock.patch.object(pv, "GitHub", lambda repo, image_repo, uat_token=None: gh), \
                    mock.patch.dict(os.environ, env, clear=True), \
                    contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
                try:
                    code = pv.main(argv_for(pfile, ofile))
                except SystemExit as e:
                    code = e.code
            outputs = None
            if os.path.exists(ofile):
                with open(ofile) as f:
                    # name<<EOF_xxxx\nvalue\nEOF_xxxx\n, in the order written
                    outputs = [(m[0], m[2]) for m in re.findall(r"(\w+)<<(EOF_\w+)\n(.*?)\n\2\n", f.read(), re.S)]
        return code, out.getvalue(), err.getvalue(), outputs, sorted(gh.downloads)

    @staticmethod
    def verify_argv(pf, out, *extra):
        return ["verify", "--repo", REPO, "--image-repo", IMAGE_REPO, "--payload", pf, "--github-output", out, *extra]

    def refused(self, *reasons):
        return [("refused", "true"), ("refusal", json.dumps(list(reasons)))]

    def assertRefusedWith(self, result, *reasons, downloads=()):
        code, out, err, outputs, downloaded = result
        self.assertEqual((code, err, downloaded), (0, "", sorted(downloads)))
        self.assertEqual(out, "".join(f"::error::{r}\n" for r in reasons))
        self.assertEqual(outputs, self.refused(*reasons))

    def accepted_outputs_list(self):
        compact = json.dumps(good_payload(), sort_keys=True, separators=(",", ":"))
        return [("refused", "false"), ("refusal", "[]"), ("tag", "v0.6.0"), ("version", "0.6.0"), ("sha", SHA),
                ("ide_image", f"{IMAGE_REPO}@{DIGEST}"), ("vsix_sha256", sha256(b"vsix")), ("payload", compact),
                ("gate_attempt", "1"), ("gate_artifact", f"beamtalk-artifact-{RUN_ID}-1")]

    def test_an_accepted_candidate_prints_one_line_writes_every_output_and_downloads_every_asset(self):
        result = self.drive(self.verify_argv, payload=good_payload())
        self.assertEqual(result, (0, f"v0.6.0 ({SHA}): every check passed.\n", "", self.accepted_outputs_list(), sorted(BYTES)))

    def test_a_waiver_run_prints_the_same_and_writes_the_same_outputs_except_the_gate_attempt(self):
        result = self.drive(lambda pf, out: self.verify_argv(pf, out, "--waiver"), payload=good_payload())
        self.assertEqual(result, (0, f"v0.6.0 ({SHA}): every check passed.\n", "", self.accepted_outputs_list()[:-2],
                                  sorted(BYTES)))

    def test_every_refusal_is_one_error_line_in_order_and_one_json_list(self):
        gh, payload = FakeGitHub(), good_payload()
        payload["result"] = "failure"
        gh.tags["v0.6.0"] = OTHER_SHA
        self.assertRefusedWith(
            self.drive(self.verify_argv, gh, payload),
            "uat's gate result is 'failure'; only success is promoted",
            f"tag v0.6.0 now resolves to {OTHER_SHA}, not the tested {SHA}: it was moved")

    def test_a_replaced_asset_is_refused_after_every_asset_was_downloaded(self):
        gh = FakeGitHub()
        gh.files["install.sh"] = b"#!/bin/sh\necho owned\n"
        self.assertRefusedWith(
            self.drive(self.verify_argv, gh, good_payload()),
            f"asset install.sh hashes to {sha256(gh.files['install.sh'])}, not the tested {sha256(BYTES['install.sh'])}: "
            "it was replaced", downloads=BYTES)

    def test_a_payload_without_an_image_while_the_runs_manifest_records_one_is_refused(self):
        payload = good_payload()
        payload["ide_image"] = None
        manifest = "beamtalk-artifact-4242-1/manifest.json"
        self.assertRefusedWith(
            self.drive(self.verify_argv, payload=payload),
            f"the uat run's {manifest} records ide_image '{IMAGE_REPO}@{DIGEST}', not the payload's None")

    def test_a_manifest_zip_that_cannot_be_read_is_refused_with_the_token_hint(self):
        gh = FakeGitHub()
        gh.manifests[900] = (None, "the zip is corrupt")
        self.assertRefusedWith(
            self.drive(self.verify_argv, gh, good_payload()),
            "uat run 4242's beamtalk-artifact-4242-1 has no readable manifest.json: the zip is corrupt (promote.yml "
            "reads it with UAT_ACTIONS_READ_TOKEN if set, else github.token; docs/development/releasing.md \u00a7 Promotion)")

    def test_waiver_payload_prints_the_payload_the_waiver_run_will_verify(self):
        result = self.drive(lambda pf, out: ["waiver-payload", "--repo", REPO, "--image-repo", IMAGE_REPO,
                                              "--tag", "v0.6.0", "--sha", SHA])
        expected = {"assets": {n: sha256(b) for n, b in BYTES.items()}, "ide_image": f"{IMAGE_REPO}@{DIGEST}",
                    "sha": SHA, "tag": "v0.6.0", "version": "0.6.0"}
        self.assertEqual(result, (0, json.dumps(expected, sort_keys=True, separators=(",", ":")) + "\n", "", None, []))

    def recheck_argv(self, pf, out):
        return ["recheck", "--repo", REPO, "--image-repo", IMAGE_REPO, "--payload", pf]

    def test_recheck_of_an_unchanged_release_says_so(self):
        self.assertEqual(self.drive(self.recheck_argv, payload=good_payload()),
                         (0, "v0.6.0: every asset still matches the verified payload.\n", "", None, []))

    def test_recheck_of_a_replaced_asset_fails_without_downloading_when_github_reports_a_new_digest(self):
        gh = FakeGitHub()
        gh.files["install.sh"] = b"changed"
        gh.digests["install.sh"] = "sha256:" + "e" * 64
        self.assertEqual(self.drive(self.recheck_argv, gh, good_payload()), (
            1, f"::error::asset install.sh is now {'e' * 64}, not the verified {sha256(BYTES['install.sh'])}: "
               "it was replaced\n", "", None, []))

    def test_file_bug_without_a_linear_key_fails_and_says_the_refusal_was_not_filed(self):
        with mock.patch.object(pv.issues, "tracker", return_value="linear"):
            result = self.drive(lambda pf, out: ["file-bug", "--tag", "v0.6.0", "--run-url", "https://example.invalid/run/1",
                                                  "--refusal-file", pf], payload=["refused"], drop_env=("LINEAR_API_KEY",))
        self.assertEqual(result, (1, "::error::LINEAR_API_KEY is not set: the refusal was not filed as a Linear Bug\n",
                                  "", None, []))

    def test_no_repo_argument_and_no_environment_is_a_usage_error(self):
        code, out, err, outputs, downloads = self.drive(
            lambda pf, out: ["recheck", "--image-repo", IMAGE_REPO, "--payload", pf], payload=good_payload(),
            drop_env=("GITHUB_REPOSITORY",))
        self.assertEqual((code, out, outputs, downloads), (2, "", None, []))
        self.assertTrue(err.startswith("usage: "), err)
        self.assertTrue(err.endswith(": error: --repo or GITHUB_REPOSITORY is required\n"), err)


class ReadManifestZipTest(unittest.TestCase):
    """read_manifest_zip over real zip bytes, as the artifact zip endpoint returns them."""

    def zipped(self, files):
        buf = io.BytesIO()
        with zipfile.ZipFile(buf, "w") as z:
            for name, data in files.items():
                z.writestr(name, data)
        buf.seek(0)
        return buf

    def test_manifest_at_the_root_is_read(self):
        m, why = pv.read_manifest_zip(self.zipped({
            "manifest.json": json.dumps(good_manifest()), "assets/install.sh": b"#!/bin/sh\n"}))
        self.assertIsNone(why)
        self.assertEqual(m, good_manifest())

    def test_missing_manifest(self):
        self.assertEqual(pv.read_manifest_zip(self.zipped({"assets/x": b"x"})),
                         (None, "the artifact has no manifest.json"))

    def test_nested_manifest_is_not_the_runs(self):
        m, why = pv.read_manifest_zip(self.zipped({"assets/manifest.json": "{}"}))
        self.assertIsNone(m)

    def test_not_json(self):
        m, why = pv.read_manifest_zip(self.zipped({"manifest.json": "{nope"}))
        self.assertIsNone(m)
        self.assertIn("not JSON", why)

    def test_not_a_zip(self):
        m, why = pv.read_manifest_zip(io.BytesIO(b"<html>sign in</html>"))
        self.assertIsNone(m)
        self.assertIn("not a zip", why)


class DescribeGhFailureTest(unittest.TestCase):
    def test_status_is_parsed_from_gh_stderr(self):
        self.assertEqual(pv.gh_http_status("gh: Not Found (HTTP 404)"), 404)
        self.assertEqual(pv.gh_http_status("gh: HTTP 503"), 503)
        self.assertIsNone(pv.gh_http_status("dial tcp: connection refused"))

    def test_no_status_still_names_what_was_read(self):
        why = pv.describe_gh_failure("uat run 1", "repos/x", "dial tcp: connection refused", uat=True)
        self.assertIn("reading uat run 1 (gh api repos/x) failed with no HTTP status", why)
        self.assertIn("connection refused", why)

    def test_a_reply_that_is_not_json_is_a_source_error(self):
        g = pv.GitHub(REPO, IMAGE_REPO)
        g._api = lambda path, *extra, env=None, **kw: "<html>busy</html>"
        for read in (lambda: g.tag_commit("v0.6.0"), lambda: g.release("v0.6.0"), lambda: g.release_assets(7)):
            with self.assertRaises(pv.SourceError):
                read()

    def test_waiver_payload_failure_goes_to_stderr_not_the_payload(self):
        class Failing(FakeGitHub):
            def release(self, tag):
                raise pv.GhApiError("the release for v0.6.0", "repos/x", "gh: HTTP 503")
        out, err = io.StringIO(), io.StringIO()
        with mock.patch.object(pv, "GitHub", lambda *a, **k: Failing()), \
                mock.patch("sys.stdout", out), mock.patch("sys.stderr", err):
            rc = pv.main(["waiver-payload", "--repo", REPO, "--image-repo", IMAGE_REPO, "--tag", "v0.6.0", "--sha", SHA])
        self.assertEqual(rc, 1)
        self.assertEqual(out.getvalue(), "")
        self.assertIn("::error::reading the release for v0.6.0", err.getvalue())

    def test_other_404s_are_still_none(self):
        # A missing tag or release means something; only uat's reads refuse on 404.
        g = pv.GitHub(REPO, IMAGE_REPO)
        with mock.patch.object(pv.subprocess, "run",
                               lambda cmd, **kw: subprocess.CompletedProcess(cmd, 1, "", "gh: Not Found (HTTP 404)")):
            self.assertIsNone(g.release("v0.6.0"))
            with self.assertRaises(pv.GhApiError) as e:
                g.gate_run(1)
        self.assertEqual(e.exception.status, 404)


class GitHubArtifactsTest(unittest.TestCase):
    def test_every_page_is_read(self):
        g = pv.GitHub(REPO, IMAGE_REPO)
        pages = {1: [{"name": f"a{i}"} for i in range(100)], 2: [{"name": "beamtalk-artifact-1-1"}]}
        g._api = lambda path, *extra, env=None, **kw: json.dumps({"artifacts": pages.get(int(path.rsplit("=", 1)[1]), [])})
        self.assertEqual(len(g.gate_artifacts(1)), 101)

    def test_too_many_pages_is_an_error(self):
        g = pv.GitHub(REPO, IMAGE_REPO)
        g._api = lambda path, *extra, env=None, **kw: json.dumps({"artifacts": [{"name": "x"}] * 100})
        with self.assertRaises(pv.SourceError):
            g.gate_artifacts(1)


class GitHubPagingTest(unittest.TestCase):
    def test_release_assets_read_every_page(self):
        g = pv.GitHub(REPO, IMAGE_REPO)
        pages = {1: [{"name": f"a{i}"} for i in range(100)], 2: [{"name": "z"}]}
        g._api = lambda path, *extra, env=None, **kw: json.dumps(pages.get(int(path.rsplit("=", 1)[1]), []))
        self.assertEqual(len(g.release_assets(7)), 101)

    def test_uat_calls_use_the_uat_token(self):
        g = pv.GitHub(REPO, IMAGE_REPO, "uat-read")
        seen = []
        g._api = lambda path, *extra, env=None, **kw: seen.append((path, (env or {}).get("GH_TOKEN"))) or json.dumps({"artifacts": []})
        g.gate_artifacts(1)
        g.gate_run(1)
        g._api = lambda path, *extra, env=None, **kw: seen.append((path, (env or {}).get("GH_TOKEN"))) or "[]"
        g.release_assets(7)
        self.assertEqual([t for _, t in seen], ["uat-read", "uat-read", None])


class GitHubTagTest(unittest.TestCase):
    """GitHub.tag_commit over canned `gh api` answers (git/ref answers 404 for a missing tag)."""

    def gh(self, answers):
        g = pv.GitHub(REPO, IMAGE_REPO)
        g._api = lambda path, *extra, env=None, **kw: answers.get(path)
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

    def test_on_github_the_open_bug_of_our_workflows_gets_the_comment(self):
        gh = FakeIssues(issue(1, user=EVE, body="promote-refusal:v0.6.0;"), issue(2, user=BOT, body="promote-refusal:v0.6.0-rc.1;"))
        repo = pv.issues.Repo(ISSUE_REPO, gh)
        self.assertEqual(pv.file_bug_on_github("v0.6.0", "https://run", ["tag moved by @ann"], repo), "#3")
        method, path, body = gh.writes[0]
        self.assertEqual((method, path, body["type"], body["labels"]), ("POST", "/issues", "Bug", ["needs-spec", "P2"]))
        self.assertIn("- tag moved by @\u200bann", body["body"])
        self.assertEqual(pv.file_bug_on_github("v0.6.0", "https://run", ["again"], repo), "#3")
        self.assertEqual(gh.writes[1][:2], ("POST", "/issues/3/comments"))

    def test_the_switch_says_where_a_refusal_is_filed(self):
        with tempfile.TemporaryDirectory() as d, mock.patch.object(pv.issues, "tracker", return_value="github"), \
                mock.patch.object(pv, "file_bug_on_github", return_value="#7") as filed, contextlib.redirect_stdout(io.StringIO()) as out:
            refusal = os.path.join(d, "refusal.json")
            with open(refusal, "w", encoding="utf-8") as f:
                f.write('["x"]')
            code = pv.main(["file-bug", "--tag", "v1", "--run-url", "u", "--refusal-file", refusal, "--repo", ISSUE_REPO])
        self.assertEqual((code, out.getvalue(), filed.call_args.args[:3]), (0, "Filed the refusal as #7.\n", ("v1", "u", ["x"])))


if __name__ == "__main__":
    unittest.main()
