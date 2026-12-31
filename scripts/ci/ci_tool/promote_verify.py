# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci promote-verify`: verify a release candidate before promote.yml promotes it (ADR 0154 § 10 step 4, BT-5315).

uat's handshake.yml sends `repository_dispatch: uat-gate` once a Gate run on a
release candidate has COMPLETED, with exactly

    {tag, sha, version, assets: {name: sha256}, ide_image (digest ref | null),
     result: success | failure | inconclusive, run_id (number)}

A dispatch is only a claim, and so is a commit status. Assets are uploaded with
`--clobber`, so the bytes on the pre-release are not necessarily the ones uat
tested. promote.yml therefore promotes only if every one of these holds:

* `result` is `success`;
* the tag still resolves to `sha`, and its release is still a published pre-release;
* `run_id` is a completed, successful run of uat's gate.yml, on uat's main branch,
  started by a repository_dispatch, for this exact version (the run title is
  `Gate · release · <version>`), and started after the pre-release was created;
* that run's OWN record of what it tested matches (BT-5713): the `manifest.json`
  uat's resolve job writes after downloading every asset once and hashing it
  (beamtalk-uat lib/resolve.ts, schemas/manifest.ts). It is read from the
  manifest-only `beamtalk-manifest-<run_id>-<attempt>` artifact (BT-5759), or,
  only when the run has none for that attempt (a run from before beamtalk-uat
  #109), from the ~500 MB `beamtalk-artifact-<run_id>-<attempt>` bundle. The
  newest attempt's artifact is used (a re-run of failed jobs keeps resolve's); a
  manifest artifact that exists but cannot be read refuses. Its tag, version, sha, ide_image
  and {name: sha256} map must equal the payload's exactly, it must come from a
  payload (not a selector) on the release channel, and nothing in it may be
  unverified. So the payload is only a pointer to the run: a payload whose
  hashes differ from what the run tested is refused;
* if `ide_image` is not null, the `rc-<sha>` image tag resolves to that digest;
* the pre-release's assets (except `.sha256` sidecars) are exactly the tested
  names, and each one, downloaded again and hashed, matches the sha256 the run's
  manifest records (and so the payload's).

Nothing is read from GITHUB_SHA or from commit statuses. A `gh api` read that
fails (401, 403, 404 from uat, 5xx, ...) is a refusal reason naming what was read
and the HTTP status, never a crash that leaves the refusal unrecorded.

A manual waiver (workflow_dispatch) has no uat run: `waiver-payload` builds the
payload from the release as it stands (GitHub's asset digests, the `rc-<sha>`
image), and `verify --waiver` skips the result and run checks but keeps the rest.

Subcommands (`bt-ci promote-verify <subcommand>`):

  verify --payload F [--waiver]   all the checks above. Writes `refused`, `refusal`
                                  and, when accepted, `tag`, `version`, `sha`,
                                  `ide_image`, `vsix_sha256` and `payload` to
                                  $GITHUB_OUTPUT, plus `gate_attempt` and
                                  `gate_artifact` (the manifest read) for a
                                  uat-gate dispatch. Exit 0 either way; `refused`
                                  says which (the workflow fails the job after
                                  recording the refusal).
  waiver-payload --tag T --sha S  print the payload a waiver promotes.
  recheck --payload F             cheap re-check just before the release goes
                                  latest: the tag, the pre-release state, the asset
                                  set and GitHub's digests still match. Exit 1 if not.
  file-bug --tag T --run-url U --refusal-file F
                                  file (or add to) a Bug for a refusal, in Linear or on
                                  GitHub, as .github/issue-tracker.json says.

Needs: gh authenticated (GH_TOKEN), docker (buildx imagetools) for the image
check, and for file-bug LINEAR_API_KEY, or GH_TOKEN with `issues: write`. UAT_ACTIONS_READ_TOKEN, when set, is used
instead of GH_TOKEN for uat's run and artifacts (actions: read on beamtalk-uat). Tests: ci_tool/tests/test_promote_verify.py.
"""

import argparse
import hashlib
import json
import os
import re
import subprocess
import sys
import tempfile
import urllib.request
import zipfile
from datetime import datetime
from typing import IO, Any, Callable, Sequence

from . import core, issues
from .core import gh_http_status

UAT_REPO = "jamesc/beamtalk-uat"
GATE_WORKFLOW = ".github/workflows/gate.yml"
RESULTS = ("success", "failure", "inconclusive")
TAG_RE = re.compile(r"^v([0-9]+\.[0-9]+\.[0-9]+(?:-[0-9A-Za-z.-]+)?)$")
SHA_RE = re.compile(r"^[0-9a-f]{40}$")
HEX64_RE = re.compile(r"^[0-9a-f]{64}$")
VSIX_RE = re.compile(r"^beamtalk-vscode-.*\.vsix$")
# The resolve artifacts as beamtalk-uat names them (gate.yml `resolve`):
#   * `beamtalk-manifest-<run_id>-<attempt>` (since beamtalk-uat c8f44b7, #109):
#     manifest.json (schemas/manifest.ts) alone, at its root. A few KB.
#   * `beamtalk-artifact-<run_id>-<attempt>` (since cbd28d8): the downloaded assets
#     plus the same manifest.json, byte for byte, at its root. ~500 MB a release.
# Both are uploaded by the same job with the same attempt suffix and retention. The
# manifest artifact is read; the bundle only for a run that has no manifest artifact
# for the attempt read (gate runs from before uat #109). This is uat's contract,
# read here: if uat renames both, every promotion is refused (fail closed).
GATE_MANIFEST_ARTIFACT_PREFIX = "beamtalk-manifest-"
GATE_ARTIFACT_PREFIX = "beamtalk-artifact-"
GATE_MANIFEST = "manifest.json"
# More artifacts than this is an error, never "none found". uat's handshake.ts reads up
# to 50 pages of the same listing before it sends uat-gate; reading fewer here would
# refuse a run uat reported on.
MAX_ARTIFACT_PAGES = 50
LINEAR_TEAM_KEY = "BT"


Json = Any  # a decoded JSON value; the payload, runs and manifests are checked by shape, not by schema
Gql = Callable[[str, Json], Json]


class SourceError(Exception):
    """A read of GitHub that failed. verify() records it as a refusal reason, so it is
    never a crash that leaves promote.yml's `refusal` unrecorded (BT-5758, BT-5759)."""


class GhApiError(SourceError):
    """A `gh api` call that failed: says what was being read, the HTTP status, and for
    401/403 which token is at fault."""

    def __init__(self, what: str, path: str, stderr: str | None, uat: bool = False, uat_token_set: bool = True) -> None:
        self.status = gh_http_status(stderr)
        super().__init__(describe_gh_failure(what, path, stderr, uat, uat_token_set))


def describe_gh_failure(what: str, path: str, stderr: str | None, uat: bool = False, uat_token_set: bool = True) -> str:
    """A refusal reason for a failed `gh api <path>` that read `what`."""
    status = gh_http_status(stderr)
    detail = (stderr or "").strip() or "no output"
    if status in (401, 403):
        if not uat:
            hint = "GH_TOKEN (github.token) is bad or lacks permission to read it"
        elif uat_token_set:
            hint = (f"UAT_ACTIONS_READ_TOKEN is bad, expired, or lacks permission (it needs Actions: Read on "
                    f"{UAT_REPO}); fix the repository secret, then re-run the failed jobs")
        else:
            hint = (f"UAT_ACTIONS_READ_TOKEN is not set, so github.token was used, and it lacks permission on "
                    f"{UAT_REPO}; set the repository secret (Actions: Read on {UAT_REPO}), then re-run the failed jobs")
    elif status == 404:
        hint = ("it does not exist, or the token cannot see it"
                + (" (UAT_ACTIONS_READ_TOKEN needs Actions: Read on " + UAT_REPO + ")" if uat else ""))
    elif status is not None and status >= 500:
        hint = "GitHub failed on its side (e.g. artifact egress throttling); re-run the failed jobs later"
    else:
        hint = "unexpected failure"
    code = f"HTTP {status}" if status is not None else "no HTTP status"
    return f"reading {what} (gh api {path}) failed with {code}: {hint} [{detail}]"


def gate_run_title(version: str) -> str:
    """uat's gate.yml run-name for a release candidate (beamtalk-uat gate.yml)."""
    return f"Gate · release · {version}"


def is_sidecar(name: str) -> bool:
    return name.endswith(".sha256")


def parse_time(stamp: str) -> datetime:
    return datetime.fromisoformat(stamp.replace("Z", "+00:00"))


# ─── Payload shape ──────────────────────────────────────────────────────────


def check_shape(payload: Any, image_repo: str, waiver: bool = False) -> list[str]:
    """Problems with the payload's shape. Nothing else is checked if there are any."""
    if not isinstance(payload, dict):
        return ["the payload is not a JSON object"]
    problems = []
    tag = payload.get("tag")
    m = TAG_RE.match(tag) if isinstance(tag, str) else None
    if not m:
        problems.append(f"tag must be a release tag such as v0.6.0, got {tag!r}")
    version = payload.get("version")
    if m and version != m.group(1):
        problems.append(f"version must be the tag without its v ({m.group(1)!r}), got {version!r}")
    sha = payload.get("sha")
    if not (isinstance(sha, str) and SHA_RE.match(sha)):
        problems.append(f"sha must be a full 40-character commit sha, got {sha!r}")
    assets = payload.get("assets")
    if not isinstance(assets, dict) or not assets:
        problems.append("assets must be a non-empty {name: sha256} object")
    else:
        for name, digest in assets.items():
            if not (isinstance(digest, str) and HEX64_RE.match(digest)):
                problems.append(f"assets[{name!r}] must be a lowercase hex sha256, got {digest!r}")
            if is_sidecar(name):
                problems.append(f"assets[{name!r}] is a .sha256 sidecar, not an artifact")
        vsix = [n for n in assets if VSIX_RE.match(n)]
        if len(vsix) != 1:
            problems.append(f"assets must name exactly one beamtalk-vscode-*.vsix (the one promote publishes), found {len(vsix)}")
    if "ide_image" not in payload:
        problems.append("ide_image is missing (it is a digest ref, or null when no rc image was pushed)")
    else:
        image = payload["ide_image"]
        image_re = re.compile("^" + re.escape(image_repo) + r"@sha256:[0-9a-f]{64}$")
        if image is not None and not (isinstance(image, str) and image_re.match(image)):
            problems.append(f"ide_image must be null or {image_repo}@sha256:<digest>, got {image!r}")
    if not waiver:
        result = payload.get("result")
        if result not in RESULTS:
            problems.append(f"result must be one of {', '.join(RESULTS)}, got {result!r}")
        run_id = payload.get("run_id")
        if isinstance(run_id, bool) or not isinstance(run_id, int) or run_id <= 0:
            problems.append(f"run_id must be a positive JSON number, got {run_id!r}")
    return problems


# ─── The checks ─────────────────────────────────────────────────────────────


def check_gate_run(run: Any, version: str, not_before: str) -> list[str]:
    """Problems with uat's Gate run as the GitHub API reports it (its latest attempt)."""
    if run is None:
        return [f"uat run not found in {UAT_REPO}"]
    problems = []
    run_id = run.get("id")
    where = f"uat run {run_id}"
    path = (run.get("path") or "").split("@", 1)[0]
    if path != GATE_WORKFLOW:
        problems.append(f"{where} is {path or 'an unknown workflow'}, not {GATE_WORKFLOW}")
    repo = (run.get("repository") or {}).get("full_name")
    head_repo = (run.get("head_repository") or {}).get("full_name")
    if repo != UAT_REPO or head_repo != UAT_REPO:
        problems.append(f"{where} belongs to {repo}/{head_repo}, not {UAT_REPO}")
    if run.get("head_branch") != "main":
        problems.append(f"{where} ran on {run.get('head_branch')!r}, not uat's main")
    if run.get("event") != "repository_dispatch":
        problems.append(f"{where} was started by {run.get('event')!r}, not a repository_dispatch from beamtalk")
    if run.get("status") != "completed":
        problems.append(f"{where} is {run.get('status')!r}, not completed (a re-run may be in progress)")
    elif run.get("conclusion") != "success":
        problems.append(f"{where} concluded {run.get('conclusion')!r}, not success")
    title = gate_run_title(version)
    if run.get("display_title") != title:
        problems.append(f"{where} is titled {run.get('display_title')!r}, not {title!r}: it gated another version")
    created = run.get("created_at")
    if not created or (not_before and parse_time(created) < parse_time(not_before)):
        problems.append(f"{where} started at {created}, before the pre-release was created ({not_before}): it cannot have tested these assets")
    return problems


def _attempts(artifacts: list[Json], prefix: str, run_id: Any, attempt: int) -> dict[int, Json]:
    """{n: artifact} for every `<prefix><run_id>-<n>` of `run_id` with n <= `attempt`."""
    want = re.compile("^" + re.escape(f"{prefix}{run_id}-") + r"([1-9][0-9]*)$")
    found = {}
    for a in artifacts:
        m = want.match(a.get("name") or "")
        if not m:
            continue
        run = (a.get("workflow_run") or {}).get("id")
        if run is not None and run != run_id:
            continue
        n = int(m.group(1))
        if n <= attempt:
            found[n] = a
    return found


def pick_gate_artifact(artifacts: list[Json], run_id: Any, attempt: int) -> tuple[Json | None, list[str]]:
    """The resolve artifact holding the manifest the run's latest attempt tested.
    Returns (artifact, problems).

    The attempt read is the newest n <= `attempt` for which resolve uploaded either
    `beamtalk-manifest-<run_id>-<n>` or `beamtalk-artifact-<run_id>-<n>` (a re-run of
    failed jobs keeps resolve's). For that n the manifest artifact is preferred; the
    bundle is read only when the manifest artifact does not exist at all, which is a
    gate run from before beamtalk-uat #109. An older attempt is never read in place
    of a newer one, whichever kind it is."""
    small = _attempts(artifacts, GATE_MANIFEST_ARTIFACT_PREFIX, run_id, attempt)
    bundle = _attempts(artifacts, GATE_ARTIFACT_PREFIX, run_id, attempt)
    where = f"uat run {run_id}"
    if not small and not bundle:
        return None, [f"{where} has no {GATE_MANIFEST_ARTIFACT_PREFIX}{run_id}-<attempt> or "
                      f"{GATE_ARTIFACT_PREFIX}{run_id}-<attempt> artifact (attempt <= {attempt}): "
                      "there is no record of what it tested"]
    n = max([*small, *bundle])
    best = small.get(n) or bundle[n]
    if best.get("expired"):
        return None, [f"{where}'s {best['name']} has expired: its record of what it tested is gone; "
                      "re-run uat's gate on this candidate"]
    return best, []


def check_gate_manifest(manifest: Any, payload: Json, artifact_name: str) -> list[str]:
    """Problems when the Gate run's own manifest differs from the payload in any way."""
    where = f"the uat run's {artifact_name}/{GATE_MANIFEST}"
    if not isinstance(manifest, dict):
        return [f"{where} is not a JSON object"]
    problems = []
    if manifest.get("schemaVersion") != 1:
        problems.append(f"{where} has schemaVersion {manifest.get('schemaVersion')!r}, not 1")
    if manifest.get("source") != "payload":
        problems.append(f"{where} was resolved from {manifest.get('source')!r}, not a beamtalk-artifact payload")
    if manifest.get("channel") != "release":
        problems.append(f"{where} is for channel {manifest.get('channel')!r}, not release")
    for key in ("tag", "version", "sha"):
        if manifest.get(key) != payload[key]:
            problems.append(f"{where} records {key} {manifest.get(key)!r}, not the payload's {payload[key]!r}: "
                            "the run tested another candidate")
    image = manifest.get("ide_image")
    if image != payload["ide_image"]:
        problems.append(f"{where} records ide_image {image!r}, not the payload's {payload['ide_image']!r}")
    if manifest.get("unverified") != []:
        problems.append(f"{where} lists unverified assets {manifest.get('unverified')!r}: "
                        "the run did not check every asset against a hash")
    assets = manifest.get("assets")
    if not isinstance(assets, dict) or not assets:
        problems.append(f"{where} has no assets map")
        return problems
    tested = {}
    for name, entry in assets.items():
        digest = entry.get("sha256") if isinstance(entry, dict) else None
        if not (isinstance(digest, str) and HEX64_RE.match(digest)):
            problems.append(f"{where}: assets[{name!r}] has no lowercase hex sha256")
        else:
            tested[name] = digest
    for name in sorted(set(payload["assets"]) - set(assets)):
        problems.append(f"asset {name} is in the payload but the uat run never tested it")
    for name in sorted(set(assets) - set(payload["assets"])):
        problems.append(f"asset {name} was tested by the uat run but is not in the payload")
    for name in sorted(set(tested) & set(payload["assets"])):
        if tested[name] != payload["assets"][name]:
            problems.append(f"asset {name}: the uat run tested {tested[name]}, but the payload claims "
                            f"{payload['assets'][name]}")
    return problems


def check_asset_names(release_assets: list[Json], expected: Any) -> list[str]:
    """Problems when the release's artifacts (not sidecars) differ from `expected`."""
    names = {a["name"] for a in release_assets if not is_sidecar(a["name"])}
    problems = []
    for name in sorted(set(expected) - names):
        problems.append(f"asset {name} is in the payload but not on the release")
    for name in sorted(names - set(expected)):
        problems.append(f"asset {name} is on the release but uat never tested it")
    return problems


def verify(payload: Any, src: Any, image_repo: str, waiver: bool = False, record: dict[str, str] | None = None) -> list[str]:
    """Every problem that refuses promotion; empty means promote. `record`, if given,
    receives `gate_attempt` (the run's latest attempt, the one that passed) and
    `gate_artifact` (the resolve artifact whose manifest was read). A read of GitHub
    that fails is one more problem, never an exception."""
    problems: list[str] = []
    try:
        _verify(payload, src, image_repo, waiver, record, problems)
    except SourceError as e:
        problems.append(str(e))
    return problems


def _verify(payload: Json, src: Any, image_repo: str, waiver: bool, record: dict[str, str] | None,
            problems: list[str]) -> list[str]:
    """verify()'s checks, appending to `problems`."""
    problems += check_shape(payload, image_repo, waiver)
    if problems:
        return problems
    tag, sha, version = payload["tag"], payload["sha"], payload["version"]

    if not waiver and payload["result"] != "success":
        problems.append(f"uat's gate result is {payload['result']!r}; only success is promoted")

    tag_problems, release = check_tag_and_release(tag, sha, src)
    problems += tag_problems
    if release is None:
        return problems

    if not waiver:
        # `published_at`, not `created_at`: GitHub dates `created_at` by the commit.
        run = src.gate_run(payload["run_id"])
        run_problems = check_gate_run(run, version, release.get("published_at") or release.get("created_at"))
        problems += run_problems
        # The run's own record of what it tested (BT-5713). Only for a run that is
        # otherwise acceptable: no point downloading another workflow's artifacts.
        if run_problems:
            return problems
        attempt = run.get("run_attempt")
        if isinstance(attempt, bool) or not isinstance(attempt, int) or attempt < 1:
            problems.append(f"uat run {payload['run_id']} reports no run_attempt ({attempt!r})")
            return problems
        artifact, art_problems = pick_gate_artifact(src.gate_artifacts(payload["run_id"]), payload["run_id"], attempt)
        problems += art_problems
        if artifact is None:
            return problems
        manifest, why = src.gate_manifest(artifact)
        if manifest is None:
            # A manifest artifact that exists but cannot be read refuses: no fallback.
            problems.append(f"uat run {payload['run_id']}'s {artifact['name']} has no readable {GATE_MANIFEST}: {why} "
                            "(promote.yml reads it with UAT_ACTIONS_READ_TOKEN if set, else github.token; "
                            "docs/development/releasing.md § Promotion)")
            return problems
        problems += check_gate_manifest(manifest, payload, artifact["name"])
        if record is not None:
            # The attempt whose success promotes, and the (possibly earlier) attempt's
            # resolve artifact it tested: a re-run of failed jobs keeps resolve's.
            record["gate_attempt"] = str(attempt)
            record["gate_artifact"] = artifact["name"]

    image = payload["ide_image"]
    if image is not None:
        digest = src.rc_image_digest(sha)
        want = image.split("@", 1)[1]
        if digest is None:
            problems.append(f"rc-{sha} does not resolve to an image")
        elif digest != want:
            problems.append(f"rc-{sha} resolves to {digest}, not the tested {want}")

    assets = src.release_assets(release["id"])
    name_problems = check_asset_names(assets, payload["assets"])
    problems += name_problems
    # Re-hashing downloads every asset: only worth it when nothing else refused.
    if problems:
        return problems
    for asset in assets:
        name = asset["name"]
        if is_sidecar(name):
            continue
        got = src.asset_sha256(asset)
        # The payload's hashes equal the run's manifest here (or this is a waiver).
        if got != payload["assets"][name]:
            problems.append(f"asset {name} hashes to {got}, not the tested {payload['assets'][name]}: it was replaced")
    return problems


def check_tag_and_release(tag: str, sha: str, src: Any) -> tuple[list[str], Json]:
    """The tag still resolves to `sha` and its release is still a published pre-release."""
    problems = []
    commit = src.tag_commit(tag)
    if commit is None:
        problems.append(f"tag {tag} no longer exists")
    elif commit != sha:
        problems.append(f"tag {tag} now resolves to {commit}, not the tested {sha}: it was moved")
    release = src.release(tag)
    if release is None:
        problems.append(f"there is no release for {tag}")
    elif release.get("draft") or not release.get("prerelease"):
        problems.append(f"release {tag} is not a published pre-release (prerelease={release.get('prerelease')}, draft={release.get('draft')}); "
                        "it has already been promoted or was edited by hand")
    return problems, release


def recheck(payload: Json, src: Any) -> list[str]:
    """Just before the release goes latest (after an approval that may take hours):
    the tag, the release state and the assets, by GitHub's own digests, are still
    what verify() accepted."""
    problems, release = check_tag_and_release(payload["tag"], payload["sha"], src)
    if release is None:
        return problems
    assets = src.release_assets(release["id"])
    problems += check_asset_names(assets, payload["assets"])
    for asset in assets:
        name = asset["name"]
        if is_sidecar(name) or name not in payload["assets"]:
            continue
        digest = (asset.get("digest") or "").removeprefix("sha256:")
        if not HEX64_RE.match(digest):
            digest = src.asset_sha256(asset)
        if digest != payload["assets"][name]:
            problems.append(f"asset {name} is now {digest}, not the verified {payload['assets'][name]}: it was replaced")
    return problems


def waiver_payload(tag: str, sha: str, src: Any, image_repo: str) -> Json:
    """The payload a manual waiver promotes: the release's assets as they are now."""
    m = TAG_RE.match(tag)
    if not m:
        raise SystemExit(f"error: tag must be a release tag such as v0.6.0, got {tag!r}")
    release = src.release(tag)
    if release is None:
        raise SystemExit(f"error: there is no release for {tag}")
    assets = {}
    for asset in src.release_assets(release["id"]):
        if is_sidecar(asset["name"]):
            continue
        digest = (asset.get("digest") or "").removeprefix("sha256:")
        assets[asset["name"]] = digest if HEX64_RE.match(digest) else src.asset_sha256(asset)
    digest = src.rc_image_digest(sha) if SHA_RE.match(sha) else None
    return {
        "tag": tag,
        "sha": sha,
        "version": m.group(1),
        "assets": assets,
        "ide_image": f"{image_repo}@{digest}" if digest else None,
    }


# ─── GitHub, for real ───────────────────────────────────────────────────────


class GitHub:
    """The live sources: `gh api` for GitHub, `docker buildx imagetools` for ghcr."""

    def __init__(self, repo: str, image_repo: str, uat_token: str | None = None) -> None:
        self.repo = repo
        self.image_repo = image_repo
        # uat's run, its artifacts and their zips are read with this token when given
        # (actions: read on beamtalk-uat); otherwise with gh's own (GH_TOKEN).
        self.uat_env = {**os.environ, "GH_TOKEN": uat_token} if uat_token else None

    def _error(self, what: str, path: str, stderr: str) -> GhApiError:
        return GhApiError(what, path, stderr, uat=path.startswith(f"repos/{UAT_REPO}/"),
                          uat_token_set=self.uat_env is not None)

    def _api(self, path: str, *extra: str, env: dict[str, str] | None = None, what: str | None = None,
             allow_404: bool = True) -> str | None:
        """`gh api path`'s stdout. A 404 is None when `allow_404` (a missing tag or
        release means something); any other failure raises GhApiError."""
        out = subprocess.run(["gh", "api", path, *extra], capture_output=True, text=True, env=env)
        if out.returncode != 0:
            if allow_404 and gh_http_status(out.stderr) == 404:
                return None
            raise self._error(what or path, path, out.stderr)
        return out.stdout

    def _json(self, path: str, *extra: str, env: dict[str, str] | None = None, what: str | None = None,
              allow_404: bool = True) -> Json:
        """`_api`'s answer as JSON (None for an allowed 404). A reply that is not JSON
        raises SourceError, like a failed call."""
        out = self._api(path, *extra, env=env, what=what, allow_404=allow_404)
        if not out:
            return None
        try:
            return json.loads(out)
        except ValueError as e:
            raise SourceError(f"reading {what or path} (gh api {path}) answered something that is not JSON ({e})") from e

    def _api_pages(self, path: str, key: str | None = None, max_pages: int | None = None,
                   env: dict[str, str] | None = None, what: str | None = None,
                   allow_404: bool = True) -> list[Json]:
        """Every item of a paginated listing, 100 a page (`--paginate` can stop after
        the first). `key` names the list in an object answer; None means a bare list.
        More than `max_pages` pages is an error, never a silently short list."""
        items, page = [], 1
        sep = "&" if "?" in path else "?"
        while max_pages is None or page <= max_pages:
            out = self._json(f"{path}{sep}per_page=100&page={page}", env=env, what=what, allow_404=allow_404)
            batch = (out or {}).get(key, []) if key else (out or [])
            if not isinstance(batch, list):
                raise SourceError(f"reading {what or path} (gh api {path}) answered no list of items")
            items += batch
            if len(batch) < 100:
                return items
            page += 1
        raise SourceError(f"{what or path} lists more than {max_pages * 100} items; refusing to guess")

    def tag_commit(self, tag: str) -> str | None:
        # git/ref answers 404 for a missing tag (commits/<ref> answers 422).
        ref = self._json(f"repos/{self.repo}/git/ref/tags/{tag}", what=f"tag {tag}")
        obj = ref.get("object") if isinstance(ref, dict) else None
        if not isinstance(obj, dict):
            return None
        if obj.get("type") == "tag":  # annotated: follow it to the commit
            annotated = self._json(f"repos/{self.repo}/git/tags/{obj.get('sha')}", what=f"tag {tag}'s tag object")
            obj = (annotated or {}).get("object") or {}
        return obj.get("sha") if obj.get("type") == "commit" else None

    def release(self, tag: str) -> Json:
        return self._json(f"repos/{self.repo}/releases/tags/{tag}", what=f"the release for {tag}")

    def release_assets(self, release_id: Any) -> list[Json]:
        return self._api_pages(f"repos/{self.repo}/releases/{release_id}/assets")

    def asset_sha256(self, asset: Json) -> str:
        with tempfile.TemporaryFile() as f:
            proc = subprocess.run(
                ["gh", "api", "-H", "Accept: application/octet-stream", f"repos/{self.repo}/releases/assets/{asset['id']}"],
                stdout=f, stderr=subprocess.PIPE)
            if proc.returncode != 0:
                path = f"repos/{self.repo}/releases/assets/{asset['id']}"
                raise self._error(f"release asset {asset['name']}", path, proc.stderr.decode(errors="replace"))
            f.seek(0)
            h = hashlib.sha256()
            for chunk in iter(lambda: f.read(1 << 20), b""):
                h.update(chunk)
        return h.hexdigest()

    def rc_image_digest(self, sha: str) -> str | None:
        ref = f"{self.image_repo}:rc-{sha}"
        out = subprocess.run(["docker", "buildx", "imagetools", "inspect", ref, "--format", "{{.Manifest.Digest}}"],
                             capture_output=True, text=True)
        if out.returncode != 0:
            print(f"::warning::{ref} did not resolve: {out.stderr.strip()}", file=sys.stderr)
            return None
        return out.stdout.strip() or None

    def gate_run(self, run_id: Any) -> Json:
        # A 404 is a refusal with its reason: a bad token reads a private repo as 404.
        return self._json(f"repos/{UAT_REPO}/actions/runs/{run_id}", env=self.uat_env,
                          what=f"uat run {run_id}", allow_404=False)

    def gate_artifacts(self, run_id: Any) -> list[Json]:
        """Every artifact of uat's run, all pages (one page silently missed one in BT-5385)."""
        return self._api_pages(f"repos/{UAT_REPO}/actions/runs/{run_id}/artifacts", key="artifacts",
                               max_pages=MAX_ARTIFACT_PAGES, env=self.uat_env,
                               what=f"uat run {run_id}'s artifact list", allow_404=False)

    def gate_manifest(self, artifact: Json) -> tuple[Json | None, str | None]:
        """(manifest, None) from the artifact's manifest.json, or (None, why). A bundle
        artifact's zip holds every tested asset too, so it goes to a temporary file."""
        path = f"repos/{UAT_REPO}/actions/artifacts/{artifact['id']}/zip"
        with tempfile.TemporaryFile() as f:
            proc = subprocess.run(["gh", "api", path], stdout=f, stderr=subprocess.PIPE, env=self.uat_env)
            if proc.returncode != 0:
                return None, str(self._error(artifact["name"], path, proc.stderr.decode(errors="replace")))
            f.seek(0)
            return read_manifest_zip(f)


def read_manifest_zip(fileobj: IO[bytes]) -> tuple[Json | None, str | None]:
    """(manifest, None) from manifest.json at the root of an artifact zip, or (None, why)."""
    try:
        with zipfile.ZipFile(fileobj) as z:
            try:
                data = z.read(GATE_MANIFEST)
            except KeyError:
                return None, f"the artifact has no {GATE_MANIFEST}"
    except zipfile.BadZipFile as e:
        return None, f"the artifact is not a zip ({e})"
    try:
        return json.loads(data), None
    except (UnicodeDecodeError, json.JSONDecodeError) as e:
        return None, f"{GATE_MANIFEST} is not JSON ({e})"


# ─── Linear ─────────────────────────────────────────────────────────────────


def bug_marker(tag: str) -> str:
    """Visible, and terminated: `promote-refusal:v0.6.0;` is not inside `...:v0.6.0-rc.1;`."""
    return f"promote-refusal:{tag};"


def bug_report(tag: str, run_url: str, refusal: list[str]) -> tuple[str, str]:
    """Title and description of the Bug a refusal files."""
    first = refusal[0] if refusal else "no reason recorded"
    title = f"promote.yml refused {tag}: {first}"
    if len(title) > 200:
        title = title[:197] + "..."
    lines = [
        f"promote.yml refused to promote **{tag}** ([run]({run_url})).",
        "",
        "Every reason it gave:",
        "",
        *[f"- {r}" for r in refusal],
        "",
        "A non-`success` uat result is uat's verdict and is triaged there. Any other reason means the "
        "candidate changed after uat tested it (assets replaced, tag moved, image retagged) or the dispatch "
        "does not match a real Gate run. Investigate before re-running uat or waiving (docs/development/releasing.md).",
        "",
        f"Dedup key: `{bug_marker(tag)}`",
    ]
    return title, "\n".join(lines)


def file_bug(tag: str, run_url: str, refusal: list[str], gql: Gql) -> str:
    """Add a comment to the open Bug for this tag, or file one. Returns its identifier."""
    title, body = bug_report(tag, run_url, refusal)
    found = gql(
        "query($k:String!,$m:String!){issues(first:1,filter:{team:{key:{eq:$k}},description:{contains:$m},"
        "state:{type:{nin:[\"completed\",\"canceled\"]}}}){nodes{id identifier}}}",
        {"k": LINEAR_TEAM_KEY, "m": bug_marker(tag)})["issues"]["nodes"]
    if found:
        gql("mutation($i:String!,$b:String!){commentCreate(input:{issueId:$i,body:$b}){success}}",
            {"i": found[0]["id"], "b": body})
        found_ident: str = found[0]["identifier"]
        return found_ident
    team = gql("query($k:String!){teams(filter:{key:{eq:$k}}){nodes{id}}}", {"k": LINEAR_TEAM_KEY})["teams"]["nodes"][0]["id"]
    labels = gql("query($t:ID!){issueLabels(filter:{name:{eq:\"Bug\"},or:[{team:{id:{eq:$t}}},{team:{null:true}}]}){nodes{id}}}",
                 {"t": team})["issueLabels"]["nodes"]
    created: Json = gql("mutation($i:IssueCreateInput!){issueCreate(input:$i){success issue{identifier}}}",
                  {"i": {"teamId": team, "title": title, "description": body, "priority": 2,
                         "labelIds": [labels[0]["id"]] if labels else []}})
    ident: str = created["issueCreate"]["issue"]["identifier"]
    return ident


def file_bug_on_github(tag: str, run_url: str, refusal: list[str], repo: issues.Repo) -> str:
    """The same on GitHub. Only an issue that our own workflows wrote is taken for the open Bug."""
    title, body = bug_report(tag, run_url, refusal)
    for found in issues.open_by_workflows(repo):
        if bug_marker(tag) in (found.get("body") or ""):
            repo.call(f"/issues/{found['number']}/comments", "POST", {"body": issues.harmless(body)})
            return f"#{found['number']}"
    created = repo.call("/issues", "POST", {"title": issues.harmless(title), "body": issues.harmless(body), "type": "Bug",
                                            "labels": ["needs-spec", "P2"]})
    return f"#{created['number']}"


def linear_gql(api_key: str) -> Gql:
    def gql(query: str, variables: Json) -> Json:
        req = urllib.request.Request(
            "https://api.linear.app/graphql",
            data=json.dumps({"query": query, "variables": variables}).encode(),
            headers={"Content-Type": "application/json", "Authorization": api_key})
        with urllib.request.urlopen(req, timeout=30) as resp:
            body = json.load(resp)
        if body.get("errors"):
            raise SystemExit(f"error: Linear: {body['errors']}")
        return body["data"]
    return gql


# ─── CLI ────────────────────────────────────────────────────────────────────


def write_outputs(path: str, outputs: dict[str, str]) -> None:
    """Append to $GITHUB_OUTPUT, each value under its own heredoc delimiter."""
    with open(path, "a", encoding="utf-8") as f:
        for key, value in outputs.items():
            delim = f"EOF_{hashlib.sha256(os.urandom(16)).hexdigest()[:16]}"
            f.write(f"{key}<<{delim}\n{value}\n{delim}\n")


def accepted_outputs(payload: Json) -> dict[str, str]:
    vsix = next(n for n in payload["assets"] if VSIX_RE.match(n))
    return {
        "tag": payload["tag"],
        "version": payload["version"],
        "sha": payload["sha"],
        "ide_image": payload["ide_image"] or "",
        "vsix_sha256": payload["assets"][vsix],
        "payload": json.dumps(payload, separators=(",", ":"), sort_keys=True),
    }


def add_arguments(parser: argparse.ArgumentParser) -> None:
    sub = parser.add_subparsers(dest="cmd", required=True)
    for name in ("verify", "waiver-payload", "recheck"):
        p = sub.add_parser(name)
        p.add_argument("--repo", default=os.environ.get("GITHUB_REPOSITORY"))
        p.add_argument("--image-repo", required=True, help="ghcr.io/<owner>/beamtalk-ide")
    sub.choices["verify"].add_argument("--payload", required=True)
    sub.choices["verify"].add_argument("--waiver", action="store_true")
    sub.choices["verify"].add_argument("--github-output", default=os.environ.get("GITHUB_OUTPUT"))
    sub.choices["recheck"].add_argument("--payload", required=True)
    sub.choices["waiver-payload"].add_argument("--tag", required=True)
    sub.choices["waiver-payload"].add_argument("--sha", required=True)
    bug = sub.add_parser("file-bug")
    bug.add_argument("--tag", required=True)
    bug.add_argument("--run-url", required=True)
    bug.add_argument("--refusal-file", required=True)
    bug.add_argument("--repo", default=os.environ.get("GITHUB_REPOSITORY") or issues.DEFAULT_REPO)
    parser.set_defaults(promote_parser=parser)


def main(argv: Sequence[str] | None = None) -> int:
    """Parse and run on their own (the tests drive this; bt-ci goes through cli.py)."""
    ap = argparse.ArgumentParser(prog="bt-ci promote-verify", description=__doc__.split("\n\n")[0])
    add_arguments(ap)
    return run(ap.parse_args(argv))


def run(args: argparse.Namespace) -> int:
    if args.cmd == "file-bug":
        with open(args.refusal_file, encoding="utf-8") as f:
            refusal = json.load(f)
        if issues.tracker() == "github":
            ident = file_bug_on_github(args.tag, args.run_url, refusal, issues.Repo(args.repo))
        else:
            key = os.environ.get("LINEAR_API_KEY")
            if not key:
                print("::error::LINEAR_API_KEY is not set: the refusal was not filed as a Linear Bug")
                return core.EXIT_FAIL
            ident = file_bug(args.tag, args.run_url, refusal, linear_gql(key))
        print(f"Filed the refusal as {ident}.")
        return core.EXIT_OK

    if not args.repo:
        args.promote_parser.error("--repo or GITHUB_REPOSITORY is required")
    src = GitHub(args.repo, args.image_repo, os.environ.get("UAT_ACTIONS_READ_TOKEN") or None)

    if args.cmd == "waiver-payload":
        try:
            payload = waiver_payload(args.tag, args.sha, src, args.image_repo)
        except SourceError as e:
            # stderr: promote.yml redirects stdout to payload.json.
            print(f"::error::{e}", file=sys.stderr)
            return core.EXIT_FAIL
        print(json.dumps(payload, separators=(",", ":"), sort_keys=True))
        return core.EXIT_OK

    with open(args.payload, encoding="utf-8") as f:
        payload = json.load(f)

    if args.cmd == "recheck":
        try:
            problems = recheck(payload, src)
        except SourceError as e:
            problems = [str(e)]
        for p in problems:
            print(f"::error::{p}")
        if not problems:
            print(f"{payload['tag']}: every asset still matches the verified payload.")
        return core.EXIT_FAIL if problems else core.EXIT_OK

    record: dict[str, str] = {}
    problems = verify(payload, src, args.image_repo, waiver=args.waiver, record=record)
    outputs = {"refused": "true" if problems else "false", "refusal": json.dumps(problems)}
    if problems:
        for p in problems:
            print(f"::error::{p}")
    else:
        outputs.update(accepted_outputs(payload))
        outputs.update(record)
        print(f"{payload['tag']} ({payload['sha']}): every check passed.")
    if args.github_output:
        write_outputs(args.github_output, outputs)
    return core.EXIT_OK

