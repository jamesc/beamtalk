#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Tests scripts/ci/publish-mode.sh (BT-5714), scripts/ci/publish-guard.sh and
# scripts/ci/verify-release-assets.sh (BT-5313), the latter against a stub
# `gh`, and that the workflows read RELEASE_PUBLISH_MODE only through
# publish-mode.sh.
# shellcheck disable=SC2015  # pass/fail always return 0, so A && B || C is if/else here
set -euo pipefail
# macOS before 15 has `shasum` only; its output and its `-c` are the same.
command -v sha256sum >/dev/null 2>&1 || sha256sum() { shasum -a 256 "$@"; }

here="$(cd "$(dirname "$0")" && pwd)"
tmp="$(mktemp -d)"
trap 'rm -rf "${tmp}"' EXIT
failures=0
pass() { echo "ok: $1"; }
fail() { echo "FAIL: $1" >&2; failures=$((failures + 1)); }

# guard <mode|-> <caller>: exit status of the guard (mode '-' = unset)
guard() {
    local mode="$1" caller="$2" kind="${3:-}"
    if [ "${mode}" = - ]; then
        env -u RELEASE_PUBLISH_MODE -u GITHUB_OUTPUT GITHUB_REPOSITORY=o/r GITHUB_WORKFLOW_REF="${caller}" \
            "${here}/publish-guard.sh" test ${kind:+"${kind}"} >/dev/null 2>&1
    else
        RELEASE_PUBLISH_MODE="${mode}" env -u GITHUB_OUTPUT GITHUB_REPOSITORY=o/r GITHUB_WORKFLOW_REF="${caller}" \
            "${here}/publish-guard.sh" test ${kind:+"${kind}"} >/dev/null 2>&1
    fi
}
PROMOTE="o/r/.github/workflows/promote.yml@refs/heads/main"
RELEASE="o/r/.github/workflows/release.yml@refs/tags/v0.6.0"

# ─── publish-mode.sh: exact, fail closed (BT-5714) ──────────────────────
# mode <value|->: stdout of publish-mode.sh, or "ERR" when it exits non-zero
mode() {
    if [ "$1" = - ]; then
        env -u RELEASE_PUBLISH_MODE -u GITHUB_OUTPUT "${here}/publish-mode.sh" 2>/dev/null || echo ERR
    else
        RELEASE_PUBLISH_MODE="$1" env -u GITHUB_OUTPUT "${here}/publish-mode.sh" 2>/dev/null || echo ERR
    fi
}
[ "$(mode promote)" = promote ] && pass "mode: promote" || fail "mode: promote not accepted"
# `legacy` (ungated publish from release.yml's interim jobs) was removed in
# BT-5394: publishing goes only through promote.yml.
for bad in - "" legacy Promote PROMOTE Legacy "promote " " legacy" legcy promoted "promote
legacy"; do
    [ "$(mode "${bad}")" = ERR ] && pass "mode: '${bad}' is refused" || fail "mode: '${bad}' was accepted as $(mode "${bad}")"
done
err="$(env -u RELEASE_PUBLISH_MODE "${here}/publish-mode.sh" 2>&1 >/dev/null || true)"
grep -q "'promote'" <<<"${err}" \
    && pass "mode: the unset error names the accepted value" || fail "mode: unset error does not name the accepted value: ${err}"
err="$(RELEASE_PUBLISH_MODE=Promote "${here}/publish-mode.sh" 2>&1 >/dev/null || true)"
grep -q "Promote" <<<"${err}" && grep -q "'promote'" <<<"${err}" \
    && pass "mode: an unknown value's error shows it and the accepted value" || fail "mode: unknown-value error unclear: ${err}"
err="$(RELEASE_PUBLISH_MODE=legacy "${here}/publish-mode.sh" 2>&1 >/dev/null || true)"
grep -q "removed" <<<"${err}" && grep -q "'promote'" <<<"${err}" \
    && pass "mode: legacy's error says it was removed and names 'promote'" || fail "mode: legacy error unclear: ${err}"
: > "${tmp}/out"
RELEASE_PUBLISH_MODE=promote GITHUB_OUTPUT="${tmp}/out" "${here}/publish-mode.sh" >/dev/null
[ "$(cat "${tmp}/out")" = "mode=promote" ] && pass "mode: written to GITHUB_OUTPUT" || fail "mode: GITHUB_OUTPUT holds '$(cat "${tmp}/out")'"
: > "${tmp}/out"
RELEASE_PUBLISH_MODE=bogus GITHUB_OUTPUT="${tmp}/out" "${here}/publish-mode.sh" >/dev/null 2>&1 || true
[ ! -s "${tmp}/out" ] && pass "mode: nothing written to GITHUB_OUTPUT on refusal" || fail "mode: refusal wrote '$(cat "${tmp}/out")'"

# ─── publish-guard.sh ────────────────────────────────────────────────────
guard - "${RELEASE}" && fail "unset mode: release.yml was allowed (fails open)" || pass "unset mode is refused"
guard "" "${RELEASE}" && fail "empty mode: release.yml was allowed" || pass "empty mode is refused"
guard Promote "${PROMOTE}" && fail "'Promote': promote.yml was allowed" || pass "'Promote' is refused (exact match)"
guard Promote "${RELEASE}" && fail "'Promote': release.yml was allowed" || pass "'Promote' is refused for release.yml"
guard Legacy "${RELEASE}" && fail "'Legacy': release.yml was allowed" || pass "'Legacy' is refused (exact match)"
guard legacy "${RELEASE}" && fail "legacy: release.yml was allowed (legacy was removed, BT-5394)" || pass "legacy is refused for release.yml"
guard legacy "${PROMOTE}" && fail "legacy: promote.yml was allowed" || pass "legacy is refused for promote.yml"
guard promote "${PROMOTE}" && pass "promote: promote.yml on main may publish" || fail "promote refused promote.yml on main"
guard promote "${RELEASE}" && fail "promote: release.yml was allowed" || pass "promote: release.yml is refused"
guard promote "o/r/.github/workflows/promote.yml@refs/heads/feature" \
    && fail "promote: promote.yml on a branch was allowed" || pass "promote: promote.yml off main is refused"
guard promote "x/r/.github/workflows/promote.yml@refs/heads/main" \
    && fail "promote: another repo's promote.yml was allowed" || pass "promote: another repo is refused"
# Rolling channel (nightly, BT-5325): nightly.yml on main is allowed, only there.
NIGHTLY="o/r/.github/workflows/nightly.yml@refs/heads/main"
guard legacy "${NIGHTLY}" rolling && fail "legacy: nightly.yml was allowed (rolling)" || pass "legacy is refused for nightly.yml (rolling)"
guard promote "${NIGHTLY}" rolling && pass "promote: nightly.yml on main may publish the rolling release" || fail "promote refused nightly.yml (rolling)"
guard promote "${PROMOTE}" rolling && pass "promote: promote.yml may still publish the rolling release" || fail "promote refused promote.yml (rolling)"
guard promote "${NIGHTLY}" && fail "promote: nightly.yml was allowed to publish a non-rolling channel" || pass "promote: nightly.yml is refused for a non-rolling channel"
guard promote "o/r/.github/workflows/nightly.yml@refs/heads/feature" rolling \
    && fail "promote: nightly.yml off main was allowed" || pass "promote: nightly.yml off main is refused (rolling)"
guard promote "${RELEASE}" rolling && fail "promote: release.yml was allowed (rolling)" || pass "promote: release.yml is refused (rolling)"
guard promote "${PROMOTE}" bogus && fail "an unknown kind was allowed" || pass "an unknown kind is refused"
guard bogus "${PROMOTE}" && fail "an unknown mode was allowed" || pass "an unknown mode is refused"
guard - "${NIGHTLY}" rolling && fail "unset mode: nightly.yml was allowed (rolling)" || pass "unset mode is refused (rolling)"

# ─── Workflows read the variable only through publish-mode.sh ───────────
# A workflow expression comparing the variable is a second parser: `!=
# 'promote'` fails open when it is unset, and `==` ignores case. The only
# allowed use is handing it to one step as RELEASE_PUBLISH_MODE (a step-level
# env, so no `env.RELEASE_PUBLISH_MODE` expression can see it), and every
# checkout step that sparse-checks-out publish-guard.sh must also check out
# publish-mode.sh, which the guard runs.
wf="${here}/../../.github/workflows"
# Not a heredoc inside `$(...)`: bash 3.2 (macOS) loses track of the quotes in it.
cat > "${tmp}/check1.py" <<'PY'
import pathlib, re, sys
import yaml

ALLOWED = "${{ vars.RELEASE_PUBLISH_MODE }}"
problems = []
for path in sorted(pathlib.Path(sys.argv[1]).glob("*.y*ml")):
    text = path.read_text()
    for n, line in enumerate(text.splitlines(), 1):
        code = line.split("#", 1)[0] if line.lstrip().startswith("#") else line
        if "RELEASE_PUBLISH_MODE" in code and "${{" in code:
            if code.strip() != "RELEASE_PUBLISH_MODE: " + ALLOWED:
                problems.append(f"{path.name}:{n}: expression reads the variable: {line.strip()}")
    doc = yaml.safe_load(text) or {}
    if "RELEASE_PUBLISH_MODE" in (doc.get("env") or {}):
        problems.append(f"{path.name}: workflow-level env carries RELEASE_PUBLISH_MODE")
    for job_id, job in (doc.get("jobs") or {}).items():
        if "RELEASE_PUBLISH_MODE" in (job.get("env") or {}):
            problems.append(f"{path.name}: job {job_id}: job-level env carries RELEASE_PUBLISH_MODE")
        for i, step in enumerate(job.get("steps") or []):
            sparse = (step.get("with") or {}).get("sparse-checkout")
            if not isinstance(sparse, str):
                continue
            paths = {p.strip() for p in sparse.split()}
            if "scripts/ci/publish-guard.sh" in paths and "scripts/ci/publish-mode.sh" not in paths:
                problems.append(f"{path.name}: job {job_id} step {i}: sparse-checks-out publish-guard.sh without publish-mode.sh")
print("\n".join(problems))
sys.exit(1 if problems else 0)
PY
if out="$(python3 "${tmp}/check1.py" "${wf}" 2>&1)"; then
    pass "workflows read RELEASE_PUBLISH_MODE only as a step env, and check out publish-mode.sh with the guard"
else
    fail "workflow use of RELEASE_PUBLISH_MODE:
${out}"
fi

# ─── No ungated publish path in release.yml (BT-5394) ───────────────────
# A tag push only builds and attaches; promote.yml is the one publisher. So
# release.yml has no interim-* (or publish-mode) job, calls no channel
# workflow with `publish: true` and never marks a release latest. And
# `packages: write` is granted only where an image is pushed or deleted: the
# rc-<sha> push and the dry-run discard in release.yml, nightly.yml's
# nightly-<sha> push (refused elsewhere by the guard's `rolling`), promote.yml's
# Environment-gated retag, the two liveview-docker.yml jobs they call, and
# dev-image.yml, whose image holds tools only and is no part of a release.
cat > "${tmp}/check2.py" <<'PY'
import pathlib, re, sys
import yaml

wf = pathlib.Path(sys.argv[1])
PACKAGES_WRITE = {
    ("release.yml", "ide-image"),        # push rc-<sha> / dryrun-<sha>
    ("nightly.yml", "ide-image"),        # push nightly-<sha>, delete old ones
    ("release.yml", "discard"),          # delete the dry-run image
    ("promote.yml", "publish-ide-image"),  # retag <version>/latest, in release-promotion
    ("liveview-docker.yml", "docker"),   # the rc push those callers reach
    ("liveview-docker.yml", "publish"),  # the retag promote.yml reaches
    ("dev-image.yml", "publish"),        # push the image of the tools, only from main (BT-7273)
}
problems = []
seen = set()
for path in sorted(wf.glob("*.y*ml")):
    doc = yaml.safe_load(path.read_text()) or {}
    def grants_packages(perms):
        return perms == "write-all" or (isinstance(perms, dict) and perms.get("packages") == "write")
    if grants_packages(doc.get("permissions")):
        problems.append(f"{path.name}: workflow-level packages: write (or write-all)")
    for job_id, job in (doc.get("jobs") or {}).items():
        if grants_packages(job.get("permissions")):
            seen.add((path.name, job_id))
            if (path.name, job_id) not in PACKAGES_WRITE:
                problems.append(f"{path.name}: job {job_id} grants packages: write")
for missing in sorted(PACKAGES_WRITE - seen):
    problems.append(f"{missing[0]}: job {missing[1]} no longer grants packages: write (update this allowlist)")

rel = yaml.safe_load((wf / "release.yml").read_text())
for job_id, job in rel["jobs"].items():
    if job_id.startswith("interim-") or job_id == "publish-mode":
        problems.append(f"release.yml: job {job_id} still exists (ungated publish path, BT-5394)")
    if (job.get("with") or {}).get("publish"):
        problems.append(f"release.yml: job {job_id} calls {job.get('uses')} with publish: true")
    if job.get("permissions") == "write-all":
        problems.append(f"release.yml: job {job_id} grants write-all")
    for step in job.get("steps") or []:
        # Leaving pre-release (`--prerelease=false`, `prerelease: false`) or
        # `make_latest` makes a release latest as surely as `--latest`.
        body = str(step.get("run", "")) + " " + str(step.get("with", ""))
        if (re.search(r"--latest(?!=false)", body) or re.search(r"--prerelease=false", body)
                or "make_latest" in body or re.search(r"'prerelease':\s*False", body)):
            problems.append(f"release.yml: job {job_id} marks a release latest or non-prerelease")
text = (wf / "release.yml").read_text()
if "RELEASE_PUBLISH_MODE" in "\n".join(l for l in text.splitlines() if not l.lstrip().startswith("#")):
    problems.append("release.yml: still reads RELEASE_PUBLISH_MODE")
print("\n".join(problems))
sys.exit(1 if problems else 0)
PY
if out="$(python3 "${tmp}/check2.py" "${wf}" 2>&1)"; then
    pass "release.yml has no ungated publish path; packages: write only on the rc and nightly push, dry-run discard and promote retag"
else
    fail "release.yml publish path / packages: write:
${out}"
fi

# ─── verify-release-assets.sh ────────────────────────────────────────────
# The stub copies the files of ${tmp}/release/<case>/ that match --pattern.
mkdir -p "${tmp}/bin"
cat > "${tmp}/bin/gh" <<'STUB'
#!/usr/bin/env bash
# release download <tag> --pattern <glob> --dir <dir>
[ "$1 $2" = "release download" ] || exit 2
[ -z "${STUB_AUTH_FAIL:-}" ] || { echo "HTTP 401: Bad credentials" >&2; exit 1; }
shopt -s nullglob
n=0
for f in "${STUB_RELEASE}"/$5; do cp "$f" "$7/"; n=$((n + 1)); done
# Like gh: no matching asset is an error.
[ "$n" -gt 0 ] || { echo "no assets match the file pattern" >&2; exit 1; }
STUB
chmod +x "${tmp}/bin/gh"

mk() { # mk <case> <name> <content> [bad]: writes an asset and its sidecar
    mkdir -p "${tmp}/release/$1"
    printf '%s' "$3" > "${tmp}/release/$1/$2"
    if [ "${4:-}" = bad ]; then
        echo "$(printf 0%.0s {1..64})  $2" > "${tmp}/release/$1/$2.sha256"
    else
        (cd "${tmp}/release/$1" && sha256sum "$2" > "$2.sha256")
    fi
}
verify() { # verify <case> <min>
    STUB_RELEASE="${tmp}/release/$1" PATH="${tmp}/bin:${PATH}" \
        "${here}/verify-release-assets.sh" v0.6.0 beamtalk-ide-0.6.0- "$2" >/dev/null 2>&1
}

mk good beamtalk-ide-0.6.0-linux-x86_64.tar.gz a
mk good beamtalk-ide-0.6.0-macos-arm64.tar.gz b
mk good beamtalk-0.6.0-linux-x86_64.tar.gz other   # another channel: not matched
verify good 2 && pass "matching assets verify" || fail "matching assets refused"
verify good 3 && fail "too few assets accepted" || pass "too few assets are refused"

mk badhash beamtalk-ide-0.6.0-linux-x86_64.tar.gz a bad
verify badhash 1 && fail "a hash mismatch was accepted" || pass "a hash mismatch is refused"

mk nosidecar beamtalk-ide-0.6.0-linux-x86_64.tar.gz a
rm "${tmp}/release/nosidecar/beamtalk-ide-0.6.0-linux-x86_64.tar.gz.sha256"
verify nosidecar 1 && fail "a missing sidecar was accepted" || pass "a missing sidecar is refused"

mk orphan beamtalk-ide-0.6.0-linux-x86_64.tar.gz a
mk orphan beamtalk-ide-0.6.0-macos-arm64.tar.gz b
rm "${tmp}/release/orphan/beamtalk-ide-0.6.0-macos-arm64.tar.gz"
verify orphan 1 && fail "an orphan sidecar was accepted" || pass "an orphan sidecar is refused"

STUB_AUTH_FAIL=1 verify good 1 && fail "a gh auth failure was accepted" || pass "a gh auth failure is refused"
out="$(STUB_AUTH_FAIL=1 STUB_RELEASE="${tmp}/release/good" PATH="${tmp}/bin:${PATH}" \
    "${here}/verify-release-assets.sh" v0.6.0 beamtalk-ide-0.6.0- 1 2>&1 || true)"
grep -q "Bad credentials" <<<"${out}" && pass "a gh failure is reported" || fail "a gh failure was not reported: ${out}"

mkdir -p "${tmp}/release/empty"
verify empty 1 && fail "no assets accepted" || pass "no assets are refused"

[ "${failures}" -eq 0 ] || { echo "${failures} failure(s)" >&2; exit 1; }
echo "all publish-mode / publish-guard / verify-release-assets tests passed"
