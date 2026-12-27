#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Tests scripts/ci/vscode-marketplace.sh (BT-5740): the parser, each mode's
# decision, and that the workflows read VSCODE_MARKETPLACE only through it and
# honour `off` on the promote path (the only publish path, BT-5394).
# shellcheck disable=SC2015  # pass/fail always return 0, so A && B || C is if/else here
set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
tmp="$(mktemp -d)"
trap 'rm -rf "${tmp}"' EXIT
# Never write to a real step output when run inside Actions.
unset GITHUB_OUTPUT
failures=0
pass() { echo "ok: $1"; }
fail() { echo "FAIL: $1" >&2; failures=$((failures + 1)); }

# run <value|->: stdout of the script, or "ERR" when it exits non-zero
run() {
    if [ "$1" = - ]; then
        env -u VSCODE_MARKETPLACE -u GITHUB_OUTPUT "${here}/vscode-marketplace.sh" 2>/dev/null || echo ERR
    else
        VSCODE_MARKETPLACE="$1" env -u GITHUB_OUTPUT "${here}/vscode-marketplace.sh" 2>/dev/null || echo ERR
    fi
}
# decision <value|->: the `publish=` line written to GITHUB_OUTPUT
decision() {
    : > "${tmp}/out"
    if [ "$1" = - ]; then
        env -u VSCODE_MARKETPLACE GITHUB_OUTPUT="${tmp}/out" "${here}/vscode-marketplace.sh" >/dev/null 2>&1 || true
    else
        VSCODE_MARKETPLACE="$1" GITHUB_OUTPUT="${tmp}/out" "${here}/vscode-marketplace.sh" >/dev/null 2>&1 || true
    fi
    grep '^publish=' "${tmp}/out" || echo none
}

# ─── The parser: exact, fail closed on a typo ───────────────────────────
[ "$(run on)" = on ] && pass "on is accepted" || fail "on not accepted"
[ "$(run off)" = off ] && pass "off is accepted" || fail "off not accepted"
[ "$(run -)" = off ] && pass "unset means off" || fail "unset gave $(run -)"
[ "$(run "")" = off ] && pass "empty means off" || fail "empty gave $(run "")"
for bad in On ON OFF Off true false yes 1 "on " " off" of onn promote; do
    [ "$(run "${bad}")" = ERR ] && pass "'${bad}' is refused" || fail "'${bad}' was accepted as $(run "${bad}")"
done
err="$(VSCODE_MARKETPLACE=On "${here}/vscode-marketplace.sh" 2>&1 >/dev/null || true)"
grep -q "On" <<<"${err}" && grep -q "'on'" <<<"${err}" && grep -q "'off'" <<<"${err}" && grep -q '^::error::' <<<"${err}" \
    && pass "a misspelt value's error shows it and names 'on' and 'off'" || fail "misspelt-value error unclear: ${err}"

# ─── Each mode's decision ────────────────────────────────────────────────
[ "$(decision on)" = publish=true ] && pass "on: publish" || fail "on: $(decision on)"
[ "$(decision off)" = publish=false ] && pass "off: no publish" || fail "off: $(decision off)"
[ "$(decision -)" = publish=false ] && pass "unset: no publish" || fail "unset: $(decision -)"
[ "$(decision Typo)" = none ] && pass "a typo writes no decision" || fail "typo wrote $(decision Typo)"
notice="$(VSCODE_MARKETPLACE=off "${here}/vscode-marketplace.sh" 2>&1 >/dev/null)"
[ "${notice}" = "::notice::Marketplace publish is off (VSCODE_MARKETPLACE=off); the .vsix is attached to the release" ] \
    && pass "off: the notice says so" || fail "off notice: ${notice}"
notice="$(env -u VSCODE_MARKETPLACE "${here}/vscode-marketplace.sh" 2>&1 >/dev/null)"
grep -q '^::notice::Marketplace publish is off (.*not set' <<<"${notice}" \
    && pass "unset: the notice says it is unset" || fail "unset notice: ${notice}"
! VSCODE_MARKETPLACE=on "${here}/vscode-marketplace.sh" 2>&1 >/dev/null | grep -q . \
    && pass "on: no notice or error" || fail "on printed something"

# ─── The workflows ───────────────────────────────────────────────────────
wf="${here}/../../.github/workflows"
# In a file of its own: bash 3.2 (macOS) can't read a here-document with quotes like these
# inside $(...). It stops with a syntax error there, and exits 0 after the EXIT trap.
cat > "${tmp}/check.py" <<'PY'
import pathlib, re, sys
import yaml

ALLOWED = "VSCODE_MARKETPLACE: ${{ vars.VSCODE_MARKETPLACE }}"
problems = []
for path in sorted(pathlib.Path(sys.argv[1]).glob("*.y*ml")):
    text = path.read_text()
    for n, line in enumerate(text.splitlines(), 1):
        if line.lstrip().startswith("#"):
            continue
        if "vscode_marketplace" in line.lower() and "${{" in line and line.strip() != ALLOWED:
            problems.append(f"{path.name}:{n}: expression reads the variable: {line.strip()}")
    # An expression may name the variable in any case or as vars['...'].
    for m in re.finditer(r"\$\{\{.*?\}\}", text, re.S):
        if "vscode_marketplace" in m.group(0).lower() and m.group(0) != "${{ vars.VSCODE_MARKETPLACE }}":
            problems.append(f"{path.name}: expression reads the variable: {m.group(0)!r}")
    doc = yaml.safe_load(text) or {}
    if "VSCODE_MARKETPLACE" in (doc.get("env") or {}):
        problems.append(f"{path.name}: workflow-level env carries VSCODE_MARKETPLACE")
    for job_id, job in (doc.get("jobs") or {}).items():
        if "VSCODE_MARKETPLACE" in (job.get("env") or {}):
            problems.append(f"{path.name}: job {job_id}: job-level env carries VSCODE_MARKETPLACE")

rv = yaml.safe_load((pathlib.Path(sys.argv[1]) / "release-vscode.yml").read_text())
jobs = rv["jobs"]
sw, pub = jobs.get("marketplace-switch"), jobs.get("publish-vscode")
if not sw or not pub:
    problems.append("release-vscode.yml: marketplace-switch or publish-vscode job missing")
else:
    if "marketplace-switch" not in pub["needs"]:
        problems.append("publish-vscode does not need marketplace-switch")
    if "needs.marketplace-switch.outputs.publish == 'true'" not in pub["if"]:
        problems.append("publish-vscode is not gated on the switch's publish output")
    if sw.get("environment") is not None:
        problems.append("marketplace-switch must not use the Environment (`off` must not wait for approval)")
    if "scripts/ci/vscode-marketplace.sh" not in " ".join(str(s.get("run", "")) + str(s.get("with", "")) for s in sw["steps"]):
        problems.append("marketplace-switch does not run vscode-marketplace.sh")
    pubsteps = [s.get("name", "") for s in pub["steps"]]
    if "Fail when VSCE_PAT is missing" not in pubsteps:
        problems.append("publish-vscode no longer fails loudly on a missing VSCE_PAT")
# The one publish path reaches that job: promote.yml (release.yml's legacy
# interim-publish-vscode was removed, BT-5394).
for name, job in (("promote.yml", "publish-vscode"),):
    d = yaml.safe_load((pathlib.Path(sys.argv[1]) / name).read_text())["jobs"][job]
    if d.get("uses") != "./.github/workflows/release-vscode.yml":
        problems.append(f"{name}: {job} does not call release-vscode.yml")
# promote: a skipped Marketplace publish (switch off) must not block the uat smoke.
nu = yaml.safe_load((pathlib.Path(sys.argv[1]) / "promote.yml").read_text())["jobs"]["notify-uat"]["if"]
if "needs.publish-vscode.result == 'success'" in nu or "needs.publish-vscode.result" not in nu or "skipped" not in nu:
    problems.append("promote.yml notify-uat does not accept a skipped publish-vscode")
print("\n".join(problems))
sys.exit(1 if problems else 0)
PY
if out="$(python3 "${tmp}/check.py" "${wf}" 2>&1)"; then
    pass "workflows read VSCODE_MARKETPLACE only as a step env, and off works on the promote path"
else
    fail "workflow use of VSCODE_MARKETPLACE:
${out}"
fi

if [ "${failures}" -ne 0 ]; then
    echo "${failures} failure(s)" >&2
    exit 1
fi
echo "all vscode-marketplace tests passed"
