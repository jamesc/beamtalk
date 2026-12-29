#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Test: scripts/ci/verify-macos-notarization.sh passes only when the app in
# every artifact is signed by our Developer ID, notarized and stapled, and
# desktop-release.yml runs it before it uploads anything.
#
# Runs on Linux: `codesign`, `xcrun`, `hdiutil` and `ditto` are stubbed on PATH,
# so this checks what the script makes of their answers, not a real signature.
#
# Usage: scripts/ci/test-verify-macos-notarization.sh

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
SCRIPT="$REPO_ROOT/scripts/ci/verify-macos-notarization.sh"
WORKFLOW="$REPO_ROOT/.github/workflows/desktop-release.yml"

T="$(mktemp -d)"
trap 'rm -rf "$T"' EXIT

failures=0
check() { # label, condition string (evaluated; a failing condition must not abort the run)
  if eval "$2"; then echo "ok: $1"; else echo "FAIL: $1" >&2; failures=$((failures + 1)); fi
}

# An artifact is a text file that lists what is wrong with the app in it. The
# unpacking stubs copy it into the app as `faults`; the others read it there.
mkdir -p "$T/stubs"
cat >"$T/stubs/unpack" <<'STUB'
#!/usr/bin/env bash
# artifact, destination
grep -q no-unpack "$1" && exit 1
grep -q no-app "$1" && exit 0
mkdir -p "$2/Beamtalk.app" && cp "$1" "$2/Beamtalk.app/faults"
STUB
cat >"$T/stubs/hdiutil" <<'STUB'
#!/usr/bin/env bash
echo "$1" >>"$HDIUTIL_LOG"
case "$1" in
attach) unpack "$2" "${!#}" ;;
detach) rm -rf "$2/Beamtalk.app" ;;
esac
STUB
cat >"$T/stubs/ditto" <<'STUB'
#!/usr/bin/env bash
unpack "$3" "$4"
STUB
cat >"$T/stubs/codesign" <<'STUB'
#!/usr/bin/env bash
faults="${!#}/faults"
case "$*" in
*--check-notarization*) ! grep -q not-notarized "$faults" ;;
*--display*)
  if grep -q adhoc "$faults"; then
    printf 'Signature=adhoc\nTeamIdentifier=not set\n' >&2
  elif grep -q other-team "$faults"; then
    printf 'Authority=Developer ID Application: Other (OTHER12345)\nTeamIdentifier=OTHER12345\n' >&2
  else
    printf 'Authority=Developer ID Application: Test (TEAM123456)\nTeamIdentifier=TEAM123456\n' >&2
  fi
  ;;
*) ! grep -q broken "$faults" ;;
esac
STUB
cat >"$T/stubs/xcrun" <<'STUB'
#!/usr/bin/env bash
[ "$1 $2" = "stapler validate" ] && ! grep -q not-stapled "$3/faults"
STUB
chmod +x "$T/stubs/"*

run() { # args of the script; output -> $OUT, status -> $RC
  : >"$T/hdiutil.log"
  set +e
  OUT="$(PATH="$T/stubs:$PATH" HDIUTIL_LOG="$T/hdiutil.log" bash "$SCRIPT" "$@" 2>&1)"
  RC=$?
  set -e
}

dmg="$T/beamtalk.dmg"
zip="$T/beamtalk.app.zip"
echo good >"$dmg"
echo good >"$zip"

run TEAM123456 "$dmg" "$zip"
check "passes on two good artifacts" '[ "$RC" -eq 0 ] && [[ "$OUT" == *"2 artifact(s)"* ]]'
check "unmounts the disk image" '[ "$(tr "\n" " " <"$T/hdiutil.log")" = "attach detach " ]'

# Each fault fails the run by its own message, in either kind of artifact.
expect_fault() { # fault, message
  local artifact
  for artifact in "$dmg" "$zip"; do
    echo "$1" >"$artifact"
    run TEAM123456 "$dmg" "$zip"
    check "$1 in ${artifact##*/} fails" '[ "$RC" -eq 1 ] && [[ "$OUT" == *"'"$2"'"* ]]'
    echo good >"$artifact"
  done
}
expect_fault broken "signature is missing or broken"
expect_fault adhoc "not signed with a Developer ID Application certificate"
expect_fault other-team "not signed by the team"
expect_fault not-notarized "not notarized"
expect_fault not-stapled "no notarization ticket is stapled"
expect_fault no-app "no .app inside"
expect_fault no-unpack "could not"

run TEAM123456 "$T/missing.dmg"
check "a missing artifact fails" '[ "$RC" -eq 1 ] && [[ "$OUT" == *"file not found"* ]]'
echo good >"$T/beamtalk.tar"
run TEAM123456 "$T/beamtalk.tar"
check "an unknown kind of artifact fails" '[ "$RC" -eq 1 ] && [[ "$OUT" == *"expected a .dmg"* ]]'
run TEAM123456
check "no artifacts is an error" '[ "$RC" -ne 0 ] && [[ "$OUT" == *Usage* ]]'
run "" "$dmg"
check "an empty team ID is an error that names the secret" '[ "$RC" -ne 0 ] && [[ "$OUT" == *"is APPLE_TEAM_ID set?"* ]]'

# The workflow runs the check on what it packaged, before any upload.
line_of() { grep -nF -- "$1" "$WORKFLOW" | head -1 | cut -d: -f1; }
check "the workflow verifies after packaging" \
  '[ "$(line_of "run: scripts/ci/package-desktop-release.sh")" -lt "$(line_of "scripts/ci/verify-macos-notarization.sh \"")" ]'
check "the workflow verifies before it uploads" \
  '[ "$(line_of "scripts/ci/verify-macos-notarization.sh \"")" -lt "$(line_of "- name: Upload artifact")" ]'

if [ "$failures" -ne 0 ]; then
  echo "❌ $failures check(s) failed" >&2
  exit 1
fi
echo "✅ verify-macos-notarization.sh"
