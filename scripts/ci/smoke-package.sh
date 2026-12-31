#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Install a packed release archive on the platform it is for, and use it as a person
# would (BT-7443): `beamtalk new`, build, test, start and stop a workspace, make a
# release and start it. `just test-install` checks the build tree; this checks the
# archive that is published, through the installer that people run.
#
# Usage: scripts/ci/smoke-package.sh <version> <archive.tar.gz>
#   version  as in the archive's name: `nightly`, or a release such as 0.12.0
#
# <archive>.sha256 must lie beside it. Needs `erl` on PATH and curl's place on it: the
# installer runs with a `curl` that takes the two files from that directory, so nothing
# is downloaded. HOME is a temporary directory, so no install or workspace of the person
# who runs it is touched. Takes about half a minute.

set -euo pipefail

VERSION="${1:?Usage: smoke-package.sh <version> <archive.tar.gz>}"
ARCHIVE="${2:?Usage: smoke-package.sh <version> <archive.tar.gz>}"
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
FILES="$(cd "$(dirname "${ARCHIVE}")" && pwd)"

T="$(mktemp -d)"
node=""
cleanup() {
    if [ -d "${T}/shop" ]; then (cd "${T}/shop" && beamtalk workspace stop >/dev/null 2>&1) || true; fi
    if [ -n "${node}" ]; then kill "${node}" 2>/dev/null || true; wait "${node}" 2>/dev/null || true; fi
    rm -rf "${T}"
}
trap cleanup EXIT
fail() { echo "❌ $1" >&2; exit 1; }

export HOME="${T}/home"
mkdir -p "${HOME}" "${T}/curl"
unset BEAMTALK_HOME BEAMTALK_VERSION BEAMTALK_NIGHTLY BEAMTALK_EDGE BEAMTALK_PREFIX BEAMTALK_RELEASES_URL BEAMTALK_BUILD_CHANNEL

cat > "${T}/curl/curl" <<'CURL'
#!/bin/sh
url=""; out=""
while [ $# -gt 0 ]; do
    case "$1" in
        -o) out="$2"; shift ;;
        https://*) url="$1" ;;
    esac
    shift
done
echo "$url" >> "$SMOKE_LOG"
cp "$SMOKE_FILES/$(basename "$url")" "$out"
CURL
chmod +x "${T}/curl/curl"

if [ "${VERSION}" = nightly ]; then which=(--nightly); else which=(--version "${VERSION}"); fi
PATH="${T}/curl:${PATH}" SMOKE_FILES="${FILES}" SMOKE_LOG="${T}/urls" BEAMTALK_RETRY_DELAY=0 \
    sh "${ROOT}/scripts/install.sh" "${which[@]}"
grep -q "/$(basename "${ARCHIVE}")\$" "${T}/urls" ||
    fail "on this machine the installer takes $(head -1 "${T}/urls"), not $(basename "${ARCHIVE}")"
export PATH="${HOME}/.beamtalk/bin:${PATH}"
hash -r
[ "$(command -v beamtalk)" = "${HOME}/.beamtalk/bin/beamtalk" ] || fail "another beamtalk is first on PATH"
beamtalk --version

cd "${T}"
beamtalk new shop --app
cd shop
# A program that is started goes through beamtalk-exec, the one binary the rest does not use.
cat > src/greeter.bt <<'BT'
// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

/// Answers with what another program prints.
Object subclass: Greeter

  class greet -> String =>
    agent := (Subprocess open: "echo" args: #("hello from a program")) unwrap
    line := agent readLine
    agent close
    line ifNil: [""]
BT
cat > test/greeter_test.bt <<'BT'
// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

TestCase subclass: GreeterTest

  testGreet => self assert: Greeter greet equals: "hello from a program"
BT
beamtalk build
beamtalk test

beamtalk workspace start
beamtalk workspace list | tee "${T}/list"
grep -q "1 running" "${T}/list" || fail "the workspace does not run"
beamtalk workspace stop
beamtalk workspace list | tee "${T}/list"
grep -q "0 running" "${T}/list" || fail "the workspace did not stop"

beamtalk release
shop="$(echo "${PWD}"/_build/release/shop-*/bin/shop)"
"${shop}" foreground > "${T}/release.log" 2>&1 &
node=$!
for _ in $(seq 1 60); do
    if "${shop}" ping >/dev/null 2>&1; then break; fi
    kill -0 "${node}" 2>/dev/null || break
    sleep 0.5
done
"${shop}" ping || { cat "${T}/release.log" >&2; fail "the release did not start"; }
said="$("${shop}" rpc 'Greeter greet')"
[[ "${said}" == *"hello from a program"* ]] || { cat "${T}/release.log" >&2; fail "the release answered: ${said}"; }
"${shop}" stop
wait "${node}" || fail "the release ended with an error"
node=""

echo "✅ $(basename "${ARCHIVE}") installs, builds, tests, runs a workspace and starts a release"
