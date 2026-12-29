#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Check that the macOS desktop artifacts about to ship are signed with our
# Developer ID, notarized by Apple and stapled.
#
# Why this exists: `cargo tauri build` skips notarization with only a warning
# when a credential is missing, so a build with a signing certificate can end
# green with an app that Gatekeeper still blocks. desktop-release.yml runs this
# on every macOS build that has a certificate, before anything is uploaded.
#
# It looks at the app inside each packaged file, not the one in Tauri's bundle
# dir, because the packaged copy is what users get. The .dmg itself is not
# checked: Tauri notarizes and staples the .app, and that is what Gatekeeper
# judges at launch.
#
# `spctl --assess` is deliberately not used: its answer depends on whether
# Gatekeeper is on, which a CI runner does not promise. The checks below do not.
#
# Usage: verify-macos-notarization.sh <team-id> <artifact>...
#   team-id:   the Apple Developer Team ID that must have signed the app
#   artifact:  a .dmg or .app.zip from package-desktop-release.sh
set -euo pipefail

USAGE="Usage: verify-macos-notarization.sh <team-id> <artifact>..."
TEAM_ID="${1:?${USAGE} (empty team-id: is APPLE_TEAM_ID set?)}"
shift
if [ "$#" -eq 0 ]; then
    echo "${USAGE}" >&2
    exit 1
fi

WORK="$(mktemp -d)"
MOUNT=""

unmount() {
    [ -n "${MOUNT}" ] || return 0
    hdiutil detach "${MOUNT}" -quiet || hdiutil detach "${MOUNT}" -force -quiet || true
    MOUNT=""
}
# Unmount first: `rm -rf` must never reach into a mounted image.
trap 'unmount; rm -rf "${WORK}"' EXIT

failures=0
fail() {
    echo "  ❌ $1" >&2
    failures=$((failures + 1))
}

verify_app() {
    local app="$1" details

    if codesign --verify --deep --strict --verbose=2 "${app}"; then
        echo "  ok: signature is intact"
    else
        fail "the signature is missing or broken"
    fi

    details="$(codesign --display --verbose=2 "${app}" 2>&1 || true)"
    if grep -q '^Authority=Developer ID Application: ' <<<"${details}"; then
        echo "  ok: signed with a Developer ID Application certificate"
    else
        fail "not signed with a Developer ID Application certificate (ad-hoc, or the wrong certificate type?)"
    fi
    if grep -qxF "TeamIdentifier=${TEAM_ID}" <<<"${details}"; then
        echo "  ok: signed by the expected team"
    else
        fail "not signed by the team in APPLE_TEAM_ID"
    fi

    if codesign --verify --strict --check-notarization -R=notarized "${app}"; then
        echo "  ok: notarized"
    else
        fail "not notarized (are APPLE_ID, APPLE_PASSWORD and APPLE_TEAM_ID all set?)"
    fi

    # Without a stapled ticket the first launch needs a network connection.
    if xcrun stapler validate "${app}"; then
        echo "  ok: notarization ticket is stapled"
    else
        fail "no notarization ticket is stapled"
    fi
}

index=0
for artifact in "$@"; do
    echo "🔎 ${artifact}"
    if [ ! -f "${artifact}" ]; then
        fail "file not found"
        continue
    fi

    index=$((index + 1))
    contents="${WORK}/${index}"
    mkdir "${contents}"
    case "${artifact}" in
    *.dmg)
        MOUNT="${contents}"
        if ! hdiutil attach "${artifact}" -readonly -nobrowse -quiet -mountpoint "${contents}"; then
            MOUNT=""
            fail "could not mount the disk image"
            continue
        fi
        ;;
    *.app.zip)
        if ! ditto -x -k "${artifact}" "${contents}"; then
            fail "could not unpack the archive"
            continue
        fi
        ;;
    *)
        fail "expected a .dmg or an .app.zip"
        continue
        ;;
    esac

    app="$(find "${contents}" -maxdepth 1 -type d -name '*.app' -print -quit)"
    if [ -n "${app}" ]; then
        verify_app "${app}"
    else
        fail "no .app inside"
    fi
    unmount
done

if [ "${failures}" -ne 0 ]; then
    echo "❌ ${failures} check(s) failed: macOS would block this app, so it must not ship" >&2
    exit 1
fi
echo "✅ Signed, notarized and stapled: $# artifact(s)"
