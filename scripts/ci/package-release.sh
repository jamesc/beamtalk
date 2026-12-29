#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Package a beamtalk release archive with SHA-256 checksum.
# Works on Linux, macOS, and Windows (Git Bash / MSYS2).
#
# Usage: scripts/ci/package-release.sh <version> <platform>
#
# Platform should be one of: linux-x86_64, linux-arm64, macos-x86_64, macos-arm64, windows-x86_64
#
# Expects either:
#   - dist/ directory (from `just dist` or `just install dist`) for Unix
#   - Build artifacts in target/release/, runtime/ and target/share/ (the MCP
#     corpus, `just build-corpus`) for Windows; the script lays out dist/ itself
#     (the one layout implementation, `install_layout` in just_recipes.py)
#
# Outputs (to $GITHUB_OUTPUT if set, else stdout):
#   archive=beamtalk-0.1.0-linux-x86_64.tar.gz

set -euo pipefail

VERSION="${1:?Usage: package-release.sh <version> <platform>}"
PLATFORM="${2:?Usage: package-release.sh <version> <platform>}"

PY="${PYTHON:-python3}"
if [ "${PLATFORM}" = "windows-x86_64" ]; then
    PY="${PYTHON:-python}"
    # Windows jobs do not run `just dist` (some have no `just`): lay out dist/
    # with the same Python implementation `just dist` runs, so the layout (the
    # binaries listed in scripts/ci/release-binaries.txt, OTP apps, headers,
    # rebar3, share/) has one definition (BT-6334). Needs Python and Git Bash,
    # both on the Windows runners; it needs `just build-corpus` (target/share/)
    # to have run first.
    "${PY}" -I scripts/ci/just_recipes.py dist
    ARCHIVE="beamtalk-${VERSION}-${PLATFORM}.zip"
else
    # Unix: expect dist/ from `just dist` or `just install dist`
    ARCHIVE="beamtalk-${VERSION}-${PLATFORM}.tar.gz"
fi

if [ ! -f dist/bin/beamtalk ] && [ ! -f dist/bin/beamtalk.exe ]; then
    echo "❌ dist/ directory not found or incomplete. Run 'just dist' first."
    exit 1
fi

# An app whose version rebar3 read wrong would be packed without an error (BT-7124).
"${PY}" -I scripts/ci/just_recipes.py check-dist-versions

TOPLEVEL="beamtalk-${VERSION}"
rm -rf "${TOPLEVEL}"
cp -r dist "${TOPLEVEL}"
if [ "${PLATFORM}" = "windows-x86_64" ]; then
    # `7z a` updates an existing archive in place; start from a clean slate.
    rm -f "${ARCHIVE}"
    7z a "${ARCHIVE}" "${TOPLEVEL}"
else
    tar -czf "${ARCHIVE}" "${TOPLEVEL}"
fi
rm -rf "${TOPLEVEL}"

# Generate SHA-256 checksum (cross-platform: macOS uses shasum)
if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "${ARCHIVE}" > "${ARCHIVE}.sha256"
else
    shasum -a 256 "${ARCHIVE}" > "${ARCHIVE}.sha256"
fi

if [ -n "${GITHUB_OUTPUT:-}" ]; then
    echo "archive=${ARCHIVE}" >> "${GITHUB_OUTPUT}"
else
    echo "archive=${ARCHIVE}"
fi

echo "📦 Created ${ARCHIVE} ($(du -h "${ARCHIVE}" | cut -f1))"
echo "🔒 Checksum: $(cat "${ARCHIVE}.sha256")"
