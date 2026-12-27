#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Stage scripts/install.sh and its checksum for attaching to a release (BT-5375).
# edge, nightly and tagged releases all attach the pair, so beamtalk-uat's J1
# can fetch the installer of the release under test and verify it, and
# scripts/refresh-edge.sh can verify it before running it (BT-4833).
#
# Usage: scripts/ci/stage-installer.sh <out-dir>
# Writes <out-dir>/install.sh and <out-dir>/install.sh.sha256 (`sha256sum -c` format).

set -euo pipefail
# macOS before 15 has `shasum` only; its output and its `-c` are the same.
command -v sha256sum >/dev/null 2>&1 || sha256sum() { shasum -a 256 "$@"; }

OUT="${1:?Usage: stage-installer.sh <out-dir>}"
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"

mkdir -p "${OUT}"
cp "${ROOT}/scripts/install.sh" "${OUT}/install.sh"
(cd "${OUT}" && sha256sum install.sh > install.sh.sha256)
