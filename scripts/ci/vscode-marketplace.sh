#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# The VS Code Marketplace owner switch, read from the repository variable
# VSCODE_MARKETPLACE (BT-5740). The one parser of that variable:
# release-vscode.yml asks this script and never compares the variable itself
# (a workflow `==` ignores case, so `On` would not mean the same thing).
#
#   on    publish the .vsix to the Marketplace. A missing VSCE_PAT still fails
#         loudly (release-vscode.yml).
#   off   skip the Marketplace publish. The .vsix is still built and attached
#         to the GitHub release.
#
# Unset or empty means `off`: publishing to an external store is opt-in, and
# the project has no Marketplace token yet. Any other value (`On`, `true`,
# `off `, `of`) is an error, so a typo stops the run instead of silently
# publishing or silently not publishing.
#
# Prints the mode on stdout. When GITHUB_OUTPUT is set it writes `mode=<mode>`
# and `publish=true|false` to it. `off` prints a ::notice::. Exits 1 with an
# ::error:: naming the accepted values otherwise.
#
# Usage: scripts/ci/vscode-marketplace.sh
# Env:   VSCODE_MARKETPLACE, GITHUB_OUTPUT (optional)

set -euo pipefail

MODE="${VSCODE_MARKETPLACE:-}"
if [ -z "${MODE}" ]; then
    MODE=off
    SOURCE="VSCODE_MARKETPLACE is not set, which means off"
else
    SOURCE="VSCODE_MARKETPLACE=${MODE}"
fi

case "${MODE}" in
    on) PUBLISH=true ;;
    off)
        PUBLISH=false
        if [ "${SOURCE}" = "VSCODE_MARKETPLACE=off" ]; then
            echo "::notice::Marketplace publish is off (VSCODE_MARKETPLACE=off); the .vsix is attached to the release" >&2
        else
            echo "::notice::Marketplace publish is off (${SOURCE}); the .vsix is attached to the release" >&2
        fi
        ;;
    *)
        # printf %q shows stray whitespace or case exactly as it was set.
        echo "::error::VSCODE_MARKETPLACE is $(printf '%q' "${MODE}"), which is not an accepted value. Accepted values (exact, lower case): 'on' (publish to the VS Code Marketplace) or 'off' (do not; unset also means off) (docs/development/releasing.md)." >&2
        exit 1
        ;;
esac

if [ -n "${GITHUB_OUTPUT:-}" ]; then
    {
        echo "mode=${MODE}"
        echo "publish=${PUBLISH}"
    } >> "${GITHUB_OUTPUT}"
fi
echo "${MODE}"
