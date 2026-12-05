#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# The release publish mode, read from the repository variable
# RELEASE_PUBLISH_MODE (ADR 0154 § 10, BT-5313, BT-5714). The one parser of
# that variable: publish-guard.sh and promote.yml ask this script and never
# compare the variable themselves (a workflow `==` ignores case, so `Promote`
# would not mean the same thing everywhere).
#
#   promote   the only accepted value: promote.yml publishes, after the uat
#             gate (publish-guard.sh still checks the caller).
#
# `legacy` (release.yml's interim jobs publishing on the tag push WITHOUT the
# uat gate) was removed in BT-5394 together with those jobs; it is now refused
# like any other value. The variable stays as an owner kill switch: set it to
# anything else (or delete it) and nothing publishes.
#
# The comparison is exact. Unset, empty or any other value (`Promote`,
# `promote `, `legacy`) is an error, so a missing or misspelt variable stops
# the release instead of publishing.
#
# Prints the mode on stdout and, when GITHUB_OUTPUT is set, writes `mode=<mode>`
# to it. Exits 1 with an ::error:: naming the accepted value otherwise.
#
# Usage: scripts/ci/publish-mode.sh
# Env:   RELEASE_PUBLISH_MODE, GITHUB_OUTPUT (optional)

set -euo pipefail

if [ -z "${RELEASE_PUBLISH_MODE+x}" ] || [ -z "${RELEASE_PUBLISH_MODE}" ]; then
    echo "::error::RELEASE_PUBLISH_MODE is not set, so nothing publishes. Accepted value: 'promote' (publish only through promote.yml after the uat gate). The repository owner sets it: gh variable set RELEASE_PUBLISH_MODE --body promote (docs/development/releasing.md)." >&2
    exit 1
fi

MODE="${RELEASE_PUBLISH_MODE}"
case "${MODE}" in
    promote) ;;
    legacy)
        echo "::error::RELEASE_PUBLISH_MODE is 'legacy', which was removed (BT-5394): release.yml no longer publishes on the tag push. Accepted value: 'promote' (docs/development/releasing.md)." >&2
        exit 1
        ;;
    *)
        # printf %q shows stray whitespace or case exactly as it was set.
        echo "::error::RELEASE_PUBLISH_MODE is $(printf '%q' "${MODE}"), which is not an accepted value. Accepted value (exact, lower case): 'promote' (docs/development/releasing.md)." >&2
        exit 1
        ;;
esac

if [ -n "${GITHUB_OUTPUT:-}" ]; then
    echo "mode=${MODE}" >> "${GITHUB_OUTPUT}"
fi
echo "${MODE}"
