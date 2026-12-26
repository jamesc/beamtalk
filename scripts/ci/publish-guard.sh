#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Refuse a channel publish (VS Code Marketplace, the ghcr version/latest retag,
# the desktop and IDE-archive publish) that the release flow does not allow
# (ADR 0154 § 10, BT-5313).
#
# Publishing is behind promotion: a tag push only builds and attaches to a
# pre-release, and the publish halves run from promote.yml once uat passes
# (BT-5315). The repository variable RELEASE_PUBLISH_MODE is the owner's kill
# switch; scripts/ci/publish-mode.sh parses it (exactly, failing closed):
#
#   promote   only .github/workflows/promote.yml on main may publish.
#   anything else, unset or empty: refused (BT-5714). That includes `legacy`,
#             which let any caller publish without the uat gate and was
#             removed with release.yml's interim jobs (BT-5394).
#
# In a reusable workflow GITHUB_WORKFLOW_REF names the top-level caller, so a
# publish job calls this first to learn who started the run.
#
# A rolling channel (the `nightly` release, BT-5325, and the `nightly-<sha>` IDE
# image, BT-7006) has no promotion: it is
# published by nightly.yml on main. Pass `rolling` as the second argument and
# that caller is allowed in `promote` mode too; promote.yml still is, and any
# other caller is refused.
#
# A caller checks out scripts/ci/publish-mode.sh next to this script.
#
# Usage: scripts/ci/publish-guard.sh <what> [rolling]   (e.g. "VS Code Marketplace")
# Env:   RELEASE_PUBLISH_MODE, GITHUB_WORKFLOW_REF, GITHUB_REPOSITORY

set -euo pipefail

WHAT="${1:?Usage: publish-guard.sh <what> [rolling]}"
KIND="${2:-}"
case "${KIND}" in
    "" | rolling) ;;
    *) echo "::error::${WHAT}: second argument must be 'rolling' or omitted, got '${KIND}'." >&2; exit 2 ;;
esac
# Not the caller's step output: the guard only needs the value.
if ! MODE="$(env -u GITHUB_OUTPUT "$(dirname "$0")/publish-mode.sh")"; then
    echo "::error::${WHAT}: refused, RELEASE_PUBLISH_MODE is missing or not an accepted value." >&2
    exit 1
fi
CALLER="${GITHUB_WORKFLOW_REF:?GITHUB_WORKFLOW_REF is not set}"
REPO="${GITHUB_REPOSITORY:?GITHUB_REPOSITORY is not set}"
PROMOTE="${REPO}/.github/workflows/promote.yml@refs/heads/main"
NIGHTLY="${REPO}/.github/workflows/nightly.yml@refs/heads/main"

case "${MODE}" in
    promote)
        if [ "${CALLER}" = "${PROMOTE}" ] || { [ "${KIND}" = rolling ] && [ "${CALLER}" = "${NIGHTLY}" ]; }; then
            :
        else
            allowed="${PROMOTE}"
            [ "${KIND}" = rolling ] && allowed="${PROMOTE} or ${NIGHTLY}"
            echo "::error::${WHAT}: only ${allowed} may publish (RELEASE_PUBLISH_MODE=promote); this run was started by ${CALLER}."
            exit 1
        fi
        echo "${WHAT}: publishing from ${CALLER}."
        ;;
    *)
        # publish-mode.sh accepts only `promote`.
        echo "::error::${WHAT}: unexpected mode '${MODE}' from publish-mode.sh." >&2
        exit 1
        ;;
esac
