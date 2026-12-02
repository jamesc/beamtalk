#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Publish a rolling pre-release (`edge`, `nightly`) without a window in which
# no release exists (BT-5094). The old workflows deleted the release and then
# created it, so a failed create left nothing for `install.sh --edge` /
# `--nightly` to download.
#
# Order when the release already exists: upload the new assets (each archive
# followed by its checksum, see upload_ordered; replacing same-named ones), drop assets the new build no longer ships, move the tag to
# the new commit, then refresh title and notes. A move GITHUB_TOKEN is refused
# (workflow files changed since the last publish) is done as delete + create
# (BT-5742). A failure at any step leaves the
# previous release in place. When it does not exist the tag is placed first and
# the release created from it.
#
# Usage: scripts/ci/publish-rolling-release.sh <tag> <sha> <title> <notes-file> <asset>...
# Needs: gh authenticated (GH_TOKEN), GITHUB_REPOSITORY, contents: write.

set -euo pipefail

if [ $# -lt 5 ]; then
    echo "Usage: $0 <tag> <sha> <title> <notes-file> <asset>..." >&2
    exit 2
fi
TAG="$1"
SHA="$2"
TITLE="$3"
NOTES_FILE="$4"
shift 4

for f in "$@"; do
    [ -f "$f" ] || { echo "error: asset not found: $f" >&2; exit 1; }
done

# Recreate the tag at SHA when PATCH is refused (BT-5742): delete it, create it
# fresh. Creating a ref is not an update of one, so it carries no diff of
# workflow files. If the create fails the old tag is put back, so the release
# keeps a tag and the failure is the same red run as before the fallback.
recreate_tag() {
    local patch_err="$1" old_sha out
    old_sha="$(gh api "repos/${GITHUB_REPOSITORY}/git/ref/tags/${TAG}" --jq .object.sha 2>/dev/null || true)"
    echo "::warning::could not PATCH tag ${TAG} (${patch_err}); recreating it at ${SHA}"
    if ! out="$(gh api -X DELETE "repos/${GITHUB_REPOSITORY}/git/refs/tags/${TAG}" 2>&1)"; then
        echo "error: could not move tag ${TAG} to ${SHA}: ${patch_err}; delete also failed: ${out}" >&2
        return 1
    fi
    if out="$(gh api -X POST "repos/${GITHUB_REPOSITORY}/git/refs" \
        -f ref="refs/tags/${TAG}" -f sha="${SHA}" 2>&1)"; then
        return 0
    fi
    echo "error: could not move tag ${TAG} to ${SHA}: ${patch_err}; recreate failed: ${out}" >&2
    if [ -n "${old_sha}" ]; then
        gh api -X POST "repos/${GITHUB_REPOSITORY}/git/refs" \
            -f ref="refs/tags/${TAG}" -f sha="${old_sha}" >/dev/null \
            || echo "error: could not restore tag ${TAG} at ${old_sha}" >&2
    fi
    return 1
}

move_tag() {
    # PATCH moves an existing tag; only a missing ref is created with POST. Any
    # other failure is reported as itself and stops, so the real cause
    # (permissions, rate limit, ...) is not replaced by a POST error (BT-5101).
    # Ask whether the tag exists instead of matching the text of PATCH's
    # error message (BT-5134): a 404 from the GET is the only "missing" case.
    local out
    if out="$(gh api "repos/${GITHUB_REPOSITORY}/git/ref/tags/${TAG}" 2>&1)"; then
        out="$(gh api -X PATCH "repos/${GITHUB_REPOSITORY}/git/refs/tags/${TAG}" \
            -f sha="${SHA}" -F force=true 2>&1)" && return 0
        # GITHUB_TOKEN may not update a ref whose move brings in changes under
        # .github/workflows/ (that needs a `workflows` permission it never
        # has, BT-5742). Only that refusal falls back to recreating the tag.
        if grep -q 'Resource not accessible by integration' <<<"${out}"; then
            recreate_tag "${out}"
            return $?
        fi
        echo "error: could not move tag ${TAG} to ${SHA}: ${out}" >&2
        return 1
    fi
    if grep -q 'HTTP 404' <<<"${out}"; then
        gh api -X POST "repos/${GITHUB_REPOSITORY}/git/refs" \
            -f ref="refs/tags/${TAG}" -f sha="${SHA}" >/dev/null
    else
        echo "error: could not move tag ${TAG} to ${SHA}: ${out}" >&2
        return 1
    fi
}

# Upload order when replacing assets (BT-5101). install.sh requires the
# .sha256 to match the archive, so a client must not see a new archive next to
# an old checksum for longer than one small upload. Each archive is therefore
# uploaded alone, immediately followed by its own <archive>.sha256, one call per
# file (a multi-file `gh release upload` uploads concurrently, so its argument
# order guarantees nothing). Uploading all archives first and all checksums
# last would only move the mismatch window, not shrink it. Any checksum whose
# archive is not in the list goes last. `--clobber` deletes the old asset
# before uploading the new one, so an archive can be briefly absent (a clear
# download error, not a mismatch); GitHub has no atomic asset replace or rename
# over an existing name.
upload_ordered() {
    local f done_list=$'\n' all_list
    # A here-string match, not `printf | grep -q`: under pipefail grep exiting
    # early can SIGPIPE printf and report a false "no checksum".
    all_list="$(printf '%s\n' "$@")"
    for f in "$@"; do
        [[ "${f}" == *.sha256 ]] && continue
        gh release upload "${TAG}" "${f}" --clobber
        done_list+="${f}"$'\n'
        if grep -qxF -- "${f}.sha256" <<<"${all_list}"; then
            gh release upload "${TAG}" "${f}.sha256" --clobber
            done_list+="${f}.sha256"$'\n'
        fi
    done
    for f in "$@"; do
        grep -qxF -- "${f}" <<<"${done_list}" || gh release upload "${TAG}" "${f}" --clobber
    done
}

if gh release view "${TAG}" >/dev/null 2>&1; then
    upload_ordered "$@"

    keep=""
    for f in "$@"; do keep+="$(basename "$f")"$'\n'; done
    while IFS= read -r name; do
        [ -n "${name}" ] || continue
        if ! grep -qxF -- "${name}" <<<"${keep}"; then
            gh release delete-asset "${TAG}" "${name}" --yes
        fi
    done < <(gh release view "${TAG}" --json assets --jq '.assets[].name')

    move_tag
    gh release edit "${TAG}" --title "${TITLE}" --notes-file "${NOTES_FILE}" \
        --draft=false --prerelease
else
    move_tag
    gh release create "${TAG}" --title "${TITLE}" --notes-file "${NOTES_FILE}" \
        --prerelease --target "${SHA}" "$@"
fi
