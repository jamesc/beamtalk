#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Publish a rolling pre-release (`edge`, `nightly`) without a window in which
# no release exists (BT-5094). The old workflows deleted the release and then
# created it, so a failed create left nothing for `install.sh --edge` /
# `--nightly` to download.
#
# Order when the release already exists (BT-6849):
#   0. title the release "Publishing <sha>". The real title comes back as the very last
#      call, so a publish that fails anywhere in between leaves this one, and
#      `bt-ci rolling-not-older --same` refuses to add to or report such a release (BT-7065);
#   1. upload every new asset as `incoming-<name>`: the slow part, during which
#      the published names still serve the previous build;
#   2. swap by renaming, one archive with its checksum at a time (swap_group):
#      the old pair to `outgoing-<name>`, the new pair to its own names;
#   3. delete everything the new build does not ship (the `outgoing-` files and
#      any other stale asset), move the tag, refresh title and notes.
# A name is thus missing for a few small API calls, not for an upload. A move
# GITHUB_TOKEN is refused (workflow files changed since the last publish) is
# done as delete + create (BT-5742). A failure in step 1 leaves the previous
# release as it was; one in step 2 puts the pair being swapped back. A failed
# delete + create can leave the release without its tag until the old tag is
# restored. When the release does not exist the tag is placed first and the
# release created from it.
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
# fresh. Only for a move that really changes .github/workflows/ (the one thing
# GITHUB_TOKEN may not move a ref over); any other refusal keeps its own error.
# The tag is absent, and a published release can show as a draft, from the
# DELETE until publish_release, so that runs straight after the create (or the
# restore) and not at the end of the script. If the create fails the old tag is
# put back; the old sha is read first and the delete is not attempted without it.
publish_release() {
    gh release edit "${TAG}" --draft=false --prerelease
}

recreate_tag() {
    local patch_err="$1" old_sha out changed
    old_sha="$(gh api "repos/${GITHUB_REPOSITORY}/git/ref/tags/${TAG}" --jq .object.sha 2>/dev/null || true)"
    if [ -z "${old_sha}" ]; then
        echo "error: could not move tag ${TAG} to ${SHA}: ${patch_err}" >&2
        return 1
    fi
    changed="$(gh api "repos/${GITHUB_REPOSITORY}/compare/${old_sha}...${SHA}" \
        --jq '[.files[].filename | select(startswith(".github/workflows/"))] | length' 2>/dev/null || true)"
    if [ -z "${changed}" ] || [ "${changed}" -eq 0 ]; then
        echo "error: could not move tag ${TAG} to ${SHA}: ${patch_err}" >&2
        return 1
    fi
    echo "::warning::could not PATCH tag ${TAG} (${patch_err}); ${changed} workflow file(s) changed since ${old_sha}, recreating the tag at ${SHA}"
    if ! out="$(gh api -X DELETE "repos/${GITHUB_REPOSITORY}/git/refs/tags/${TAG}" 2>&1)"; then
        echo "error: could not move tag ${TAG} to ${SHA}: ${patch_err}; delete also failed: ${out}" >&2
        return 1
    fi
    if out="$(gh api -X POST "repos/${GITHUB_REPOSITORY}/git/refs" \
        -f ref="refs/tags/${TAG}" -f sha="${SHA}" 2>&1)"; then
        publish_release
        return 0
    fi
    echo "error: could not move tag ${TAG} to ${SHA}: ${patch_err}; recreate failed: ${out}" >&2
    if gh api -X POST "repos/${GITHUB_REPOSITORY}/git/refs" \
        -f ref="refs/tags/${TAG}" -f sha="${old_sha}" >/dev/null; then
        publish_release || true
    else
        echo "error: could not restore tag ${TAG} at ${old_sha}; the release has no tag" >&2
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

INCOMING="incoming-"
OUTGOING="outgoing-"

# "<id>TAB<name>" for every asset (the release object itself may not list all).
list_assets() {
    gh api "${RELEASE_API}/assets?per_page=100" --jq '.[] | "\(.id)\t\(.name)"'
}

# The id of asset $1 in ${ASSETS}, or nothing.
asset_id() {
    awk -F'\t' -v n="$1" '$2 == n { print $1; exit }' <<<"${ASSETS}"
}

rename_asset() { # id, new name
    local out try
    for try in 1 2 3; do
        out="$(gh api -X PATCH "repos/${GITHUB_REPOSITORY}/releases/assets/$1" \
            -f name="$2" 2>&1)" && return 0
        [ "${try}" -eq 3 ] || sleep 1
    done
    echo "error: could not rename asset $1 to $2: ${out}" >&2
    return 1
}

now_ms() {
    if [ -n "${EPOCHREALTIME:-}" ]; then
        echo $((${EPOCHREALTIME//[!0-9]/} / 1000))
    else
        echo $((SECONDS * 1000))
    fi
}

# Replace one archive and its checksum (or a lone file) with their incoming-
# copies. The checksum is taken away first and put back last, so at no step
# does an archive sit next to another build's checksum (BT-5101): a reader gets
# a matching pair, or a 404 that install.sh retries. GitHub cannot rename over
# an existing name, so the names are missing for these few calls; the log says
# for how long. If a call fails, the old files get their names back.
swap_group() { # name, or archive name and checksum name
    local names=("$@") i id start moved_out="" moved_in="" ok=1
    start="$(now_ms)"
    for ((i = ${#names[@]} - 1; i >= 0; i--)); do
        id="$(asset_id "${names[i]}")"
        [ -n "${id}" ] || continue
        # Noted before the call: a rename reported as failed may have happened.
        moved_out="${i} ${moved_out}"
        rename_asset "${id}" "${OUTGOING}${names[i]}" || { ok=0; break; }
    done
    if [ "${ok}" -eq 1 ]; then
        for ((i = 0; i < ${#names[@]}; i++)); do
            moved_in="${i} ${moved_in}"
            rename_asset "$(asset_id "${INCOMING}${names[i]}")" "${names[i]}" || { ok=0; break; }
        done
    fi
    if [ "${ok}" -eq 1 ]; then
        echo "swapped ${names[*]} in $(($(now_ms) - start)) ms"
        return 0
    fi
    echo "error: swapping ${names[*]} failed; putting the previous files back" >&2
    for i in ${moved_in}; do
        rename_asset "$(asset_id "${INCOMING}${names[i]}")" "${INCOMING}${names[i]}" || true
    done
    for i in ${moved_out}; do
        rename_asset "$(asset_id "${names[i]}")" "${names[i]}" || true
    done
    return 1
}

# Delete every asset whose name is not in $1 (one per line).
delete_assets_except() {
    local name
    while IFS=$'\t' read -r _ name; do
        [ -n "${name}" ] || continue
        grep -qxF -- "${name}" <<<"$1" || gh release delete-asset "${TAG}" "${name}" --yes
    done <<<"${ASSETS}"
}

replace_assets() {
    local f name published shipped="" staging
    RELEASE_API="$(gh release view "${TAG}" --json apiUrl --jq .apiUrl)"
    RELEASE_API="${RELEASE_API#https://api.github.com/}"

    # rolling_not_older.py's PUBLISHING; its test pins this line.
    gh release edit "${TAG}" --title "Publishing ${SHA}"

    # What a publish that died half-way left behind.
    ASSETS="$(list_assets)"
    published="$(cut -f2 <<<"${ASSETS}" | grep -vE "^(${INCOMING}|${OUTGOING})" || true)"
    delete_assets_except "${published}"

    # `gh release upload` names an asset after its file.
    staging="$(mktemp -d)"
    for f in "$@"; do
        name="$(basename "${f}")"
        shipped+="${name}"$'\n'
        cp "${f}" "${staging}/${INCOMING}${name}"
        gh release upload "${TAG}" "${staging}/${INCOMING}${name}"
        rm -f "${staging}/${INCOMING}${name}"
    done
    rmdir "${staging}"

    ASSETS="$(list_assets)"
    for f in "$@"; do
        name="$(basename "${f}")"
        if [ -z "$(asset_id "${INCOMING}${name}")" ]; then
            echo "error: ${INCOMING}${name} was uploaded but is not on the release" >&2
            return 1
        fi
    done

    # Each archive with its checksum, then any checksum without an archive here.
    for f in "$@"; do
        name="$(basename "${f}")"
        if [[ "${name}" == *.sha256 ]]; then
            grep -qxF -- "${name%.sha256}" <<<"${shipped}" || swap_group "${name}"
        elif grep -qxF -- "${name}.sha256" <<<"${shipped}"; then
            swap_group "${name}" "${name}.sha256"
        else
            swap_group "${name}"
        fi
    done

    ASSETS="$(list_assets)"
    delete_assets_except "${shipped}"
}

if gh release view "${TAG}" >/dev/null 2>&1; then
    replace_assets "$@"
    move_tag
    gh release edit "${TAG}" --title "${TITLE}" --notes-file "${NOTES_FILE}" \
        --draft=false --prerelease
else
    move_tag
    gh release create "${TAG}" --title "${TITLE}" --notes-file "${NOTES_FILE}" \
        --prerelease --target "${SHA}" "$@"
fi
