#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Test (BT-5094): scripts/ci/publish-rolling-release.sh never deletes the
# existing release, uploads before it removes anything, drops stale assets, and
# leaves the old release untouched when an upload fails. Runs against a fake
# `gh` that records its calls and keeps the release's assets like GitHub does:
# ids, one asset per name, no rename over an existing name. Every change is
# saved as a step, and the real scripts/install.sh is run against the steps to
# show what a download meets at each one (BT-6849).
#
# Usage: scripts/ci/test-publish-rolling-release.sh

# shellcheck disable=SC2016,SC2034  # conditions are single-quoted and eval'd by check(); RC is read there
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
SCRIPT="$REPO_ROOT/scripts/ci/publish-rolling-release.sh"

T="$(mktemp -d)"
trap 'rm -rf "$T"' EXIT
mkdir -p "$T/bin" "$T/assets"
echo a > "$T/assets/new.tar.gz"
echo b > "$T/assets/new.tar.gz.sha256"
echo c > "$T/assets/other.tar.gz"
echo d > "$T/assets/other.tar.gz.sha256"
echo notes > "$T/notes.md"

# Fake gh. FAKE_RELEASE_EXISTS=1 makes `release view` succeed; the assets are
# $FAKE_STORE/<id>/<name>; FAKE_FAIL_ON makes the named subcommand fail, and
# FAKE_FAIL_RENAME every asset rename that is "<old name>><new name>".
cat > "$T/bin/gh" <<'GH'
#!/usr/bin/env bash
echo "$*" >> "$FAKE_LOG"
[ -z "${FAKE_FAIL_ON:-}" ] || [[ "$1 $2" != "$FAKE_FAIL_ON"* ]] || exit 1
find_asset() { find "$FAKE_STORE" -mindepth 2 -name "$1" -type f; }
step() { # keep what a download by name gets after this change
  local d
  d="$FAKE_STEPS/$(printf %03d "$(find "$FAKE_STEPS" -mindepth 1 -maxdepth 1 | wc -l)")"
  mkdir "$d"
  find "$FAKE_STORE" -mindepth 2 -type f -exec ln {} "$d/" \;
}
case "$1 $2" in
  "api repos/o/r/releases/7/assets"*)
    find "$FAKE_STORE" -mindepth 2 -type f | awk -F/ '{ print $(NF - 1) "\t" $NF }' ;;
  "release upload")
    name="$(basename "$4")"
    if [ -n "$(find_asset "$name")" ]; then echo "asset under the same name already exists" >&2; exit 1; fi
    id=$(($(cat "$FAKE_STORE/next") + 1)); echo "$id" > "$FAKE_STORE/next"
    mkdir "$FAKE_STORE/$id"; cp "$4" "$FAKE_STORE/$id/$name"; step ;;
  "release delete-asset")
    f="$(find_asset "$4")"; [ -n "$f" ] || exit 1
    rm "$f"; step ;;
  "api repos/o/r/git/ref/tags/edge")
    # FAKE_REF_ERR: the existence check fails with this message.
    if [[ -n "${FAKE_REF_ERR:-}" ]]; then echo "gh: ${FAKE_REF_ERR}" >&2; exit 1; fi
    # --jq .object.sha: the sha the tag points at now (recreate_tag keeps it).
    if [[ "$*" == *--jq* ]]; then echo "${FAKE_OLD_SHA:-}"; fi ;;
  "api repos/o/r/compare/"*)
    # FAKE_COMPARE_COUNT: workflow files changed between the old and new sha.
    echo "${FAKE_COMPARE_COUNT-1}" ;;
  "api -X")
    if [[ "$4" == repos/o/r/releases/assets/* ]]; then
      id="${4##*/}"; new="${6#name=}"
      old="$(find "$FAKE_STORE/$id" -type f)"
      if [ "${FAKE_FAIL_RENAME:-}" = "${old##*/}>$new" ]; then echo "gh: Server Error (HTTP 502)" >&2; exit 1; fi
      [ "${old##*/}" != "$new" ] || exit 0
      if [ -n "$(find_asset "$new")" ]; then echo "gh: Validation Failed (HTTP 422) already_exists" >&2; exit 1; fi
      mv "$old" "$FAKE_STORE/$id/$new"; step; exit 0
    fi
    # FAKE_DELETE_ERR / FAKE_POST_ERR_SHA: DELETE of the ref fails; POST fails
    # only when it creates the ref at that sha (so a restore at another sha works).
    if [[ "$*" == *"-X DELETE"* && -n "${FAKE_DELETE_ERR:-}" ]]; then
      echo "gh: ${FAKE_DELETE_ERR}" >&2; exit 1
    fi
    if [[ "$*" == *"-X POST"* && -n "${FAKE_POST_ERR_SHA:-}" && "$*" == *"sha=${FAKE_POST_ERR_SHA}"* ]]; then
      echo "gh: Resource not accessible by integration (HTTP 403)" >&2; exit 1
    fi
    # FAKE_PATCH_ERR: PATCH of the tag ref fails with this message.
    if [[ "$*" == *"-X PATCH"* && -n "${FAKE_PATCH_ERR:-}" ]]; then
      echo "gh: ${FAKE_PATCH_ERR}" >&2; exit 1
    fi ;;
  "release view")
    [ "${FAKE_RELEASE_EXISTS:-0}" = 1 ] || exit 1
    if [[ "$*" == *apiUrl* ]]; then echo "https://api.github.com/repos/o/r/releases/7"; fi ;;
esac
exit 0
GH
# Virtual time: a retry's wait moves the clock instead of passing.
cat > "$T/bin/sleep" <<'SLEEP'
#!/usr/bin/env bash
[ -z "${FAKE_CLOCK:-}" ] || echo $(($(cat "$FAKE_CLOCK") + $1)) > "$FAKE_CLOCK"
SLEEP
chmod +x "$T/bin/gh" "$T/bin/sleep"
export FAKE_STORE="$T/store" FAKE_STEPS="$T/steps"

# Start from a release with these assets, each holding "old <name>".
seed() {
  local n i=100
  rm -rf "$FAKE_STORE" "$FAKE_STEPS"; mkdir -p "$FAKE_STORE" "$FAKE_STEPS"
  for n in "$@"; do i=$((i + 1)); mkdir "$FAKE_STORE/$i"; echo "old $n" > "$FAKE_STORE/$i/$n"; done
  echo "$i" > "$FAKE_STORE/next"
}
OLD="new.tar.gz new.tar.gz.sha256 other.tar.gz other.tar.gz.sha256 old.tar.gz"
# The assets now, as "<name>=<content>" lines.
state() { find "$FAKE_STORE" -mindepth 2 -type f | while read -r f; do echo "$(basename "$f")=$(cat "$f")"; done | LC_ALL=C sort; }

failures=0
check() { # label, condition (eval'd so a false condition cannot abort the run)
  if eval "$2"; then echo "ok: $1"; else echo "FAIL: $1" >&2; failures=$((failures + 1)); fi
}
run() {
  : > "$T/log"
  # shellcheck disable=SC2086  # a list of names
  [ -n "${KEEP_STORE:-}" ] || seed ${SEED-$OLD}
  set +e
  PATH="$T/bin:$PATH" FAKE_LOG="$T/log" GITHUB_REPOSITORY=o/r \
    bash "$SCRIPT" edge abc123 "Edge" "$T/notes.md" "$T/assets/new.tar.gz" "$T/assets/other.tar.gz" "$T/assets/new.tar.gz.sha256" "$T/assets/other.tar.gz.sha256" >/dev/null 2>&1
  RC=$?
  set -e
}
line_of() { grep -n -- "$1" "$T/log" | head -1 | cut -d: -f1; }

# Existing release: update in place, never delete the release.
FAKE_RELEASE_EXISTS=1 run
check "existing: succeeds" '[ "$RC" -eq 0 ]'
check "existing: never runs release delete" '! grep -q "^release delete " "$T/log"'
check "existing: never runs release create" '! grep -q "^release create" "$T/log"'
check "existing: stale asset removed" 'grep -q "^release delete-asset edge old.tar.gz --yes" "$T/log"'
NEW_STATE="$(printf '%s\n' new.tar.gz=a new.tar.gz.sha256=b other.tar.gz=c other.tar.gz.sha256=d | LC_ALL=C sort)"
check "existing: exactly the new build is left" '[ "$(state)" = "$NEW_STATE" ]'
check "existing: upload comes before the stale-asset removal" \
  '[ "$(line_of "release upload")" -lt "$(line_of "delete-asset")" ]'
check "existing: tag moved after assets" \
  '[ "$(line_of "delete-asset")" -lt "$(line_of "api -X PATCH repos/o/r/git/refs/tags/edge")" ]'
MARK="^release edit edge --title Publishing abc123$"
check "existing: marked as being published before any asset is touched" \
  '[ "$(line_of "$MARK")" -lt "$(grep -nE "^(release (upload|delete-asset)|api -X)" "$T/log" | head -1 | cut -d: -f1)" ]'
check "existing: the real title and notes are the last call, after the tag" \
  'tail -1 "$T/log" | grep -q "^release edit edge --title Edge --notes-file" && [ "$(grep -c "^release edit" "$T/log")" -eq 2 ]'

check "existing: every upload comes before the first rename" \
  '[ "$(grep -n "^release upload" "$T/log" | tail -1 | cut -d: -f1)" -lt "$(line_of "releases/assets/")" ]'
check "existing: uploads never replace a published name" \
  '[ "$(grep -c "^release upload" "$T/log")" -eq 4 ] && ! grep "^release upload" "$T/log" | grep -qv "/incoming-[^/]*$"'

# Upload fails: nothing else happens, the old release is untouched.
# shellcheck disable=SC2086  # a list of names
seed $OLD; OLD_STATE="$(state)"
FAKE_RELEASE_EXISTS=1 FAKE_FAIL_ON="release upload" run
check "failed upload: script fails" '[ "$RC" -ne 0 ]'
check "failed upload: no tag move, rename or delete" \
  '! grep -qE "^(api -X|release delete)" "$T/log"'
check "failed upload: stays marked as being published" \
  'grep -q "$MARK" "$T/log" && [ "$(grep -c "^release edit" "$T/log")" -eq 1 ]'
check "failed upload: old assets untouched" '[ "$(state)" = "$OLD_STATE" ]'
FAKE_RELEASE_EXISTS=1 FAKE_FAIL_ON="release edit" run
check "failed mark: script fails before it touches an asset or the tag" \
  '[ "$RC" -ne 0 ] && ! grep -qE "^(api -X|release upload|release delete)" "$T/log"'

# A rename that keeps failing: the pair gets its old files back, whichever of
# the four renames it was, and the next publish cleans up and succeeds.
for r in "other.tar.gz.sha256>outgoing-other.tar.gz.sha256" "other.tar.gz>outgoing-other.tar.gz" \
         "incoming-other.tar.gz>other.tar.gz" "incoming-other.tar.gz.sha256>other.tar.gz.sha256"; do
  FAKE_RELEASE_EXISTS=1 FAKE_FAIL_RENAME="$r" run
  check "failed rename $r: script fails, tag not moved, still marked" \
    '[ "$RC" -ne 0 ] && ! grep -q "refs/tags" "$T/log" && [ "$(grep -c "^release edit" "$T/log")" -eq 1 ]'
  check "failed rename $r: the old pair is back" \
    '[ "$(state | grep -c "^other.tar.gz\(.sha256\)\?=old other")" -eq 2 ]'
done
KEEP_STORE=1 FAKE_RELEASE_EXISTS=1 run
check "after a failed publish: the next one succeeds and leaves only the new build" \
  '[ "$RC" -eq 0 ] && [ "$(state)" = "$NEW_STATE" ]'

# What a download gets while the release is being replaced (BT-6849). The fake
# release holds two real builds; the publish is recorded as steps; install.sh
# runs against them with one step per second of its own virtual clock, so its
# waits (5, 10, 20 s) meet later steps. A real rename takes well under a second.
if command -v sha256sum >/dev/null 2>&1; then sum() { sha256sum "$1"; }; else sum() { shasum -a 256 "$1"; }; fi
mkdir -p "$T/build/beamtalk-edge/bin" "$T/dl"
for v in old new; do
  mkdir -p "$T/$v"
  printf '#!/bin/sh\necho %s\n' "$v" > "$T/build/beamtalk-edge/bin/beamtalk"
  chmod +x "$T/build/beamtalk-edge/bin/beamtalk"
  for p in linux-x86_64 macos-arm64; do
    tar -czf "$T/$v/beamtalk-edge-$p.tar.gz" -C "$T/build" beamtalk-edge
    sum "$T/$v/beamtalk-edge-$p.tar.gz" | awk -v n="beamtalk-edge-$p.tar.gz" '{print $1 "  " n}' \
      > "$T/$v/beamtalk-edge-$p.tar.gz.sha256"
  done
done
seed
i=0
for f in "$T"/old/*; do i=$((i + 1)); mkdir "$FAKE_STORE/$i"; cp "$f" "$FAKE_STORE/$i/"; done
echo "$i" > "$FAKE_STORE/next"
mkdir "$FAKE_STEPS/000"; cp "$T"/old/* "$FAKE_STEPS/000/"
: > "$T/log"
PATH="$T/bin:$PATH" FAKE_RELEASE_EXISTS=1 FAKE_LOG="$T/log" GITHUB_REPOSITORY=o/r \
  bash "$SCRIPT" edge abc123 "Edge" "$T/notes.md" "$T"/new/* >/dev/null
LAST=$(($(find "$FAKE_STEPS" -mindepth 1 -maxdepth 1 | wc -l) - 1))

mismatched=0 missing=0 worst=0
for p in linux-x86_64 macos-arm64; do
  a="beamtalk-edge-$p.tar.gz" gone=0
  for ((n = 0; n <= LAST; n++)); do
    d="$FAKE_STEPS/$(printf %03d "$n")"
    if [ -f "$d/$a" ] && [ -f "$d/$a.sha256" ]; then
      [ "$(sum "$d/$a" | awk '{print $1}')" = "$(awk '{print $1}' "$d/$a.sha256")" ] || mismatched=$((mismatched + 1))
    else
      gone=$((gone + 1)); missing=$((missing + 1))
    fi
  done
  [ "$gone" -le "$worst" ] || worst=$gone
done
check "steps: an archive never sits next to another build's checksum" '[ "$mismatched" -eq 0 ]'
check "steps: a pair is incomplete for three steps, all renames (was: two uploads)" '[ "$worst" -eq 3 ] && [ "$missing" -eq 6 ]'

# A download takes FAKE_TAKES steps, so an archive and its checksum can come
# from different sides of a swap.
cat > "$T/dl/curl" <<'CURL'
#!/usr/bin/env bash
while [ $# -gt 0 ]; do
  case "$1" in
    -o) out="$2"; shift 2 ;;
    --proto|--proto-redir|--connect-timeout|--speed-limit|--speed-time) shift 2 ;;
    -*) shift ;;
    *) url="$1"; shift ;;
  esac
done
now="$(cat "$FAKE_CLOCK")"
[ "$now" -le "$FAKE_LAST" ] || now="$FAKE_LAST"
src="$FAKE_STEPS/$(printf %03d "$now")/${url##*/}"
[ -f "$src" ] || exit 22
cp "$src" "$out"
echo $((now + FAKE_TAKES)) > "$FAKE_CLOCK"
CURL
printf '#!/bin/sh\n[ "$1" = -m ] && echo x86_64 || echo Linux\n' > "$T/dl/uname"
chmod +x "$T/dl/curl" "$T/dl/uname"
bad="" most=1
for takes in 0 1 2 4; do
  for ((n = 0; n <= LAST; n++)); do
    echo "$n" > "$T/clock"; rm -rf "$T/prefix"
    if PATH="$T/dl:$T/bin:$PATH" FAKE_CLOCK="$T/clock" FAKE_LAST="$LAST" FAKE_TAKES="$takes" \
         sh "$REPO_ROOT/scripts/install.sh" --edge --prefix "$T/prefix" > "$T/out" 2>&1 \
       && grep -q "Checksum verified" "$T/out" \
       && [ "$(awk '{print $1}' "$T/prefix/.beamtalk-build.sha256")" = \
            "$(awk '{print $1}' "$T/$("$T/prefix/bin/beamtalk")/beamtalk-edge-linux-x86_64.tar.gz.sha256")" ]; then
      tries=$(($(grep -c "Retrying in" "$T/out" || true) + 1))
      [ "$tries" -le "$most" ] || most=$tries
    else
      bad="$bad $n/$takes"
    fi
  done
done
check "install.sh --edge started at any step installs a matching pair${bad:+ (failed at step/takes:$bad)}" '[ -z "$bad" ]'
check "install.sh --edge needs at most one retry (most attempts: $most)" '[ "$most" -le 2 ]'

# Tag move (BT-5101): only a missing ref falls through to create.
FAKE_RELEASE_EXISTS=1 FAKE_REF_ERR="Not Found (HTTP 404)" run
check "missing ref: succeeds" '[ "$RC" -eq 0 ]'
check "missing ref: tag created with POST" 'grep -q "^api -X POST repos/o/r/git/refs .*refs/tags/edge" "$T/log"'
check "missing ref: no PATCH" '! grep -q "^api -X PATCH repos/o/r/git/refs" "$T/log"'
FAKE_RELEASE_EXISTS=1 FAKE_REF_ERR="Resource not accessible by integration (HTTP 403)" run
check "ref check failure: script fails" '[ "$RC" -ne 0 ]'
check "ref check failure: no POST fall-through" '! grep -q "^api -X POST" "$T/log"'
FAKE_RELEASE_EXISTS=1 FAKE_PATCH_ERR="Server Error (HTTP 500)" run
check "other PATCH failure: script fails" '[ "$RC" -ne 0 ]'
check "other PATCH failure: no delete or POST fall-through" '! grep -qE "^api -X (POST|DELETE)" "$T/log"'
check "other PATCH failure: release notes not edited, still marked" \
  'grep -q "$MARK" "$T/log" && [ "$(grep -c "^release edit" "$T/log")" -eq 1 ]'
ERR_OUT="$(FAKE_RELEASE_EXISTS=1 FAKE_PATCH_ERR="Server Error (HTTP 500)" PATH="$T/bin:$PATH" FAKE_LOG="$T/log2" GITHUB_REPOSITORY=o/r bash "$SCRIPT" edge abc "t" "$T/notes.md" "$T/assets/new.tar.gz" 2>&1 || true)"
check "other PATCH failure: own error reported" '[[ "$ERR_OUT" == *"Server Error"* ]]'

# BT-5742: GITHUB_TOKEN may not update a ref when workflow files changed since
# the last publish ("Resource not accessible by integration"). Only that
# refusal falls back to delete + create; the release is then still refreshed.
DENIED="Resource not accessible by integration (HTTP 403)"
FAKE_RELEASE_EXISTS=1 FAKE_PATCH_ERR="$DENIED" FAKE_OLD_SHA=old999 run
check "refused PATCH: recreated, script succeeds" '[ "$RC" -eq 0 ]'
check "refused PATCH: tag deleted then created at the new sha" \
  '[ "$(line_of "api -X PATCH repos/o/r/git/refs")" -lt "$(line_of "api -X DELETE repos/o/r/git/refs/tags/edge")" ] && [ "$(line_of "api -X DELETE")" -lt "$(line_of "api -X POST repos/o/r/git/refs -f ref=refs/tags/edge -f sha=abc123")" ]'
check "refused PATCH: published (not draft) right after the create, before assets are touched again" \
  '[ "$(line_of "sha=abc123")" -lt "$(line_of "release edit edge --draft=false --prerelease")" ]'
check "refused PATCH: release notes refreshed after" 'tail -1 "$T/log" | grep -q "^release edit edge --title Edge --notes-file"'
check "refused PATCH: release itself never deleted" '! grep -q "^release delete " "$T/log"'
FAKE_RELEASE_EXISTS=1 FAKE_PATCH_ERR="$DENIED" FAKE_OLD_SHA=old999 FAKE_POST_ERR_SHA=abc123 run
check "refused PATCH, create fails: script fails" '[ "$RC" -ne 0 ]'
check "refused PATCH, create fails: old tag put back" 'grep -q "^api -X POST repos/o/r/git/refs -f ref=refs/tags/edge -f sha=old999" "$T/log"'
check "refused PATCH, create fails: release left published after the restore" \
  '[ "$(line_of "sha=old999")" -lt "$(line_of "release edit edge --draft=false")" ] && [ "$(grep -c "^release edit" "$T/log")" -eq 2 ]'
FAKE_RELEASE_EXISTS=1 FAKE_PATCH_ERR="$DENIED" FAKE_OLD_SHA=old999 FAKE_DELETE_ERR="$DENIED" run
check "refused PATCH, delete fails: script fails without a POST" '[ "$RC" -ne 0 ] && ! grep -q "^api -X POST" "$T/log"'

# Not a workflow move, or the old sha is unknown: no delete, the PATCH error stands.
FAKE_RELEASE_EXISTS=1 FAKE_PATCH_ERR="$DENIED" FAKE_OLD_SHA=old999 FAKE_COMPARE_COUNT=0 run
check "refused PATCH, no workflow change: fails without delete" '[ "$RC" -ne 0 ] && ! grep -qE "^api -X (DELETE|POST)" "$T/log"'
FAKE_RELEASE_EXISTS=1 FAKE_PATCH_ERR="$DENIED" FAKE_OLD_SHA='' run
check "refused PATCH, old sha unknown: fails without delete" '[ "$RC" -ne 0 ] && ! grep -qE "^api -X (DELETE|POST)" "$T/log"'

# No release yet: tag placed, then the release created from it.
FAKE_RELEASE_EXISTS=0 run
check "absent: succeeds" '[ "$RC" -eq 0 ]'
check "absent: created with the target sha" 'grep -q "^release create edge .*--target abc123" "$T/log"'
check "absent: tag placed before create" '[ "$(line_of "api -X PATCH repos/o/r/git/refs")" -lt "$(line_of "release create")" ]'

# Missing asset is rejected before anything is called.
: > "$T/log"
set +e; PATH="$T/bin:$PATH" FAKE_LOG="$T/log" GITHUB_REPOSITORY=o/r bash "$SCRIPT" edge abc "t" "$T/notes.md" "$T/assets/missing" >/dev/null 2>&1; RC=$?; set -e
check "missing asset: rejected without calling gh" '[ "$RC" -ne 0 ] && [ ! -s "$T/log" ]'

[ "$failures" -eq 0 ] || { echo "$failures failure(s)" >&2; exit 1; }
echo "all publish-rolling-release tests passed"
