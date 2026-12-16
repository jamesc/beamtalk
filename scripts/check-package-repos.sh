#!/usr/bin/env bash
# Build the ten Beamtalk package repos with a given `beamtalk` binary and print
# every diagnostic, so a type-checker change shows what it does to real code
# (BT-6355). `beamtalk check` over stdlib/ and examples/ does not cover them.
#
#   scripts/check-package-repos.sh [BEAMTALK_BINARY [WORK_DIR]]
#
# Defaults: target/debug/beamtalk and $TMPDIR/beamtalk-package-repos. Each repo
# is cloned (or fast-forwarded) shallow into WORK_DIR and built with
# `beamtalk build`, which resolves its dependencies. Diagnostics go to
# WORK_DIR/out/<repo>.txt; the last lines summarise them as `<repo>: N
# diagnostics, exit M`. To compare two compilers run it twice with two binaries
# and two WORK_DIRs and `diff -r` the two `out/` directories.
set -u
BIN=$(realpath "${1:-target/debug/beamtalk}" 2>/dev/null)
[ -x "$BIN" ] || { echo "no beamtalk binary: ${1:-target/debug/beamtalk}"; exit 2; }
WORK=${2:-${TMPDIR:-/tmp}/beamtalk-package-repos}
REPOS=(agents announcements buccaneer catalina hpack http linear mint oauth yaml)
mkdir -p "$WORK/out"
status=0
for repo in "${REPOS[@]}"; do
  dir="$WORK/beamtalk-$repo"
  if [ -d "$dir/.git" ]; then
    git -C "$dir" pull -q --ff-only || echo "$repo: warning: could not fast-forward, building the cached checkout" >&2
  else
    GIT_LFS_SKIP_SMUDGE=1 git clone -q --depth 1 "https://github.com/jamesc/beamtalk-$repo" "$dir" || { echo "$repo: clone failed"; status=1; continue; }
  fi
  (cd "$dir" && "$BIN" build > "$WORK/out/$repo.txt" 2>&1)
  code=$?
  count=$(grep -Ec '^  (×|⚠)' "$WORK/out/$repo.txt" || true)
  echo "$repo: $count diagnostics, exit $code"
  [ "$code" -ne 0 ] && status=1
done
exit $status
