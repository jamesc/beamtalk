#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Mixes of modules compiled before and after ADR 0170 in one running node.
#
#   compat.sh                     §3: the actor rewritten with thin spawn functions
#   AFTER=path/beamtalk compat.sh §1, §2: `after` is what that toolchain compiles (the prototype),
#                                 once on this toolchain's runtime and once on the other's
#
# Run run.sh with the same BEAMTALK first; it leaves the modules this script loads.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
if [[ -z "${BEAMTALK:-}" ]]; then
  if command -v beamtalk >/dev/null 2>&1; then BEAMTALK=beamtalk; else BEAMTALK="$repo/dist/bin/beamtalk"; fi
fi
# The code path of a toolchain's runtime and standard library.
libs_of() {
  local sysroot rt
  sysroot="$("$1" --print-sysroot)"
  if [[ -d "$sysroot/lib/beamtalk/lib" ]]; then
    echo "$sysroot"/lib/beamtalk/lib/*/ebin
  else
    rt="$(dirname "$sysroot")/runtime"
    echo "$rt"/_build/default/lib/*/ebin "$rt/apps/beamtalk_stdlib/ebin"
  fi
}

out="$here/harness/_build"
today="$out/today_ebin"
after="$out/after_ebin"
rm -rf "$today" "$after"
cp -r "$here/beamtalk/_build/dev/ebin" "$today"
erlc -o "$out" "$here"/harness/ctor_*.erl
export BEAMTALK_NO_FILE_LOG=1

mixes() { # BEAMTALK of the runtime
  # shellcheck disable=SC2046 # one word per directory; no spaces in a build path
  erl -noshell -pa $(libs_of "$1") "$today" "$out" \
    -eval "ctor_compat:run([\"$today\", \"$after\"]), halt()."
}

if [[ -n "${AFTER:-}" ]]; then
  (cd "$here/beamtalk" && "$AFTER" build --force --optimize >&2)
  mv "$here/beamtalk/_build/dev/ebin" "$after"
  cp -r "$today" "$here/beamtalk/_build/dev/ebin"
  echo "## runtime from before the change"
  mixes "$BEAMTALK"
  echo "## runtime after the change"
  mixes "$AFTER"
else
  # Only the actor differs; the other modules are today's.
  cp -r "$today" "$after"
  erlc -o "$after" "$out"/after/*.core
  mixes "$BEAMTALK"
fi
