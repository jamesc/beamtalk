#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Mixes of modules compiled before and after ADR 0170 in one running node.
# Run run.sh first; it leaves the modules this script loads.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
if [[ -z "${BEAMTALK:-}" ]]; then
  if command -v beamtalk >/dev/null 2>&1; then BEAMTALK=beamtalk; else BEAMTALK="$repo/dist/bin/beamtalk"; fi
fi
sysroot="$("$BEAMTALK" --print-sysroot)"
if [[ -d "$sysroot/lib/beamtalk/lib" ]]; then
  libs=("$sysroot"/lib/beamtalk/lib/*/ebin)
else
  rt="$(dirname "$sysroot")/runtime"
  libs=("$rt"/_build/default/lib/*/ebin "$rt/apps/beamtalk_stdlib/ebin")
fi
out="$here/harness/_build"
today="$here/beamtalk/_build/dev/ebin"
mkdir -p "$out/after_ebin"
erlc -o "$out/after_ebin" "$out"/after/*.core

# Today's runtime, with the ADR's new runtime functions beside it (ctor_proto).
erlc -o "$out" "$here"/harness/ctor_*.erl
export BEAMTALK_NO_FILE_LOG=1
erl -noshell -pa "${libs[@]}" "$today" "$out" \
  -eval "ctor_compat:run([\"$today\", \"$out/after_ebin\"]), halt()."
