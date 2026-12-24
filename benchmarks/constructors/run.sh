#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Constructor and spawn sends, today and as ADR 0170 proposes (BT-7018).
#
#   benchmarks/constructors/run.sh [--layouts N] [ROUNDS [TEXT]]     only rows with TEXT in their label
#   ... | harness/summary.py                                   one table over the layouts
#
# BEAMTALK selects the compiler, as in benchmarks/dispatch-overhead/run.sh.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
# shellcheck source=../layouts.sh
source "$here/../layouts.sh"
parse_layouts "$@"
set -- ${ARGS[@]+"${ARGS[@]}"}
rounds="${1:-15}"
only="${2:+,\"$2\"}"

if [[ -z "${BEAMTALK:-}" ]]; then
  if command -v beamtalk >/dev/null 2>&1; then BEAMTALK=beamtalk; else BEAMTALK="$repo/dist/bin/beamtalk"; fi
fi
sysroot="$("$BEAMTALK" --print-sysroot)"
(cd "$here/beamtalk" && "$BEAMTALK" build --force --optimize >&2)

out="$here/harness/_build"
rm -rf "$out"
mkdir -p "$out"
erlc -o "$out" "$here"/harness/*.erl
python3 "$here/harness/rewrite.py" "$here/beamtalk/_build/dev/ebin" "$out/core"
erlc -o "$out" "$out"/core/*.core

if [[ -d "$sysroot/lib/beamtalk/lib" ]]; then
  libs=("$sysroot"/lib/beamtalk/lib/*/ebin)
else
  rt="$(dirname "$sysroot")/runtime"
  libs=("$rt"/_build/default/lib/*/ebin "$rt/apps/beamtalk_stdlib/ebin")
fi

export BEAMTALK_NO_FILE_LOG=1
echo "| send | ns, median | ns, best | reductions |"
echo "|---|--:|--:|--:|"
# The rewritten modules come last in -pa, so they are found first.
exec_erl_layouts "$out/layouts" -pa "${libs[@]}" "$here/beamtalk/_build/dev/ebin" "$out" \
  -eval "ctor_bench:time([\"$rounds\"$only]), halt()."
