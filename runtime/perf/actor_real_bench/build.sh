#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# BT-5918: build the benchmark actors, then derive the lowered variants.
#   build.sh <beamtalk binary> <out dir>
# Writes <out dir>/*.beam: each actor as compiled (sq) and, per actor, _ctl (rename only),
# _o1 (Option 1, inline cell) and _o2 (Option 2, syntactic regions) from
# runtime/perf/lower_actor_state.py. Then:
#   escript runtime/perf/bench_actor_real.escript <runtime lib dir> <out dir> 5 50000 1500 6 gate1 selfsend orch eventstore
set -euo pipefail
BT=${1:?beamtalk binary}
OUT=$(realpath -m "${2:?out dir}")
HERE=$(cd "$(dirname "$0")" && pwd)
mkdir -p "$OUT/core"
(cd "$HERE" && BEAMTALK_CORE_SNAPSHOT_DIR="$OUT/core" "$BT" build --force --optimize)
cp "$HERE"/_build/dev/ebin/*.beam "$OUT/"
for core in "$HERE"/_build/dev/ebin/bt@rb@*.core; do
  base=$(basename "$core" .core)
  for v in ctl o1 o2; do
    python3 -I "$HERE/../lower_actor_state.py" "$core" "$v" "_$v" "$OUT/core/${base}_$v.core"
    erlc +from_core -o "$OUT" "$OUT/core/${base}_$v.core"
  done
done
