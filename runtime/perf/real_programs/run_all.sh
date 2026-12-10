#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# BT-3695: build every workload and measure it. Run on an otherwise idle machine.
#   [ONLY="name ..."] [BEAMTALK_ACTOR_CELL_MODE=1] run_all.sh <beamtalk binary> <out dir> [reps=5] [ext dir holding beamtalk-exdura/ and beamtalk-symphony/]
# Per workload: <reps> unprofiled `wall` runs (median/min/max in summary.tsv), one cprof and one
# eprof run (ranking only: the profilers slow the run, so they are never mixed into wall numbers).
# Needs `cargo build --release`, `rebar3 compile` and `beamtalk build-stdlib` done first.
set -euo pipefail
BT=$(realpath "${1:?beamtalk binary}")
OUT=$(realpath -m "${2:?out dir}")
REPS=${3:-5}
EXT=${4:-}
HERE=$(cd "$(dirname "$0")" && pwd)
ROOT=$(cd "$HERE/../../.." && pwd)
LIB="$ROOT/runtime/_build/default/lib:$ROOT/runtime/apps"
mkdir -p "$OUT"
{
  echo "date: $(date -u +%FT%TZ)"
  echo "commit: $(git -C "$ROOT" rev-parse HEAD)"
  echo "cpus: $(nproc)"
  echo "uptime: $(uptime)"
  echo "otp: $(erl -noshell -eval 'io:format("~s",[erlang:system_info(otp_release)]),halt().')"
  echo "beamtalk: $("$BT" --version)"
} > "$OUT/env.txt"

# name | ebin dirs | class | iterations
WORKLOADS=()
add() { WORKLOADS+=("$1|$2|$3|$4"); }

for ex in bank chat-room otp-tree gof-patterns sicp; do
  e=$("$HERE/build.sh" "$BT" "$ROOT/examples/$ex" "$HERE/drivers/$ex/perf_driver.bt" "$OUT/ws/$ex" 2>/dev/null | tail -1)
  case $ex in
    bank) n=20000;; chat-room) n=2000;; otp-tree) n=100000;; gof-patterns) n=60000;; sicp) n=40;;
  esac
  add "$ex" "$e" PerfDriver "$n"
done

FILES="array_test.bt bag_test.bt collections_test.bt collection_max_min_test.bt collection_mutations_test.bt collection_protocol_test.bt dictionary_test.bt dictionary_threaded_fold_test.bt interval_test.bt queue_test.bt set_test.bt set_edge_cases_test.bt stream_collections_test.bt stream_test.bt default_sort_test.bt list_literals_test.bt list_pattern_test.bt regex_test.bt json_test.bt string_advanced_methods_test.bt"
# shellcheck disable=SC2086
e=$("$HERE/build_bunit.sh" "$BT" "$OUT/ws/bunit-collections" $FILES 2>/dev/null | tail -1)
add bunit-collections "$e" @bunit 100

if [ -n "$EXT" ]; then
  for pkg in exdura symphony; do
    mapfile -t dirs < <("$HERE/build_package_tests.sh" "$BT" "$EXT/beamtalk-$pkg" "$OUT/ws/$pkg" 2>/dev/null)
    e=$(IFS=:; echo "${dirs[*]}")
    add "$pkg-tests" "$e" @bunit 1
  done
fi

# ONLY="bank sicp" restricts the measured set (everything is still built).
# BEAMTALK_ACTOR_CELL_MODE=1 in the environment builds every workload with cell-mode actor
# methods (ADR 0156), which is what BT-5949 makes the default.
printf 'workload\titers\twall_ms_runs\tmedian_ms\tmin_ms\tmax_ms\treductions\tgcs\n' > "$OUT/summary.tsv"
for w in "${WORKLOADS[@]}"; do
  IFS='|' read -r name ebin class iters <<< "$w"
  if [ -n "${ONLY:-}" ] && ! [[ " $ONLY " == *" $name "* ]]; then continue; fi
  echo ">> $name ($class x $iters)" >&2
  : > "$OUT/$name.wall"
  for i in $(seq "$REPS"); do
    escript "$HERE/profile.escript" wall "$LIB" "$ebin" "$class" "$iters" 2>/dev/null | grep '^RESULT' >> "$OUT/$name.wall"
  done
  python3 -I - "$name" "$iters" "$OUT/$name.wall" >> "$OUT/summary.tsv" <<'PY'
import re, statistics, sys
name, iters, path = sys.argv[1:4]
rows = [dict(kv.split("=", 1) for kv in l.split()[1:]) for l in open(path)]
w = [float(r["wall_ms"]) for r in rows]
print("\t".join([name, iters, ",".join(f"{x:.0f}" for x in w), f"{statistics.median(w):.0f}", f"{min(w):.0f}", f"{max(w):.0f}",
                rows[0]["reductions"], rows[0]["gcs"]]))
PY
  # profiles run on fewer iterations for the slow eprof; same workload shape
  pi=$iters
  [ "$class" = "PerfDriver" ] && pi=$(( iters / 4 > 0 ? iters / 4 : 1 ))
  escript "$HERE/profile.escript" cprof "$LIB" "$ebin" "$class" "$pi" "$OUT/$name.cprof" >/dev/null 2>&1 || echo "cprof failed: $name" >&2
  escript "$HERE/profile.escript" eprof "$LIB" "$ebin" "$class" "$pi" "$OUT/$name.eprof" >/dev/null 2>&1 || echo "eprof failed: $name" >&2
done
echo "done: $OUT/summary.tsv" >&2
