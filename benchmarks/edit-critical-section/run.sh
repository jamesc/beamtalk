#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
# ADR 0157 A2 gate (BT-5929). Needs `just build` (Erlang runtime, stdlib) and a
# compiler port: `cargo build --release -p beamtalk-compiler-port`.
# Usage: run.sh [runs-per-load (default 5)]  -> results in $OUT (default: a temp dir)
set -euo pipefail
cd "$(dirname "$0")/../.."
root="$PWD"
runs="${1:-5}"
out="${OUT:-$(mktemp -d)}"
export ERL_LIBS="$root/runtime/_build/default/lib"
export ERL_FLAGS="-pa $root/runtime/apps/beamtalk_stdlib/ebin"
export BEAMTALK_COMPILER_PORT_BIN="${BEAMTALK_COMPILER_PORT_BIN:-$root/target/release/beamtalk-compiler-port}"
export BENCH_TMP="$out"
bench=benchmarks/edit-critical-section/edit_bench.escript
{ echo "date: $(date -u +%FT%TZ)  commit: $(git rev-parse --short HEAD)"; echo "cpus: $(nproc)"; uname -a; } > "$out/env.txt"
for load in moderate saturated; do
    sleep_ms=1; [ "$load" = saturated ] && sleep_ms=0
    for i in $(seq 1 "$runs"); do
        escript "$bench" run "$out/$load-$i.terms" gen_sleep="$sleep_ms" >"$out/$load-$i.log" 2>&1
        echo "$load run $i done"
    done
    escript "$bench" report "$out"/"$load"-*.terms | tee "$out/report-$load.txt"
done
echo "results in $out"
