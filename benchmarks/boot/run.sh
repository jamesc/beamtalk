#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Cold-boot benchmark (ADR 0167 stage 2 gate): RUNS fresh nodes, each timing
# application:ensure_all_started(beamtalk_runtime) and, with BOOT_BENCH_LOAD set,
# the load of a package's compiled classes. Prints every run and the medians.
#
#   benchmarks/boot/run.sh [RUNS]
#   BOOT_BENCH_LOAD=dir1:dir2 benchmarks/boot/run.sh 9
#
# BEAMTALK selects the build (default: `beamtalk` on PATH, else dist/bin/beamtalk).
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
runs="${1:-9}"

if [[ -z "${BEAMTALK:-}" ]]; then
  if command -v beamtalk >/dev/null 2>&1; then BEAMTALK=beamtalk; else BEAMTALK="$repo/dist/bin/beamtalk"; fi
fi
sysroot="$("$BEAMTALK" --print-sysroot)"

paths=()
if [[ -d "$sysroot/lib/beamtalk/lib" ]]; then
  paths=("$sysroot"/lib/beamtalk/lib/*/ebin)
else
  rt="$(dirname "$sysroot")/runtime"
  paths=("$rt"/_build/default/lib/*/ebin "$rt/apps/beamtalk_stdlib/ebin")
fi

out="$(mktemp -d)"
trap 'rm -rf "$out"' EXIT
erlc -o "$out" "$here/boot_bench.erl"

echo "# boot bench: $("$BEAMTALK" --version), otp $(erl -noshell -eval 'io:format("~s",[erlang:system_info(otp_release)]),halt().'), $runs runs"
[[ -n "${BOOT_BENCH_LOAD:-}" ]] && echo "# loading: $BOOT_BENCH_LOAD"
printf 'start_ms\tclasses\tprocesses\tregistrar_ms\tload_ms\tloaded_modules\n'
results="$out/results.tsv"
for _ in $(seq "$runs"); do
  BEAMTALK_NO_FILE_LOG=1 erl -noshell -pa "${paths[@]}" "$out" -eval 'boot_bench:run().' | tail -1 | tee -a "$results"
done

median() { sort -n | awk '{a[NR]=$1} END {print (NR % 2 ? a[(NR+1)/2] : (a[NR/2] + a[NR/2+1]) / 2)}'; }
echo "median start_ms $(cut -f1 "$results" | median), registrar_ms $(cut -f4 "$results" | median), load_ms $(cut -f5 "$results" | median)"
