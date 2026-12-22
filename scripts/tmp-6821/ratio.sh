#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
# TEMPORARY (BT-6821). Usage: ratio.sh BEAMTALK REPS
set -euo pipefail
bt="$1"; root="$(cd "$(dirname "$0")/../.." && pwd)"; t="$(mktemp -d)"
cp -R "$root/runtime/perf/super_send_bench" "$t/b"; mkdir -p "$t/b/src" "$t/pa"; rm "$t/b/test/"*
cp "$root"/stdlib/test/fixtures/Bt6570Super{Base,Mid,Sub}.bt "$t/b/src/"
cp "$root/scripts/tmp-6821/ratio_test.bt" "$t/b/test/super_send_probe_test.bt"
sed 's/^-module(beamtalk_dispatch)/-module(bt6821_dispatch)/' "$root/runtime/apps/beamtalk_runtime/src/beamtalk_dispatch.erl" > "$t/bt6821_dispatch.erl"
cd "$t"
ERL_LIBS="$root/runtime/apps" erlc +export_all +nowarn_export_all -I "$root/runtime/apps/beamtalk_runtime/include" -I "$root/runtime/apps/beamtalk_runtime/src" -I "$root/runtime/apps" -o pa bt6821_dispatch.erl
erlc -o pa "$root/scripts/tmp-6821/bt6821_probe.erl"
cd b
for i in $(seq "$2"); do for f in "+S 1" ""; do echo "-- run $i flags '$f'" >> probe.out; ERL_FLAGS="$f -pa $t/pa" "$bt" test > log 2>&1 || cat log; done; done; cat probe.out
