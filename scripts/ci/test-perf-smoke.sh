#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Perf-script smoke (BT-5059): tiny iteration counts.
# Body of the Justfile recipe `test-perf-smoke` (BT-6048); the Justfile line only dispatches here.
# Run from the repository root (the recipe's working directory).
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../.."
root="$(pwd)"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
echo "🧪 Perf-script smoke (tiny iteration counts)..."
cp -R "$root/runtime/perf/self_send_bench" "$tmp/bench"
(cd "$tmp/bench" && "$root/target/debug/beamtalk" build >/dev/null)
export ERL_FLAGS="+S 1 -pa $root/runtime/_build/default/lib/beamtalk_runtime/ebin -pa $root/runtime/apps/beamtalk_stdlib/ebin"
TMPDIR="$tmp" escript "$root/runtime/perf/bench_adr0137_gates.escript" "$tmp/bench" 3 200 >/dev/null
escript "$root/runtime/perf/bench_telemetry_facade.escript" 3 2000 >/dev/null
escript "$root/runtime/perf/bench_actor_state_home.escript" "$root/runtime/_build/default/lib/beamtalk_runtime/ebin" 2 200 >/dev/null
erlc -I "$root/runtime/apps" -o "$tmp" "$root/runtime/perf/bench_block_threading.erl"
escript "$root/runtime/perf/bench_loop_modes.escript" "$tmp" 1 >/dev/null
# BT-6596: the timing ratio of a super send to a cached read (3x bound). Real counts, not tiny ones: the
# ratio check lives here, off the default BUnit suite, because it is wall-clock.
# The fixtures are the ones stdlib/test/super_send_cost_test.bt uses, copied not duplicated.
cp -R "$root/runtime/perf/super_send_bench" "$tmp/super_bench"
mkdir -p "$tmp/super_bench/src"
cp "$root"/stdlib/test/fixtures/Bt6570Super{Base,Mid,Sub}.bt "$tmp/super_bench/src/"
(cd "$tmp/super_bench" && "$root/target/debug/beamtalk" test)
echo "✅ Perf-script smoke complete"
