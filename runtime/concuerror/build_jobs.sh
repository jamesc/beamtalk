#!/bin/sh
# Build the target-3 scaffolding into $1: the real beamtalk_repl_jobs with its
# single unsupported process_info(Pid, parent) call routed through cc_shim.
set -e
OUT=$1; D=$(dirname "$0"); mkdir -p "$OUT"
sed 's/erlang:process_info(Pid, parent)/cc_shim:parent(Pid)/' \
  "$D/../apps/beamtalk_workspace/src/beamtalk_repl_jobs.erl" > "$OUT/beamtalk_repl_jobs.erl"
grep -q 'cc_shim:parent(Pid)' "$OUT/beamtalk_repl_jobs.erl" || {
    echo "build_jobs.sh: the process_info(Pid, parent) call is gone from beamtalk_repl_jobs.erl; update the sed" >&2
    exit 1
}
erlc -o "$OUT" "$D"/cc_jobs_tests.erl "$D"/stubs/*.erl "$OUT/beamtalk_repl_jobs.erl"
# BT-6416: the real stop/run modules, unchanged (-I finds beamtalk_runtime/include).
W="$D/../apps/beamtalk_workspace/src"
# Two edits to beamtalk_repl_test_stops: gen_server:call/3 uses monitor/3, which Concuerror does
# not support, so it goes to cc_shim:call/2; and the sweep timer, which re-arms itself while a
# stop is held and so is an infinite schedule, is dropped (expiry is checked on read, `live/2`).
sed -e 's/gen_server:call(Pid, Request, ?CALL_TIMEOUT_MS)/cc_shim:call(Pid, Request)/' \
    -e 's/erlang:send_after(Every, self(), sweep)/make_ref()/' \
  "$W/beamtalk_repl_test_stops.erl" > "$OUT/beamtalk_repl_test_stops.erl"
grep -q 'cc_shim:call(Pid, Request)' "$OUT/beamtalk_repl_test_stops.erl" &&
grep -q 'sweep := make_ref()' "$OUT/beamtalk_repl_test_stops.erl" || {
    echo "build_jobs.sh: the gen_server:call or the sweep send_after in beamtalk_repl_test_stops.erl is gone; update the sed" >&2
    exit 1
}
erlc -I "$D/../apps" -o "$OUT" "$D"/cc_stops_tests.erl "$OUT/beamtalk_repl_test_stops.erl" "$W/beamtalk_repl_test_runs.erl"
