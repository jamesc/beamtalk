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
