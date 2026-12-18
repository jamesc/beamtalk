#!/bin/sh
# Build the BT-6417 scaffolding into $1: the real beamtalk_ets_heir (a copy whose one
# gen_server:call is routed through cc_call_shim: Concuerror does not support the
# erlang:monitor/3 that OTP 28's gen:call uses) and the real beamtalk_call_failure.
# NOLOGGER turns the heir's ?LOG_DEBUG calls into no-ops: the logger is not under test.
set -e
OUT=$1; D=$(dirname "$0"); S="$D/../apps/beamtalk_runtime"
mkdir -p "$OUT"
sed 's/gen_server:call(?MODULE, {reclaim, Table})/cc_call_shim:call(?MODULE, {reclaim, Table})/' \
  "$S/src/beamtalk_ets_heir.erl" > "$OUT/beamtalk_ets_heir.erl"
grep -q 'cc_call_shim:call(?MODULE, {reclaim, Table})' "$OUT/beamtalk_ets_heir.erl" || {
    echo "build_heir.sh: the reclaim gen_server:call is gone from beamtalk_ets_heir.erl; update the sed" >&2
    exit 1
}
erlc -DNOLOGGER -I "$S/include" -I "$S/.." -o "$OUT" \
  "$OUT/beamtalk_ets_heir.erl" "$S/src/beamtalk_call_failure.erl" \
  "$D"/cc_heir_tests.erl "$D/stubs/beamtalk_logging_config.erl" "$D/stubs/cc_call_shim.erl"
