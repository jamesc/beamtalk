#!/bin/sh
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
# Build the BT-6415 scaffolding into $1: the real beamtalk_stop with its one
# sys:terminate/3 call routed through cc_sys (Concuerror cannot run the real one).
set -e
OUT=$1; D=$(dirname "$0")
sed 's/sys:terminate(Pid, Reason, Timeout)/cc_sys:terminate(Pid, Reason, Timeout)/' \
  "$D/../apps/beamtalk_runtime/src/beamtalk_stop.erl" > "$OUT/beamtalk_stop.erl"
grep -q 'cc_sys:terminate(Pid, Reason, Timeout)' "$OUT/beamtalk_stop.erl" || {
    echo "build_stop.sh: the sys:terminate(Pid, Reason, Timeout) call is gone from beamtalk_stop.erl; update the sed" >&2
    exit 1
}
erlc -o "$OUT" "$D"/cc_stop_tests.erl "$D"/stubs/cc_sys.erl "$OUT/beamtalk_stop.erl"
