#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# BT-6412: run the Concuerror schedule-exploration tests (`just concuerror`).
#
# Concuerror is a test-only tool, not a dependency of anything we build or ship: it is
# cloned at the commit below into runtime/_build/concuerror (git-ignored) and built there
# with the repo's own erl/make, once. It is not in rebar.config, so it adds nothing to the
# runtime's deps, rebar.lock or the OTP-window gate. Concuerror's escript runs on whatever
# `erl` is first on PATH, so the OTP is the one `.tool-versions` selects (28 at the pin);
# it was built and run on OTP 28 only, which is the pinned window's lower bound.
# Moving the pin: change CONCUERROR_REF, rerun, and check the state-space counts below.
#
# Usage: runtime/concuerror/run.sh
#
# This directory is deliberately not under runtime/test/: rebar3 compiles the root `test/`
# dir into every EUnit run, and the stubs here reuse production module names.
set -euo pipefail

CONCUERROR_REPO="https://github.com/parapluu/Concuerror"
CONCUERROR_REF="0cbd2fc2acd7e1e01dc92c41c303f7f37b13dcca"

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT="$(cd "$HERE/../.." && pwd)"
WORK="$ROOT/runtime/_build/concuerror"
SRC="$WORK/src"
EBIN="$WORK/ebin"
BIN="$SRC/bin/concuerror"

if [[ ! -x "$BIN" || "$(git -C "$SRC" rev-parse HEAD 2>/dev/null || true)" != "$CONCUERROR_REF" ]]; then
    echo "🔧 Building Concuerror $CONCUERROR_REF ..."
    rm -rf "$SRC"
    mkdir -p "$WORK"
    git init -q "$SRC"
    git -C "$SRC" fetch -q --depth 1 "$CONCUERROR_REPO" "$CONCUERROR_REF"
    git -C "$SRC" checkout -q FETCH_HEAD
    make -C "$SRC" >/dev/null
fi

EBIN_PG="$WORK/ebin_pg"
rm -rf "$EBIN" "$EBIN_PG"
"$HERE/build_jobs.sh" "$EBIN"
"$HERE/build_heir.sh" "$EBIN"
"$HERE/build_stop.sh" "$EBIN"
"$HERE/build_class.sh" "$EBIN"
"$HERE/build_pg.sh" "$EBIN_PG"

# Each test must explore its whole schedule space with no error. `killed` is the job or run being
# killed by the interrupt or cancel, and `stopped` the run that saw its stop; both are what the tests provoke, and `shutdown` and `boom` the exit reasons the stop tests (BT-6415) provoke on purpose. --depth_bound keeps a runaway
# test from running forever; the space is far inside it.
run() {
    local module=$1 test=$2 ebin=${3:-$EBIN}
    echo "🧪 Concuerror: $module:$test"
    local out rc=0
    out="$("$BIN" -pa "$ebin" -m "$module" -t "$test" --treat_as_normal killed --treat_as_normal stopped --treat_as_normal shutdown --treat_as_normal boom --depth_bound 500 2>&1 | tr '\r' '\n')" || rc=$?
    echo "$out" | grep -a "Summary" || true
    if [[ $rc -ne 0 ]] || ! echo "$out" | grep -aq "Exit status: ok"; then
        echo "❌ $module:$test: Concuerror found an error (see $WORK/concuerror_report.txt)" >&2
        exit 1
    fi
}

cd "$WORK"
run cc_jobs_tests interrupt_vs_finish
run cc_heir_tests claim_vs_death
run cc_heir_tests kill_while_claiming
run cc_heir_tests two_claimants
run cc_stops_tests cancel_vs_blocking_run
run cc_stops_tests cancel_vs_finishing_run
run cc_stop_tests stops_in_time
run cc_stop_tests ignores_until_deadline
run cc_stop_tests dies_on_its_own
run cc_class_tests define_vs_remove
run cc_class_tests define_vs_kill_during_start
run cc_class_tests define_vs_kill_of_loaded
for t in join_twice_leave_once join_once_leave_once member_dies_during_join_leave reader_during_changes; do
    run cc_pg_tests "$t" "$EBIN_PG"
done
echo "✅ Concuerror tests passed"
