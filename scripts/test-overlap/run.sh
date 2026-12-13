#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Cross-layer test overlap report (BT-6068). See scripts/test-overlap/README.md.
#
# Usage: scripts/test-overlap/run.sh <step>...
#
#   prepare     compile the BUnit suite into a kept build dir and the EUnit
#               test profile (runs each suite once, uninstrumented)
#   footprints  per-test footprints over the slice, EUnit and BUnit
#   layers      suite-level slice lines for the bootstrap .btscript suite and
#               the REPL-protocol suite, from their existing cover hooks
#   mutate      mutation run over the slice, against both layers
#   report      write report.md in the output dir from what is there
#   all         prepare footprints layers mutate report
#
# Needs a built tree first: `just build build-stdlib`.
#
# Environment:
#   OVERLAP_OUT         output dir                (default target/test-overlap)
#   OVERLAP_COVER_MODS  Erlang modules to line-cover and mutate
#   OVERLAP_COUNT_MODS  compiled class modules to call-count
#
# This is a research tool. It is not run by `just ci` or any PR workflow, and
# it changes no test.

set -euo pipefail

REPO="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
HERE="$REPO/scripts/test-overlap"
OUT="${OVERLAP_OUT:-$REPO/target/test-overlap}"
COVER_MODS="${OVERLAP_COVER_MODS:-beamtalk_list,beamtalk_map,beamtalk_repl_ops_actors}"
COUNT_MODS="${OVERLAP_COUNT_MODS:-bt@stdlib@list,bt@stdlib@dictionary}"
BEAMTALK="$REPO/target/debug/beamtalk"
RUNTIME="$REPO/runtime"
BUNIT_BUILD="$OUT/bunit-build"
DRIVER_EBIN="$OUT/driver-ebin"

# A looping mutant must not take the machine down: cap every process heap
# (words) and kill the offender instead of the node.
ERL_LIMITS=(+hmax 250000000 +hmaxk true +hmaxel false)

# `just test-overlap` passes the Justfile's test_epmd_port; this default is
# only for running the script directly.
export ERL_EPMD_PORT="${ERL_EPMD_PORT:-4373}"
export BEAMTALK_NO_FILE_LOG=1 BEAMTALK_NO_FOREGROUND_PRUNE=1

log() { printf '== %s\n' "$*" >&2; }

compile_driver() {
    mkdir -p "$DRIVER_EBIN"
    erlc -Werror -o "$DRIVER_EBIN" "$HERE/overlap_driver.erl"
}

pa_dirs() { for d in "$@"; do [ -d "$d" ] && printf -- '-pa\n%s\n' "$d"; done; }

# Code path of `beamtalk test`: the kept build dir, then the runtime apps.
bunit_erl() {
    local -a pa
    mapfile -t pa < <(pa_dirs "$BUNIT_BUILD" "$RUNTIME"/_build/default/lib/*/ebin \
        "$RUNTIME/apps/beamtalk_stdlib/ebin" "$DRIVER_EBIN")
    (cd "$REPO/stdlib" && erl -noshell "${ERL_LIMITS[@]}" "${pa[@]}" \
        -run overlap_driver main -extra "$@")
}

# Code path of `rebar3 eunit`: the test profile's apps and their test dirs.
eunit_erl() {
    local -a pa
    mapfile -t pa < <(pa_dirs "$RUNTIME"/_build/test/lib/*/ebin \
        "$RUNTIME"/_build/test/lib/beamtalk_*/test \
        "$RUNTIME/apps/beamtalk_stdlib/ebin" "$DRIVER_EBIN")
    (cd "$RUNTIME" && erl -noshell "${ERL_LIMITS[@]}" "${pa[@]}" \
        -config apps/beamtalk_runtime/test/sys.config \
        -run overlap_driver main -extra "$@")
}

existing_dirs() { for d in "$@"; do [ -d "$d" ] && printf '%s\n' "$d"; done; }

step_prepare() {
    [ -x "$BEAMTALK" ] || { echo "missing $BEAMTALK: run 'just build build-stdlib' first" >&2; exit 1; }
    mkdir -p "$OUT"
    log "BUnit: compiling the suite into $BUNIT_BUILD (runs it once)"
    rm -rf "$BUNIT_BUILD"
    (cd "$REPO/stdlib" && BEAMTALK_CORE_SNAPSHOT_DIR="$BUNIT_BUILD" \
        "$BEAMTALK" test --warnings-as-errors --quiet) | tail -2
    log "EUnit: compiling the test profile (runs both passes once)"
    (cd "$RUNTIME" && rebar3 eunit --cover=false | tail -2 &&
        rebar3 eunit --cover=false --dir=apps/beamtalk_stdlib/test | tail -2)
}

step_footprints() {
    compile_driver
    log "BUnit footprints"
    bunit_erl bunit "$OUT/footprints-bunit.jsonl" "$COVER_MODS" "$COUNT_MODS" \
        "$BUNIT_BUILD/bunit_load_modules.terms" "$BUNIT_BUILD/bunit_test_classes.terms"
    log "EUnit footprints"
    local -a dirs
    mapfile -t dirs < <(existing_dirs "$RUNTIME"/_build/test/lib/beamtalk_*/ebin \
        "$RUNTIME"/_build/test/lib/beamtalk_*/test)
    eunit_erl eunit "$OUT/footprints-eunit.jsonl" "$COVER_MODS" "$COUNT_MODS" "${dirs[@]}"
}

# The bootstrap .btscript suite and the REPL-protocol suite have no per-test
# hook, only the suite-level coverdata their existing *_COVER switches write.
step_layers() {
    local cover="$RUNTIME/_build/test/cover"
    mkdir -p "$cover"
    rm -f "$cover"/stdlib.coverdata "$cover"/e2e*.coverdata
    log "bootstrap .btscript suite with STDLIB_COVER"
    (cd "$REPO/stdlib" && STDLIB_COVER=1 "$BEAMTALK" test-stdlib --warnings-as-errors \
        --quiet bootstrap-test) || true
    escript "$HERE/coverdata_lines.escript" stdlib-script "$COVER_MODS" \
        "$OUT/footprints-stdlib-script.jsonl" "$cover/stdlib.coverdata" >/dev/null
    log "REPL-protocol suite with E2E_COVER"
    (cd "$REPO" && E2E_COVER=1 cargo test --test repl_protocol -- --ignored) || true
    escript "$HERE/coverdata_lines.escript" repl-protocol "$COVER_MODS" \
        "$OUT/footprints-repl-protocol.jsonl" "$cover"/e2e*.coverdata >/dev/null
}

step_mutate() {
    compile_driver
    # Core Erlang of the stdlib classes, without touching the built ebin.
    log "stdlib .core snapshot"
    (cd "$REPO" && BEAMTALK_CORE_SNAPSHOT_ONLY=1 BEAMTALK_CORE_SNAPSHOT_DIR="$OUT/stdlib-core" \
        "$BEAMTALK" build-stdlib --quiet)
    cat "$OUT"/footprints-eunit.jsonl "$OUT"/footprints-bunit.jsonl >"$OUT/footprints-merged.tmp"
    log "mutants against BUnit"
    bunit_erl mutate-bunit "$OUT/mutants-bunit.jsonl" "$OUT/footprints-merged.tmp" "$COVER_MODS" \
        "$COUNT_MODS" "$OUT/stdlib-core" \
        "$BUNIT_BUILD/bunit_load_modules.terms" "$BUNIT_BUILD/bunit_test_classes.terms"
    log "mutants against EUnit"
    eunit_erl mutate-eunit "$OUT/mutants-eunit.jsonl" "$OUT/footprints-merged.tmp" "$COVER_MODS" \
        "$COUNT_MODS" "$OUT/stdlib-core"
    rm -f "$OUT/footprints-merged.tmp"
}

step_report() {
    python3 "$HERE/report.py" "$OUT" --repo "$REPO" >"$OUT/report.md"
    log "report written to $OUT/report.md"
}

[ $# -gt 0 ] || { sed -n '5,27p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'; exit 2; }
for step in "$@"; do
    case "$step" in
        prepare) step_prepare ;;
        footprints) step_footprints ;;
        layers) step_layers ;;
        mutate) step_mutate ;;
        report) step_report ;;
        all) step_prepare; step_footprints; step_layers; step_mutate; step_report ;;
        *) echo "unknown step: $step" >&2; exit 2 ;;
    esac
done
