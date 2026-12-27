#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Test (BT-7246): scripts/check-tools.sh names every missing tool in one run, each with the
# command for the system it runs on, and passes when all are there. PATH holds stubs only.
#
# Usage: scripts/ci/test-check-tools.sh

set -uo pipefail

SCRIPT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)/check-tools.sh"
BASH_BIN="$(command -v bash)"
T="$(mktemp -d)"
trap 'rm -rf "$T"' EXIT
failures=0

TOOLS="git cargo rustc cargo-clippy rustfmt cargo-nextest erl escript rebar3 mix node npm jq"

stub() { printf '#!/bin/sh\n%s\n' "$2" > "$BIN/$1"; chmod +x "$BIN/$1"; }

fresh() { # case name, system: a PATH where nothing is missing
  BIN="$T/$1"
  mkdir -p "$BIN"
  stub uname "echo $2"
  stub python3 'exit 0'
  ln -s "$(command -v readlink)" "$BIN/readlink"
  for t in $TOOLS; do stub "$t" 'exit 0'; done
}

run() { OUT="$(PATH="$BIN" "$BASH_BIN" "$SCRIPT" 2>&1)"; RC=$?; }

ok() { echo "ok: $1"; }
bad() { printf 'FAIL: %s\n%s\n' "$1" "$OUT" >&2; failures=$((failures + 1)); }
expect_rc() { if [ "$RC" -eq "$2" ]; then ok "$1"; else bad "$1 (exit $RC)"; fi; }
expect() { case "$OUT" in *"$2"*) ok "$1" ;; *) bad "$1" ;; esac; }
expect_lines() { if [ "$(grep -c '^❌' <<<"$OUT")" -eq "$2" ]; then ok "$1"; else bad "$1"; fi; }

fresh complete Darwin; run
expect_rc "all there: passes" 0
expect "all there: says so" "All required tools found"

fresh two Darwin; rm "$BIN/jq" "$BIN/cargo-nextest"; run
expect_rc "two missing: fails" 1
expect_lines "two missing: both in one run" 2
expect "macOS: the brew command for jq" "jq is missing: brew install jq"
expect "macOS: the brew command for cargo-nextest" "brew install cargo-nextest"

fresh linux Linux; rm "$BIN/jq"; run
expect "Linux: the apt command" "sudo apt-get install jq"

fresh none Darwin; for t in $TOOLS python3; do rm "$BIN/$t"; done; run
# shellcheck disable=SC2086  # one word per tool
expect_lines "nothing there: every tool is named" "$(($(set -- $TOOLS; echo $#) + 1))"

fresh yaml Darwin; stub python3 'case "$*" in *yaml*) exit 1 ;; esac'; run
expect_rc "no PyYAML: fails" 1
expect "no PyYAML: the pip command" "pip install --user --break-system-packages pyyaml"

fresh oldpy Darwin; stub python3 'case "$*" in *tomllib*) exit 1 ;; --version) echo Python 3.9.6 ;; esac'; run
expect "Python too old: names the version found" "older than 3.11 (Python 3.9.6"
expect_lines "Python too old: one finding, not a second for PyYAML" 1

fresh shim Darwin; mkdir -p "$T/mise/shims"; mv "$BIN/mix" "$T/mise/shims/mix"
ln -s "$T/mise/shims/mix" "$BIN/mix"; stub mise 'exit 1'
printf '#!/bin/sh\nexit 1\n' > "$T/mise/shims/mix"; run
expect "a mise shim that can't run here" "mise trust && mise install"
stub mise 'exit 0'; run
expect_rc "a mise shim that runs" 0
stub mise 'exit 1'; printf '#!/bin/sh\nexit 0\n' > "$T/mise/shims/mix"; run
expect_rc "a shim of a tool no config names, which runs the system's" 0

# As in a service: the shims are on PATH, mise is not. The shim is a link to mise.
fresh service Darwin; mkdir -p "$T/service/mise/shims" "$T/home"; rm "$BIN/mix"
printf '#!/bin/sh\nexit 0\n' > "$T/home/mise"; chmod +x "$T/home/mise"
ln -s "$T/home/mise" "$BIN/mise/shims/mix"
OUT="$(PATH="$BIN:$BIN/mise/shims" "$BASH_BIN" "$SCRIPT" 2>&1)"; RC=$?
expect_rc "a shim that runs, without mise on PATH" 0
printf '#!/bin/sh\nexit 1\n' > "$T/home/mise"
OUT="$(PATH="$BIN:$BIN/mise/shims" "$BASH_BIN" "$SCRIPT" 2>&1)"; RC=$?
expect "a shim that can't run, without mise on PATH" "mise can't run mix"

fresh pyshim Darwin; mv "$BIN/python3" "$T/mise/shims/python3"; stub mise 'exit 1'
ln -s "$T/mise/shims/python3" "$BIN/python3"
printf '#!/bin/sh\nexit 1\n' > "$T/mise/shims/python3"; run
expect "python3 as a mise shim that can't run here" "mise can't run python3"
expect_lines "python3 as a mise shim: one finding, not a second about its version" 1

if [ "$failures" -ne 0 ]; then echo "$failures failed" >&2; exit 1; fi
echo "✅ check-tools.sh names all that is missing"
