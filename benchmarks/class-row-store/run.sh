#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
# Measurements behind ADR 0158. micro and ets_options need only OTP.
# bench_fetch needs `cd runtime && rebar3 compile` first and is skipped without it.
set -euo pipefail
cd "$(dirname "$0")"
out="$(mktemp -d)"
trap 'rm -rf "$out"' EXIT
erlc -o "$out" gs.erl
ERL_FLAGS="-pa $out" escript micro.escript
escript ets_options.escript
if ls ../../runtime/_build/*/lib/*/ebin >/dev/null 2>&1; then
    # the script compiles a renamed copy of the module into $TMPDIR
    TMPDIR="$out" escript "$(cd ../derived-cache && pwd)/bench_fetch.escript" 1000000
else
    echo "bench_fetch skipped: run 'cd runtime && rebar3 compile' first"
fi
