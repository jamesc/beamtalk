#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Self-test for lint-eunit-timeouts.escript (BT-6079): an unlisted raise fails, a stale
# entry fails, an exact entry passes, and comments, strings and timer messages are
# not counted. Runs the lint against a throwaway tree built from a fixture.
set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
lint="$here/lint-eunit-timeouts.escript"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp/runtime/apps/fixture/test"
cp "$here/fixtures/eunit-timeouts/raises_tests.erl" "$tmp/runtime/apps/fixture/test/"
path="runtime/apps/fixture/test/raises_tests.erl"

allow() { # allow <N-or-empty>: write an allowlist with N raises for the fixture
    : >"$tmp/allow.txt"
    if [ -n "$1" ]; then
        printf 'eunit-timeout\t%s\t%s raises: self-test\n' "$path" "$1" >"$tmp/allow.txt"
    fi
}
run() { escript "$lint" "$tmp" "$tmp/allow.txt" 2>&1; }
expect() { # expect <pass|fail> <description> [grep pattern]
    local want="$1" what="$2" pat="${3:-}" out rc=0
    out="$(run)" || rc=$?
    if [ "$want" = pass ] && [ "$rc" -ne 0 ]; then echo "FAIL: $what"; echo "$out"; exit 1; fi
    if [ "$want" = fail ] && [ "$rc" -eq 0 ]; then echo "FAIL: $what (lint passed)"; echo "$out"; exit 1; fi
    if [ -n "$pat" ] && ! grep -q "$pat" <<<"$out"; then echo "FAIL: $what (no '$pat')"; echo "$out"; exit 1; fi
    echo "ok: $what"
}

allow ""; expect fail "an unlisted raise fails" "lists 0"
allow 1;  expect fail "a new raise beyond the entry fails" "lists 1"
allow 2;  expect pass "an exact entry passes"
allow 3;  expect fail "a stale entry fails" "stale entry"
allow "";  printf 'eunit-timeout\t%s\t2 raises: x\neunit-timeout\truntime/apps/fixture/test/gone_tests.erl\t1 raise: y\n' "$path" >"$tmp/allow.txt"
expect fail "an entry for a missing module fails" "gone_tests"
printf 'eunit-timeout\t%s\t2 raises:\n' "$path" >"$tmp/allow.txt"
expect fail "an entry without a reason fails" "must start with"
echo "test-lint-eunit-timeouts: ok"
