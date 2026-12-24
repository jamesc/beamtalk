#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# What a user waits for when a one-line Beamtalk escript runs, next to a plain Erlang
# one that prints the same line (BT-7054). PAIRS runs of both, taking turns. The report
# has the form of vs-elixir's, one per pair, so scripts/ci/vs_elixir_nightly.py reads it:
# the "Elixir" side is the Erlang escript, and an operation is one run of the program.
#
#   benchmarks/boot/escript.sh [PAIRS]
#
# BEAMTALK selects the build (default: `beamtalk` on PATH, else dist/bin/beamtalk).
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
pairs="${1:-9}"

if [[ -z "${BEAMTALK:-}" ]]; then
  if command -v beamtalk >/dev/null 2>&1; then BEAMTALK=beamtalk; else BEAMTALK="$repo/dist/bin/beamtalk"; fi
fi

out="$(mktemp -d)"
trap 'rm -rf "$out"' EXIT
(cd "$here/hello" && "$BEAMTALK" build --escript --optimize --entry "Hello run" -o "$out/beamtalk" >&2)
cat >"$out/erlang_hello.erl" <<'ERL'
-module(erlang_hello).
-export([main/1]).
main(_) -> io:put_chars("hello\n").
ERL
(cd "$out" && erlc erlang_hello.erl && erl -noshell -eval '
  {ok, Beam} = file:read_file("erlang_hello.beam"),
  ok = escript:create("erlang", [shebang, {emu_args, "-escript main erlang_hello"},
                                 {archive, [{"erlang_hello.beam", Beam}], []}]),
  halt().' && chmod +x erlang)

# One run, in ns. A program that fails or prints something else is no measurement.
run_ns() {
  local begin end
  begin="$(date +%s%N)"
  [[ "$("$out/$1" </dev/null)" == hello ]] || { echo "error: the $1 escript did not print hello" >&2; exit 1; }
  end="$(date +%s%N)"
  echo $((end - begin))
}

run_ns beamtalk >/dev/null
run_ns erlang >/dev/null
for i in $(seq "$pairs"); do
  bt="$(run_ns beamtalk)"
  erl="$(run_ns erlang)"
  echo "# layout $i/$pairs"
  echo "## Results"
  echo
  echo "| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words |"
  echo "|---|---|--:|--:|--:|--:|--:|--:|"
  echo "| start | run a one-line escript / the same in Erlang | $bt | 0 | 0 | $erl | 0 | 0 |"
done
