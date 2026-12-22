# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
# shellcheck shell=bash
#
# Code layouts for a benchmark run, sourced by the run.sh scripts beside it
# (BT-6669). Where the JIT happens to place a module's machine code moves a
# timing by tens of percent with no change to the code (BT-6661), and repeating
# one build only repeats its one layout. So a run can time the same build under
# several layouts: each loads an unrelated module of N trivial functions before
# anything else (`-s padN start`), which shifts every module loaded after it.
# The method and pad sizes are beamtalk-examples' `bench/bench.py --layouts`.
#
#   parse_layouts "$@"            take `--layouts N` out of the arguments;
#                                 sets LAYOUTS (default 1) and ARGS (the rest)
#   exec_erl_layouts DIR ERL...   run `erl -noshell ERL...` once per layout,
#                                 compiling the pads into DIR. With one layout
#                                 it is a plain `exec erl`.
#
# Each of several layouts is preceded by a `# layout i/N (pad P)` line on
# stdout, which scripts/ci/vs_elixir_nightly.py splits the report on.

# "none" is the layout a run without pads measures.
LAYOUT_PADS=(none 1 3 7 13 23 37 53 79 113 199 257 509)

parse_layouts() {
  LAYOUTS=1
  ARGS=()
  while (($#)); do
    case "$1" in
      --layouts) LAYOUTS="${2:-}"; shift; (($#)) && shift ;;
      --layouts=*) LAYOUTS="${1#*=}"; shift ;;
      *) ARGS+=("$1"); shift ;;
    esac
  done
  if ! [[ "$LAYOUTS" =~ ^[1-9][0-9]?$ ]] || ((LAYOUTS > ${#LAYOUT_PADS[@]})); then
    echo "--layouts takes a number from 1 to ${#LAYOUT_PADS[@]}, not '$LAYOUTS'" >&2
    exit 2
  fi
}

# Compile the module `pad$1` (`start/0` plus $1 functions of no use) into $2.
compile_pad() {
  local n="$1" dir="$2" i exports="start/0"
  local src="$dir/pad$n.erl"
  for ((i = 0; i < n; i++)); do exports+=",f$i/1"; done
  {
    echo "-module(pad$n)."
    echo "-export([$exports])."
    echo "start() -> ok."
    for ((i = 0; i < n; i++)); do echo "f$i(X) -> X * $i + erlang:phash2({X, $i})."; done
  } >"$src"
  erlc -o "$dir" "$src"
}

exec_erl_layouts() {
  local dir="$1" i pad
  shift
  if ((LAYOUTS == 1)); then
    exec erl -noshell "$@"
  fi
  mkdir -p "$dir"
  for ((i = 0; i < LAYOUTS; i++)); do
    pad="${LAYOUT_PADS[i]}"
    echo "# layout $((i + 1))/$LAYOUTS (pad $pad)"
    if [[ "$pad" == none ]]; then
      erl -noshell "$@"
    else
      compile_pad "$pad" "$dir"
      erl -noshell -pa "$dir" -s "pad$pad" start "$@"
    fi
  done
  exit 0
}
