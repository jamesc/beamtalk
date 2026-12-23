#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# BT-7010 spike: builds the prototypes into a temporary directory, checks them
# against a model, then measures. Usage: run.sh [check|time|grow|small|worst|all]
# `beamtalk_set` and `beamtalk_list` are taken from commit c0261c0, so "today"
# stays the version that was measured.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
cp "$here"/*.erl "$here"/*.src "$here"/*.hrl "$here"/tab.py "$out"
cd "$out"
mkdir beamtalk_runtime beamtalk_runtime/include
for h in beamtalk beamtalk_sentinel_tags; do
  git -C "$repo" show "c0261c0:runtime/apps/beamtalk_runtime/include/$h.hrl" > "beamtalk_runtime/include/$h.hrl"
done
for m in beamtalk_set beamtalk_list; do
  git -C "$repo" show "c0261c0:runtime/apps/beamtalk_stdlib/src/$m.erl" \
    | sed 's#include_lib("beamtalk_runtime/include/#include("#' > "$m.erl"
done
{ echo '-module(treap_s).'; echo '-define(STORED,1).'; cat treap.src; } > treap_s.erl
{ echo '-module(treap_r).'; cat treap.src; } > treap_r.erl
{ echo '-module(treap_bad).'; echo '-define(BAD,1).'; cat treap.src; } > treap_bad.erl
for t in 0 32 128; do { echo "-module(hyb_$t)."; echo "-define(T,$t)."; cat hyb.src; } > "hyb_$t.erl"; done
erlc +nowarn_export_all -I beamtalk_runtime/include ./*.erl
what=${1:-all}
if [[ $what == check || $what == all ]]; then erl -noshell -eval 'check:main(),halt().'; fi
if [[ $what == time || $what == all ]]; then
  for r in 1 2 3; do erl -noshell -eval "b3:main($r,[10,100,1000,10000]),halt()."; done > b3.txt
  python3 tab.py
fi
if [[ $what == grow || $what == all ]]; then
  erl -noshell -eval 'grow:main(1000,[beamtalk_set,hyb_32,lt32,tup32]),halt().'
  erl -noshell -eval 'grow:main(10000,[hyb_32,lt32,tup32]),halt().'
  erl -noshell -eval 'grow:once(str,10000,[beamtalk_set]),grow:once(str,100000,[hyb_32,lt32,tup32]),halt().'
fi
if [[ $what == small || $what == all ]]; then erl -noshell -eval 'small:main(),halt().'; fi
if [[ $what == worst || $what == all ]]; then erl -noshell -eval 'w:main(),halt().'; fi
