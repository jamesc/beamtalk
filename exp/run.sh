#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
# BT-7325 measurement, not for merging. SECS per case.
set -eu
S=${SECS:-20}; W=$((S + S / 2 + 6)); mkdir -p out; rustc -O --edition 2024 -o out/exp exp/exp.rs
cp exp/exp.escript out/
for w in std posix otp; do
  d=out/$w; rm -rf $d; escript out/exp.escript prepare $d
  echo "== $w, rust reader"
  if [ $w = otp ]; then escript out/exp.escript write $d $S & else out/exp write $w $d $S & fi
  out/exp read $d/m.beam $d/a.bin $d/b.bin $S; wait
  echo "== $w, Erlang readers"
  if [ $w = otp ]; then escript out/exp.escript write $d $W & else out/exp write $w $d $W & fi
  escript out/exp.escript read $d $S; wait
done
