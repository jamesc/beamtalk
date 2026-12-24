#!/bin/bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
# abba.sh ROUNDS: interleaved, a fresh server VM per slot; "ctl" is base again (A/A control)
S=$(dirname "$0"); O=$S/raw; mkdir -p $O
slots=(base prop all ctl)
for r in $(seq 1 $1); do
  for i in 0 1 2 3; do
    s=${slots[$(( (i + r - 1) % 4 ))]}; side=$s; [ $s = ctl ] && side=base
    d=$O/$s-$r; mkdir -p $d
    $S/run.sh $side bench_main --rounds 1 --duration 5000 --warmup 1000 --impls buccaneer \
      --only get_c1,get_c10,h2_get_10x10 --max-load 100 --out $d > $d/log 2>&1
    echo "$r $s exit $? $(cut -d' ' -f1 /proc/loadavg)"; grep " /s " $d/log
  done
done
echo ALLDONE
