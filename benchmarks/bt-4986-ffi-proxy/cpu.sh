#!/bin/bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
S=$(dirname "$0")
for r in $(seq 1 $1); do for s in $(shuf -e base ctl prop all --random-source=<(yes $r)); do
 side=$s; [ $s = ctl ] && side=base
 $S/run.sh $side bench_cpu $s 2>&1 | grep -E "^CPU|rror" | sed "s/^/$r /"; done; done
echo ALLDONE
