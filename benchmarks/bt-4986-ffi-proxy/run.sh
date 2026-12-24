#!/bin/bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
# run.sh base|prop|all MODULE ARGS... : one bench entry with that side's toolchain
side=$1; shift
case $side in prop) export BT4986_SPIKE=proposal;; all) export BT4986_SPIKE=all;; esac
export PATH=/home/user/bt-$side/target/debug:$PATH BENCH_SKIP_BANDIT=1
exec /home/user/bucc-$side/bench/run.sh "$@"
