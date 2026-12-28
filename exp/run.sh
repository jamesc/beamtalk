#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
# BT-7325 measurement, not for merging. SECS per case.
set -eu
S=${SECS:-40}; mkdir -p out; rustc -O --edition 2024 -o out/exp exp/exp.rs
[ "${RUNNER_OS:-}" != Windows ] || powershell -Command 'Get-MpComputerStatus | Select-Object RealTimeProtectionEnabled,OnAccessProtectionEnabled,AntivirusEnabled | Format-List' || true
T="$(mktemp -d)"
if command -v cygpath >/dev/null; then T="$(cygpath -m "$T")"; fi
for kind in write erlc; do
  echo "== $kind"
  for d in "$T/$kind-1" "$T/$kind-2" "out/$kind"; do escript exp/exp.escript prepare "$d"; done
  for d in "$T/$kind-1" "$T/$kind-2" "out/$kind"; do
    out/exp build $kind "$d" $S &
    out/exp read "$d/m.beam" $S &
  done
  wait
done
