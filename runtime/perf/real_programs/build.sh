#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# BT-3695: build one example (or an external package dir) plus its PerfDriver into a scratch
# package, so the example's own tree is never written to.
#   build.sh <beamtalk binary> <example dir> <driver .bt> <out dir>
# Prints the ebin dir to use with profile.escript.
set -euo pipefail
BT=$(realpath "${1:?beamtalk binary}")
EX=$(realpath "${2:?example dir}")
DRV=$(realpath "${3:?driver .bt}")
OUT=$(realpath -m "${4:?out dir}")
rm -rf "$OUT"
mkdir -p "$OUT"
cp -R "$EX/src" "$OUT/src"
cp "$EX/beamtalk.toml" "$OUT/beamtalk.toml"
cp "$DRV" "$OUT/src/perf_driver.bt"
(cd "$OUT" && "$BT" build --force --optimize >&2)
echo "$OUT/_build/dev/ebin"
