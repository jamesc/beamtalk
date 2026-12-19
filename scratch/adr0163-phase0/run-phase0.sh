#!/usr/bin/env bash
# THROWAWAY (ADR 0163 phase 0, BT-6449): run every variant and record reports.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
hp=$here/hpack
out=$here/results
rm -rf "$out"; mkdir -p "$out"
cd "$hp"
run() { # variant spans base tag
  BT_PROP_OUT=$out/$1-spans$2-base$3$4.terms BT_PROP_SPANS=$2 BT_PROP_BASE=$3 \
    beamtalk test -j 1 test/p0test.bt > "$out/$1-spans$2-base$3$4.log" 2>&1
}
for v in none A-evict-off-by-one B-dropped-pending-resize C-huffman-length; do
  [ "$v" = none ] || git apply "$here/bugs/$v.patch"
  for s in 0 1; do run "$v" $s 0 ""; done
  [ "$v" = none ] || git apply -R "$here/bugs/$v.patch"
done
# cost: two more runs of the correct hpack
for r in 2 3; do run none 0 0 "-run$r"; done
# T10 (and everything else) at base seeds 1..19, with and without spans
for b in $(seq 1 19); do for s in 0 1; do run seeds $s $b ""; done; done
git status --short
