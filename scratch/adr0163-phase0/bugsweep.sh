#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd); cd "$here/hpack"; out=$here/results/bugsweep; mkdir -p "$out"
for v in A-evict-off-by-one B-dropped-pending-resize C-huffman-length; do
  git apply "$here/bugs/$v.patch"
  for b in $(seq 1 19); do for s in 0 1; do
    BT_PROP_OUT=$out/$v-spans$s-base$b.terms BT_PROP_SPANS=$s BT_PROP_BASE=$b beamtalk test -j 1 test/p0test.bt > "$out/$v-spans$s-base$b.log" 2>&1
  done; done
  git apply -R "$here/bugs/$v.patch"
done
git status --short
