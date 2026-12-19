#!/usr/bin/env bash
# THROWAWAY: replay the pre-registered expected sequences on each bug, plus the
# shrinker's results, to show which fail and how.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd); cd "$here/hpack"; out=$here/results/replay; mkdir -p "$out"
rp() { # bug tag seq
  [ "$1" = none ] || git apply "$here/bugs/$1.patch"
  BT_PROP_OUT=$out/$1-$2.terms BT_PROP_REPLAY=$3 beamtalk test -j 1 test/p0test.bt > "$out/$1-$2.log" 2>&1
  [ "$1" = none ] || git apply -R "$here/bugs/$1.patch"
}
rp A-evict-off-by-one expected 1,0,1,0,0,0,0,0,1,1,0,0
rp B-dropped-pending-resize expected 1,1,0,1,0,1,0,0,0,0,0,0
rp C-huffman-length expected 1,1,0,0,0,1,0,0,0,0
rp none expectedA 1,0,1,0,0,0,0,0,1,1,0,0
rp none expectedB 1,1,0,1,0,1,0,0,0,0,0,0
rp none expectedC 1,1,0,0,0,1,0,0,0,0
