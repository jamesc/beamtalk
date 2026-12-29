#!/bin/sh
# solve.sh DEPOT b|c: applies the solution written by hand to a running depot, with files and ./ops only.
set -e
here=$(cd "$(dirname "$0")" && pwd); lang=ex; [ ! -d "$1/src" ] || lang=bt
export DEPOT_DIR="$1"; ops="$here/depot/$lang/ops"
patch -s -d "$1" -p1 < "$here/solution_$2.$lang.diff"
"$ops" deploy >&2
if [ "$2" = b ]; then
  "$ops" repair
  printf '{"items": {"bolt": 40, "cable": 15, "fuse": 8}, "reservations": [1, 5, 9]}' > "$1/REPORT.json"
fi
