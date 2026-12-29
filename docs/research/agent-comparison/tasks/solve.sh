#!/bin/sh
# solve.sh DEPOT b|c: applies the solution written by hand to a running depot, with files and ./ops only.
here=$(cd "$(dirname "$0")" && pwd); lang=ex; [ -d "$1/src" ] && lang=bt
patch -s -d "$1" -p1 < "$here/solution_$2.$lang.diff"  && DEPOT_DIR="$1" "$here/depot/$lang/ops" deploy >&2
[ "$2" = b ] && DEPOT_DIR="$1" "$here/depot/$lang/ops" repair && printf '{"items": {"bolt": 40, "cable": 15, "fuse": 8}, "reservations": [1, 5, 9]}' > "$1/REPORT.json"
exit 0
