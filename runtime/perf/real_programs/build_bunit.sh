#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# BT-3695: build a curated, self-contained slice of stdlib/test as a scratch package, so its
# TestCase classes can be run in-process under profile.escript (`@bunit`).
#   build_bunit.sh <beamtalk binary> <out dir> <stdlib test file>...
set -euo pipefail
BT=$(realpath "${1:?beamtalk binary}")
OUT=$(realpath -m "${2:?out dir}")
shift 2
HERE=$(cd "$(dirname "$0")" && pwd)
TESTS=$(realpath "$HERE/../../../stdlib/test")
rm -rf "$OUT"
mkdir -p "$OUT/src"
printf '[package]\nname = "bunit_slice"\nversion = "0.1.0"\n\n[dependencies]\n' > "$OUT/beamtalk.toml"
for f in "$@"; do cp "$TESTS/$f" "$OUT/src/$f"; done
# BT-5989: a test file spawns the helper classes defined in stdlib/test/fixtures/*.bt. Without them
# the call hits a module that does not exist, the test fails every round, and the run measures
# failure rendering and code-path scans instead of passing tests. Copy each fixture whose class
# a file already in the slice mentions, and repeat until nothing new is added, so a fixture that
# subclasses or uses another fixture brings that one along. `//` comments do not count.
copied=1
while [ "$copied" -gt 0 ]; do
  copied=0
  # (read into a variable: `grep -q` closing a pipe early would fail it under pipefail)
  slice_text=$(sed 's|//.*$||' "$OUT"/src/*.bt)
  for fx in "$TESTS"/fixtures/*.bt; do
    dest="$OUT/src/$(basename "$fx")"
    [ -e "$dest" ] && continue
    cls=$(grep -m1 -E '^[A-Za-z0-9_ ]*subclass: +[A-Za-z0-9_]+' "$fx" | grep -oE '[A-Za-z0-9_]+$' || true)
    [ -n "$cls" ] || continue
    if grep -qw "$cls" <<< "$slice_text"; then cp "$fx" "$dest"; copied=$((copied + 1)); fi
  done
done
(cd "$OUT" && "$BT" build --force --optimize >&2)
echo "$OUT/_build/dev/ebin"
