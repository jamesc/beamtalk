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
(cd "$OUT" && "$BT" build --force --optimize >&2)
echo "$OUT/_build/dev/ebin"
