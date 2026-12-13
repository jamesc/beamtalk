#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# BT-3695: build an external package (read-only checkout) together with its own tests, as one
# package in a scratch dir, so the tests can be run in-process under profile.escript (`@bunit`).
# The checkout is never written to.
#   build_package_tests.sh <beamtalk binary> <package checkout> <out dir>
# Prints the ebin dir and, on following lines, any dependency ebin dirs.
set -euo pipefail
BT=$(realpath "${1:?beamtalk binary}")
PKG=$(realpath "${2:?package checkout}")
OUT=$(realpath -m "${3:?out dir}")
rm -rf "$OUT"
mkdir -p "$OUT"
cp -R "$PKG/src" "$OUT/src"
[ -d "$PKG/native" ] && cp -R "$PKG/native" "$OUT/native"
cp "$PKG/beamtalk.toml" "$OUT/beamtalk.toml"
[ -f "$PKG/beamtalk.lock" ] && cp "$PKG/beamtalk.lock" "$OUT/beamtalk.lock"
mkdir -p "$OUT/src/__tests"
cp -R "$PKG/test/." "$OUT/src/__tests/"
(cd "$OUT" && "$BT" build --force --optimize >&2)
echo "$OUT/_build/dev/ebin"
find "$OUT/_build" -type d -name ebin -not -path "$OUT/_build/dev/ebin" 2>/dev/null
