#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Compiled size and BEAM compile time of the standard library, today, with
# the thin constructor functions of ADR 0170, and with none (BT-7018).
#
#   BEAMTALK=target/debug/beamtalk benchmarks/constructors/size.sh   (from the repo root)
#
# BEAMTALK must be a build of this checkout (`just build`): the .core files come from
# `build-stdlib` in snapshot mode, which writes nothing into the tree.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
beamtalk="$(realpath "${BEAMTALK:-$repo/target/debug/beamtalk}")"
out="$here/harness/_build/size"
rm -rf "$out"
mkdir -p "$out/today" "$out/thin" "$out/none"
(cd "$repo" && BEAMTALK_CORE_SNAPSHOT_DIR="$out/today" BEAMTALK_CORE_SNAPSHOT_ONLY=1 \
  "$beamtalk" build-stdlib --quiet >&2)
python3 "$here/harness/size_variants.py" "$out/today" "$out/thin" "$out/none"
escript "$here/harness/size.escript" "$out/today" "$out/thin" "$out/none"
