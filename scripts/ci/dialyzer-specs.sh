#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Validate the -spec attributes generated from Beamtalk type annotations.
# Body of the Justfile recipe `dialyzer-specs` (BT-6048); the Justfile line only dispatches here.
# Run from the repository root (the recipe's working directory).
#
# BEAMTALK_RUN_ONLY=1 (`just run-dialyzer-specs`, BT-6090): run the `beamtalk` that
# `just unpack-build` put at target/plain/debug instead of `cargo run`, which would build
# the workspace from nothing in a job that only downloaded the build.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../.."
echo "🔬 Validating generated -spec attributes..."
# Compile stdlib to Core Erlang (preserves .core files)
CORE_DIR=$(mktemp -d)
trap 'rm -rf "$CORE_DIR"' EXIT
# Copy .bt sources and build in temp dir to get .core files.
# Flattened on purpose: stdlib module names come from the file stem, so any
# stdlib/src/ subdirectories are irrelevant here (and unique stems are
# enforced by build-stdlib's duplicate-stem check).
find stdlib/src -type f -name '*.bt' -exec cp {} "$CORE_DIR/" \;
if [ "${BEAMTALK_RUN_ONLY:-}" = 1 ]; then
    beamtalk="target/plain/debug/beamtalk"
    if [ ! -x "$beamtalk" ]; then
        echo "❌ run-dialyzer-specs: no build to test (missing: $beamtalk; run 'just unpack-build')" >&2
        exit 1
    fi
    BEAMTALK_RUNTIME_DIR="$PWD/runtime" "$beamtalk" build --stdlib-mode "$CORE_DIR/"
else
    cargo run --bin beamtalk --quiet -- build --stdlib-mode "$CORE_DIR/"
fi
# Run spec validation on the generated .core files
escript scripts/validate_specs.escript "$CORE_DIR/build/"
echo "✅ All generated specs are valid"
