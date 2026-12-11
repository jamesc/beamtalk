#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Coverage of the REPL compile path (BT-6009).
#
# The REPL compiles inside the `beamtalk-compiler-port` process, which a plain
# `cargo llvm-cov nextest` run never starts, so the REPL path shows as
# "unmeasured". This runs `cargo test --test repl_protocol -- --ignored` (the
# body of `just test-repl-protocol`) under `cargo llvm-cov`. The tests spawn the
# compiler port next to the instrumented `beamtalk` binary, so the port is
# instrumented and its profiles merge with the test binary's.
#
# Usage: scripts/coverage-repl.sh [OUT_DIR]     (default target/coverage-repl)
# Output: OUT_DIR/repl.json  (llvm-cov export; feed to coverage-fn-classify.py)
#         OUT_DIR/repl.lcov
# Needs: cargo-llvm-cov, erl on PATH, and a built stdlib (`just build-stdlib`).
set -euo pipefail
cd "$(dirname "$0")/.."
out="${1:-target/coverage-repl}"
mkdir -p "$out"

# A BEAM node left over from an earlier run holds the fixed node name the tests
# use ("the name beamtalk_e2e_test@localhost seems to be in use") and every
# REPL-spawning test then fails with "Timed out waiting for BEAM node to report
# its port" — a false failure that also loses the REPL profile. Refuse to start.
if command -v epmd >/dev/null 2>&1 && epmd -names 2>/dev/null | grep -q 'name beamtalk_e2e'; then
    echo "error: a beamtalk_e2e* Erlang node is already registered with epmd; stop it first (epmd -names)." >&2
    exit 1
fi

cargo llvm-cov clean --workspace
# Build the instrumented compiler port (the tests do not build a plain [[bin]]).
cargo llvm-cov run --no-report -p beamtalk-compiler-port --bin beamtalk-compiler-port -- --help >/dev/null 2>&1 || true
# --test-threads=1: each test starts its own BEAM node under one node name.
cargo llvm-cov --no-report test -p beamtalk-cli --test repl_protocol -- --ignored --test-threads=1
cargo llvm-cov report --json --output-path "$out/repl.json"
cargo llvm-cov report --lcov --output-path "$out/repl.lcov"
echo "wrote $out/repl.json and $out/repl.lcov"
echo "classify: scripts/coverage-fn-classify.py --src crates/beamtalk-codegen/src/core_erlang --tests T.json --workloads W.json --repl $out/repl.json"
