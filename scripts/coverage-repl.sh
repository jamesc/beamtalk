#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Coverage of the REPL compile path (BT-6009).
#
# The REPL compiles inside the `beamtalk-compiler-port` process, which a plain
# `cargo llvm-cov nextest` run never starts. This runs the body of
# `just test-repl-protocol` (`cargo test --test repl_protocol -- --ignored`)
# with the compiler port instrumented. Three details matter, each learned the
# hard way (see docs/development/codegen-audit-post-adr-0156.md, Appendix A):
#
#  1. BEAMTALK_COMPILER_PORT_BIN must name the instrumented port. The main
#     `ProcessManager::start` node does not set it, so the BEAM finds the port
#     relative to the workspace (`target/debug/`), which is the uninstrumented
#     build: the profile then holds ~34 requests instead of ~28,000.
#  2. The tests end a node with SIGKILL, and a port killed that way never
#     writes its profile. Continuous mode (`%c` in LLVM_PROFILE_FILE, with
#     `-Cllvm-args=-runtime-counter-relocation`) keeps the counters in a
#     memory-mapped file, so nothing is lost.
#  3. A BEAM node left over from an earlier run holds the node name
#     `beamtalk_e2e_test@localhost`, and every REPL-spawning test then fails
#     with "Timed out waiting for BEAM node to report its port". Refuse to
#     start while one is registered.
#
# Usage: scripts/coverage-repl.sh [OUT_DIR]     (default target/coverage-repl)
# Output: OUT_DIR/repl.json  (llvm-cov export; feed to coverage-fn-classify.py)
# Needs:  cargo-llvm-cov, erl on PATH, and a built stdlib (`just build-stdlib`).
set -euo pipefail
cd "$(dirname "$0")/.."
root="$PWD"
out="${1:-target/coverage-repl}"
case "$out" in /*) ;; *) out="$root/$out" ;; esac
mkdir -p "$out"

if command -v epmd >/dev/null 2>&1 && epmd -names 2>/dev/null | grep -q 'name bt_e2e\|name beamtalk_e2e'; then
    echo "error: a bt_e2e*/beamtalk_e2e* Erlang node is registered with epmd; stop it first (epmd -names)." >&2
    exit 1
fi

cargo llvm-cov clean --workspace
# Instrumented build environment (RUSTC_WRAPPER etc.) in a dedicated target
# dir, so cargo never reuses an uninstrumented artifact.
# shellcheck disable=SC1090
source <(cargo llvm-cov show-env --sh 2>/dev/null)
export CARGO_TARGET_DIR="$root/target/llvm-cov-target"
export RUSTFLAGS="${RUSTFLAGS:-} -Cllvm-args=-runtime-counter-relocation"
export LLVM_PROFILE_FILE="$CARGO_TARGET_DIR/beamtalk-%p-%m%c.profraw"

cargo build -p beamtalk-compiler-port -p beamtalk-cli --bins
export BEAMTALK_COMPILER_PORT_BIN="$CARGO_TARGET_DIR/debug/beamtalk-compiler-port"
# --test-threads=1: each test starts its own BEAM node under one node name.
status=0
cargo test -p beamtalk-cli --test repl_protocol -- --ignored --test-threads=1 || status=$?

unset BEAMTALK_COMPILER_PORT_BIN RUSTC_WRAPPER CARGO_LLVM_COV CARGO_LLVM_COV_SHOW_ENV \
    __CARGO_LLVM_COV_RUSTC_WRAPPER CARGO_TARGET_DIR CARGO_LLVM_COV_TARGET_DIR \
    CARGO_LLVM_COV_BUILD_DIR RUSTFLAGS LLVM_PROFILE_FILE
cargo llvm-cov report --json --output-path "$out/repl.json"
echo "wrote $out/repl.json (tests exit status: $status)"
# Sanity check: a good run has thousands of port requests, not tens.
python3 - "$out/repl.json" <<'PY'
import json, sys
d = json.load(open(sys.argv[1]))["data"][0]
n = max((f["count"] for f in d["functions"]
         if f["filenames"][0].endswith("beamtalk-compiler-port/src/main.rs") and f["name"].endswith("14handle_request")), default=0)
print(f"compiler-port requests served: {n}")
if n < 1000:
    sys.exit("error: the port was not instrumented (expected thousands of requests)")
PY
exit "$status"
