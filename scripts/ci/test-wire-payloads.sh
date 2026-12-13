#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# The per-op wire payload fixture checks (Rust, Erlang and TypeScript).
# Body of the Justfile recipe `test-wire-payloads` (BT-6048); the Justfile line only dispatches here.
# Run from the repository root (the recipe's working directory).
set -eo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../.."
echo "🔍 Rust: op payloads decode into the client types..."
cargo test -p beamtalk-repl-protocol --test op_payloads
echo "🔍 Erlang: encoders and handlers match the payload fixture..."
(cd runtime && BEAMTALK_NO_FILE_LOG=1 BEAMTALK_NO_FOREGROUND_PRUNE=1 \
    rebar3 eunit --cover=false \
    --module=beamtalk_repl_op_table_tests,beamtalk_repl_ops_dev_tests,beamtalk_repl_ops_browse_tests)
echo "🔍 TypeScript: WorkspaceClient reads the payloads..."
(cd editors/vscode && npm ci --quiet && npx vitest run src/__tests__/opPayloads.test.ts)
echo "✅ Wire payload fixture checks passed"
