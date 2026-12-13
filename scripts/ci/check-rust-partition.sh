#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Prove the N `MODE:i/N` nextest shards run every test of FILTERSET exactly once.
# Body of the Justfile recipe `check-rust-partition` (BT-6048); the Justfile line only dispatches here.
# Run from the repository root (the recipe's working directory).
set -euo pipefail
# Usage: check-rust-partition.sh FILTERSET MODE N
cd "$(dirname "${BASH_SOURCE[0]}")/../.."
root="$(pwd)"
filter="$1"
# stdout is the JSON listing; build errors and warnings stay on stderr.
list() { cargo nextest list --lib --bins --tests --examples --message-format json -E "$filter" "$@"; }
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
list > "$tmp/full.json"
shards=()
for i in $(seq 1 $3); do list --partition "$2:$i/$3" > "$tmp/shard-$i.json"; shards+=("$tmp/shard-$i.json"); done
python3 -I "$root/scripts/ci/check_nextest_partition.py" "$tmp/full.json" "${shards[@]}"
