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
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
# BEAMTALK_NEXTEST_ARCHIVE (the run-only form, BT-6089): list a nextest archive's tests, extracted
# into a private directory (not over target/debug), instead of building them. It is unpacked once and
# every listing reads that copy: unpacking it for each took 30 s of the longest `test-rust` shard (BT-6158).
if [ -n "${BEAMTALK_NEXTEST_ARCHIVE:-}" ]; then
    mkdir -p "$tmp/extract"
    # Nothing is compiled, so a listing takes seconds; one that never ends is a fault (see the script).
    limit=(python3 -I "$root/scripts/ci/dump_if_hung.py" 120)
    "${limit[@]}" cargo nextest list --archive-file "$BEAMTALK_NEXTEST_ARCHIVE" --extract-to "$tmp/extract" \
        --workspace-remap "$root" --list-type binaries-only > /dev/null
    meta="$tmp/extract/target/nextest"
    targets=(--binaries-metadata "$meta/binaries-metadata.json" --cargo-metadata "$meta/cargo-metadata.json"
        --target-dir-remap "$tmp/extract/target" --workspace-remap "$root")
else
    targets=(--lib --bins --tests --examples)
    limit=()
fi
# Windows runs this under Git Bash: MSYS must not rewrite the filterset's `/regex/`
# arguments into Windows paths, and `python3` there can be the Store alias stub.
list() { MSYS2_ARG_CONV_EXCL='*' ${limit[@]+"${limit[@]}"} cargo nextest list "${targets[@]}" --message-format json -E "$filter" "$@"; }
if [[ "${OSTYPE:-}" == msys* ]]; then py=python; else py=python3; fi
list > "$tmp/full.json"
shards=()
for i in $(seq 1 $3); do list --partition "$2:$i/$3" > "$tmp/shard-$i.json"; shards+=("$tmp/shard-$i.json"); done
"$py" -I -X utf8 "$root/scripts/ci/bt-ci" nextest-partition "$tmp/full.json" "${shards[@]}"
