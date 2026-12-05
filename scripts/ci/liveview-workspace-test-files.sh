#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# BT-5838: list the LiveView test files the non-browser `:workspace` step of
# liveview-e2e.yml runs. ExUnit's `--only` wins over `--exclude`, so a tag
# filter cannot leave a Playwright test out of that step: the step passes these
# paths instead, and a new `:workspace` file is picked up with no workflow change.
#
# A file is listed when any `@tag`, `@describetag` or `@moduletag` attribute at
# the start of a line names `workspace`, in any form ExUnit reads: `:workspace`,
# `workspace: true`, or inside a list (`[:workspace, :slow]`). A mention in a
# doc string does not count. A file whose tag attributes name `playwright` is a
# browser file, run by the browser step, and is left out. A file that tags only
# some of its tests or describe blocks `playwright` and also has `:workspace`
# tests mixes the two lanes: this script fails on it, since neither step could
# run it correctly.
#
# Usage: scripts/ci/liveview-workspace-test-files.sh [TEST_DIR]
#   TEST_DIR defaults to editors/liveview/test. Paths are printed relative to
#   TEST_DIR's parent (the mix project root), one per line, sorted.

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
TEST_DIR="${1:-$REPO_ROOT/editors/liveview/test}"
PROJECT_DIR="$(cd "$TEST_DIR/.." && pwd)"
TEST_NAME="$(basename "$TEST_DIR")"

# A tag attribute (`@tag`, `@describetag`, `@moduletag`) naming TAG as an atom
# (`:tag`) or a keyword (`tag: …`).
tag_re() { # tag, attribute-prefix regex
  printf '^[[:space:]]*@%stag[[:space:]](.*[^[:alnum:]_:])?(:%s([^[:alnum:]_?!]|$)|%s:[[:space:]])' "$2" "$1" "$1"
}

# grep exits 1 on no match; any other non-zero status is a real error.
grep_files() { # regex
  grep -rlE "$1" "$TEST_NAME" --include='*_test.exs' || [ $? -eq 1 ]
}

cd "$PROJECT_DIR"
# Captured first, so a grep error stops the script (`set -e`) rather than
# yielding a short list.
matches="$(grep_files "$(tag_re workspace '(module|describe)?')")"
status=0
listed=()
while IFS= read -r file; do
  [ -n "$file" ] || continue
  if grep -qE "$(tag_re playwright '(module|describe)?')" "$file"; then
    if ! grep -qE "$(tag_re playwright module)" "$file"; then
      echo "error: $file tags some tests :playwright and has :workspace tests;" \
        "split the browser tests into their own file (@moduletag :playwright)" >&2
      status=1
    fi
    continue
  fi
  listed+=("$file")
done <<<"$matches"

[ "$status" -eq 0 ] || exit "$status"
[ "${#listed[@]}" -eq 0 ] || printf '%s\n' "${listed[@]}" | LC_ALL=C sort
