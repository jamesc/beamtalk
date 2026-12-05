#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# BT-5838: list the LiveView test files the non-browser `:workspace` step of
# liveview-e2e.yml runs. A file is listed when it tags any test, describe block
# or module `:workspace` and is not a Playwright browser file (module tag
# `:playwright`), which the browser step runs instead. ExUnit's `--only` wins
# over `--exclude`, so a tag filter cannot leave the browser file out: the step
# passes these paths instead. A new `:workspace` file is picked up with no
# workflow change.
#
# Usage: scripts/ci/liveview-workspace-test-files.sh [TEST_DIR]
#   TEST_DIR defaults to editors/liveview/test. Paths are printed relative to
#   TEST_DIR's parent (the mix project root), one per line, sorted.

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
TEST_DIR="${1:-$REPO_ROOT/editors/liveview/test}"
PROJECT_DIR="$(cd "$TEST_DIR/.." && pwd)"
TEST_NAME="$(basename "$TEST_DIR")"

cd "$PROJECT_DIR"
{ grep -rlE '^[[:space:]]*@(module|describe)?tag[[:space:]]+:workspace([^[:alnum:]_]|$)' "$TEST_NAME" --include='*_test.exs' || true; } |
  while IFS= read -r file; do
    grep -qE '^[[:space:]]*@moduletag[[:space:]]+:playwright([^[:alnum:]_]|$)' "$file" || printf '%s\n' "$file"
  done | LC_ALL=C sort
