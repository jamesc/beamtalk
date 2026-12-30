#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Which of the slow suites that no pull request's pipeline runs a change can break. Reads the
# changed paths on stdin, one per line, and prints the command of each such suite. `just
# slow-suites` gives it the paths of the branch; the coder of the factory runs what it names
# (factory/workers/coder/worker.md).
#
# It has no path list of its own: corpus-gate.sh and the `[gate.*]` tables of ci-table.toml,
# which `just ci-changed` reads too, say which path belongs to which suite. If one of them can't
# be read, its suites are named.
set -euo pipefail

root="$(cd "$(dirname "$0")/../.." && pwd)"
paths="$(cat)"

matches() {
  local answer
  answer="$(printf '%s\n' "$paths" | python3 "$root/scripts/ci/bt-ci" ci-table match "$1")" || return 0
  [[ "$answer" == true ]]
}

# The gate exits with 1 for "no". With any other error it has not said so.
corpus=0
printf '%s\n' "$paths" | "$root/scripts/ci/corpus-gate.sh" || corpus=$?
if [[ $corpus != 1 ]]; then
  echo "just test-corpus"
fi
if matches rust; then
  echo "just test-cli-slow"
  echo "just check-release-build"
fi
if matches cluster; then
  echo "just test-cluster"
fi
if matches install; then
  echo "just test-install"
fi
