#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Test (BT-3926): scripts/lint-stamp.sh writes the same fingerprint whatever
# the cwd and whatever repository-local GIT_* variables it inherits.
#
# The `lint-js` recipe runs `lint-stamp.sh write js` from `editors/vscode`, and
# under the pre-push hook git exports GIT_DIR, which (without GIT_WORK_TREE)
# makes the cwd the work tree, so `hash-object` failed to open the
# repo-root-relative paths `ls-files` printed. This writes the js stamp from
# the repo root with a clean environment, then from `editors/vscode` with and
# without hook-style GIT_* variables, and asserts every stamp is equal.
#
# Also (BT-7277): a lint that the pre-push hook starts from a worktree can't change
# the repository that is pushed.
#
# The developer's existing .lint-js-stamp is restored on exit, so running this
# never marks the JS lint as passed.
#
# Usage: scripts/ci/test-lint-stamp.sh

set -euo pipefail

# shellcheck disable=SC2046  # the variable names contain no whitespace
unset $(git rev-parse --local-env-vars)

REPO_ROOT="$(git -C "$(dirname "${BASH_SOURCE[0]}")" rev-parse --show-toplevel)"
GIT_DIR_ABS="$(git -C "$REPO_ROOT" rev-parse --absolute-git-dir)"
LINT_STAMP="$REPO_ROOT/scripts/lint-stamp.sh"
STAMP_FILE="$REPO_ROOT/.lint-js-stamp"
SUBDIR="$REPO_ROOT/editors/vscode"
# sha1 of empty input: what the fingerprint would be if no file got hashed.
EMPTY_SHA1="da39a3ee5e6b4b0d3255bfef95601890afd80709"

BACKUP="$(mktemp)"
had_stamp=false
if [[ -f "$STAMP_FILE" ]]; then
  cp "$STAMP_FILE" "$BACKUP"
  had_stamp=true
fi
restore() {
  if $had_stamp; then cp "$BACKUP" "$STAMP_FILE"; else rm -f "$STAMP_FILE"; fi
  rm -f "$BACKUP"
}
trap restore EXIT

failures=0

# write_from <label> <dir> [VAR=value ...]: write the js stamp from <dir> with
# the given extra environment and print the stamp's contents.
write_from() {
  local dir="$2"
  shift 2
  rm -f "$STAMP_FILE"
  (cd "$dir" && env "$@" "$LINT_STAMP" write js) && cat "$STAMP_FILE"
}

expect_same() {
  local label="$1" got
  if ! got="$(write_from "$@")"; then
    echo "FAIL: $label: lint-stamp.sh write js failed" >&2
    failures=$((failures + 1))
  elif [[ "$got" != "$reference" ]]; then
    echo "FAIL: $label: stamp '$got' != repo-root stamp '$reference'" >&2
    failures=$((failures + 1))
  else
    echo "ok: $label"
  fi
}

reference="$(write_from "repo root" "$REPO_ROOT")"
if [[ -z "$reference" || "$reference" == "$EMPTY_SHA1" ]]; then
  echo "FAIL: repo-root js stamp is '$reference' (no tracked JS file was hashed)" >&2
  exit 1
fi
echo "ok: repo root ($reference)"

expect_same "editors/vscode" "$SUBDIR"
expect_same "editors/vscode, hook GIT_DIR" "$SUBDIR" \
  "GIT_DIR=$GIT_DIR_ABS"
expect_same "editors/vscode, hook GIT_DIR + GIT_WORK_TREE=." "$SUBDIR" \
  "GIT_DIR=$GIT_DIR_ABS" "GIT_WORK_TREE=."
expect_same "editors/vscode, GIT_PREFIX" "$SUBDIR" \
  "GIT_DIR=$GIT_DIR_ABS" "GIT_PREFIX=editors/vscode/"
# A relative GIT_DIR, as exported for a hook run from the main checkout's root,
# names nothing once a recipe has changed directory.
expect_same "editors/vscode, relative GIT_DIR=.git" "$SUBDIR" \
  "GIT_DIR=.git"
expect_same "repo root, hook GIT_DIR" "$REPO_ROOT" \
  "GIT_DIR=$GIT_DIR_ABS"

# BT-5086: a dependency manifest anywhere in the tree changes the stamp of the
# language it builds, so a dependency bump cannot reuse a stale "lint passed".
# Runs against a throwaway repo (the script finds its repo from its own path).
SCRATCH="$(mktemp -d)"
trap 'restore; rm -rf "$SCRATCH"' EXIT
mkdir -p "$SCRATCH/scripts" "$SCRATCH/crates/x" "$SCRATCH/runtime"
cp "$LINT_STAMP" "$SCRATCH/scripts/lint-stamp.sh"
(
  cd "$SCRATCH"
  git init -q .
  printf 'a\n' >Cargo.toml
  printf 'a\n' >crates/x/Cargo.toml
  printf 'a\n' >runtime/rebar.config
  printf 'a\n' >runtime/rebar.lock
  git add -A
)
scratch_stamp() { (cd "$SCRATCH" && scripts/lint-stamp.sh write "$1" && cat ".lint-$1-stamp"); }
expect_manifest_changes_stamp() {
  local lang="$1" file="$2" before after
  before="$(scratch_stamp "$lang")"
  printf 'b\n' >"$SCRATCH/$file"
  after="$(scratch_stamp "$lang")"
  printf 'a\n' >"$SCRATCH/$file"
  if [[ "$before" == "$after" ]]; then
    echo "FAIL: editing $file does not change the $lang stamp" >&2
    failures=$((failures + 1))
  else
    echo "ok: $file is part of the $lang stamp"
  fi
}
expect_manifest_changes_stamp rust crates/x/Cargo.toml
expect_manifest_changes_stamp erlang runtime/rebar.config
expect_manifest_changes_stamp erlang runtime/rebar.lock

# BT-7277: a lint that starts `git init`, as `mix deps.get` does for a git dependency,
# makes a repository of its own when the push comes from a worktree.
HOOKED="$SCRATCH/hooked"
git init -q "$HOOKED"
(
  export GIT_AUTHOR_NAME=t GIT_AUTHOR_EMAIL=t@t GIT_COMMITTER_NAME=t GIT_COMMITTER_EMAIL=t@t
  cd "$HOOKED"
  mkdir -p .githooks scripts bin
  cp "$REPO_ROOT/.githooks/pre-push" .githooks/
  cp "$LINT_STAMP" scripts/
  printf 'a\n' >a.js
  # Stands in for every lint.
  printf '#!/bin/sh\nmkdir -p dep && cd dep && git init -q\n' >bin/just
  chmod +x bin/just
  git add -A
  git -c commit.gpgsign=false commit -qm x
  git config core.hooksPath .githooks
  git init -q --bare "$SCRATCH/remote"
  git worktree add -q "$SCRATCH/tree"
  cd "$SCRATCH/tree"
  PATH="$HOOKED/bin:$PATH" git push -q "$SCRATCH/remote" HEAD:refs/heads/x >"$SCRATCH/push.log" 2>&1
) || {
  echo "FAIL: push from a worktree" >&2
  cat "$SCRATCH/push.log" >&2
  failures=$((failures + 1))
}
if [[ "$(git config --file "$HOOKED/.git/config" core.bare)" == false && -d "$SCRATCH/tree/dep/.git" ]]; then
  echo "ok: a lint's git init leaves the pushed repository alone"
else
  echo "FAIL: a lint's git init went to the repository that is pushed" >&2
  failures=$((failures + 1))
fi

if ((failures > 0)); then
  echo "❌ test-lint-stamp: $failures case(s) failed" >&2
  exit 1
fi
echo "✅ test-lint-stamp: js stamp is cwd- and GIT_*-independent, and a lint leaves the pushed repository alone"
