#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Test (BT-5838): liveview-workspace-test-files.sh lists every non-browser
# `:workspace` LiveView test file, and liveview-e2e.yml's workspace step runs
# that list rather than a hand-kept one.
#
# Usage: scripts/ci/test-liveview-workspace-test-files.sh

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
LIST="$REPO_ROOT/scripts/ci/liveview-workspace-test-files.sh"
WORKFLOW="$REPO_ROOT/.github/workflows/liveview-e2e.yml"

failures=0
check() { # label, expected, actual
  if [ "$2" = "$3" ]; then echo "ok: $1"; else
    printf 'FAIL: %s\n  expected: %s\n  actual:   %s\n' "$1" "$2" "$3" >&2
    failures=$((failures + 1))
  fi
}

# A fixture project: one file per way a test can be tagged, plus the cases
# that must be left out.
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT
mk() { mkdir -p "$(dirname "$TMP/test/$1")"; printf '%s\n' "$2" > "$TMP/test/$1"; }
mk a/module_test.exs '  @moduletag :workspace'
mk a/describe_test.exs '    @describetag :workspace'
mk a/keyword_test.exs '  @moduletag workspace: true'
mk a/list_test.exs '  @tag [:slow, :workspace]'
mk b/test_tag_test.exs '  @tag :workspace'
mk b/browser_test.exs "$(printf '  @moduletag :workspace\n  @moduletag :playwright')"
mk b/browser_list_test.exs '  @moduletag [:workspace, :playwright]'
mk b/other_tag_test.exs '  @tag :workspace_extra'
mk b/plain_test.exs '  # no tag'
mk b/helper.ex '  @moduletag :workspace'
mk b/doc_mention_test.exs '  @moduledoc "covered by the `@tag :workspace` e2e tests"'

check "fixture: atom, keyword, list, describe and test-level tags listed; browser, other-tag, untagged, doc-mention and non-test files left out" \
  "test/a/describe_test.exs test/a/keyword_test.exs test/a/list_test.exs test/a/module_test.exs test/b/test_tag_test.exs" \
  "$("$LIST" "$TMP/test" | tr '\n' ' ' | sed 's/ $//')"

# A file mixing :workspace tests with describe-level :playwright ones is an
# error, never silently run by the wrong step.
mk c/mixed_test.exs "$(printf '  @moduletag :workspace\n  describe "x" do\n    @describetag :playwright')"
if "$LIST" "$TMP/test" >/dev/null 2>&1; then
  echo "FAIL: a file mixing :workspace and describe-level :playwright tests was accepted" >&2
  failures=$((failures + 1))
else echo "ok: a file mixing :workspace and describe-level :playwright tests is an error"; fi
rm -rf "$TMP/test/c"

# The real tree: the files CI never ran before BT-5838 are listed, and the
# Playwright browser file is not.
real="$("$LIST")"
for f in test/bt_attach/error_message_conformance_test.exs test/bt_attach/workspace_test.exs \
  test/bt_attach_web/workspace_live_test.exs; do
  if grep -qxF "$f" <<<"$real"; then echo "ok: real tree lists $f"; else
    echo "FAIL: real tree does not list $f" >&2; failures=$((failures + 1)); fi
done
if grep -qxF test/bt_attach_web/workspace_browser_test.exs <<<"$real"; then
  echo "FAIL: real tree lists the Playwright browser file" >&2; failures=$((failures + 1))
else echo "ok: real tree leaves out the Playwright browser file"; fi

# The workflow's workspace step (its own non-comment lines, not the `paths:`
# filter or a comment naming the script) calls the script and runs
# `mix test --only workspace` on what it prints.
step="$(awk '/- name: Run workspace e2e suite/{on=1; next} on && /^[[:space:]]*- name:/{on=0} on' "$WORKFLOW" |
  grep -v '^[[:space:]]*#' || true)"
if grep -q 'liveview-workspace-test-files\.sh' <<<"$step" && grep -q 'mix test --only workspace' <<<"$step"; then
  echo "ok: liveview-e2e.yml's workspace step runs the generated list"
else
  echo "FAIL: liveview-e2e.yml's workspace step does not run scripts/ci/liveview-workspace-test-files.sh" >&2
  failures=$((failures + 1))
fi

if [ "$failures" -ne 0 ]; then
  echo "$failures check(s) failed" >&2
  exit 1
fi
echo "All LiveView workspace test-file checks passed"
