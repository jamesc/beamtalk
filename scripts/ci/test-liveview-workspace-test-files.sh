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
mkdir -p "$TMP/test/a" "$TMP/test/b"
printf '  @moduletag :workspace\n' > "$TMP/test/a/module_test.exs"
printf '    @describetag :workspace\n' > "$TMP/test/a/describe_test.exs"
printf '  @tag :workspace\n' > "$TMP/test/b/test_tag_test.exs"
printf '  @moduletag :workspace\n  @moduletag :playwright\n' > "$TMP/test/b/browser_test.exs"
printf '  @tag :workspace_extra\n' > "$TMP/test/b/other_tag_test.exs"
printf '  # no tag\n' > "$TMP/test/b/plain_test.exs"
printf '  @moduletag :workspace\n' > "$TMP/test/b/helper.ex"
printf '  @moduledoc "covered by the `@tag :workspace` e2e tests"\n' > "$TMP/test/b/doc_mention_test.exs"

check "fixture: module, describe and test tags listed; browser, other-tag, untagged, doc-mention and non-test files left out" \
  "test/a/describe_test.exs test/a/module_test.exs test/b/test_tag_test.exs" \
  "$("$LIST" "$TMP/test" | tr '\n' ' ' | sed 's/ $//')"

# The real tree: the files CI never ran before BT-5838 are listed, and the
# Playwright browser file is not.
real="$("$LIST")"
for f in test/bt_attach/error_message_conformance_test.exs test/bt_attach_web/workspace_live_test.exs; do
  if grep -qxF "$f" <<<"$real"; then echo "ok: real tree lists $f"; else
    echo "FAIL: real tree does not list $f" >&2; failures=$((failures + 1)); fi
done
if grep -qxF test/bt_attach_web/workspace_browser_test.exs <<<"$real"; then
  echo "FAIL: real tree lists the Playwright browser file" >&2; failures=$((failures + 1))
else echo "ok: real tree leaves out the Playwright browser file"; fi

# The workflow runs the list, not a hand-kept file name.
# (the `paths:` filter naming the script does not count: the step must call it
# and pass what it prints to `mix test`).
if grep -qF 'mapfile -t files < <(../../scripts/ci/liveview-workspace-test-files.sh)' "$WORKFLOW" &&
  grep -qF 'mix test --only workspace "${files[@]}"' "$WORKFLOW"; then
  echo "ok: liveview-e2e.yml runs the generated list"
else
  echo "FAIL: liveview-e2e.yml's workspace step does not run scripts/ci/liveview-workspace-test-files.sh" >&2
  failures=$((failures + 1))
fi

if [ "$failures" -ne 0 ]; then
  echo "$failures check(s) failed" >&2
  exit 1
fi
echo "All LiveView workspace test-file checks passed"
