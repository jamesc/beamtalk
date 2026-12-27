#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Test (BT-5767): the version editors/liveview/mix.exs embeds in the LiveView
# IDE release.
#   - no BEAMTALK_BUILD_CHANNEL (local and release builds): the plain VERSION;
#   - BEAMTALK_BUILD_CHANNEL=nightly (nightly.yml's IDE lane): the core
#     toolchain's `<VERSION>-nightly+<sha>`, not the unreleased bare VERSION.
#   - no VERSION file: 0.0.0 for a plain `mix`, an error for MIX_ENV=prod, which
#     every release is built with.
# Loads only mix.exs (no deps needed), so it needs Elixir but not `mix deps.get`.
#
# Usage: scripts/ci/test-liveview-version.sh

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
BASE="$(tr -d '[:space:]' < "$REPO_ROOT/VERSION")"
SHA=0123456789abcdef

failures=0
check() { # label, expected, actual
  if [ "$2" = "$3" ]; then echo "ok: $1 ($3)"; else echo "FAIL: $1: expected '$2', got '$3'" >&2; failures=$((failures + 1)); fi
}

# mix_version [channel]: the `version` mix.exs reports, with the commit pinned.
mix_version() {
  (cd "$REPO_ROOT/editors/liveview" &&
    BEAMTALK_BUILD_CHANNEL="${1:-}" BEAMTALK_BUILD_COMMIT="$SHA" elixir -e \
      'Mix.start(); Mix.Project.in_project(:bt_attach, ".", fn _ -> IO.write(Mix.Project.config()[:version]) end)')
}

check "no channel embeds the plain VERSION" "$BASE" "$(mix_version)"
check "nightly embeds the channel-suffixed VERSION" "$BASE-nightly+${SHA:0:7}" "$(mix_version nightly)"

# mix.exs on its own, two directories below a place without a VERSION file.
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp/src/app"
cp "$REPO_ROOT/editors/liveview/mix.exs" "$tmp/src/app/"
alone() { # MIX_ENV
  (cd "$tmp/src/app" && MIX_ENV="$1" BEAMTALK_BUILD_CHANNEL="" elixir -e \
    'Mix.start(); Mix.Project.in_project(:bt_attach, ".", fn _ -> IO.write(Mix.Project.config()[:version]) end)' 2>&1)
}
check "no VERSION file, dev: the fallback" "0.0.0" "$(alone dev)"
if out="$(alone prod)"; then
  echo "FAIL: a prod build without a VERSION file reports '$out'" >&2
  failures=$((failures + 1))
elif grep -q "no version in" <<<"$out"; then
  echo "ok: no VERSION file, prod: refused"
else
  echo "FAIL: a prod build without a VERSION file failed for another reason: $out" >&2
  failures=$((failures + 1))
fi
printf '1.2.3' > "$tmp/VERSION"
check "a VERSION file two directories up, prod" "1.2.3" "$(alone prod)"

if [ "$failures" -ne 0 ]; then
  echo "$failures check(s) failed" >&2
  exit 1
fi
echo "All LiveView version checks passed"
