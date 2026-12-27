#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Gets a fresh clone ready to build that a program made for itself, such as a factory or an agent,
# in a folder of its own. NOT for a person's own checkout: it trusts the clone's mise.toml, and it
# sets how cargo compiles in the whole folder above the clone.
#
# So that it can't do that by mistake, the caller names the folder above the clone, and the script
# refuses, before it changes anything, if that is the home directory or holds more than the clone.
# It never overwrites a file. It may be run again, also once the folder holds more.
#
# `factory/runners/checkout.yaml` calls it. It is no `just` recipe, as `just` itself can come from
# mise, which runs nothing here before the trust. It needs no network and installs nothing; what is
# missing on the machine, `just check-tools` says. Runs with the bash 3.2 of macOS. Tested by
# scripts/ci/test-setup-workspace.sh.
#
# Usage, in the folder that holds the clone: beamtalk/scripts/setup-workspace.sh .

set -euo pipefail

refuse() {
  printf '❌ setup-workspace: %s. Nothing was changed.\n' "$1" >&2
  exit 1
}

clone="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd -P)"
workspace="$(dirname "$clone")"

[ $# -eq 1 ] || refuse "this is for a clone that a program made for itself, not for your own checkout. \
Such a program names the folder that holds the clone: beamtalk/scripts/setup-workspace.sh ."
[ "$1" -ef "$workspace" ] || refuse "'$1' is not the folder that holds the clone, which is $workspace"
# There, .cargo/config.toml is the user's own, for all that they build.
[ ! "$workspace" -ef "${HOME:-}" ] || refuse "$workspace is the home directory"

# As in CI, cargo compiles without incremental compilation here: with it, a build in a workspace that
# had merged a newer `main` ended with a linker error on macOS. Cargo reads this file, which is next to
# the clone and not in it, for all that runs in the clone. So all builds in there have the same setting
# and use each other's results, the clone stays clean, and nobody's own checkout changes.
cargo_config="$workspace/.cargo/config.toml"
cargo_setting='[build]
incremental = false'

if [ -f "$cargo_config" ] && [ "$(cat "$cargo_config")" = "$cargo_setting" ]; then
  : # an earlier run wrote it
else
  # The setting would count for everything else in this folder too.
  for entry in "$workspace"/* "$workspace"/.[!.]* "$workspace"/..?*; do
    if [ -e "$entry" ] || [ -L "$entry" ]; then
      [ "$entry" -ef "$clone" ] || refuse "$workspace holds more than the clone: ${entry##*/}"
    fi
  done
  mkdir "$workspace/.cargo"
  printf '%s\n' "$cargo_setting" > "$cargo_config" || {
    # A full disk, say. Left behind, it would look like somebody's own and stop the next run.
    rm -f "$cargo_config"
    rmdir "$workspace/.cargo"
    exit 1
  }
fi

# mise runs nothing in a clone that it doesn't trust, so each `just` recipe would fail at once. This
# trusts the file of this one clone, also after it has changed. Who works in the clone can run anything
# with `just` as it is.
if command -v mise >/dev/null 2>&1; then
  mise trust --quiet "$clone/mise.toml"
fi
