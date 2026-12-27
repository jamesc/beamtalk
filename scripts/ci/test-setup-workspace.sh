#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Test: scripts/setup-workspace.sh gets a program's clone ready, also twice, and refuses without
# changing anything where it could reach a person's settings. mise is a stub, HOME is a directory of
# the test.
#
# Usage: scripts/ci/test-setup-workspace.sh

set -uo pipefail

SCRIPT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)/setup-workspace.sh"
T="$(cd "$(mktemp -d)" && pwd -P)"
trap 'rm -rf "$T"' EXIT
failures=0
SETTING='[build]
incremental = false'

mkdir -p "$T/bin" "$T/none" "$T/home"
for tool in bash dirname cat mkdir rm rmdir; do
  ln -s "$(command -v "$tool")" "$T/bin/$tool"
  ln -s "$(command -v "$tool")" "$T/none/$tool"
done
printf '#!/bin/sh\necho "$*" >> "%s/trusted"\nexit "${MISE_RC:-0}"\n' "$T" > "$T/bin/mise"
chmod +x "$T/bin/mise"

fresh() { # case name: a folder with nothing but the clone
  WS="$T/$1"
  mkdir -p "$WS/beamtalk/scripts"
  cp "$SCRIPT" "$WS/beamtalk/scripts/"
  : > "$WS/beamtalk/mise.toml"
  : > "$T/trusted"
}

run() { # the script's arguments; as in the factory, the current directory is the workspace
  OUT="$(cd "$WS" && env -i PATH="${USE_PATH:-$T/bin}" HOME="${USE_HOME:-$T/home}" MISE_RC="${MISE_RC:-0}" \
    beamtalk/scripts/setup-workspace.sh "$@" 2>&1)"
  RC=$?
}

ok() { echo "ok: $1"; }
bad() { printf 'FAIL: %s\n%s\n' "$1" "$OUT" >&2; failures=$((failures + 1)); }
check() { local name="$1"; shift; if "$@"; then ok "$name"; else bad "$name"; fi; }

is_set() { [ "$RC" -eq 0 ] && [ "$(cat "$WS/.cargo/config.toml")" = "$SETTING" ]; }
trusts_clone() { [ "$(cat "$T/trusted")" = "trust --quiet $WS/beamtalk/mise.toml" ]; }
clone_is_clean() { [ "$(cd "$WS/beamtalk" && find . -type f | sort | tr '\n' ' ')" = "./mise.toml ./scripts/setup-workspace.sh " ]; }
refused() { # what the message has to say
  [ "$RC" -eq 1 ] && [ ! -s "$T/trusted" ] && case "$OUT" in *"$1"*"Nothing was changed."*) true ;; *) false ;; esac
}
no_cargo() { [ ! -e "$WS/.cargo" ]; }

fresh "made by a program"; run .
check "a fresh clone: cargo's setting is next to it" is_set
check "a fresh clone: mise trusts its file and no other" trusts_clone
check "a fresh clone: nothing new in the clone" clone_is_clean

: > "$T/trusted"; : > "$WS/notes"; run "$WS"
check "a second run, with more in the folder by now: passes" is_set
check "a second run: trusts again" trusts_clone

fresh no-mise; USE_PATH="$T/none" run .
check "without mise: cargo's setting alone" is_set

fresh mise-fails; MISE_RC=3 run .
check "mise fails: so does the script" test "$RC" -eq 3

# The new folder gets a link to nowhere, so the write into it fails, as on a full disk.
fresh write-fails; mkdir "$T/full"
for tool in bash dirname cat rm rmdir; do ln -s "$T/bin/$tool" "$T/full/$tool"; done
printf '#!/bin/sh\n"%s/bin/mkdir" "$1" && ln -s nowhere/file "$1/config.toml"\n' "$T" > "$T/full/mkdir"
ln -s "$(command -v ln)" "$T/full/ln"
chmod +x "$T/full/mkdir"
USE_PATH="$T/full" run .
check "the write fails: so does the script" test "$RC" -eq 1
check "the write fails: leaves nothing behind" no_cargo
run .
check "the write fails: the next run mends it" is_set

fresh no-argument; run
check "no argument, as by mistake: refuses" refused "not for your own checkout"
check "no argument: writes nothing" no_cargo

fresh other-folder; run beamtalk
check "the clone instead of its folder: refuses" refused "is not the folder that holds the clone"
check "the clone instead of its folder: writes nothing" no_cargo

fresh projects; mkdir "$WS/other-project"; run .
check "another project beside it: refuses and names it" refused "more than the clone: other-project"
check "another project beside it: writes nothing" no_cargo

fresh hidden; : > "$WS/.envrc"; run .
check "a hidden file beside it: refuses" refused "more than the clone: .envrc"

fresh link; ln -s nowhere "$WS/dangling"; run .
check "a dangling link beside it: refuses" refused "more than the clone: dangling"

fresh own-cargo; mkdir "$WS/.cargo"; echo '[net]' > "$WS/.cargo/config.toml"; run .
check "somebody's own cargo settings: refuses" refused "more than the clone: .cargo"
check "somebody's own cargo settings: unchanged" test "$(cat "$WS/.cargo/config.toml")" = "[net]"

fresh home; USE_HOME="$WS" run .
check "in the home directory: refuses" refused "is the home directory"
check "in the home directory: writes nothing" no_cargo

if [ "$failures" -ne 0 ]; then echo "$failures failed" >&2; exit 1; fi
echo "✅ setup-workspace.sh gets a program's clone ready and leaves a person's alone"
