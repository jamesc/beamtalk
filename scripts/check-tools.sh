#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# `just check-tools` (BT-7246): every tool `just ci-changed` needs is there. Names all that
# are missing at once, each with the command that installs it, and fails if there is one.
# `ci-changed` runs it first, so it only looks: no network, no build, under a second.
#
# Runs with the bash 3.2 of macOS. Tested by scripts/ci/test-check-tools.sh.
#
# Usage: scripts/check-tools.sh

set -uo pipefail

# mise asks the network for its latest version, up to a second for each call.
export MISE_OFFLINE=1

system="$(uname -s)"
missing=0

need() { # tool, install command on macOS, install command elsewhere
  local path target mise
  if path="$(command -v "$1" 2>/dev/null)"; then
    # A mise shim is there for every tool mise knows, also when the pinned version isn't
    # installed or this checkout's mise.toml isn't trusted. Then each call fails.
    target="$(readlink "$path" 2>/dev/null)"
    case "$path $target" in
      */mise/shims/*)
        # A shim is a link to mise and runs without it on PATH, as in a service. For a tool
        # that no config names, `mise which` fails but the shim runs the system's.
        mise="$(command -v mise 2>/dev/null)" || mise="$target"
        case "$mise" in
          */mise) "$mise" which "$1" >/dev/null 2>&1 || "$1" --version </dev/null >/dev/null 2>&1 ||
            absent "mise can't run $1 in this checkout" "mise trust && mise install" ;;
        esac ;;
    esac
    return 0
  fi
  if [ "$system" = Darwin ]; then absent "$1 is missing" "$2"; else absent "$1 is missing" "$3"; fi
}

absent() { # what is wrong, command that mends it
  printf '❌ %s: %s\n' "$1" "$2"
  missing=$((missing + 1))
}

RUSTUP="https://rustup.rs (it then reads rust-toolchain.toml)"
MISE="mise install (reads .tool-versions; mise: https://mise.jdx.dev)"
NEXTEST="https://nexte.st/docs/installation/pre-built-binaries"

need git "xcode-select --install" "sudo apt-get install git"
need cargo "$RUSTUP" "$RUSTUP"
need rustc "$RUSTUP" "$RUSTUP"
need cargo-clippy "rustup component add clippy" "rustup component add clippy"
need rustfmt "rustup component add rustfmt" "rustup component add rustfmt"
need cargo-nextest "brew install cargo-nextest" "$NEXTEST"
need erl "$MISE" "$MISE"
need escript "$MISE" "$MISE"
need rebar3 "$MISE" "$MISE"
need mix "$MISE" "$MISE"
need node "$MISE" "$MISE"
need npm "$MISE" "$MISE"
need jq "brew install jq" "sudo apt-get install jq"

# The scripts in scripts/ci read TOML with `tomllib` (Python 3.11) and the workflows with PyYAML.
before=$missing
need python3 "brew install python3" "sudo apt-get install python3 python3-yaml"
if [ "$missing" -ne "$before" ]; then
  : # not there, or a mise shim that can't run: named above
elif ! python3 -c 'import tomllib' 2>/dev/null; then
  absent "python3 is older than 3.11 ($(python3 --version 2>&1), $(command -v python3))" \
    "$([ "$system" = Darwin ] && echo "brew install python3" || echo "from your distribution, or mise use -g python@3.13")"
elif ! python3 -c 'import yaml' 2>/dev/null; then
  absent "PyYAML is missing (for $(command -v python3))" \
    "$([ "$system" = Darwin ] && echo "python3 -m pip install --user --break-system-packages pyyaml" || echo "sudo apt-get install python3-yaml, or python3 -m pip install pyyaml")"
fi

if [ "$missing" -ne 0 ]; then
  echo "$missing to mend. See CONTRIBUTING.md § Without Devcontainer."
  exit 1
fi
echo "✅ All required tools found"
