#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Tries an image of build.sh the way it is meant to be used: a user without rights, an empty
# home, a read-only system. `dev-image.yml` publishes only an image that passed both steps.
# See docs/development/dev-image.md.
#
#   tools  Every tool starts in an empty folder, without a network, and all files can be read.
#   build  `scripts/check-tools.sh`, the downloads of `just lint` and the editors' tests, and
#          `just build`, in a clone of this checkout's commit. Also without a network: all of it
#          has to come from /opt/cache and /opt/clone in the image.
#
# Usage: scripts/dev-image/try.sh IMAGE tools|build

set -euo pipefail

image="${1:?Usage: scripts/dev-image/try.sh IMAGE tools|build}"
step="${2:?Usage: scripts/dev-image/try.sh IMAGE tools|build}"
repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"

flags=(
  --rm --init --pull=never --network=none
  --user=1000:1000 --cap-drop=all --security-opt=no-new-privileges
  --read-only "--tmpfs=/tmp:exec,mode=1777"
)

tools() {
  docker run "${flags[@]}" --env HOME=/tmp/home "${image}" bash -c '
    mkdir -p /tmp/home /tmp/empty; cd /tmp/empty
    bad=0
    try() { local out; out="$("$@" 2>&1)" && echo "ok: $*" || { bad=1; echo "FAILED: $*: ${out}"; }; }
    try erl -noshell -eval "halt(0)."
    try escript /usr/local/bin/rebar3 --version
    for tool in elixir mix rebar3 cargo rustc rustfmt node npm npx git gh jq python3 cc make curl shellcheck just; do
      try "${tool}" --version
    done
    try cargo clippy --version
    try cargo nextest --version
    try python3 -c "import tomllib, yaml"
    try test "$(locale charmap)" = UTF-8
    closed="$(find / -xdev \( -path /proc -o -path /sys -o -path /root \) -prune -o \
      \( -type d ! -perm -o=rx -o -type f ! -perm -o=r \) -print 2>/dev/null |
      grep -E "^/(opt|usr/local|etc/(mise|profile.d))(/|$)")"
    [ -z "${closed}" ] || { bad=1; echo "FAILED: not for all to read:"; echo "${closed}" | head; }
    for name in claude codex nono; do
      ! command -v "${name}" || { bad=1; echo "FAILED: ${name} is in the image"; }
    done
    ! env | grep -iE "proxy|token|secret|password" || { bad=1; echo "FAILED: these variables are in the image"; }
    exit "${bad}"
  '
  # As root, which can read every file. What it prints counts: grep fails for any file it can't
  # read. The second form is that of the tokens of GitHub Actions.
  local found
  found="$(docker run --rm --pull=never --network=none --user=0 "${image}" sh -c '
    grep -rIlE "gh[a-z]_[A-Za-z0-9]{30}|gh[a-z]_[0-9]+_eyJ[A-Za-z0-9_-]{20}|github_pat_[A-Za-z0-9]{20}" \
      /etc /opt /root /home /usr/local /var /tmp || true
  ')"
  [ -z "${found}" ] || { echo "FAILED: a token is in these files:"; echo "${found}"; return 1; }
}

build() {
  work="$(docker volume create)"
  trap 'docker volume rm -f "${work}" >/dev/null' EXIT
  docker run --rm --pull=never --user=0 -v "${work}:/work" "${image}" chown 1000:1000 /work
  docker run "${flags[@]}" --env HOME=/work/home -v "${work}:/work" -v "${repo}:/repo:ro" "${image}" bash -euc '
    mkdir /work/home
    cp -r /opt/cache/. "${HOME}"
    git config --global safe.directory "*"
    git clone --quiet --no-local /repo /work/beamtalk
    cd /work/beamtalk
    cp -r /opt/clone/. .
    bash scripts/check-tools.sh
    test "$(node --version)" = "v$(sed -n "s/^nodejs //p" .tool-versions)"
    # What `just lint` and the tests of the editors download, before the long part.
    cargo fetch --locked --offline --manifest-path fuzz/Cargo.toml
    for dir in vscode github-chrome; do (cd "editors/${dir}" && npm ci --offline --ignore-scripts --no-audit --no-fund); done
    (cd editors/liveview && ELIXIR_ERL_OPTIONS=+fnu mix deps.get)
    time just build
    du -sh /work/beamtalk "${HOME}"
  '
}

case "${step}" in
  tools | build) "${step}" ;;
  *) echo "unknown step: ${step}" >&2; exit 2 ;;
esac
