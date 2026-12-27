#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Builds the image of scripts/dev-image/Dockerfile from this checkout, and labels it with the
# commit, the versions of the tools as they start in it, and the git ids of the files that
# decide what is in it (`git hash-object`). See docs/development/dev-image.md.
#
# Usage: scripts/dev-image/build.sh IMAGE [argument for `docker build` ...]

set -euo pipefail

image="${1:?Usage: scripts/dev-image/build.sh IMAGE [argument for docker build ...]}"
shift
cd "$(dirname "${BASH_SOURCE[0]}")/../.."

prefix=io.github.jamesc.beamtalk

# One manifest without attestations: an index would leave parts without a tag on ghcr, and
# `bt-ci prune-dev-images` deletes old versions without a tag.
build=(docker build --provenance=false --sbom=false)

# Optional: a token that may only read lifts GitHub's limit for anonymous requests. As a secret
# of BuildKit it isn't stored in the image.
[ -z "${GITHUB_TOKEN:-}" ] || set -- --secret id=github_token,env=GITHUB_TOKEN "$@"

"${build[@]}" "$@" --pull -f scripts/dev-image/Dockerfile -t "${image}" .

# Which Node, gh and Ubuntu it became is only known now, so the labels come in a second step.
versions="$(docker run --rm --network=none --env HOME=/tmp "${image}" sh -euc '
  echo "ubuntu $(. /etc/os-release; echo "${VERSION_ID}")"
  echo "erlang $(cat "$(erl -noshell -eval "io:put_chars(code:root_dir()), halt().")"/releases/*/OTP_VERSION)"
  echo "elixir $(elixir --short-version)"
  echo "rebar3 $(rebar3 --version | cut -d" " -f2)"
  echo "rust $(rustc --version | cut -d" " -f2)"
  echo "node $(node --version | tr -d v)"
  echo "npm $(npm --version)"
  echo "just $(just --version | cut -d" " -f2)"
  echo "cargo-nextest $(cargo nextest --version | sed -n "1s/^cargo-nextest \([^ ]*\).*/\1/p")"
  echo "gh $(gh --version | sed -n "1s/^gh version \([^ ]*\).*/\1/p")"
  echo "python $(python3 --version | cut -d" " -f2)"
')"

labels=(
  --label "org.opencontainers.image.title=beamtalk-dev"
  --label "org.opencontainers.image.description=The tools that work on Beamtalk needs, without its sources"
  --label "org.opencontainers.image.source=https://github.com/jamesc/beamtalk"
  --label "org.opencontainers.image.documentation=https://github.com/jamesc/beamtalk/blob/main/docs/development/dev-image.md"
  --label "org.opencontainers.image.revision=$(git rev-parse HEAD)"
  --label "org.opencontainers.image.created=$(date -u +%Y-%m-%dT%H:%M:%SZ)"
  --label "org.opencontainers.image.version="
  --label "org.opencontainers.image.ref.name="
  --label "${prefix}.caches=/opt/cache"
)
while read -r tool version; do
  [ -n "${version}" ] || { echo "no version of ${tool} found in the image" >&2; exit 1; }
  labels+=(--label "${prefix}.version.${tool}=${version}")
done <<< "${versions}"
for file in scripts/setup-cloud.sh .tool-versions rust-toolchain.toml scripts/dev-image/Dockerfile; do
  labels+=(--label "${prefix}.file.${file}=$(git hash-object "${file}")")
done

echo "FROM ${image}" | "${build[@]}" "${labels[@]}" -t "${image}" -
docker image inspect --format '{{range $k, $v := .Config.Labels}}{{$k}}={{$v}}{{"\n"}}{{end}}' "${image}"
