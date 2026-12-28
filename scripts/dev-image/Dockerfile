# syntax=docker/dockerfile:1
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# ghcr.io/jamesc/beamtalk-dev: the tools that `just ci-changed` needs, and none of Beamtalk's
# sources (BT-7273). See docs/development/dev-image.md. Built by build.sh in this folder with
# the repository as its context, tried by try.sh.
#
# Whoever runs it may have no rights, any uid, an empty home and a read-only system. So nothing
# here lies in a home, and everything is readable by all.

# By tag, not by digest: the weekly build is there to take Ubuntu's security updates.
FROM ubuntu:24.04

ENV LANG=C.UTF-8 \
    RUSTUP_HOME=/opt/rustup \
    MIX_HOME=/opt/mix \
    MISE_DATA_DIR=/usr/local/share/mise \
    MISE_TRUSTED_CONFIG_PATHS=/ \
    PATH=/opt/cargo/bin:/usr/local/share/mise/shims:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin

# The script downloads before it installs packages, so these two come first.
RUN apt-get update -q \
    && DEBIAN_FRONTEND=noninteractive apt-get upgrade -y -q \
    && DEBIAN_FRONTEND=noninteractive apt-get install -y -q --no-install-recommends ca-certificates curl \
    && rm -rf /var/lib/apt/lists/*

# CARGO_HOME only here: later cargo has to write to the user's own home. The script installs
# `stable`; only the toolchain that the repository pins stays, as a user can't fetch it here.
# The versions of Erlang and Elixir go to /etc, as the script sets them in root's home, which no
# user has: `erl` would then only start inside of a clone. Node comes first, at the version that
# CI has too: the script would take the newest LTS, and leaves one alone that is there.
RUN --mount=type=secret,id=github_token,env=GITHUB_TOKEN \
    --mount=type=bind,source=scripts/setup-cloud.sh,target=/src/scripts/setup-cloud.sh \
    --mount=type=bind,source=.tool-versions,target=/src/.tool-versions \
    --mount=type=bind,source=rust-toolchain.toml,target=/src/rust-toolchain.toml \
    set -eu; cd /src; \
    export CARGO_HOME=/opt/cargo DEBIAN_FRONTEND=noninteractive; \
    node="$(awk '$1 == "nodejs" {print $2}' .tool-versions)"; \
    archive="node-v$node-linux-x64.tar.gz"; \
    fetch() { curl -fsSL --proto '=https' --retry 5 --retry-all-errors -o "/tmp/$1" "https://nodejs.org/dist/v$node/$1"; }; \
    fetch "$archive"; fetch SHASUMS256.txt; \
    (cd /tmp && grep " $archive\$" SHASUMS256.txt | sha256sum -c -); \
    tar -xzf "/tmp/$archive" -C /usr/local --strip-components=1 --no-same-owner --wildcards '*/bin' '*/include' '*/lib' '*/share'; \
    SKIP_SKILLS=1 CLAUDE_PROJECT_DIR=/src bash scripts/setup-cloud.sh </dev/null; \
    rustup set profile minimal; \
    rustup toolchain install; \
    rust="$(rustup show active-toolchain | cut -d' ' -f1)"; \
    rustup default "$rust"; \
    ! rustup component list --installed | grep -q '^rust-docs' || rustup component remove rust-docs; \
    rustup toolchain uninstall stable; \
    mkdir -p /etc/mise; \
    { echo '[tools]'; awk '$1 ~ /^(erlang|elixir)$/ {print $1 " = \"" $2 "\""}' .tool-versions; } >/etc/mise/config.toml; \
    rm -rf /var/lib/apt/lists/* /opt/cargo/registry /opt/cargo/git /opt/cargo/binstall.toml /root/.cache /root/.config /root/.local /root/.npm /tmp/*

# The downloads that every clone needs, laid out as in a home: `cp -r /opt/cache/. ~`. The whole
# repository is only mounted, and what is written to it is thrown away. Mix has no cache for
# dependencies from git: their checkouts go to /opt/clone, laid out as in a clone.
# `cp -r /opt/clone/. .` there, and Mix asks the network only for another version (BT-7329).
RUN --mount=type=bind,target=/repo,rw \
    set -eu; export HOME=/opt/cache; mkdir -p "$HOME"; \
    cd /repo; cargo fetch --locked; cargo fetch --locked --manifest-path fuzz/Cargo.toml; \
    for dir in vscode github-chrome; do (cd "editors/$dir" && npm ci --ignore-scripts --no-audit --no-fund); done; \
    (cd editors/liveview && ELIXIR_ERL_OPTIONS=+fnu mix deps.get); \
    mkdir -p /opt/clone; \
    for git in editors/liveview/deps/*/.git; do [ ! -e "$git" ] || cp -r --parents "${git%/.git}" /opt/clone; done; \
    (cd runtime && rebar3 as test get-deps); \
    rm -rf "$HOME/.cargo/registry/src" "$HOME/.npm/_logs" "$HOME/.local" "$HOME/.cache/mise" /tmp/*; \
    chmod -R a+rX "$HOME" /opt/clone

# Last, as the build needs mise online: a user behind a firewall would wait for 12 seconds each
# time that one of its programs starts.
ENV MISE_OFFLINE=1

USER 1000:1000
WORKDIR /
