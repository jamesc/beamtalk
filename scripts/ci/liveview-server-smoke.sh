#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# BT-5189: run the built LiveView IDE release's `bin/server <workspace-id>`
# once, the way a user does, and check it serves HTTP.
#
# Usage: scripts/ci/liveview-server-smoke.sh <dist-liveview-dir>
#
# The workspace is a stand-in: a BEAMTALK_HOME holding
# workspaces/<id>/{metadata.json,cookie}, which is all `bin/server <id>` reads
# to resolve BT_WORKSPACE_NODE / BT_WORKSPACE_COOKIE_FILE. No workspace node needs
# to run: the front boots and serves its pages without one (it attaches on
# LiveView mount). SECRET_KEY_BASE is left unset, so the launcher's own key
# generation is exercised too.
#
# BT-7277: also that the agent is off unless ide.toml asks for it, and that the runtime
# which the release carries for it starts there. A release built without it (`just
# dist-liveview` without a build of Beamtalk) has to say so instead.
set -euo pipefail

dist=${1:?usage: liveview-server-smoke.sh <dist-liveview-dir>}
dist=$(cd -P -- "$dist" && pwd)

work=$(mktemp -d)
server_pid=
cleanup() {
    if [ -n "$server_pid" ]; then
        kill "$server_pid" 2>/dev/null || true
        wait "$server_pid" 2>/dev/null || true
    fi
    rm -rf "$work"
}
trap cleanup EXIT

ws_id=ci-smoke
ws_dir="$work/home/workspaces/$ws_id"
mkdir -p "$ws_dir"
printf '{"node_name": "beamtalk_workspace_%s@localhost"}\n' "$ws_id" >"$ws_dir/metadata.json"
printf 'ci-smoke-cookie\n' >"$ws_dir/cookie"
port_file="$work/port"
log="$work/server.log"

# The agent asked for, and a stand-in for the installed Beamtalk: only its version and
# the place of its programs are asked for before an agent starts.
printf '[agent]\nprovider = "claude"\n' >"$work/home/ide.toml"
version=$(ls "$dist/lib" | sed -n 's/^bt_attach-//p')
mkdir -p "$work/bin"
touch "$work/bin/beamtalk-exec" "$work/bin/beamtalk-mcp"
printf '#!/bin/sh\ncase "$1" in --version) echo "beamtalk %s" ;; *) echo "%s" ;; esac\n' \
    "$version" "$work" >"$work/bin/beamtalk"
chmod +x "$work/bin/beamtalk"

status_line=$(env -u BT_IDE_AGENT -u BT_IDE_CONFIG BEAMTALK_HOME="$work" SECRET_KEY_BASE=ci-smoke PORT=0 \
    "$dist/bin/bt_attach" eval 'Application.load(:bt_attach); IO.inspect(BtAttach.Agent.status())' | tail -n 1)
if [ "$status_line" != "{:off, :not_configured}" ]; then
    echo "❌ Without a setting the agent should be off, the release says $status_line" >&2
    exit 1
fi

# With a name, so that `bin/bt_attach rpc` below can ask the running front.
export RELEASE_DISTRIBUTION=sname RELEASE_NODE="bt_smoke_$$"
export BEAMTALK_CLI_PATH="$work/bin/beamtalk"
env -u SECRET_KEY_BASE \
    BEAMTALK_HOME="$work/home" \
    PORT=0 \
    BT_ATTACH_PORT_FILE="$port_file" \
    "$dist/bin/server" "$ws_id" >"$log" 2>&1 &
server_pid=$!

# Wait (up to 60 s) for the endpoint to report its bound port.
for _ in $(seq 1 120); do
    [ -s "$port_file" ] && break
    if ! kill -0 "$server_pid" 2>/dev/null; then
        echo "❌ bin/server exited before serving:" >&2
        cat "$log" >&2
        exit 1
    fi
    sleep 0.5
done

if [ ! -s "$port_file" ]; then
    echo "❌ bin/server did not report a port within 60 s:" >&2
    cat "$log" >&2
    exit 1
fi

port=$(tr -d '[:space:]' <"$port_file")
# -L: `/` only leads to `/next` (BT-7339), and that page is what has to answer.
status=$(curl -sL -o /dev/null -w '%{http_code}' "http://127.0.0.1:${port}/")

grep -q "LiveView IDE → beamtalk_workspace_${ws_id}@localhost" "$log" || {
    echo "❌ bin/server did not resolve the workspace node:" >&2
    cat "$log" >&2
    exit 1
}
grep -q "generated an ephemeral one" "$log" || {
    echo "❌ bin/server did not generate SECRET_KEY_BASE:" >&2
    cat "$log" >&2
    exit 1
}

case "$status" in
2??)
    echo "✅ bin/server ${ws_id} served HTTP ${status} on port ${port}"
    ;;
*)
    echo "❌ bin/server answered HTTP ${status} on port ${port}:" >&2
    cat "$log" >&2
    exit 1
    ;;
esac

if [ -d "$dist/lib/bt_attach-$version/priv/agent" ]; then
    expected='{:embedded, true, :ok}'
else
    expected='{:embedded, true, :no_files}'
fi
said=$(BEAMTALK_HOME="$work/home" "$dist/bin/bt_attach" rpc '
    before = Process.whereis(:beamtalk_runtime_sup) == nil
    result = with {:error, {reason, _}} <- BtAttach.Agent.Runtime.ensure_started(), do: reason, else: ({:ok, _} -> :ok)
    IO.inspect({:code.get_mode(), before, result})' | tail -n 1)
if [ "$said" != "$expected" ]; then
    echo "❌ The agent's runtime: expected $expected, the front says $said" >&2
    cat "$log" >&2
    exit 1
fi
echo "✅ The agent is off by default; asked for, its runtime in the front: $said"
curl -sfL -o /dev/null "http://127.0.0.1:${port}/" || {
    echo "❌ The front no longer answers after that" >&2
    exit 1
}
