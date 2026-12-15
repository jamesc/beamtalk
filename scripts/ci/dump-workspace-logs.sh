#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Surfaces epmd state and the most recent workspace logs of a failed job. The
# recurring "REPL did not report port" flake (BT-1599) means a workspace BEAM
# node booted but never became healthy, and the logs are the only diagnostics;
# they are unrecoverable once the runner is gone.
#
# startup.log holds VM boot / -eval crash output; workspace.log holds the OTP
# logger stream where beamtalk_ws_handler writes session/auth failures (e.g.
# "Session creation failed"). The "port accepting TCP but WS health check
# failed" flake (BT-2532) leaves startup.log empty, and the real cause is in
# workspace.log, so dump both.
#
# Usage: dump-workspace-logs.sh
set -uo pipefail

epmd -names || true
# shellcheck disable=SC2012 # the names come from our own glob; `ls -t` orders by age
for f in $(ls -t "$HOME"/.beamtalk/workspaces/*/startup.log "$HOME"/.beamtalk/workspaces/*/workspace.log 2>/dev/null | head -10); do
  echo "=== $f ==="
  cat "$f"
done
