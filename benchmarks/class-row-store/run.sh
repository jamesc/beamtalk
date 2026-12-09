#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
# Measurements behind ADR 0158. Needs only OTP; does not touch the runtime.
set -euo pipefail
cd "$(dirname "$0")"
out="$(mktemp -d)"
trap 'rm -rf "$out"' EXIT
erlc -o "$out" gs.erl
ERL_FLAGS="-pa $out" escript micro.escript
escript ets_options.escript
