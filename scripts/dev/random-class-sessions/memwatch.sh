#!/bin/bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
# Kills a node of a random session (its command line names the workspace fzi<seed>_) above 1.5 GB and notes it.
while :; do for p in $(pgrep -x beam.smp); do r=$(awk '/VmRSS/{print $2}' /proc/$p/status 2>/dev/null); w=$(tr '\0' ' ' </proc/$p/cmdline 2>/dev/null | grep -o 'fzi[0-9_]*' | head -1); if [ -n "$w" ] && [ "${r:-0}" -gt 1500000 ]; then echo "$(date) GROWTH $w rss $r" >> growth.log; kill -9 $p; fi; done; sleep 2; done
