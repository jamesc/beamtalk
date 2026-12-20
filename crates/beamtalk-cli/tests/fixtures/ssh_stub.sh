#!/bin/sh
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# A stand-in for `ssh` in the `ssh://` end-to-end tests (ADR 0165, BT-6552).
# Tests run it as BEAMTALK_SSH_COMMAND="sh <this file>". It checks the argument
# vector Beamtalk builds, then runs the remote half on this machine: the one
# remote command string after `--` and the destination, through `sh -c`, as
# sshd hands it to the login shell.
#
#   SSH_STUB_LOG   if set, each argument is written to it, one per line,
#                  before anything else (a test asserts the argv, or that the
#                  stub never ran)
#   SSH_STUB_EXIT  if set, exit with this status instead of running anything
#                  (ssh's own failure is 255)
#   SSH_STUB_HOME  the directory the remote command starts in (default: $HOME)

if [ -n "$SSH_STUB_LOG" ]; then
    printf '%s\n' "$@" > "$SSH_STUB_LOG"
fi

fail() {
    echo "ssh-stub: $*" >&2
    exit 254
}

saw_alive=no
while [ $# -gt 0 ]; do
    case "$1" in
        --) shift; break ;;
        -t|-T) ;;
        -p)
            shift
            case "$1" in ''|*[!0-9]*) fail "-p needs a port, got '$1'" ;; esac ;;
        -o)
            shift
            case "$1" in
                ServerAliveInterval=15) saw_alive=yes ;;
                BatchMode=yes) ;;
                *) fail "unexpected -o $1" ;;
            esac ;;
        *) fail "unexpected option before --: $1" ;;
    esac
    shift
done

[ "$saw_alive" = yes ] || fail "no -o ServerAliveInterval=15"
[ $# -ge 1 ] || fail "no destination after --"
case "$1" in -*) fail "destination looks like an option: $1" ;; esac
shift
[ $# -eq 1 ] || fail "expected one remote command string, got $#"

if [ -n "$SSH_STUB_EXIT" ]; then
    echo "ssh-stub: exiting $SSH_STUB_EXIT as asked" >&2
    exit "$SSH_STUB_EXIT"
fi

cd "${SSH_STUB_HOME:-$HOME}" || fail "cannot cd to the remote home"
exec sh -c "$1"
