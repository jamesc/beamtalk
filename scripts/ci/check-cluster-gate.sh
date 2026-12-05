#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Guard (BT-5729): the `cluster` path filter in .github/workflows/ci.yml
# (which gates the three-node `test-cluster` job) covers every runtime module
# the distribution tests exercise. Without it, a PR that changes such a module
# skips the cluster run and a break shows up on main.
#
# The modules checked are:
#   * every `beamtalk_*` module called by name (`beamtalk_x:`) from
#     runtime/apps/*/test/beamtalk_dist_*_tests.erl or passed as the module of
#     an rpc/erpc/peer call there (`rpc:call(Node, beamtalk_x, ...)`), every `beamtalk_*`
#     name in examples/cluster's sources, tests and scripts, that has a source
#     file under runtime/apps/*/src (test-support modules excluded);
#   * the modules listed in scripts/ci/cluster-gate-modules.txt, which the
#     tests reach only through other runtime modules (an entry the scan already
#     finds, or one with no source file, fails).
#
# Each module's source path must match one of the `cluster=$(flag matches ...)`
# patterns, with the same shell-glob rule the filter uses (`*` crosses `/`).
#
# To clear a failure: add the path (or a glob) to the `cluster` filter in
# ci.yml, or fix the list entry the message names.
#
# Usage: scripts/ci/check-cluster-gate.sh [path/to/ci.yml]

set -euo pipefail

REPO_ROOT="$(git rev-parse --show-toplevel)"
cd "$REPO_ROOT"

CI_YML="${1:-.github/workflows/ci.yml}"
LIST=scripts/ci/cluster-gate-modules.txt

# The filter's patterns: the words of the `cluster=$(flag matches ...)` block,
# up to the line that closes the `$(`.
patterns=()
# shellcheck disable=SC2016 # the sed expressions match a literal `$(`.
while IFS= read -r word; do
    patterns+=("$word")
done < <(
    awk '
        /cluster=\$\(flag matches/ { on = 1 }
        on { print; if ($0 ~ /\)[[:space:]]*$/) exit }
    ' "$CI_YML" \
        | sed -e 's/cluster=\$(flag matches//' -e 's/)[[:space:]]*$//' -e 's/\\[[:space:]]*$//' \
        | tr -s ' \t' '\n' \
        | sed -e "s/^'//" -e "s/'$//" \
        | grep -v '^$' || true
)

if [ "${#patterns[@]}" -eq 0 ]; then
    echo "❌ no \`cluster=\$(flag matches ...)\` filter found in $CI_YML"
    exit 1
fi

# Modules the tests name directly: called as `beamtalk_x:f(...)`, or passed as
# the module of a remote call (`rpc:call(Node, beamtalk_x, f, Args)`, likewise
# erpc and peer; the files are joined into one line so a call split across
# lines is still seen).
scanned="$(
    {
        cat runtime/apps/*/test/beamtalk_dist_*_tests.erl \
            | grep -oE '(^|[^a-z0-9_])beamtalk_[a-z0-9_]+:' \
            | sed -E 's/^[^b]*//; s/:$//'
        cat runtime/apps/*/test/beamtalk_dist_*_tests.erl \
            | tr '\n' ' ' \
            | grep -oE '(rpc|erpc|peer):[a-z_]+\([^,()]*,[[:space:]]*beamtalk_[a-z0-9_]+' \
            | sed -E 's/.*,[[:space:]]*//'
        find examples/cluster -type f \( -name '*.bt' -o -name '*.sh' -o -name '*.toml' \) \
            -exec cat {} + \
            | grep -oE '(^|[^a-z0-9_])beamtalk_[a-z0-9_]+' \
            | sed -E 's/^[^b]*//'
    } | sort -u
)"

# Modules the list names.
listed="$(sed -e 's/#.*//' -e 's/[[:space:]]//g' "$LIST" | grep -v '^$' | sort -u)"

missing=()
stale=()
redundant=()

src_of() {
    # The module's source file outside the test-support app, if any.
    local f
    for f in runtime/apps/*/src/"$1".erl; do
        case "$f" in
            runtime/apps/beamtalk_test_support/*) ;;
            *) [ -f "$f" ] && { echo "$f"; return 0; } ;;
        esac
    done
    return 1
}

covered() {
    local pat
    for pat in "${patterns[@]}"; do
        # shellcheck disable=SC2254
        case "$1" in $pat) return 0 ;; esac
    done
    return 1
}

check() {
    local module="$1" origin="$2" path
    if ! path="$(src_of "$module")"; then
        [ "$origin" = list ] && stale+=("$module")
        return 0
    fi
    covered "$path" || missing+=("$path ($origin)")
}

while IFS= read -r m; do [ -n "$m" ] && check "$m" tests; done <<< "$scanned"
while IFS= read -r m; do
    [ -n "$m" ] || continue
    if grep -qx "$m" <<< "$scanned"; then
        redundant+=("$m")
    else
        check "$m" list
    fi
done <<< "$listed"

status=0
if [ "${#stale[@]}" -gt 0 ]; then
    echo "❌ $LIST names modules with no source file under runtime/apps/*/src:"
    printf '    %s\n' "${stale[@]}"
    status=1
fi
if [ "${#redundant[@]}" -gt 0 ]; then
    echo "❌ $LIST names modules the distribution tests already call directly; remove them:"
    printf '    %s\n' "${redundant[@]}"
    status=1
fi
if [ "${#missing[@]}" -gt 0 ]; then
    echo "❌ the \`cluster\` path filter in $CI_YML does not match these modules the"
    echo "   distribution tests exercise, so a change to them skips test-cluster:"
    printf '    %s\n' "${missing[@]}" | sort -u
    echo "   Add each path (or a glob) to the \`cluster=\$(flag matches ...)\` list."
    status=1
fi
[ "$status" -eq 0 ] && echo "✅ the cluster path filter covers every module the distribution tests exercise"
exit "$status"
