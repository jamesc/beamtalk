#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Tests for scripts/install.sh (BT-5087): the checksum is mandatory unless
# --insecure-skip-checksum is given, an install replaces the previous one
# instead of extracting over it, and --uninstall removes it. BT-5307: --edge
# installs on every target edge.yml builds, and only on those. BT-5761: the
# latest release is resolved from the github.com redirect, not the rate-limited
# GitHub API. BT-7095: an install that running workspaces use is left alone.
#
# install.sh downloads with `curl --proto '=https'`, so the tests put a fake
# `curl` first on PATH that serves a local fixture directory. The --edge tests
# also put a fake `uname` first, so every target's detection runs on any host.
set -u
unset BEAMTALK_RELEASES_URL

SCRIPT="$(cd "$(dirname "$0")/../.." && pwd)/scripts/install.sh"
T="$(mktemp -d)"
trap 'rm -rf "$T"' EXIT
FAILED=0

check() { # name, exit-status-of-the-assertion (0 = pass)
    if [ "$2" -eq 0 ]; then echo "ok   - $1"; else echo "FAIL - $1"; FAILED=1; fi
}

no_entries() { # dir, name-prefix: true when no entry of dir starts with the prefix
    for e in "$1"/"$2"*; do
        if [ -e "$e" ] || [ -L "$e" ]; then return 1; fi
    done
    return 0
}

# ── fake curl ──
# BT-5761: the "latest release" lookup is also faked. The web URL
# .../releases/latest answers a `-w '%{redirect_url}'` with $FAKE_REDIRECT, and
# the API URL answers with the body $FAKE_API_BODY.
mkdir -p "$T/fakebin"
cat > "$T/fakebin/curl" <<'FAKE'
#!/bin/sh
echo "$*" >> "${FAKE_CURL_LOG:-/dev/null}"
out=""; url=""; wfmt=""
while [ $# -gt 0 ]; do
    case "$1" in
        -o) out="$2"; shift 2 ;;
        -w) wfmt="$2"; shift 2 ;;
        -H|--proto|--proto-redir) shift 2 ;;
        -*) shift ;;
        *) url="$1"; shift ;;
    esac
done
case "$url" in
    https://api.github.com/repos/*/releases/latest)
        printf '%s' "${FAKE_API_BODY:-}"; exit 0 ;;
    https://github.com/*/releases/latest)
        [ "$wfmt" = '%{redirect_url}' ] && printf '%s' "${FAKE_REDIRECT:-}"
        exit 0 ;;
esac
# A download that takes until the test says so.
if [ -n "${FAKE_HOLD:-}" ]; then
    case "$url" in *.tar.gz) echo up > "$FAKE_HOLD.up"; read -r _ < "$FAKE_HOLD.go" ;; esac
fi
src="$FAKE_RELEASE_DIR/$(basename "$url")"
[ -f "$src" ] || exit 22
cp "$src" "$out"
FAKE
chmod +x "$T/fakebin/curl"

# ── an unwritable --prefix (BT-5318, BT-5549) ──
# These run on every host, Windows (Git Bash) included, before the fixture
# release below, which needs a supported tar.gz target. The check happens
# before any download, so the fake curl serves nothing here.
# A path as the user typed it: Git Bash sees /c/..., the user C:\... .
# The expected name is built here from a directory known to exist plus the
# rest, not by the installer's own fallback (BT-5751): an independent oracle.
# Never empty: an empty expected name would match any output.
expected_native() { # existing-dir, rest-or-empty
    if command -v cygpath >/dev/null 2>&1; then
        n=$(cygpath -w "$1") || n=""
        [ -n "$n" ] || { echo "expected_native: cygpath -w '$1' failed" >&2; return 1; }
        if [ -n "$2" ]; then printf '%s\\%s' "$n" "$2"; else printf '%s' "$n"; fi
    elif [ -n "$2" ]; then
        printf '%s/%s' "$1" "$2"
    else
        printf '%s' "$1"
    fi
}
expect_prefix_refused() { # name, prefix, reason-regex, the prefix as the user spells it
    PATH="$T/fakebin:$PATH" FAKE_RELEASE_DIR="$T/none" FAKE_CURL_LOG="$T/curl.log" \
        sh "$SCRIPT" --version 9.9.9 --prefix "$2" >"$T/out" 2>&1; rc=$?
    # The whole name: followed by " (" (its Git Bash form) or ":" (the reason).
    [ $rc -ne 0 ] && [ -n "$4" ] \
        && { grep -qF -- "cannot create install prefix $4 (" "$T/out" \
            || grep -qF -- "cannot create install prefix $4:" "$T/out"; } \
        && grep -qiE "$3" "$T/out" && [ ! -e "$2/bin" ] && [ ! -s "$T/curl.log" ]
    status=$?
    [ $status -eq 0 ] || sed 's/^/    | /' "$T/out"
    rm -f "$T/curl.log"
    check "$1" $status
}
echo 'not a directory' > "$T/a-file"
expect_prefix_refused "a --prefix below a regular file names the prefix, the problem, and downloads nothing" \
    "$T/a-file/bt" 'cannot create.*not a directory' "$(expected_native "$T/a-file" bt)"
# The same prefix typed the Windows way, with backslashes.
case "$(uname -s)" in MINGW*|MSYS*|CYGWIN*)
    expect_prefix_refused "a backslash --prefix below a regular file is named in native form" \
        "$(expected_native "$T/a-file" bt)" 'cannot create.*not a directory' \
        "$(expected_native "$T/a-file" bt)" ;;
esac
# chmod models a read-only directory only for a non-root user on a POSIX host,
# and only there is `ln -s` a real symbolic link.
case "$(uname -s)" in MINGW*|MSYS*|CYGWIN*) ;; *)
    ln -s "$T/nowhere" "$T/dangling"
    expect_prefix_refused "a --prefix below a broken symbolic link names the prefix and the link" \
        "$T/dangling/bt" 'cannot create.*broken symbolic link' "$T/dangling/bt"
    if [ "$(id -u)" != 0 ]; then
        mkdir -p "$T/locked" && chmod 555 "$T/locked"
        expect_prefix_refused "a --prefix in a read-only directory names the prefix and says it is not writable" \
            "$T/locked/bt" 'cannot create.*not writable' "$T/locked/bt"
        chmod 755 "$T/locked"
    fi ;;
esac

# ── fixture release: beamtalk-9.9.9-<platform>.tar.gz ──
case "$(uname -s)-$(uname -m)" in
    Linux-x86_64) PLAT=linux-x86_64 ;;
    Linux-aarch64) PLAT=linux-arm64 ;;
    Darwin-x86_64) PLAT=macos-x86_64 ;;
    Darwin-arm64) PLAT=macos-arm64 ;;
    *) echo "skip - the fixture-release tests need a tar.gz target"; exit $FAILED ;;
esac
mkdir -p "$T/stage/beamtalk-9.9.9/bin" "$T/stage/beamtalk-9.9.9/lib/beamtalk/lib" "$T/release"
printf '#!/bin/sh\necho beamtalk\n' > "$T/stage/beamtalk-9.9.9/bin/beamtalk"
printf '#!/bin/sh\necho exec\n' > "$T/stage/beamtalk-9.9.9/bin/beamtalk-exec"
chmod +x "$T/stage/beamtalk-9.9.9/bin/beamtalk" "$T/stage/beamtalk-9.9.9/bin/beamtalk-exec"
echo new > "$T/stage/beamtalk-9.9.9/lib/beamtalk/lib/new.beam"
mkdir -p "$T/stage/beamtalk-9.9.9/share/beamtalk" "$T/stage/beamtalk-9.9.9/extra"
echo stub > "$T/stage/beamtalk-9.9.9/share/beamtalk/stub.bt"
echo x > "$T/stage/beamtalk-9.9.9/extra/file.txt"
mkdir -p "$T/stage/beamtalk-9.9.9/include"
echo h > "$T/stage/beamtalk-9.9.9/include/beamtalk.h"
ARCHIVE="beamtalk-9.9.9-${PLAT}.tar.gz"
(cd "$T/stage" && tar -czf "$T/release/$ARCHIVE" beamtalk-9.9.9)
if command -v sha256sum >/dev/null 2>&1; then SUM="$(sha256sum "$T/release/$ARCHIVE" | awk '{print $1}')"
else SUM="$(shasum -a 256 "$T/release/$ARCHIVE" | awk '{print $1}')"; fi

run_install() { # prefix, extra args...
    prefix="$1"; shift
    PATH="$T/fakebin:$PATH" FAKE_RELEASE_DIR="$T/release" BEAMTALK_PREFIX="$prefix" \
        FAKE_CURL_LOG="$T/curl.log" \
        sh "$SCRIPT" --version 9.9.9 "$@" >"$T/out" 2>&1
}

# 1. missing checksum: fails, installs nothing, names the escape hatch
P="$T/p1"
run_install "$P"; rc=$?
[ $rc -ne 0 ] && [ ! -e "$P/bin/beamtalk" ] && grep -q -- '--insecure-skip-checksum' "$T/out"
check "missing checksum is an error and installs nothing" $?

# 2. missing checksum with the explicit flag: installs
P="$T/p2"
run_install "$P" --insecure-skip-checksum; rc=$?
[ $rc -eq 0 ] && [ -x "$P/bin/beamtalk" ]
check "--insecure-skip-checksum installs without a checksum file" $?

# 3. mismatching checksum fails even with the file present
echo "0000000000000000000000000000000000000000000000000000000000000000  $ARCHIVE" > "$T/release/$ARCHIVE.sha256"
P="$T/p3"
run_install "$P"; rc=$?
[ $rc -ne 0 ] && [ ! -e "$P/bin/beamtalk" ] && grep -q 'Checksum verification failed' "$T/out"
check "wrong checksum is an error" $?

# 4. good checksum installs; a reinstall drops stale files but keeps unrelated ones
echo "$SUM  $ARCHIVE" > "$T/release/$ARCHIVE.sha256"
P="$T/p4"
mkdir -p "$P/lib/beamtalk/lib" "$P/lib/other"
echo stale > "$P/lib/beamtalk/lib/stale.beam"
echo keep > "$P/lib/other/keep.txt"
run_install "$P"; rc=$?
[ $rc -eq 0 ] && [ -x "$P/bin/beamtalk" ] && [ -f "$P/lib/beamtalk/lib/new.beam" ] \
    && [ ! -e "$P/lib/beamtalk/lib/stale.beam" ] && [ -f "$P/lib/other/keep.txt" ] \
    && no_entries "$P" .beamtalk-stage
check "good checksum installs, replaces stale files, keeps unrelated ones" $?

P4="$P"
# 4b. an archive entry outside bin/ lib/beamtalk share/beamtalk is still installed
[ -f "$P/extra/file.txt" ]
check "other top-level archive entries are merged, not dropped" $?

# 4c. a failure part-way through the swap rolls back every unit already swapped
mkdir -p "$T/mvbin"
cat > "$T/mvbin/mv" <<'FAKEMV'
#!/bin/sh
# fail only the move of the new $FAIL_UNIT into place
case "$*" in *.beamtalk-stage*/"$FAIL_UNIT"\ *) exit 1 ;; esac
exec /bin/mv "$@"
FAKEMV
chmod +x "$T/mvbin/mv"
for unit in share/beamtalk bin/beamtalk; do
    P="$T/p4c-$(echo "$unit" | tr / _)"
    mkdir -p "$P/lib/beamtalk" "$P/share/beamtalk" "$P/bin"
    echo old > "$P/lib/beamtalk/old.txt"
    echo old > "$P/share/beamtalk/old.txt"
    echo oldbin > "$P/bin/beamtalk"
    FAIL_UNIT="$unit" PATH="$T/mvbin:$T/fakebin:$PATH" FAKE_RELEASE_DIR="$T/release" BEAMTALK_PREFIX="$P" \
        sh "$SCRIPT" --version 9.9.9 >"$T/out" 2>&1; rc=$?
    [ $rc -ne 0 ] && [ -f "$P/lib/beamtalk/old.txt" ] && [ ! -e "$P/lib/beamtalk/lib/new.beam" ] \
        && [ -f "$P/share/beamtalk/old.txt" ] && [ "$(cat "$P/bin/beamtalk")" = oldbin ] \
        && no_entries "$P" .beamtalk-
    check "failure while swapping $unit restores the whole previous install" $?
done

# 4e. BT-7248: the programs are there at every moment of an update and of a
# rollback. The commands that change files are wrapped to look before and after
# each call (between two calls nothing can change), and a loop looks all the time,
# also while a command runs. $CUT_AT kills the installer at that look, counting
# those at the commands of the swap.
mkdir -p "$T/lookbin"
cat > "$T/lookbin/look" <<'FAKELOOK'
#!/bin/sh
look() {
    for f in beamtalk beamtalk-exec; do
        [ -e "$LOOK_AT/$f" ] || echo "$f missing $1" >> "$LOOK_LOG.missing"
    done
    case "$1" in *.beamtalk-old.*|*.beamtalk-stage.*) ;; *) return 0 ;; esac
    echo "$1" >> "$LOOK_LOG.looks"
    if [ "$(wc -l < "$LOOK_LOG.looks")" -eq "${CUT_AT:-0}" ]; then
        kill -9 "$PPID"
        exit 1
    fi
}
cmd="$(basename "$0")"
look "before $cmd $*"
rc=0
case "$cmd $*" in
    "mv "*.beamtalk-stage*/"${FAIL_UNIT:-none}"\ *) rc=1 ;;
    "ln "*) if [ -n "${NO_LINKS:-}" ]; then rc=1; else /bin/ln "$@" || rc=$?; fi ;;
    *) "/bin/$cmd" "$@" || rc=$? ;;
esac
look "after $cmd $*"
exit $rc
FAKELOOK
chmod +x "$T/lookbin/look"
for c in mv ln cp rm; do ln -s look "$T/lookbin/$c"; done
old_install() { # prefix: an earlier install whose beamtalk-exec is a symbolic link
    mkdir -p "$1/bin" "$1/lib/beamtalk" "$1/share/beamtalk"
    echo oldbin > "$1/bin/beamtalk"; chmod 555 "$1/bin/beamtalk"
    echo oldexec > "$1/bin/exec-target"
    ln -s exec-target "$1/bin/beamtalk-exec"
    echo old > "$1/lib/beamtalk/old.txt"
    echo old > "$1/share/beamtalk/old.txt"
}
is_old_bin() { # prefix
    [ "$(cat "$1/bin/beamtalk")" = oldbin ] && [ ! -w "$1/bin/beamtalk" -o "$(id -u)" = 0 ] \
        && [ -L "$1/bin/beamtalk-exec" ] && [ "$(cat "$1/bin/beamtalk-exec")" = oldexec ]
}
is_new_bin() { # prefix
    [ -x "$1/bin/beamtalk" ] && [ -x "$1/bin/beamtalk-exec" ] && [ ! -L "$1/bin/beamtalk-exec" ] \
        && [ "$(sh "$1/bin/beamtalk")" = beamtalk ] && [ "$(sh "$1/bin/beamtalk-exec")" = exec ]
}
look_install() { # prefix; $FAIL_UNIT, $NO_LINKS and $CUT_AT as above
    rm -f "$T/look.missing" "$T/look.looks"
    LOOK_AT="$1/bin" LOOK_LOG="$T/look" PATH="$T/lookbin:$T/fakebin:$PATH" \
        FAKE_RELEASE_DIR="$T/release" BEAMTALK_PREFIX="$1" \
        sh "$SCRIPT" --version 9.9.9 >"$T/out" 2>&1
}
for no_links in "" 1; do
    for unit in "" bin/beamtalk-exec share/beamtalk; do
        during="an update"
        [ -z "$unit" ] || during="the rollback after a failure at $unit"
        P="$T/p4e-$no_links-$(echo "$unit" | tr / _)"
        old_install "$P"
        rm -f "$T/loop.missing"
        while :; do
            # The link itself first: on macOS, following a link that is being replaced
            # fails for an instant (EINVAL), though its name is always there.
            [ -e "$P/bin/beamtalk" ] || echo beamtalk >> "$T/loop.missing"
            [ -L "$P/bin/beamtalk-exec" ] || [ -e "$P/bin/beamtalk-exec" ] || echo beamtalk-exec >> "$T/loop.missing"
        done & LOOP=$!
        NO_LINKS="$no_links" FAIL_UNIT="$unit" look_install "$P"; rc=$?
        kill "$LOOP"; wait "$LOOP" 2>/dev/null
        if [ -z "$unit" ]; then [ $rc -eq 0 ] && is_new_bin "$P"
        else [ $rc -ne 0 ] && is_old_bin "$P" && [ -f "$P/share/beamtalk/old.txt" ]; fi &&
            [ -s "$T/look.looks" ] && [ ! -e "$T/look.missing" ] && [ ! -e "$T/loop.missing" ] \
            && no_entries "$P" .beamtalk-old
        status=$?
        [ $status -eq 0 ] || cat "$T/out" "$T/look.missing" "$T/loop.missing" 2>/dev/null
        check "no program is missing during $during${no_links:+ (no hard links)}" $status
    done
done

# 4f. An update that is killed at any point while it replaces programs leaves
# each of them in place, and the journal is enough to roll back.
{ echo 'set -eu'; sed -n '/^rollback_swap() {/,/^}/p; /^move_over() {/,/^}/p' "$SCRIPT"; echo rollback_swap; } > "$T/rollback.sh"
for no_links in "" 1; do
    cuts=0; status=0; n=0
    while [ $n -lt 60 ]; do
        n=$((n + 1))
        P="$T/p4f-$no_links-$n"
        old_install "$P"
        { NO_LINKS="$no_links" CUT_AT=$n look_install "$P"; } 2>/dev/null
        # From the first directory on, the swap is not about programs.
        if grep -qF "mv $P/lib/beamtalk " "$T/look.looks"; then break; fi
        for old in "$P"/.beamtalk-old.*; do
            [ -d "$old" ] || continue
            cuts=$((cuts + 1))
            OLD="$old" sh "$T/rollback.sh" >"$T/out" 2>&1
        done
        if [ -e "$T/look.missing" ] || ! is_old_bin "$P" || ! no_entries "$P" .beamtalk-old; then
            status=1; echo "    | cut at $n: $(tail -1 "$T/look.looks")"
        fi
    done
    [ $status -eq 0 ] && [ $cuts -ge 8 ] && [ $n -lt 60 ]
    check "an update killed at any of $cuts points among the programs can be rolled back${no_links:+ (no hard links)}" $?
done

# 4g. Windows refuses to replace a program that runs, but lets it be renamed. The
# functions of the swap run here with a stand-in for its uname and for such an mv:
# the new beamtalk-exec comes in all the same, and a failure after that, or of the
# last rename itself, brings the old one back.
mkdir -p "$T/busybin"
printf '#!/bin/sh\necho MINGW64_NT-10.0\n' > "$T/busybin/uname"
cat > "$T/busybin/mv" <<'FAKEBUSY'
#!/bin/sh
case "$*" in
    -f\ *) shift
        if [ -e "$2" ]; then echo "refused $2" >> "$BUSY_LOG"; exit 1; fi
        case "$1" in */"${FAIL_UNIT:-none}") exit 1 ;; esac ;;
esac
exec /bin/mv "$@"
FAKEBUSY
chmod +x "$T/busybin/"*
{
    echo 'set -eu; UNIT_N=0'
    for f in rollback_swap move_over install_unit; do sed -n "/^$f() {/,/^}/p" "$SCRIPT"; done
    echo 'install_unit "$STAGE/beamtalk-exec" "$PREFIX/bin/beamtalk-exec"'
    echo 'install_unit "$STAGE/beamtalk-lsp" "$PREFIX/bin/beamtalk-lsp"'
} > "$T/swap.sh"
for unit in "" beamtalk-exec beamtalk-lsp; do
    P="$T/p4g-$unit"; want=newexec; want_rc=0; result="the new one comes in"
    [ -z "$unit" ] || { want=oldexec; want_rc=1; result="the old one is back after a failure at $unit"; }
    mkdir -p "$P/bin" "$P/stage" "$P/.beamtalk-old.x"
    echo oldexec > "$P/bin/beamtalk-exec"
    echo newexec > "$P/stage/beamtalk-exec"
    echo newlsp > "$P/stage/beamtalk-lsp"
    PATH="$T/busybin:$PATH" BUSY_LOG="$P/refused" FAIL_UNIT="${unit:+stage/$unit}" \
        PREFIX="$P" STAGE="$P/stage" OLD="$P/.beamtalk-old.x" sh "$T/swap.sh" >"$T/out" 2>&1; rc=$?
    [ $rc -eq $want_rc ] && [ "$(cat "$P/bin/beamtalk-exec")" = $want ] && [ -s "$P/refused" ]
    check "a running program on Windows: $result" $?
done

# 4d. a directory where a binary should go fails before anything is changed
P="$T/p4d"
mkdir -p "$P/bin/beamtalk" "$P/lib/beamtalk"
echo old > "$P/lib/beamtalk/old.txt"
run_install "$P"; rc=$?
[ $rc -ne 0 ] && [ -f "$P/lib/beamtalk/old.txt" ] && no_entries "$P" .beamtalk-
check "a directory in place of a binary is refused before any change" $?

# 5. uninstall removes beamtalk, keeps unrelated files, needs no network
P="$P4"
PATH="$T/fakebin:$PATH" FAKE_RELEASE_DIR="$T/none" BEAMTALK_PREFIX="$P" sh "$SCRIPT" --uninstall >"$T/out" 2>&1; rc=$?
[ $rc -eq 0 ] && [ ! -e "$P/bin/beamtalk" ] && [ ! -e "$P/lib/beamtalk" ] && [ ! -e "$P/extra" ] && [ -f "$P/lib/other/keep.txt" ]
check "--uninstall removes beamtalk and keeps unrelated files" $?

# 6. uninstall of a beamtalk-only prefix removes the prefix
P="$T/p6"
run_install "$P"; PATH="$T/fakebin:$PATH" BEAMTALK_PREFIX="$P" sh "$SCRIPT" --uninstall >/dev/null 2>&1
[ ! -e "$P" ]
check "--uninstall removes an otherwise empty prefix" $?

# 7. hostile --version / --prefix are refused before any download
for v in 'v1/../x' '1.0;rm' '../x' ''; do
    [ -z "$v" ] && continue
    PATH="$T/fakebin:$PATH" FAKE_RELEASE_DIR="$T/none" BEAMTALK_PREFIX="$T/p7" sh "$SCRIPT" --version "$v" >"$T/out" 2>&1; rc=$?
    [ $rc -ne 0 ] && grep -q "invalid version" "$T/out"
    check "--version '$v' is rejected" $?
done
PATH="$T/fakebin:$PATH" FAKE_RELEASE_DIR="$T/release" sh "$SCRIPT" --version 9.9.9 --prefix "$T/a|b" >"$T/out" 2>&1; rc=$?
[ $rc -ne 0 ] && [ ! -e "$T/a|b" ]
check "--prefix containing '|' is rejected" $?

# 8. BT-5185: every curl download refuses a redirect off https
[ -s "$T/curl.log" ] && ! grep -v -- "--proto-redir =https" "$T/curl.log" | grep -q .
check "curl downloads pin redirects to https (--proto-redir)" $?

# 9. BT-5185: a shared top-level directory (include/) is merged into, never
# replaced or removed wholesale
P="$T/p9"
mkdir -p "$P/include"
echo theirs > "$P/include/other.h"
run_install "$P"; rc=$?
[ $rc -eq 0 ] && [ -f "$P/include/other.h" ] && [ -f "$P/include/beamtalk.h" ]
check "install keeps other files in a shared top-level directory" $?
PATH="$T/fakebin:$PATH" BEAMTALK_PREFIX="$P" sh "$SCRIPT" --uninstall >/dev/null 2>&1
[ -f "$P/include/other.h" ] && [ ! -e "$P/include/beamtalk.h" ]
check "--uninstall keeps other files in a shared top-level directory" $?

# 10. BT-5185: a unit an earlier release installed and a later one dropped is
# still removed by --uninstall (the manifest is merged, not overwritten)
mkdir -p "$T/stage/beamtalk-9.9.8/bin"
cp "$T/stage/beamtalk-9.9.9/bin/beamtalk" "$T/stage/beamtalk-9.9.8/bin/beamtalk"
ARCHIVE8="beamtalk-9.9.8-${PLAT}.tar.gz"
(cd "$T/stage" && tar -czf "$T/release/$ARCHIVE8" beamtalk-9.9.8)
if command -v sha256sum >/dev/null 2>&1; then SUM8="$(sha256sum "$T/release/$ARCHIVE8" | awk '{print $1}')"
else SUM8="$(shasum -a 256 "$T/release/$ARCHIVE8" | awk '{print $1}')"; fi
echo "$SUM8  $ARCHIVE8" > "$T/release/$ARCHIVE8.sha256"
P="$T/p10"
run_install "$P" && PATH="$T/fakebin:$PATH" FAKE_RELEASE_DIR="$T/release" BEAMTALK_PREFIX="$P" \
    sh "$SCRIPT" --version 9.9.8 >"$T/out" 2>&1 \
    && PATH="$T/fakebin:$PATH" BEAMTALK_PREFIX="$P" sh "$SCRIPT" --uninstall >/dev/null 2>&1
[ ! -e "$P/extra/file.txt" ] && [ ! -e "$P/include/beamtalk.h" ]
check "--uninstall removes units an earlier release installed" $?

# 11. BT-5185: with only a wget that lacks --https-only (BusyBox), the error
# says so instead of failing on an unknown option
mkdir -p "$T/nocurl"
for d in /usr/local/bin /usr/bin /bin; do
    [ -d "$d" ] || continue
    for f in "$d"/*; do
        n="$(basename "$f")"
        case "$n" in curl|wget) continue ;; esac
        [ -e "$T/nocurl/$n" ] || ln -s "$f" "$T/nocurl/$n"
    done
done
cat > "$T/nocurl/wget" <<'FAKEWGET'
#!/bin/sh
case "$*" in *--help*) echo "BusyBox v1.36 multi-call binary. Usage: wget [-cqS] [-O FILE] URL"; exit 1 ;; esac
echo "wget: unrecognized option: https-only" >&2
exit 1
FAKEWGET
chmod +x "$T/nocurl/wget"
PATH="$T/nocurl" BEAMTALK_PREFIX="$T/p11" sh "$SCRIPT" --version 9.9.9 >"$T/out" 2>&1; rc=$?
[ $rc -ne 0 ] && grep -q "does not support --https-only" "$T/out" && [ ! -e "$T/p11/bin/beamtalk" ]
check "BusyBox wget gets a clear error, nothing installed" $?

# 12. BT-5744: a bare top-level directory an older install.sh recorded
# (include, from a wholesale install into a shared prefix) is not migrated as
# "every current child": a file another package added there later is never
# recorded, so --uninstall keeps it. What this release installs is removed.
P="$T/p12"
mkdir -p "$P/include"
echo old > "$P/include/beamtalk.h"
echo theirs > "$P/include/other.h"
printf 'include\n' > "$P/.beamtalk-installed"
run_install "$P"; rc=$?
[ $rc -eq 0 ] && ! grep -qxF include/other.h "$P/.beamtalk-installed" \
    && ! grep -qxF include "$P/.beamtalk-installed" \
    && grep -qxF include/beamtalk.h "$P/.beamtalk-installed"
check "a legacy bare manifest entry does not claim other packages' files" $?
PATH="$T/fakebin:$PATH" BEAMTALK_PREFIX="$P" sh "$SCRIPT" --uninstall >/dev/null 2>&1
[ -f "$P/include/other.h" ] && [ ! -e "$P/include/beamtalk.h" ]
check "--uninstall after a legacy manifest keeps other packages' files" $?

# 12b. BT-5761: with no --version, the latest release is resolved from the
# redirect of github.com/<repo>/releases/latest, not the GitHub API. The API is
# stubbed with its rate-limit body (as on a shared runner IP).
RATE_LIMITED='{"message":"API rate limit exceeded for 203.0.113.7. (But here'"'"'s the good news: Authenticated requests get a higher rate limit.)","documentation_url":"https://docs.github.com/rest/overview/resources-in-the-rest-api#rate-limiting"}'
REDIRECT_OK="https://github.com/jamesc/beamtalk/releases/tag/v9.9.9"
run_latest() { # prefix, redirect, api-body
    : > "$T/latest-curl.log"
    PATH="$T/fakebin:$PATH" FAKE_RELEASE_DIR="$T/release" FAKE_CURL_LOG="$T/latest-curl.log" \
        FAKE_REDIRECT="$2" FAKE_API_BODY="$3" BEAMTALK_PREFIX="$1" \
        BEAMTALK_VERSION= BEAMTALK_NIGHTLY= BEAMTALK_EDGE= GITHUB_TOKEN= GH_TOKEN= \
        sh "$SCRIPT" >"$T/out" 2>&1
}
P="$T/p12b"
run_latest "$P" "$REDIRECT_OK" "$RATE_LIMITED"; rc=$?
[ $rc -eq 0 ] && [ -x "$P/bin/beamtalk" ] \
    && grep -q "/releases/download/v9.9.9/beamtalk-9.9.9-${PLAT}.tar.gz " "$T/latest-curl.log" \
    && ! grep -q "api.github.com" "$T/latest-curl.log"
status=$?; [ $status -eq 0 ] || sed 's/^/    | /' "$T/out"
check "a rate-limited GitHub API does not stop the latest-release install (redirect)" $status

# The redirect is validated against ^v[0-9]+\.[0-9]+\.[0-9]+$; anything else
# (no release yet -> the releases list, a pre-release-shaped or hostile tag,
# another host) falls back to the API, which then names the tag.
for bad in "" "https://github.com/jamesc/beamtalk/releases" \
    "https://github.com/jamesc/beamtalk/releases/tag/v9.9" \
    "https://github.com/jamesc/beamtalk/releases/tag/v9.9.9-rc.1" \
    "https://github.com/jamesc/beamtalk/releases/tag/v9..9" \
    "https://github.com/jamesc/beamtalk/releases/tag/v9.9.9/../../x" \
    "https://github.com/jamesc/beamtalk/releases/tag/9.9.9" \
    "https://evil.example/jamesc/beamtalk/releases/tag/v1.2.3"; do
    P="$T/p12b-fallback"; rm -rf "$P"
    run_latest "$P" "$bad" '{"tag_name": "v9.9.9", "name": "v9.9.9"}'; rc=$?
    [ $rc -eq 0 ] && [ -x "$P/bin/beamtalk" ] && grep -q "api.github.com" "$T/latest-curl.log" \
        && grep -q "/releases/download/v9.9.9/beamtalk-9.9.9-${PLAT}.tar.gz " "$T/latest-curl.log"
    status=$?; [ $status -eq 0 ] || sed 's/^/    | /' "$T/out"
    check "redirect '${bad:-<none>}' is not trusted; the API fallback names the tag" $status
done

# Both failing keeps the existing error: GitHub's message and the way out.
P="$T/p12b-fail"
run_latest "$P" "" "$RATE_LIMITED"; rc=$?
[ $rc -ne 0 ] && [ ! -e "$P/bin/beamtalk" ] \
    && grep -q "Could not determine the latest version" "$T/out" \
    && grep -q "GitHub API: API rate limit exceeded" "$T/out" && grep -q "Set GITHUB_TOKEN" "$T/out"
check "no redirect and a rate-limited API is the existing clear error" $?

# A hostile tag from the API fallback is refused like a hostile --version.
P="$T/p12b-hostile"
run_latest "$P" "" '{"tag_name": "v1/../../x"}'; rc=$?
[ $rc -ne 0 ] && [ ! -e "$P/bin/beamtalk" ] && grep -q "invalid latest version" "$T/out" \
    && ! grep -q "/releases/download/" "$T/latest-curl.log"
check "a tag with path metacharacters from the API fallback is refused" $?

# The redirect probe ignores ~/.curlrc (-q first) and never follows the 302.
run_latest "$T/p12b-flags" "$REDIRECT_OK" "$RATE_LIMITED" >/dev/null 2>&1
grep "https://github.com/jamesc/beamtalk/releases/latest" "$T/latest-curl.log" | grep -q -- "^-q .*--max-redirs 0"
check "the redirect probe ignores ~/.curlrc and follows no redirect" $?

# A token goes to the API fallback only, never to github.com.
P="$T/p12b-token"
: > "$T/latest-curl.log"
PATH="$T/fakebin:$PATH" FAKE_RELEASE_DIR="$T/release" FAKE_CURL_LOG="$T/latest-curl.log" \
    FAKE_REDIRECT="" FAKE_API_BODY='{"tag_name":"v9.9.9"}' BEAMTALK_PREFIX="$P" \
    BEAMTALK_VERSION= BEAMTALK_NIGHTLY= BEAMTALK_EDGE= GITHUB_TOKEN=test-token GH_TOKEN= \
    sh "$SCRIPT" >"$T/out" 2>&1; rc=$?
[ $rc -eq 0 ] && grep "api.github.com" "$T/latest-curl.log" | grep -q "Authorization: Bearer test-token" \
    && ! grep "https://github.com/" "$T/latest-curl.log" | grep -q "Authorization"
check "GITHUB_TOKEN authenticates the API fallback only" $?

# The same lookup with only GNU wget: the Location header of the 302.
mkdir -p "$T/wgetonly"
for f in "$T"/nocurl/*; do
    n="$(basename "$f")"; [ "$n" = wget ] && continue
    ln -s "$(readlink "$f")" "$T/wgetonly/$n"
done
cat > "$T/wgetonly/wget" <<'FAKEWGET'
#!/bin/sh
echo "$*" >> "${FAKE_CURL_LOG:-/dev/null}"
case "$*" in *--help*) echo "  --https-only   only follow secure HTTPS links"; exit 0 ;; esac
out=""; url=""
while [ $# -gt 0 ]; do
    case "$1" in
        -qO|-O) out="$2"; shift 2 ;;
        --header=*|-*) shift ;;
        *) url="$1"; shift ;;
    esac
done
case "$url" in
    https://api.github.com/repos/*/releases/latest) printf '%s' "${FAKE_API_BODY:-}"; exit 0 ;;
    https://github.com/*/releases/latest)
        printf 'HTTP request sent, awaiting response... \n  HTTP/1.1 302 Found\n  Server: github.com\n  Location: %s\nLocation: %s [following]\n0 redirections exceeded.\n' \
            "$FAKE_REDIRECT" "$FAKE_REDIRECT" >&2
        exit 8 ;;
esac
src="$FAKE_RELEASE_DIR/$(basename "$url")"
[ -f "$src" ] || exit 8
cp "$src" "$out"
FAKEWGET
chmod +x "$T/wgetonly/wget"
P="$T/p12b-wget"
: > "$T/latest-curl.log"
PATH="$T/wgetonly" FAKE_RELEASE_DIR="$T/release" FAKE_CURL_LOG="$T/latest-curl.log" \
    FAKE_REDIRECT="$REDIRECT_OK" FAKE_API_BODY="$RATE_LIMITED" BEAMTALK_PREFIX="$P" \
    BEAMTALK_VERSION= BEAMTALK_NIGHTLY= BEAMTALK_EDGE= GITHUB_TOKEN= GH_TOKEN= \
    sh "$SCRIPT" >"$T/out" 2>&1; rc=$?
[ $rc -eq 0 ] && [ -x "$P/bin/beamtalk" ] && ! grep -q "api.github.com" "$T/latest-curl.log" \
    && grep -q "/releases/download/v9.9.9/beamtalk-9.9.9-${PLAT}.tar.gz" "$T/latest-curl.log"
status=$?; [ $status -eq 0 ] || sed 's/^/    | /' "$T/out"
check "with only wget, the latest release is resolved from the redirect's Location" $status

# 13. BT-5307: --edge (and BEAMTALK_EDGE=1) installs on exactly the targets
# edge.yml builds. The list is read from the workflow's matrix, so a target
# added there and not to install.sh (or the reverse) fails here.
EDGE_YML="$(dirname "$SCRIPT")/../.github/workflows/edge.yml"
EDGE_TARGETS="$(sed -n 's/^ *- platform: *\([a-z0-9_-]*\).*/\1/p' "$EDGE_YML")"
[ -n "$EDGE_TARGETS" ] && echo "$EDGE_TARGETS" | grep -qx linux-x86_64 \
    && echo "$EDGE_TARGETS" | grep -qx macos-arm64; rc=$?
check "edge.yml builds linux-x86_64 and macos-arm64 (read: $(echo "$EDGE_TARGETS" | tr '\n' ' '))" $rc

mkdir -p "$T/unamebin"
cat > "$T/unamebin/uname" <<'FAKEUNAME'
#!/bin/sh
case "$1" in
    -s) echo "$FAKE_UNAME_S" ;;
    -m) echo "$FAKE_UNAME_M" ;;
    *) echo "$FAKE_UNAME_S" ;;
esac
FAKEUNAME
chmod +x "$T/unamebin/uname"

uname_for() { # platform -> "S M" as uname reports them
    case "$1" in
        linux-x86_64) echo "Linux x86_64" ;;
        linux-arm64) echo "Linux aarch64" ;;
        macos-arm64) echo "Darwin arm64" ;;
        macos-x86_64) echo "Darwin x86_64" ;;
        windows-x86_64) echo "MINGW64_NT-10.0 x86_64" ;;
        *) return 1 ;;
    esac
}

# An edge fixture per target: beamtalk-edge-<platform>.tar.gz plus its checksum.
mkdir -p "$T/edge"
for plat in linux-x86_64 linux-arm64 macos-arm64 macos-x86_64; do
    rm -rf "$T/stage/beamtalk-edge"
    cp -r "$T/stage/beamtalk-9.9.9" "$T/stage/beamtalk-edge"
    a="beamtalk-edge-${plat}.tar.gz"
    (cd "$T/stage" && tar -czf "$T/edge/$a" beamtalk-edge)
    if command -v sha256sum >/dev/null 2>&1; then s="$(sha256sum "$T/edge/$a" | awk '{print $1}')"
    else s="$(shasum -a 256 "$T/edge/$a" | awk '{print $1}')"; fi
    echo "$s  $a" > "$T/edge/$a.sha256"
done

run_edge() { # platform, prefix, extra args... ($EDGE_ENV is passed as BEAMTALK_EDGE)
    plat="$1"; prefix="$2"; shift 2
    read -r s m <<<"$(uname_for "$plat")"
    : > "$T/edge-curl.log"
    PATH="$T/unamebin:$T/fakebin:$PATH" FAKE_UNAME_S="$s" FAKE_UNAME_M="$m" \
        FAKE_RELEASE_DIR="$T/edge" FAKE_CURL_LOG="$T/edge-curl.log" \
        BEAMTALK_PREFIX="$prefix" BEAMTALK_EDGE="${EDGE_ENV:-}" sh "$SCRIPT" "$@" >"$T/out" 2>&1
}

for plat in $EDGE_TARGETS; do
    P="$T/p13-$plat"
    run_edge "$plat" "$P" --edge; rc=$?
    [ $rc -eq 0 ] && [ -x "$P/bin/beamtalk" ] \
        && grep -q "/releases/download/edge/beamtalk-edge-${plat}.tar.gz " "$T/edge-curl.log" \
        && grep -q "  beamtalk-edge-${plat}.tar.gz\$" "$P/.beamtalk-build.sha256"
    check "--edge installs beamtalk-edge-${plat}.tar.gz on ${plat}" $?
done

P="$T/p13-env"
EDGE_ENV=1 run_edge macos-arm64 "$P"; rc=$?
[ $rc -eq 0 ] && [ -x "$P/bin/beamtalk" ] \
    && grep -q "/releases/download/edge/beamtalk-edge-macos-arm64.tar.gz " "$T/edge-curl.log"
check "BEAMTALK_EDGE=1 installs the edge build on macos-arm64" $?

for plat in linux-arm64 macos-x86_64; do
    if echo "$EDGE_TARGETS" | grep -qx "$plat"; then continue; fi
    P="$T/p13-no-$plat"
    run_edge "$plat" "$P" --edge; rc=$?
    [ $rc -ne 0 ] && [ ! -e "$P/bin/beamtalk" ] && [ ! -s "$T/edge-curl.log" ] \
        && grep -q "edge is not built for ${plat}" "$T/out" \
        && grep -q "covers: linux-x86_64, macos-arm64" "$T/out"
    check "--edge on ${plat} is a clear error before any download" $?
done

# Windows is no longer supported (BT-7532): said before any download, on every channel.
for channel in --edge --nightly "--version 0.12.0"; do
    P="$T/p13-windows"
    # shellcheck disable=SC2086  # a channel can be two words
    run_edge windows-x86_64 "$P" $channel; rc=$?
    [ $rc -ne 0 ] && [ ! -e "$P/bin/beamtalk" ] && [ ! -s "$T/edge-curl.log" ] \
        && grep -q "no longer supports Windows" "$T/out" && grep -q "WSL" "$T/out"
    check "${channel} on Windows points to WSL before any download" $?
done

# 13b. BT-7443: nightly.yml packs a linux-arm64 archive, which the installer takes on a
# machine whose `uname -m` is aarch64. A release from before it says what to do instead.
run_arm() { # prefix, file name in the fake release or "", args...
    prefix="$1"; served="$2"; shift 2
    rm -rf "$T/arm"; mkdir -p "$T/arm"; : > "$T/edge-curl.log"
    if [ -n "$served" ]; then
        cp "$T/edge/beamtalk-edge-linux-arm64.tar.gz" "$T/arm/$served"
        sed "s/beamtalk-edge-linux-arm64.tar.gz/$served/" "$T/edge/beamtalk-edge-linux-arm64.tar.gz.sha256" \
            > "$T/arm/$served.sha256"
    fi
    PATH="$T/unamebin:$T/fakebin:$PATH" FAKE_UNAME_S=Linux FAKE_UNAME_M=aarch64 \
        FAKE_RELEASE_DIR="$T/arm" FAKE_CURL_LOG="$T/edge-curl.log" BEAMTALK_RETRY_DELAY=0 \
        BEAMTALK_PREFIX="$prefix" sh "$SCRIPT" "$@" >"$T/out" 2>&1
}
P="$T/p13-arm"
grep -q "package-release.sh nightly linux-arm64\$" "$(dirname "$SCRIPT")/../.github/workflows/nightly.yml" \
    && run_arm "$P" beamtalk-nightly-linux-arm64.tar.gz --nightly && [ -x "$P/bin/beamtalk" ] \
    && grep -q "/releases/download/nightly/beamtalk-nightly-linux-arm64.tar.gz " "$T/edge-curl.log"
check "--nightly installs the nightly's linux-arm64 package" $?

P="$T/p13-arm-version"
run_arm "$P" beamtalk-9.9.9-linux-arm64.tar.gz --version 9.9.9 && [ -x "$P/bin/beamtalk" ]
check "--version installs a release's linux-arm64 package" $?

P="$T/p13-arm-old"
run_arm "$P" "" --version 0.11.2; rc=$?
[ $rc -ne 0 ] && [ ! -e "$P/bin/beamtalk" ] && grep -q "Use --nightly" "$T/out"
check "a release without a linux-arm64 package is an error that names --nightly" $?

# 14. BT-5337: --edge retries while edge is being republished (asset or checksum
# briefly missing, or an archive next to its old checksum), never skips the
# checksum, and fails cleanly when the problem persists. Non-edge installs make a
# single attempt. A flaky curl fails the first FLAKY_FAILS requests whose name
# ends in FLAKY_SUFFIX (counted in FLAKY_COUNT); mode "stale" serves a wrong
# checksum instead of failing.
mkdir -p "$T/flakybin"
cat > "$T/flakybin/curl" <<'FLAKY'
#!/bin/sh
out=""; url=""
while [ $# -gt 0 ]; do
    case "$1" in
        -o) out="$2"; shift 2 ;;
        --proto|--proto-redir|--connect-timeout|--speed-limit|--speed-time) printf '%s %s\n' "$1" "$2" >> "$FLAKY_ARGS"; shift 2 ;;
        -*) shift ;;
        *) url="$1"; shift ;;
    esac
done
name="$(basename "$url")"
case "$name" in
    *"$FLAKY_SUFFIX")
        n=$(cat "$FLAKY_COUNT" 2>/dev/null || echo 0); n=$((n + 1)); echo "$n" > "$FLAKY_COUNT"
        if [ "$n" -le "$FLAKY_FAILS" ]; then
            if [ "$FLAKY_MODE" = stale ]; then
                echo "0000000000000000000000000000000000000000000000000000000000000000  x" > "$out"; exit 0
            fi
            exit 22
        fi ;;
esac
src="$FAKE_RELEASE_DIR/$name"
[ -f "$src" ] || exit 22
cp "$src" "$out"
FLAKY
chmod +x "$T/flakybin/curl"

run_flaky() { # prefix, suffix, mode, fails, args...
    prefix="$1"; fsuf="$2"; fmode="$3"; ffails="$4"; shift 4
    rm -f "$T/flaky.count" "$T/flaky.args"
    read -r s m <<<"$(uname_for linux-x86_64)"
    PATH="$T/unamebin:$T/flakybin:$PATH" FAKE_UNAME_S="$s" FAKE_UNAME_M="$m" \
        FAKE_RELEASE_DIR="$T/edge" FLAKY_SUFFIX="$fsuf" FLAKY_MODE="$fmode" FLAKY_FAILS="$ffails" \
        FLAKY_COUNT="$T/flaky.count" FLAKY_ARGS="$T/flaky.args" BEAMTALK_RETRY_DELAY=0 \
        BEAMTALK_PREFIX="$prefix" sh "$SCRIPT" "$@" >"$T/out" 2>&1
}

for spec in "missing archive:tar.gz:missing" "missing checksum:sha256:missing" "stale checksum:sha256:stale"; do
    label="${spec%%:*}"; rest="${spec#*:}"; suf="${rest%%:*}"; mode="${rest#*:}"
    P="$T/p14-$mode-$suf"
    run_flaky "$P" "$suf" "$mode" 2 --edge; rc=$?
    [ $rc -eq 0 ] && [ -x "$P/bin/beamtalk" ] && grep -q "Checksum verified" "$T/out" \
        && grep -q "Retrying in" "$T/out"
    check "--edge retries a $label and then installs" $?
done

P="$T/p14-persist"
run_flaky "$P" sha256 stale 99 --edge; rc=$?
[ $rc -ne 0 ] && [ ! -e "$P/bin/beamtalk" ] && grep -q "Checksum verification failed" "$T/out" \
    && [ "$(cat "$T/flaky.count")" -eq 4 ]
check "--edge gives up after 4 attempts on a persistent mismatch, installing nothing" $?

P="$T/p14-nonedge"
run_flaky "$P" tar.gz missing 1 --version 9.9.9; rc=$?
[ $rc -ne 0 ] && ! grep -q "Retrying in" "$T/out" && [ "$(cat "$T/flaky.count")" -eq 1 ]
check "a non-edge install makes a single attempt" $?

# BT-6429: a download must not hang on a stalled connection (the UAT's install step hit
# its 5-minute test timeout, so the retry loop never ran). curl gets a connect timeout
# and a minimum-speed abort, and no overall --max-time.
P="$T/p14-stall"
run_flaky "$P" tar.gz missing 0 --edge; rc=$?
[ $rc -eq 0 ] && grep -q '^--connect-timeout ' "$T/flaky.args" \
    && grep -q '^--speed-limit ' "$T/flaky.args" && grep -q '^--speed-time ' "$T/flaky.args"
check "downloads pass a connect timeout and a stall (min speed) abort to curl" $?


# ── BT-7553: BEAMTALK_RELEASES_URL, another address for the releases ──
run_from() { # address, prefix, args...
    address="$1"; prefix="$2"; shift 2
    : > "$T/from-curl.log"
    PATH="$T/unamebin:$T/fakebin:$PATH" FAKE_UNAME_S=Linux FAKE_UNAME_M=x86_64 \
        FAKE_RELEASE_DIR="$T/edge" FAKE_CURL_LOG="$T/from-curl.log" BEAMTALK_RETRY_DELAY=0 \
        BEAMTALK_RELEASES_URL="$address" BEAMTALK_PREFIX="$prefix" sh "$SCRIPT" "$@" >"$T/out" 2>&1
}
EDGE_ARCHIVE=beamtalk-edge-linux-x86_64.tar.gz

for slash in "" /; do
    P="$T/p15-https$slash"
    run_from "https://mirror.example.com:8443/bt$slash" "$P" --edge; rc=$?
    [ $rc -eq 0 ] && [ -x "$P/bin/beamtalk" ] && grep -q "Checksum verified" "$T/out" \
        && [ "$(grep -c "=https .*=https .*https://mirror.example.com:8443/bt/download/edge/$EDGE_ARCHIVE" "$T/from-curl.log")" -eq 2 ] \
        && [ "$(wc -l < "$T/from-curl.log")" -eq 2 ] && grep -q "Releases: https://mirror" "$T/out"
    check "an https mirror serves the archive and its checksum, and nothing else is asked${slash:+ (with a trailing /)}" $?
done

# A directory, read by the real curl, without a server. Its name has a space.
DIR="$T/a mirror"; DIR_URL="file://$(printf '%s' "$DIR" | sed 's/ /%20/g')"
mkdir -p "$DIR/download/edge"
cp "$T/edge/$EDGE_ARCHIVE" "$T/edge/$EDGE_ARCHIVE.sha256" "$DIR/download/edge/"
run_dir() { # prefix, args...
    prefix="$1"; shift
    PATH="$T/unamebin:$PATH" FAKE_UNAME_S=Linux FAKE_UNAME_M=x86_64 BEAMTALK_RETRY_DELAY=0 \
        BEAMTALK_RELEASES_URL="$DIR_URL" BEAMTALK_PREFIX="$prefix" sh "$SCRIPT" "$@" >"$T/out" 2>&1
}
P="$T/p15-file"
run_dir "$P" --edge; rc=$?
[ $rc -eq 0 ] && [ -x "$P/bin/beamtalk" ] && grep -q "Checksum verified" "$T/out"
status=$?; [ $status -eq 0 ] || sed 's/^/    | /' "$T/out"
check "a file:/// address installs from a directory, checksum included" $status

echo "0000000000000000000000000000000000000000000000000000000000000000  x" > "$DIR/download/edge/$EDGE_ARCHIVE.sha256"
P="$T/p15-file-bad"
run_dir "$P" --edge; rc=$?
[ $rc -ne 0 ] && [ ! -e "$P/bin/beamtalk" ] && grep -q "Checksum verification failed" "$T/out" \
    && ! grep -q "Retrying in" "$T/out"
check "a wrong checksum in the directory is an error, without a retry" $?
rm "$DIR/download/edge/$EDGE_ARCHIVE.sha256"
P="$T/p15-file-nosum"
run_dir "$P" --edge; rc=$?
[ $rc -ne 0 ] && [ ! -e "$P/bin/beamtalk" ] && grep -q "Refusing to install an unverified archive" "$T/out"
check "a directory without the checksum is an error" $?

# Only a file:/// address lets curl read files.
[ -s "$T/curl.log" ] && ! grep -h -- '=file' "$T/curl.log" "$T/edge-curl.log" "$T/from-curl.log" | grep -q .
check "without a file:/// address, curl may use https only" $?

for bad in "" http://mirror.example.com/bt ftp://mirror.example.com https:// https:///bt https:mirror.example.com \
    mirror.example.com/bt /srv/bt file:// file:/// file:////srv file://srv/bt file:/srv/bt "https://mirror.example.com/a b" \
    'https://mirror.example.com/bt?x=1' 'https://mirror.example.com/bt#x' https://me:pw@mirror.example.com/bt \
    'https://mirror.example.com/{a,b}' "https://mirror.example.com/bt
https://github.com"; do
    P="$T/p15-bad"
    run_from "$bad" "$P" --edge; rc=$?
    [ $rc -ne 0 ] && [ ! -e "$P" ] && [ ! -s "$T/from-curl.log" ] \
        && grep -q "BEAMTALK_RELEASES_URL is not an address to install from" "$T/out" && grep -q "Nothing has been installed" "$T/out" \
        && ! grep -qF -- "mirror.example.com" "$T/out"
    status=$? # taken here: the $(...) in the name below sets $? too
    check "BEAMTALK_RELEASES_URL='$(printf '%s' "$bad" | tr '\n' ' ')' is refused before any download, and not printed" $status
done

P="$T/p15-half"
run_from https://mirror.example.com/bt "$P"; rc=$?
[ $rc -ne 0 ] && [ ! -e "$P" ] && [ ! -s "$T/from-curl.log" ] \
    && grep -q "needs --version, --nightly or --edge" "$T/out"
check "BEAMTALK_RELEASES_URL without a release is refused, and GitHub isn't asked" $?

P="$T/p15-wget"
PATH="$T/unamebin:$T/nocurl" FAKE_UNAME_S=Linux FAKE_UNAME_M=x86_64 BEAMTALK_PREFIX="$P" \
    BEAMTALK_RELEASES_URL=https://mirror.example.com/bt sh "$SCRIPT" --edge >"$T/out" 2>&1; rc=$?
[ $rc -ne 0 ] && [ ! -e "$P" ] && grep -q "BEAMTALK_RELEASES_URL needs curl" "$T/out"
check "BEAMTALK_RELEASES_URL with only wget is refused, as wget can leave https" $?

P="$T/p15-uninstall"
run_edge linux-x86_64 "$P" --edge
run_from nonsense "$P" --uninstall; rc=$?
[ $rc -eq 0 ] && [ ! -e "$P" ]
check "--uninstall doesn't look at BEAMTALK_RELEASES_URL" $?

# ── BT-7095: an install that running workspaces use is not touched ──
# A stand-in for a node: a shell with a node's arguments, which waits on a
# named pipe. It says when it runs, so the check cannot come too early.
mkfifo "$T/node-up" "$T/node-hold"
start_node() { # prefix, project path
    sh -c 'echo up > "$1"; read -r _ < "$2"' node "$T/node-up" "$T/node-hold" \
        -pa "$1/lib/beamtalk/lib/beamtalk_runtime/ebin" \
        -eval "{ok, _} = beamtalk_workspace_sup:start_link(#{mode => workspace, workspace_id => <<\"abc123\">>, project_path => <<\"$2\"/utf8>>})" &
    NODE=$!
    read -r _ < "$T/node-up"
}
stop_node() { kill "$NODE" 2>/dev/null; wait "$NODE" 2>/dev/null; }

P="$T/p running"
run_install "$P"
start_node "$P" "/home/me/my shop"
echo mine > "$P/lib/beamtalk/lib/new.beam"
: > "$T/curl.log"
run_install "$P"; rc=$?
[ $rc -ne 0 ] && grep -q "/home/me/my shop  (workspace abc123, pid $NODE)" "$T/out" &&
    grep -q 'Workspace flushIncludingDestructive' "$T/out" && grep -q 'beamtalk workspace stop' "$T/out" &&
    [ "$(cat "$P/lib/beamtalk/lib/new.beam")" = mine ] && [ ! -s "$T/curl.log" ]
check "a running workspace stops the install before a download or a change, and is named" $?

HOME="$T/another-home" run_install "$P"; rc=$?
[ $rc -ne 0 ] && grep -q "/home/me/my shop" "$T/out"
check "a running workspace is found under another HOME" $?

BEAMTALK_PREFIX="$P" sh "$SCRIPT" --uninstall >"$T/out" 2>&1; rc=$?
[ $rc -ne 0 ] && [ -e "$P/bin/beamtalk" ] && grep -q "/home/me/my shop" "$T/out"
check "a running workspace stops --uninstall" $?

run_install "$T/p-other"; rc=$?
[ $rc -eq 0 ] && [ -e "$T/p-other/bin/beamtalk" ]
check "a workspace of another install does not stop the install" $?

run_install "$P" --ignore-running; rc=$?
[ $rc -eq 0 ] && [ "$(cat "$P/lib/beamtalk/lib/new.beam")" = new ]
check "--ignore-running installs under a running workspace" $?
stop_node
run_install "$P"; rc=$?
[ $rc -eq 0 ]
check "with the workspace stopped the install goes on" $?

mkfifo "$T/hold.up" "$T/hold.go"
echo mine > "$P/lib/beamtalk/lib/new.beam"
export FAKE_HOLD="$T/hold"
run_install "$P" & INSTALL=$!
unset FAKE_HOLD
read -r _ < "$T/hold.up"
start_node "$P" "/home/me/my shop"
echo go > "$T/hold.go"
wait "$INSTALL"; rc=$?
stop_node
[ $rc -ne 0 ] && grep -q "/home/me/my shop  (workspace abc123" "$T/out" &&
    [ "$(cat "$P/lib/beamtalk/lib/new.beam")" = mine ] &&
    [ -z "$(find "$P" -maxdepth 1 -name '.beamtalk-*.*')" ]
check "a workspace started during the download stops the install before a change" $?

# The Windows way of asking, with a stand-in for Git Bash's tools.
mkdir -p "$T/winbin"
printf '#!/bin/sh\necho MINGW64_NT-10.0\n' > "$T/winbin/uname"
cat > "$T/winbin/cygpath" <<'FAKE'
#!/bin/sh
case "$1" in -m) echo "C:/Users/Me/.beamtalk" ;; *) echo 'C:\Users\Me\.beamtalk' ;; esac
FAKE
cat > "$T/winbin/powershell.exe" <<'FAKE'
#!/bin/sh
printf '%s\r\n' \
  '41 "C:\Erl\bin\erl.exe" -pa "c:\users\me\.beamtalk\lib\beamtalk\lib\beamtalk_runtime\ebin" -eval "beamtalk_workspace_sup:start_link(#{workspace_id => <<\"abc123\">>, project_path => <<\"C:\\Users\\Me\\shop\"/utf8>>})"' \
  '42 "C:\Erl\bin\erl.exe" -pa "D:\beamtalk\lib\beamtalk\lib\beamtalk_runtime\ebin" -eval "beamtalk_workspace_sup:start_link(#{project_path => <<\"C:\\other\"/utf8>>})"'
FAKE
chmod +x "$T/winbin/"*
PATH="$T/winbin:$PATH" sh "$SCRIPT" --check-running --prefix "$P" >"$T/out" 2>&1; rc=$?
[ $rc -ne 0 ] && grep -q 'C:/Users/Me/shop  (workspace abc123, pid 41)' "$T/out" && ! grep -q 'pid 42' "$T/out"
check "a running workspace is found on Windows" $?

# A query that fails is said, not taken for "none".
printf '#!/bin/sh\nexit 1\n' > "$T/winbin/powershell.exe"
PATH="$T/winbin:$PATH" sh "$SCRIPT" --check-running --prefix "$P" >"$T/out" 2>&1; rc=$?
[ $rc -eq 0 ] && grep -q 'could not check whether workspaces are running' "$T/out"
check "a failed query for running workspaces is a warning on Windows" $?
printf '#!/bin/sh\necho Darwin\n' > "$T/winbin/uname"
printf '#!/bin/sh\nexit 1\n' > "$T/winbin/ps"; chmod +x "$T/winbin/ps"
PATH="$T/winbin:$PATH" sh "$SCRIPT" --check-running --prefix "$P" >"$T/out" 2>&1; rc=$?
[ $rc -eq 0 ] && grep -q 'could not check whether workspaces are running' "$T/out"
check "a failed query for running workspaces is a warning on macOS" $?

exit $FAILED
