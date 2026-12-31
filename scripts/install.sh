#!/bin/sh
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Beamtalk installer script
#
# Usage:
#   curl -fsSL https://beamtalk.dev/install.sh | sh
#   curl ... | sh -s -- --version v0.1.0         # specific version
#   curl ... | sh -s -- --nightly                # latest nightly build
#   curl ... | sh -s -- --edge                   # latest main (linux-x86_64, macos-arm64)
#   curl ... | sh -s -- --prefix /usr/local       # custom install location
#   curl ... | sh -s -- --uninstall               # remove an installed copy
#   curl ... | sh -s -- --insecure-skip-checksum  # install without verifying
#                                                 # the archive's SHA-256
#   curl ... | sh -s -- --ignore-running          # replace an install that running
#                                                 # workspaces use
#
# Environment variables:
#   BEAMTALK_VERSION   - version to install (default: latest)
#   BEAMTALK_NIGHTLY   - set to 1 for nightly build
#   BEAMTALK_EDGE      - set to 1 for the edge build
#   BEAMTALK_PREFIX    - install prefix (default: ~/.beamtalk)
#   BEAMTALK_IGNORE_RUNNING - set to 1 for --ignore-running
#   BEAMTALK_RELEASES_URL - where the releases are (default:
#                        https://github.com/jamesc/beamtalk/releases): a mirror
#                        (https://...) or a directory of this machine
#                        (file:///...), see set_releases_url
#   GITHUB_TOKEN       - optional; authenticates the GitHub API fallback of the
#                        "latest release" lookup (GH_TOKEN also works). The
#                        lookup first reads the redirect of
#                        github.com/<repo>/releases/latest, which needs no
#                        API call; nightly and edge need none either.

set -eu

REPO="jamesc/beamtalk"
DEFAULT_PREFIX="${HOME}/.beamtalk"
GITHUB_API="https://api.github.com"
GITHUB_RELEASES="https://github.com/${REPO}/releases"
# Where archives and their checksums come from; set_releases_url may change both.
RELEASES_URL="${GITHUB_RELEASES}"
DOWNLOAD_PROTO="https"
# Targets the rolling edge release is built for: the `platform:` entries of
# .github/workflows/edge.yml's matrix. scripts/ci/test-install.sh checks the two
# lists are the same.
EDGE_PLATFORMS="linux-x86_64 macos-arm64"

# ─── Parse arguments ────────────────────────────────────────────────────

VERSION="${BEAMTALK_VERSION:-}"
NIGHTLY="${BEAMTALK_NIGHTLY:-}"
EDGE="${BEAMTALK_EDGE:-}"
PREFIX="${BEAMTALK_PREFIX:-${DEFAULT_PREFIX}}"
SKIP_CHECKSUM=""
UNINSTALL=""
IGNORE_RUNNING="${BEAMTALK_IGNORE_RUNNING:-}"
CHECK_RUNNING=""

while [ $# -gt 0 ]; do
    case "$1" in
        --version)
            if [ $# -lt 2 ]; then echo "Error: --version requires a value"; exit 1; fi
            VERSION="$2"; shift 2 ;;
        --nightly)
            NIGHTLY=1; shift ;;
        --edge)
            EDGE=1; shift ;;
        --prefix)
            if [ $# -lt 2 ]; then echo "Error: --prefix requires a value"; exit 1; fi
            PREFIX="$2"; shift 2 ;;
        --insecure-skip-checksum)
            SKIP_CHECKSUM=1; shift ;;
        --uninstall)
            UNINSTALL=1; shift ;;
        --ignore-running)
            IGNORE_RUNNING=1; shift ;;
        # Only the check, for `just install`, which copies the files itself.
        --check-running)
            CHECK_RUNNING=1; shift ;;
        --help)
            echo "Usage: install.sh [--version VERSION] [--nightly | --edge] [--prefix PATH]"
            echo "                  [--insecure-skip-checksum] [--ignore-running]"
            echo "       install.sh --uninstall [--prefix PATH] [--ignore-running]"
            echo ""
            echo "Options:"
            echo "  --version VERSION   Install a specific version (e.g., v0.1.0)"
            echo "  --nightly           Install the latest nightly build"
            echo "  --edge              Install the build of the latest main commit"
            echo "                      (linux-x86_64 and macos-arm64; for CI of downstream packages)"
            echo "  --prefix PATH       Install to PATH (default: ~/.beamtalk)"
            echo "  --insecure-skip-checksum"
            echo "                      Install even if the archive's SHA-256 cannot be fetched"
            echo "                      or verified (by default that is an error)"
            echo "  --ignore-running    Go on even if running workspaces use the install that is"
            echo "                      replaced (by default that is an error: they break, and"
            echo "                      their unsaved edits can be lost)"
            echo "  --uninstall         Remove beamtalk from PATH's prefix and exit"
            echo ""
            echo "Environment variables:"
            echo "  BEAMTALK_VERSION    Same as --version"
            echo "  BEAMTALK_NIGHTLY    Set to 1 for nightly build"
            echo "  BEAMTALK_EDGE       Set to 1 for edge build"
            echo "  BEAMTALK_PREFIX     Same as --prefix"
            echo "  BEAMTALK_IGNORE_RUNNING"
            echo "                      Set to 1 for --ignore-running"
            echo "  BEAMTALK_RELEASES_URL"
            echo "                      Take the release from this address and not from GitHub:"
            echo "                      https://... or file:///... (with --version, --nightly or --edge)"
            echo "  GITHUB_TOKEN        Optional; authenticates the latest-release API fallback"
            exit 0
            ;;
        *)  echo "Unknown option: $1"; exit 1 ;;
    esac
done

# The swap journal is `dest|slot` per line, so a `|` or newline in the prefix
# would truncate a rollback path.
case "${PREFIX}" in
    *'|'*|*'
'*) echo "Error: --prefix may not contain '|' or a newline"; exit 1 ;;
esac

# ─── Prefix checks ──────────────────────────────────────────────────────

# A path as the user knows it. Under Git Bash/MSYS (Windows) the shell sees
# /c/Users/..., but the user typed, and their tools print, C:\Users\..., so an
# error names both (BT-5549).
display_path() {
    case "$(uname -s)" in
        MINGW*|MSYS*|CYGWIN*)
            if command -v cygpath >/dev/null 2>&1; then
                native=$(native_path "$1") || native=""
                if [ -n "${native}" ] && [ "${native}" != "$1" ]; then
                    printf '%s (%s)' "${native}" "$1"
                    return
                fi
            fi ;;
    esac
    printf '%s' "$1"
}

# `cygpath -w` of a path, or, when cygpath cannot convert it (a path below a
# regular file: ENOTDIR), of its parent with the last component appended.
# So a prefix that cannot be created is still named in full (BT-5751).
# Backslashes are read as separators, so `C:\a-file\bt` splits like
# `C:/a-file/bt`. Call it only in a command substitution: it sets globals.
native_path() {
    if _np_n=$(cygpath -w "$1" 2>/dev/null) && [ -n "${_np_n}" ]; then
        printf '%s' "${_np_n}"
        return 0
    fi
    _np_path=$(printf '%s' "$1" | tr '\\' '/')
    _np_parent=$(dirname "${_np_path}")
    [ "${_np_parent}" != "${_np_path}" ] && [ "${_np_parent}" != "." ] || return 1
    _np_n=$(native_path "${_np_parent}") || return 1
    case "${_np_n}" in
        *\\) printf '%s%s' "${_np_n}" "$(basename "${_np_path}")" ;;
        *) printf '%s\\%s' "${_np_n}" "$(basename "${_np_path}")" ;;
    esac
}

# Fail before detecting the platform or downloading anything when PREFIX
# cannot be created or written:
# the nearest existing ancestor must be a writable directory. The error names
# the prefix and the reason (BT-5318, BT-5549).
check_prefix_writable() {
    p="${PREFIX}"
    # A prefix typed the Windows way (C:\...) walks up like C:/... .
    case "$(uname -s)" in
        MINGW*|MSYS*|CYGWIN*) p=$(printf '%s' "${p}" | tr '\\' '/') ;;
    esac
    while [ ! -e "${p}" ] && [ ! -L "${p}" ]; do
        parent=$(dirname "${p}")
        if [ "${parent}" = "${p}" ]; then break; fi
        p="${parent}"
    done
    if [ -L "${p}" ] && [ ! -e "${p}" ]; then
        reason="$(display_path "${p}") is a broken symbolic link"
    elif [ -e "${p}" ] && [ ! -d "${p}" ]; then
        reason="$(display_path "${p}") is not a directory"
    elif [ -d "${p}" ] && [ ! -w "${p}" ]; then
        reason="$(display_path "${p}") is not writable (permission denied)"
    else
        return 0
    fi
    echo "Error: cannot create install prefix $(display_path "${PREFIX}"): ${reason}"
    exit 1
}

# ─── Running workspaces ─────────────────────────────────────────────────

# A check that could not be made is not a check that found nothing.
warn_not_checked() {
    echo "Warning: could not check whether workspaces are running from this install." >&2
    echo "If some are, replacing it breaks them; see \`beamtalk workspace list\`." >&2
}

# The command lines of this machine's Beamtalk nodes, one per line, the process
# id first. Processes, not the files under ~/.beamtalk/workspaces, say what
# runs: they also show the workspaces of another user or HOME, as when the
# installer runs under sudo.
node_command_lines() {
    case "$(uname -s)" in
        Linux)
            [ -r /proc/self/cmdline ] || { warn_not_checked; return 0; }
            # /proc rather than ps, which small images do not have.
            grep -lF beamtalk_workspace_sup:start_link /proc/[0-9]*/cmdline 2>/dev/null |
                while read -r _rw_file; do
                    _rw_pid="${_rw_file#/proc/}"
                    # One that ended since (the grep itself, for one) is left out.
                    { _rw_args=$(tr '\0\n' '  ' < "${_rw_file}"); } 2>/dev/null || continue
                    printf '%s %s\n' "${_rw_pid%/cmdline}" "${_rw_args}"
                done ;;
        MINGW*|MSYS*|CYGWIN*)
            _rw_list=$(powershell.exe -NoProfile -NonInteractive -Command \
                "\$ErrorActionPreference = 'Stop'; Get-CimInstance Win32_Process -Filter \"Name LIKE 'erl%' OR Name LIKE 'beam%'\" | ForEach-Object { [string]\$_.ProcessId + ' ' + (\$_.CommandLine -replace '[\\r\\n]', ' ') }" \
                2>/dev/null </dev/null) || { warn_not_checked; return 0; }
            printf '%s\n' "${_rw_list}" | tr -d '\r' ;;
        *)
            ps -axww -o pid=,command= 2>/dev/null || warn_not_checked ;;
    esac
}

# The workspaces that run from PREFIX, one "  <project>  (workspace <id>, pid
# <pid>)" per line. A node names its code directories on its command line.
running_workspaces() {
    [ -d "${PREFIX}/lib/beamtalk/lib" ] || return 0
    _rw_dir=$(cd "${PREFIX}" && pwd)
    _rw_real=$(cd "${PREFIX}" && pwd -P)
    _rw_windows=""
    case "$(uname -s)" in
        MINGW*|MSYS*|CYGWIN*)
            _rw_windows=1
            _rw_dir=$(cygpath -m "${_rw_dir}")
            _rw_real=$(cygpath -m "${_rw_real}") ;;
    esac
    node_command_lines |
        RW_DIR="${_rw_dir}" RW_REAL="${_rw_real}" RW_WINDOWS="${_rw_windows}" awk '
            # The text between `start` and the next quote, "" when there is none.
            function quoted(line, start,    at) {
                at = index(line, start)
                if (!at) return ""
                line = substr(line, at + length(start))
                return substr(line, 1, index(line, "\"") - 1)
            }
            function uses(line, dir) {
                return index(line, "-pa " dir "/lib/beamtalk/lib/") ||
                    index(line, "-pa \"" dir "/lib/beamtalk/lib/")
            }
            {
                line = $0
                if (ENVIRON["RW_WINDOWS"]) {
                    gsub(/\\"/, "\"", line)
                    gsub(/\\+/, "/", line)
                    if (!uses(tolower(line), tolower(ENVIRON["RW_DIR"])) &&
                        !uses(tolower(line), tolower(ENVIRON["RW_REAL"]))) next
                } else if (!uses(line, ENVIRON["RW_DIR"]) && !uses(line, ENVIRON["RW_REAL"])) next
                if (!index(line, "beamtalk_workspace_sup:start_link")) next
                project = quoted(line, "project_path => <<\"")
                if (project == "") project = quoted(line, "file:set_cwd(\"")
                if (project == "") project = "unknown project"
                id = quoted(line, "workspace_id => <<\"")
                printf "  %s  (%spid %s)\n", project, (id == "" ? "" : "workspace " id ", "), $1
            }'
}

# Stop before anything is changed when workspaces run from the install in PREFIX
# (BT-7095). A node loads modules when it first needs them, so one whose install
# is replaced ends up with code of two versions, and can no longer save its edits.
check_running_workspaces() {
    [ "${IGNORE_RUNNING}" != "1" ] || return 0
    running=$(running_workspaces)
    [ -n "${running}" ] || return 0
    {
        echo "Error: workspaces are running from the beamtalk in $(display_path "${PREFIX}"):"
        echo ""
        printf '%s\n' "${running}"
        echo ""
        echo "Changing it now would break them, and their unsaved edits could be lost."
        echo "Nothing has been changed. For each of them, in its project folder:"
        echo "  1. save the edits: run \`beamtalk repl\`, then \`Workspace flush\`"
        echo "     (\`Workspace flushIncludingDestructive\` if you renamed or removed something)"
        echo "  2. stop it: \`beamtalk workspace stop\`"
        echo "Then try again. To go on regardless: --ignore-running, or BEAMTALK_IGNORE_RUNNING=1."
    } >&2
    exit 1
}

# ─── Detect platform ────────────────────────────────────────────────────

detect_platform() {
    OS="$(uname -s)"
    ARCH="$(uname -m)"

    case "${OS}" in
        Linux)   PLATFORM_OS="linux" ;;
        Darwin)  PLATFORM_OS="macos" ;;
        MINGW*|MSYS*|CYGWIN*)  PLATFORM_OS="windows" ;;
        *)  echo "Error: Unsupported operating system: ${OS}"; exit 1 ;;
    esac

    case "${ARCH}" in
        x86_64|amd64)   PLATFORM_ARCH="x86_64" ;;
        aarch64|arm64)  PLATFORM_ARCH="arm64" ;;
        *)  echo "Error: Unsupported architecture: ${ARCH}"; exit 1 ;;
    esac

    # Only certain platform combinations are supported
    case "${PLATFORM_OS}-${PLATFORM_ARCH}" in
        linux-x86_64)   PLATFORM="linux-x86_64"; EXT="tar.gz" ;;
        linux-arm64)    PLATFORM="linux-arm64"; EXT="tar.gz" ;;
        macos-x86_64)   PLATFORM="macos-x86_64"; EXT="tar.gz" ;;
        macos-arm64)    PLATFORM="macos-arm64"; EXT="tar.gz" ;;
        windows-*)
            echo "Error: Beamtalk no longer supports Windows. Install it in WSL (Linux inside Windows):"
            echo "  wsl --install -d Ubuntu-24.04"
            echo "and run this installer there. 0.11.2 was the last release with a Windows build:"
            echo "  https://github.com/jamesc/beamtalk/releases/tag/v0.11.2"
            exit 1 ;;
        *)  echo "Error: Unsupported platform: ${PLATFORM_OS}-${PLATFORM_ARCH}"; exit 1 ;;
    esac
}

# ─── Where the releases are ─────────────────────────────────────────────

# BT-7553: BEAMTALK_RELEASES_URL names another place with the layout of GitHub's
# releases, <address>/download/<tag>/<archive> and <archive>.sha256. It is https,
# or file:/// for a directory of this machine; nothing else, and file only when
# the address says so. An empty value is an error too: it is a setting that went
# wrong, and must not quietly install what GitHub has.
set_releases_url() {
    [ -n "${BEAMTALK_RELEASES_URL+set}" ] || return 0
    RELEASES_URL="${BEAMTALK_RELEASES_URL%/}"
    case "${RELEASES_URL}" in
        *[!A-Za-z0-9._~:/%+-]*) bad_releases_url ;;
        https://[A-Za-z0-9]*) ;;
        file:///[!/]*) DOWNLOAD_PROTO="file" ;;
        *) bad_releases_url ;;
    esac
    # The newest version is known only for GitHub's releases.
    if [ -z "${VERSION}" ] && [ "${NIGHTLY}" != "1" ] && [ "${EDGE}" != "1" ]; then
        echo "Error: BEAMTALK_RELEASES_URL needs --version, --nightly or --edge as well."
        echo "  Nothing has been installed."
        exit 1
    fi
    # wget reads no file:///, and follows a mirror's redirect off https: its
    # --https-only is for recursive downloads.
    if ! command -v curl >/dev/null 2>&1; then
        echo "Error: BEAMTALK_RELEASES_URL needs curl, which is not installed."
        echo "  Nothing has been installed."
        exit 1
    fi
}

# The value is not printed: it can hold a password or a token.
bad_releases_url() {
    echo "Error: BEAMTALK_RELEASES_URL is not an address to install from."
    echo "  It has to be https://<host>/<path>, or file:///<path> for a directory of this machine,"
    echo "  without a user name, '?' or '#', and with special characters as %XX (a space is %20)."
    echo "  Unset it to install from GitHub. Nothing has been installed."
    exit 1
}

# ─── Determine version ──────────────────────────────────────────────────

# A version (without its leading v) is spliced into a download URL and a file
# name: no path or URL metacharacters.
is_safe_version() {
    case "$1" in
        ''|*[!A-Za-z0-9._+-]*|[!A-Za-z0-9]*) return 1 ;;
    esac
    return 0
}

resolve_version() {
    if [ -n "${VERSION}" ] && [ "${NIGHTLY}" = "1" ]; then
        echo "Error: --version and --nightly cannot be used together"
        exit 1
    fi
    if [ "${EDGE}" = "1" ] && { [ -n "${VERSION}" ] || [ "${NIGHTLY}" = "1" ]; }; then
        echo "Error: --edge cannot be used with --version or --nightly"
        exit 1
    fi

    if [ -n "${VERSION}" ]; then
        # Strip leading 'v' if present for consistency, then add it back
        VERSION="${VERSION#v}"
        if ! is_safe_version "${VERSION}"; then
            echo "Error: invalid version '${VERSION}'"
            exit 1
        fi
        TAG="v${VERSION}"
        return
    fi

    if [ "${NIGHTLY}" = "1" ]; then
        # The rolling nightly release always has tag `nightly` and versionless
        # asset names (beamtalk-nightly-<platform>.<ext>), so it is downloaded
        # directly. No GitHub API call: release downloads are not subject to
        # the API's unauthenticated rate limit (60 requests/hour per IP, shared
        # by CI runners), which used to fail installs with a misleading
        # "no nightly release" error.
        TAG="nightly"
        VERSION="nightly"
        return
    fi

    if [ "${EDGE}" = "1" ]; then
        # The rolling edge release (edge.yml) is rebuilt on every merge to
        # main, with the same versionless asset naming as nightly. It is built
        # for the targets in EDGE_PLATFORMS only (edge.yml's matrix; BT-5307).
        case " ${EDGE_PLATFORMS} " in
            *" ${PLATFORM} "*) ;;
            *)
                echo "Error: edge is not built for ${PLATFORM} (--edge covers: $(echo "${EDGE_PLATFORMS}" | sed 's/ /, /g'))."
                echo "  Use --nightly, or build from source with 'just dist'."
                exit 1 ;;
        esac
        TAG="edge"
        VERSION="edge"
        return
    fi

    echo "Fetching latest release..."
    # BT-5761: read the tag from the redirect of the web URL
    # .../releases/latest -> .../releases/tag/vX.Y.Z. It is not under the
    # GitHub API's rate limit for unauthenticated calls (60 requests/hour per
    # IP), which a shared IP (CI runners, corporate NAT, cloud shells) uses up.
    TAG=$(latest_tag_from_redirect)
    if [ -n "${TAG}" ]; then
        VERSION="${TAG#v}"
        return
    fi

    # Fallback: the GitHub API.
    RELEASE_URL="${GITHUB_API}/repos/${REPO}/releases/latest"
    # Authenticate when a token is available (GitHub Actions sets
    # GITHUB_TOKEN; `gh` users have GH_TOKEN): 1,000+ requests/hour instead of
    # 60 per IP.
    TOKEN="${GITHUB_TOKEN:-${GH_TOKEN:-}}"
    if command -v curl >/dev/null 2>&1; then
        if [ -n "${TOKEN}" ]; then
            RELEASE_JSON=$(curl -sS --proto '=https' --proto-redir '=https' --retry 3 -H "Authorization: Bearer ${TOKEN}" "${RELEASE_URL}")
        else
            RELEASE_JSON=$(curl -sS --proto '=https' --proto-redir '=https' --retry 3 "${RELEASE_URL}")
        fi
    elif command -v wget >/dev/null 2>&1; then
        require_https_only_wget
        if [ -n "${TOKEN}" ]; then
            RELEASE_JSON=$(wget -qO- --https-only --header="Authorization: Bearer ${TOKEN}" "${RELEASE_URL}")
        else
            RELEASE_JSON=$(wget -qO- --https-only "${RELEASE_URL}")
        fi
    else
        echo "Error: curl or wget required"
        exit 1
    fi

    # Parse tag_name from JSON (handles variable whitespace)
    TAG=$(echo "${RELEASE_JSON}" | sed -n 's/.*"tag_name" *: *"\([^"]*\)".*/\1/p' | head -1)

    if [ -z "${TAG}" ]; then
        # Surface GitHub's own error (e.g. "API rate limit exceeded ...")
        # rather than guessing at the cause.
        API_MESSAGE=$(echo "${RELEASE_JSON}" | sed -n 's/.*"message" *: *"\([^"]*\)".*/\1/p' | head -1)
        echo "Error: Could not determine the latest version from ${RELEASE_URL}"
        if [ -n "${API_MESSAGE}" ]; then
            echo "  GitHub API: ${API_MESSAGE}"
        fi
        echo "  Set GITHUB_TOKEN to authenticate, or pass --version VERSION."
        exit 1
    fi
    if ! is_safe_version "${TAG#v}"; then
        echo "Error: invalid latest version '${TAG}' from ${RELEASE_URL}"
        echo "  Pass --version VERSION."
        exit 1
    fi

    VERSION="${TAG#v}"
}

# Prints the tag that ${GITHUB_RELEASES}/latest redirects to, or nothing when
# the redirect cannot be read or does not name a vX.Y.Z tag (e.g. no release
# yet, where GitHub redirects to the releases list). The tag is spliced into
# download URLs and file names, so it must match ^v[0-9]+\.[0-9]+\.[0-9]+$.
latest_tag_from_redirect() {
    LATEST_URL="${GITHUB_RELEASES}/latest"
    LOCATION=""
    if command -v curl >/dev/null 2>&1; then
        # %{redirect_url} is the Location of the first response, so the
        # redirect must not be followed: -q (first) ignores a ~/.curlrc that
        # sets -L, and --max-redirs 0 makes sure. The time is bounded, as the
        # API fallback follows.
        LOCATION=$(curl -q -sS --proto '=https' --proto-redir '=https' --max-redirs 0 \
            --connect-timeout 10 --max-time 20 --retry 2 \
            -o /dev/null -w '%{redirect_url}' "${LATEST_URL}" 2>/dev/null) || LOCATION=""
    elif command -v wget >/dev/null 2>&1; then
        # Runs in a command substitution, so it cannot report a wget without
        # --https-only itself: it prints nothing and the API fallback's
        # require_https_only_wget says what is missing.
        wget_has_https_only || return 0
        # -S prints the response headers; --max-redirect=0 stops at the 302
        # (wget then exits non-zero, so its status is not checked).
        LOCATION=$(wget --https-only --max-redirect=0 --timeout=10 --tries=2 \
            -S -O /dev/null "${LATEST_URL}" 2>&1 \
            | sed -n 's/^ *[Ll]ocation: *\([^ ]*\).*/\1/p' | head -1) || LOCATION=""
    fi
    LOCATION=$(printf '%s' "${LOCATION}" | tr -d '\r')
    case "${LOCATION}" in
        "${GITHUB_RELEASES}/tag/"*) ;;
        *) return 0 ;;
    esac
    LATEST_TAG="${LOCATION#"${GITHUB_RELEASES}/tag/"}"
    # ^v[0-9]+\.[0-9]+\.[0-9]+$: a leading v, then digits and dots only, no
    # empty component, and exactly two dots.
    case "${LATEST_TAG}" in v*) ;; *) return 0 ;; esac
    LATEST_NUM="${LATEST_TAG#v}"
    case "${LATEST_NUM}" in
        ''|*[!0-9.]*|.*|*.|*..*) return 0 ;;
    esac
    [ "$(printf '%s' "${LATEST_NUM}" | tr -cd '.')" = ".." ] || return 0
    printf '%s\n' "${LATEST_TAG}"
}

# ─── Download and verify ────────────────────────────────────────────────

# BT-5185: downloads must stay on https, redirects included. GNU wget has
# --https-only; BusyBox wget (Alpine) does not and would fail with an
# unrelated-looking usage error, so say what is missing instead.
# BT-7564: wget minds the option in recursive downloads only, so a redirect of
# these can still leave https. curl's --proto-redir does stop it.
wget_has_https_only() {
    wget --help 2>&1 | grep -q -- '--https-only'
}

require_https_only_wget() {
    if ! wget_has_https_only; then
        echo "Error: this wget does not support --https-only (BusyBox wget?), so downloads"
        echo "  cannot be kept on https. Install curl (e.g. 'apk add curl') or GNU wget and retry."
        exit 1
    fi
}

# A transfer that stalls (a rolling release being republished can leave a
# connection open with no bytes) must fail, not hang: the --edge/--nightly
# retry loop only runs once a download returns. No overall --max-time, so a
# slow but moving link on a big archive still finishes. curl aborts below
# 1 KB/s for 30 s; wget's --timeout is its connect/read idle timeout.
download() {
    URL="$1"
    DEST="$2"
    if command -v curl >/dev/null 2>&1; then
        curl --proto "=${DOWNLOAD_PROTO}" --proto-redir '=https' --connect-timeout 15 \
            --speed-limit 1000 --speed-time 30 -LsSf "${URL}" -o "${DEST}"
    elif command -v wget >/dev/null 2>&1; then
        require_https_only_wget
        wget -qO "${DEST}" --https-only --timeout=30 --tries=1 "${URL}"
    else
        echo "Error: curl or wget required"
        exit 1
    fi
}

verify_checksum() {
    ARCHIVE="$1"
    CHECKSUM_FILE="$2"

    if [ "${SKIP_CHECKSUM}" = "1" ]; then
        echo "Warning: --insecure-skip-checksum given, NOT verifying the archive"
        return 0
    fi

    if [ ! -s "${CHECKSUM_FILE}" ]; then
        echo "Error: Could not fetch the checksum file (${CHECKSUM_URL})."
        echo "  Refusing to install an unverified archive."
        echo "  Retry, or pass --insecure-skip-checksum to install without verification."
        return 1
    fi

    EXPECTED=$(awk '{print $1}' "${CHECKSUM_FILE}")

    if command -v sha256sum >/dev/null 2>&1; then
        ACTUAL=$(sha256sum "${ARCHIVE}" | awk '{print $1}')
    elif command -v shasum >/dev/null 2>&1; then
        ACTUAL=$(shasum -a 256 "${ARCHIVE}" | awk '{print $1}')
    else
        echo "Error: sha256sum/shasum not found, cannot verify the archive."
        echo "  Install one, or pass --insecure-skip-checksum to install without verification."
        exit 1
    fi

    if [ "${EXPECTED}" != "${ACTUAL}" ]; then
        echo "Error: Checksum verification failed!"
        echo "  Expected: ${EXPECTED}"
        echo "  Actual:   ${ACTUAL}"
        rm -f "${ARCHIVE}" "${CHECKSUM_FILE}"
        return 1
    fi

    echo "✅ Checksum verified"
}

# BT-5337: edge.yml republishes the rolling `edge` release on every merge, and
# GitHub has no atomic multi-asset replace, so for a few seconds an asset can
# be missing or an archive can sit next to its old checksum. Fetch and verify
# in one step so a caller can retry the whole pair. Never relaxes the check:
# every attempt ends in verify_checksum.
fetch_and_verify() {
    if ! download "${ARCHIVE_URL}" "${TMPDIR}/${ARCHIVE_NAME}"; then
        echo "Error: Could not download ${ARCHIVE_URL}"
        return 1
    fi
    if [ "${SKIP_CHECKSUM}" != "1" ]; then
        rm -f "${TMPDIR}/${ARCHIVE_NAME}.sha256"
        download "${CHECKSUM_URL}" "${TMPDIR}/${ARCHIVE_NAME}.sha256" 2>/dev/null || true
    fi
    verify_checksum "${TMPDIR}/${ARCHIVE_NAME}" "${TMPDIR}/${ARCHIVE_NAME}.sha256"
}

# ─── Install ────────────────────────────────────────────────────────────

install_beamtalk() {
    ARCHIVE_NAME="beamtalk-${VERSION}-${PLATFORM}.${EXT}"
    ARCHIVE_URL="${RELEASES_URL}/download/${TAG}/${ARCHIVE_NAME}"
    CHECKSUM_URL="${ARCHIVE_URL}.sha256"

    TMPDIR=$(mktemp -d)
    trap 'rm -rf "${TMPDIR}"' EXIT

    echo "Downloading beamtalk ${VERSION} for ${PLATFORM}..."
    # Only the rolling releases (edge, nightly) are republished under a
    # reader's feet, so only they retry (4 attempts, backoff 5s/10s/20s;
    # BEAMTALK_RETRY_DELAY overrides the first delay). Tagged releases make a
    # single attempt.
    MAX_ATTEMPTS=1
    if [ "${EDGE}" = "1" ] || [ "${NIGHTLY}" = "1" ]; then MAX_ATTEMPTS=4; fi
    # Nobody republishes a directory of this machine: what is missing stays missing.
    if [ "${DOWNLOAD_PROTO}" = "file" ]; then MAX_ATTEMPTS=1; fi
    DELAY="${BEAMTALK_RETRY_DELAY:-5}"
    case "${DELAY}" in ''|*[!0-9]*) DELAY=5 ;; esac
    ATTEMPT=1
    while ! fetch_and_verify; do
        if [ "${ATTEMPT}" -ge "${MAX_ATTEMPTS}" ]; then
            # BT-7443: older releases have no package for it, and a newer one may lack it.
            if [ "${PLATFORM}" = "linux-arm64" ] && [ "${NIGHTLY}" != "1" ]; then
                echo "  If this release has no package for linux-arm64 (none before 0.12.0 has one):"
                echo "  Use --nightly to install the latest nightly build."
            fi
            exit 1
        fi
        echo "The ${TAG} release may be mid-publish; the error above is usually transient."
        echo "  Retrying in ${DELAY}s (attempt $((ATTEMPT + 1)) of ${MAX_ATTEMPTS})..."
        sleep "${DELAY}"
        DELAY=$((DELAY * 2))
        ATTEMPT=$((ATTEMPT + 1))
    done

    echo "Installing to ${PREFIX}..."
    if ! mkdir -p "${PREFIX}"; then
        echo "Error: cannot create install prefix $(display_path "${PREFIX}")"
        exit 1
    fi

    # Extract into a fresh staging directory inside PREFIX (same filesystem, so
    # the swaps below are renames), never over the existing install: files a
    # newer release dropped must not linger.
    STAGE=$(mktemp -d "${PREFIX}/.beamtalk-stage.XXXXXX") || {
        echo "Error: install prefix $(display_path "${PREFIX}") is not writable"
        exit 1
    }
    trap 'rm -rf "${TMPDIR}" "${STAGE}"' EXIT

    # Archives contain a top-level beamtalk-{version}/ directory.
    case "${EXT}" in
        tar.gz)
            tar -xzf "${TMPDIR}/${ARCHIVE_NAME}" -C "${STAGE}" --strip-components=1
            ;;
        zip)
            if command -v unzip >/dev/null 2>&1; then
                unzip -qo "${TMPDIR}/${ARCHIVE_NAME}" -d "${TMPDIR}/extract"
            elif command -v 7z >/dev/null 2>&1; then
                7z x -o"${TMPDIR}/extract" -y "${TMPDIR}/${ARCHIVE_NAME}" >/dev/null
            else
                echo "Error: unzip or 7z required to extract .zip archives"
                exit 1
            fi
            cp -r "${TMPDIR}/extract/beamtalk-${VERSION}/"* "${STAGE}/"
            ;;
    esac

    # Again: the download can take minutes, in which a workspace can start.
    check_running_workspaces
    swap_into_prefix

    write_build_marker
}

# What --uninstall removes (the paths a release archive installs).
OWNED_DIRS="lib/beamtalk share/beamtalk"
OWNED_BINS="beamtalk beamtalk-compiler-port beamtalk-lsp beamtalk-mcp beamtalk-exec"
MANIFEST_NAME=".beamtalk-installed"

# Every unit the archive supplies is replaced wholesale: each child of a
# top-level directory (bin/beamtalk, lib/beamtalk, share/beamtalk, and the
# same for any other top-level directory such as include/ or man/), and each
# top-level file. A top-level directory itself is never a unit (BT-5185):
# PREFIX, and anything else in its directories, is untouched, so a shared
# prefix such as /usr/local is safe.
#
# The swap is journalled: the old copy of a unit is kept in $OLD and recorded; if
# any later step fails, rollback_swap undoes every unit done so far (new copy
# out, old copy back) and only then deletes $OLD.
#
# A file (all of bin/) is there at every moment of a swap and of a rollback
# (BT-7248), as a running beamtalk starts the others, such as beamtalk-exec: it
# is replaced by one rename, over it. A directory (lib/beamtalk,
# share/beamtalk) is still missing for a moment, between the rename of the old
# one away and that of the new one in: a rename cannot replace a directory that
# is not empty. Closing that gap takes versioned directories behind a link.
rollback_swap() {
    echo "Error: install failed part-way; restoring the previous install."
    restore_failed=""
    if [ -f "${OLD}/journal" ]; then
        while IFS='|' read -r dest slot; do
            if [ ! -L "${slot}" ] && [ "${dest}" -ef "${slot}" ]; then
                # Not replaced yet, so still the old file under its two names,
                # between which GNU mv refuses to rename.
                continue
            elif [ -e "${slot}" ] || [ -L "${slot}" ]; then
                # A rename replaces a file by a file; anything else has to go first.
                if [ -d "${dest}" ] || { [ -d "${slot}" ] && [ ! -L "${slot}" ]; }; then
                    rm -rf "${dest}"
                fi
                move_over "${slot}" "${dest}" || restore_failed=1
            else
                rm -rf "${dest}"
            fi
        done < "${OLD}/journal"
    fi
    if [ -n "${restore_failed}" ]; then
        echo "  Restore was incomplete; the previous files are kept in ${OLD}."
        exit 1
    fi
    rm -rf "${OLD}"
    exit 1
}

# move_over SRC DEST: rename SRC to DEST, over a file that is there. -f, as mv
# otherwise asks about a read-only one. Windows does not replace a program that
# runs, but lets it be renamed: there, and only there, the old one is then moved
# out of the way first.
move_over() {
    if [ -e "$2" ] || [ -L "$2" ]; then
        case "$(uname -s)" in
            MINGW*|MSYS*|CYGWIN*)
                mv -f "$1" "$2" 2>/dev/null && return 0
                MOVED_N=$((${MOVED_N:-0} + 1))
                mv "$2" "${OLD}/moved.${MOVED_N}" || return 1 ;;
        esac
    fi
    mv -f "$1" "$2"
}

# install_unit SRC DEST: keep the old DEST in $OLD (journalled), then move SRC in.
install_unit() {
    src="$1"; dest="$2"
    mkdir -p "$(dirname "${dest}")" || rollback_swap
    UNIT_N=$((UNIT_N + 1))
    slot="${OLD}/unit.${UNIT_N}"
    if [ -e "${dest}" ] || [ -L "${dest}" ]; then
        # Also a link to a directory is moved away: mv would move SRC into it.
        if [ -d "${src}" ] || [ -d "${dest}" ]; then
            mv "${dest}" "${slot}" || rollback_swap
        # A second name for the old file, or a copy where that is not possible.
        # For a symbolic link always a copy (of the link): some `ln` follow it.
        elif [ -L "${dest}" ] || ! ln "${dest}" "${slot}" 2>/dev/null; then
            cp -pRP "${dest}" "${slot}" || rollback_swap
        fi
    fi
    if ! printf '%s|%s\n' "${dest}" "${slot}" >> "${OLD}/journal"; then
        # Not journalled, so rollback cannot restore it: put the old copy back
        # if it was moved away.
        if [ ! -e "${dest}" ] && [ ! -L "${dest}" ] \
            && { [ -e "${slot}" ] || [ -L "${slot}" ]; }; then
            mv "${slot}" "${dest}" || true
        fi
        rollback_swap
    fi
    move_over "${src}" "${dest}" || rollback_swap
    printf '%s\n' "${dest#"${PREFIX}"/}" >> "${OLD}/manifest" || rollback_swap
}

swap_into_prefix() {
    # Checks that need no swap come first, so they fail with nothing changed.
    if [ -d "${STAGE}/bin" ]; then
        for f in "${STAGE}/bin/"*; do
            [ -e "${f}" ] || continue
            dest="${PREFIX}/bin/$(basename "${f}")"
            if [ -d "${dest}" ] && [ ! -L "${dest}" ]; then
                echo "Error: ${dest} is a directory; remove it and retry."
                exit 1
            fi
        done
    fi

    # The backups live in a directory outside STAGE, so the EXIT trap never
    # deletes them.
    OLD=$(mktemp -d "${PREFIX}/.beamtalk-old.XXXXXX")
    : > "${OLD}/journal"
    : > "${OLD}/manifest"
    UNIT_N=0
    for top in "${STAGE}/"*; do
        [ -e "${top}" ] || continue
        name="$(basename "${top}")"
        if [ -d "${top}" ] && [ ! -L "${top}" ]; then
            for unit in "${top}/"*; do
                [ -e "${unit}" ] || continue
                install_unit "${unit}" "${PREFIX}/${name}/$(basename "${unit}")"
            done
        else
            install_unit "${top}" "${PREFIX}/${name}"
        fi
    done
    # Record what this install owns so --uninstall removes exactly it, even
    # for units a release adds later (the OWNED_* lists are only a fallback).
    # BT-5185: keep entries an earlier install recorded that are still there,
    # so a unit a newer release dropped is not orphaned.
    if [ -f "${PREFIX}/${MANIFEST_NAME}" ]; then
        while IFS= read -r rel; do
            case "${rel}" in
                ''|/*|..|../*|*/..|*/../*) continue ;;
            esac
            if [ -d "${PREFIX}/${rel}" ] && [ ! -L "${PREFIX}/${rel}" ] \
                && [ "${rel}" = "${rel%%/*}" ]; then
                # A bare top-level directory an older install.sh installed
                # wholesale (include, man). Drop it (BT-5744): which of its
                # children that install put there is not recorded, and in a
                # shared prefix the rest belong to other packages, so none is
                # claimed. The children this release installs are already
                # recorded above; any only the older release shipped are left
                # in place rather than risk removing someone else's file.
                continue
            elif [ -e "${PREFIX}/${rel}" ] || [ -L "${PREFIX}/${rel}" ]; then
                grep -qxF -- "${rel}" "${OLD}/manifest" \
                    || printf '%s\n' "${rel}" >> "${OLD}/manifest" || rollback_swap
            fi
        done < "${PREFIX}/${MANIFEST_NAME}"
    fi
    cp "${OLD}/manifest" "${PREFIX}/${MANIFEST_NAME}" || rollback_swap
    rm -rf "${OLD}"
}

uninstall_beamtalk() {
    echo "Removing beamtalk from ${PREFIX}..."
    for b in ${OWNED_BINS}; do
        rm -f "${PREFIX}/bin/${b}" "${PREFIX}/bin/${b}.exe"
    done
    for d in ${OWNED_DIRS}; do
        rm -rf "${PREFIX:?}/${d}"
    done
    if [ -f "${PREFIX}/${MANIFEST_NAME}" ]; then
        while IFS= read -r rel; do
            case "${rel}" in
                ''|/*|..|../*|*/..|*/../*) continue ;;
            esac
            # BT-5185: a bare top-level name is a whole shared directory
            # (include, man) in a manifest an older install.sh wrote; never
            # remove one of those wholesale. Units are always <dir>/<name>.
            case "${rel}" in
                */*) ;;
                *) [ -d "${PREFIX}/${rel}" ] && [ ! -L "${PREFIX}/${rel}" ] && continue ;;
            esac
            rm -rf "${PREFIX:?}/${rel}"
            # Tidy its directory if that leaves it empty.
            case "${rel}" in
                */*) rmdir "${PREFIX}/${rel%/*}" 2>/dev/null || true ;;
            esac
        done < "${PREFIX}/${MANIFEST_NAME}"
        rm -f "${PREFIX}/${MANIFEST_NAME}"
    fi
    rm -f "${PREFIX}/.beamtalk-build.sha256"
    # Tidy up now-empty directories; rmdir refuses non-empty ones, so a shared
    # prefix keeps whatever else lives in it.
    for d in bin lib share; do
        rmdir "${PREFIX}/${d}" 2>/dev/null || true
    done
    rmdir "${PREFIX}" 2>/dev/null || true
    echo "✅ beamtalk removed. Remove the PATH entry from your shell profile if you added one."
}

# Record which rolling build is installed (BT-4813) so scripts/refresh-edge.sh
# can tell whether the published edge release is newer. Only edge and nightly
# are rolling; a pinned version never goes stale. The checksum is the one
# verify_checksum just matched against the archive.
write_build_marker() {
    if [ "${EDGE}" != "1" ] && [ "${NIGHTLY}" != "1" ]; then return; fi
    if [ -z "${EXPECTED:-}" ]; then return; fi
    printf '%s  %s\n' "${EXPECTED}" "${ARCHIVE_NAME}" > "${PREFIX}/.beamtalk-build.sha256"
}

# ─── Configure PATH ─────────────────────────────────────────────────────

configure_path() {
    BIN_DIR="${PREFIX}/bin"

    # Check if already in PATH
    case ":${PATH}:" in
        *":${BIN_DIR}:"*) return ;;
    esac

    echo ""
    echo "Add beamtalk to your PATH by adding this to your shell profile:"
    echo ""

    SHELL_NAME="$(basename "${SHELL:-/bin/sh}")"
    case "${SHELL_NAME}" in
        zsh)
            PROFILE="${HOME}/.zshrc"
            ;;
        bash)
            if [ -f "${HOME}/.bashrc" ]; then
                PROFILE="${HOME}/.bashrc"
            else
                PROFILE="${HOME}/.bash_profile"
            fi
            ;;
        fish)
            echo "  set -Ux fish_user_paths ${BIN_DIR} \$fish_user_paths"
            echo ""
            echo "Or run: fish_add_path ${BIN_DIR}"
            return
            ;;
        *)
            PROFILE="${HOME}/.profile"
            ;;
    esac

    echo "  export PATH=\"${BIN_DIR}:\${PATH}\""
    echo ""
    echo "Or run:  echo 'export PATH=\"${BIN_DIR}:\${PATH}\"' >> ${PROFILE}"
}

# ─── Report build identity ──────────────────────────────────────────────

# After an --edge/--nightly install, print what was actually installed:
# those channels are rolling, so the version number alone doesn't say which
# commit you got (BT-4812). Informational only — never fails the install.
print_build_identity() {
    if [ "${EDGE}" != "1" ] && [ "${NIGHTLY}" != "1" ]; then
        return 0
    fi
    # `beamtalk --version` prints `beamtalk <build id>`; Windows .exe installs
    # are not runnable from this shell, so fall back silently.
    IDENTITY=$("${PREFIX}/bin/beamtalk" --version 2>/dev/null) || IDENTITY=""
    if [ -n "${IDENTITY}" ]; then
        echo ""
        echo "  Build:   ${IDENTITY}"
    fi
}

# ─── Main ────────────────────────────────────────────────────────────────

main() {
    if [ "${CHECK_RUNNING}" = "1" ]; then
        check_running_workspaces
        return
    fi

    if [ "${UNINSTALL}" = "1" ]; then
        check_running_workspaces
        uninstall_beamtalk
        return
    fi

    # Before anything else: the check is local and names the prefix even
    # where the platform turns out to be unsupported.
    check_prefix_writable
    check_running_workspaces
    set_releases_url
    detect_platform
    resolve_version

    echo ""
    echo "  beamtalk installer"
    echo "  ─────────────────"
    echo "  Version:  ${VERSION}"
    echo "  Platform: ${PLATFORM}"
    echo "  Prefix:   ${PREFIX}"
    if [ "${RELEASES_URL}" != "${GITHUB_RELEASES}" ]; then
        echo "  Releases: ${RELEASES_URL}"
    fi
    if [ "${NIGHTLY}" = "1" ]; then
        echo "  Channel:  nightly (pre-release)"
    elif [ "${EDGE}" = "1" ]; then
        echo "  Channel:  edge (latest main, pre-release)"
    fi
    echo ""

    install_beamtalk

    echo ""
    echo "✅ beamtalk ${VERSION} installed successfully!"
    echo ""
    echo "  Binary:  ${PREFIX}/bin/beamtalk"
    echo "  LSP:     ${PREFIX}/bin/beamtalk-lsp"
    echo "  MCP:     ${PREFIX}/bin/beamtalk-mcp"
    echo "  Runtime: ${PREFIX}/lib/beamtalk/lib/"

    print_build_identity

    configure_path
}

main
