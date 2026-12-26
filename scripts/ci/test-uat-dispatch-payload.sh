#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Tests scripts/ci/uat-dispatch-payload.sh against a stub `gh`.
set -euo pipefail
# macOS before 15 has `shasum` only; its output and its `-c` are the same.
command -v sha256sum >/dev/null 2>&1 || sha256sum() { shasum -a 256 "$@"; }

here="$(cd "$(dirname "$0")" && pwd)"
tmp="$(mktemp -d)"
trap 'rm -rf "${tmp}"' EXIT
mkdir -p "${tmp}/bin"
H1=$(printf 'a%.0s' {1..64})

cat > "${tmp}/bin/gh" <<STUB
#!/usr/bin/env bash
# The script's own --jq is ignored: emit the raw rows it would produce, sidecars included.
if [ "\$1" = api ]; then
  case "\$2" in
    */releases/tags/*) echo 42 ;;
    */releases/42/assets*)
      printf 'beamtalk-edge-linux-x86_64.tar.gz\tsha256:${H1}\n'
      printf 'beamtalk-edge-linux-x86_64.tar.gz.sha256\tsha256:${H1}\n'
      printf 'beamtalk-vscode-0.6.0.vsix\t\n'
      # BT-5375: install.sh is an asset on every channel; its sidecar is skipped.
      printf 'install.sh\tsha256:${H1}\n'
      printf 'install.sh.sha256\tsha256:${H1}\n'
      # The nightly IDE archives (BT-5325): listed like any asset, sidecars skipped.
      printf 'beamtalk-ide-nightly-linux-x86_64.tar.gz\tsha256:${H1}\n'
      printf 'beamtalk-ide-nightly-linux-x86_64.tar.gz.sha256\tsha256:${H1}\n' ;;
  esac
elif [ "\$1" = release ]; then
  # release download <tag> --pattern <name> --dir <dir> --clobber
  echo "downloading (status line on stdout)"
  printf 'vsix-bytes' > "\$7/\$5"
fi
STUB
chmod +x "${tmp}/bin/gh"
printf 'min-major = 28\nmax-major = 29\n' > "${tmp}/otp.toml"

out="$(PATH="${tmp}/bin:${PATH}" GITHUB_REPOSITORY=o/r OTP_SUPPORT_TOML="${tmp}/otp.toml" \
    "${here}/uat-dispatch-payload.sh" edge 0.6.0-edge+abc edge deadbeef)"
vsix_hash="$(printf 'vsix-bytes' | sha256sum | cut -d' ' -f1)"
expected="$(jq -cn --arg a "${H1}" --arg v "${vsix_hash}" \
  '{channel:"edge",version:"0.6.0-edge+abc",tag:"edge",sha:"deadbeef",
    otp:{"min-major":28,"max-major":29},
    assets:{"beamtalk-edge-linux-x86_64.tar.gz":$a,"beamtalk-vscode-0.6.0.vsix":$v,"install.sh":$a,
            "beamtalk-ide-nightly-linux-x86_64.tar.gz":$a}}')"
if [ "${out}" != "${expected}" ]; then
    echo "FAIL: payload mismatch" >&2
    echo "got:      ${out}" >&2
    echo "expected: ${expected}" >&2
    exit 1
fi
# IDE_IMAGE (BT-5313) adds `ide_image`; a malformed one is refused.
img="ghcr.io/jamesc/beamtalk-ide@sha256:${H1}"
out="$(PATH="${tmp}/bin:${PATH}" GITHUB_REPOSITORY=o/r OTP_SUPPORT_TOML="${tmp}/otp.toml" IDE_IMAGE="${img}" \
    "${here}/uat-dispatch-payload.sh" release 0.6.0 v0.6.0 deadbeef)"
[ "$(jq -r .ide_image <<<"${out}")" = "${img}" ] \
    || { echo "FAIL: ide_image missing: ${out}" >&2; exit 1; }
[ "$(jq -r '.assets | length' <<<"${out}")" = 4 ] \
    || { echo "FAIL: assets changed with IDE_IMAGE: ${out}" >&2; exit 1; }
for bad in "ghcr.io/jamesc/beamtalk-ide:rc-deadbeef" "ghcr.io/jamesc/other@sha256:${H1}" \
           "ghcr.io/jamesc/beamtalk-ide@sha256:abc"; do
    if PATH="${tmp}/bin:${PATH}" GITHUB_REPOSITORY=o/r OTP_SUPPORT_TOML="${tmp}/otp.toml" IDE_IMAGE="${bad}" \
        "${here}/uat-dispatch-payload.sh" release 0.6.0 v0.6.0 deadbeef >/dev/null 2>&1; then
        echo "FAIL: malformed IDE_IMAGE '${bad}' accepted" >&2
        exit 1
    fi
done
# --otp prints just the window; a toml without it is an error.
[ "$(OTP_SUPPORT_TOML="${tmp}/otp.toml" "${here}/uat-dispatch-payload.sh" --otp)" = '{"min-major":28,"max-major":29}' ] \
    || { echo "FAIL: --otp output" >&2; exit 1; }
printf 'nothing = 1\n' > "${tmp}/bad.toml"
if OTP_SUPPORT_TOML="${tmp}/bad.toml" "${here}/uat-dispatch-payload.sh" --otp 2>/dev/null; then
    echo "FAIL: unparseable toml accepted" >&2
    exit 1
fi
if "${here}/uat-dispatch-payload.sh" bogus v t s 2>/dev/null; then
    echo "FAIL: bad channel accepted" >&2
    exit 1
fi
echo "ok"
