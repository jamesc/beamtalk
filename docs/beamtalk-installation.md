# Installation

Beamtalk is distributed as a pre-built binary for Linux and macOS (on Windows, use
[WSL](#windows)), plus a VS Code extension for the integrated development experience.

## Requirements

- **Erlang/OTP 28+** — the BEAM runtime that Beamtalk compiles to. The supported
  window is OTP 28–29 ([`otp-support.toml`](https://github.com/jamesc/beamtalk/blob/main/otp-support.toml));
  newer majors run but are untested, and OTP 27 or older cannot load Beamtalk's
  compiled runtime.
  - macOS (Apple Silicon): `brew install erlang` (links `erl` onto PATH). The versioned formulas (`erlang@28`) are keg-only and do **not** link `erl`; if you use one, add its keg to PATH: `export PATH="$(brew --prefix erlang@28)/bin:$PATH"`.
  - macOS (Intel): Homebrew only supports Intel Macs at Tier 3 and publishes no `erlang` or `erlang@N` bottles for them, so `brew install erlang@28` fails with `no bottle available!`. Use a prebuilt OTP from [erlef/otp_builds](https://github.com/erlef/otp_builds/releases) (takes seconds; pick a supported `OTP-<version>` from the releases page):
    ```bash
    OTP_VERSION=<version>   # e.g. a 28.x or 29.x release from the page above
    mkdir -p "$HOME/.otp/otp-$OTP_VERSION"
    curl -fsSL "https://github.com/erlef/otp_builds/releases/download/OTP-$OTP_VERSION/OTP-$OTP_VERSION-macos-amd64.tar.gz" | tar xz -C "$HOME/.otp/otp-$OTP_VERSION"
    export PATH="$HOME/.otp/otp-$OTP_VERSION/bin:$PATH"   # add to your shell profile
    erl -noshell -eval 'io:format("~s~n",[erlang:system_info(otp_release)]), halt().'
    ```
    Do not extract into `~/.erlang`: `erl` reads a *file* named `.erlang` in your home directory at startup, so a directory of that name makes every `erl` start log `file:path_eval(...): illegal operation on a directory` (and `erl -eval` output then starts with that error report). `~/.otp` is not read by Erlang.
    asdf (below) also works on Intel Macs, but it **compiles OTP from source** (30 minutes or more), as does `brew install --build-from-source erlang`; prefer the prebuilt archive unless you need a version manager.
  - Ubuntu 24.04 (x86_64 and ARM): use a prebuilt OTP from [builds.hex.pm](https://builds.hex.pm/builds/otp/ubuntu-24.04/builds.txt). Do **not** use `sudo apt install erlang`: the distro package is too old (Ubuntu 24.04 ships OTP 25, below the minimum in `otp-support.toml`). Pick a supported `OTP-<version>` from the `builds.txt` list (see `otp-support.toml`), then (on ARM, `aarch64` in `uname -m`, with `otp/arm64/ubuntu-24.04` in place of `otp/ubuntu-24.04` in both addresses):
    ```bash
    OTP_VERSION=<version>   # e.g. a 28.x or 29.x release from builds.txt, without the "OTP-" prefix
    mkdir -p "$HOME/.otp/otp-$OTP_VERSION"
    curl -fsSL "https://builds.hex.pm/builds/otp/ubuntu-24.04/OTP-$OTP_VERSION.tar.gz" | tar xz -C "$HOME/.otp/otp-$OTP_VERSION"
    "$HOME/.otp/otp-$OTP_VERSION/OTP-$OTP_VERSION/Install" -minimal "$HOME/.otp/otp-$OTP_VERSION/OTP-$OTP_VERSION"
    export PATH="$HOME/.otp/otp-$OTP_VERSION/OTP-$OTP_VERSION/bin:$PATH"   # add to your shell profile
    erl -noshell -eval 'io:format("~s~n",[erlang:system_info(otp_release)]), halt().'
    ```
    The `Install -minimal` step is required: the archive has no `bin/` until it runs. Do not extract into `~/.erlang` (see the macOS note above). asdf (below) also works but **compiles OTP from source** (30 minutes or more); prefer the prebuilt archive unless you need a version manager.
  - Other Debian/Ubuntu releases: do **not** use `sudo apt install erlang` (too old). Use asdf (below), or the [Erlang Solutions](https://www.erlang.org/downloads) or [RabbitMQ Erlang](https://github.com/rabbitmq/erlang-packages) package repositories, and check `erl` reports a supported OTP (see `otp-support.toml`).
  - Windows: install [WSL](#windows) and follow the Ubuntu steps in it.
  - Any platform via [asdf](https://asdf-vm.com/) (≥ 0.16). Installing is not enough: select the version and put the asdf shims on PATH (add the `export` to your shell profile):
    ```bash
    asdf plugin add erlang
    asdf install erlang 29.0
    asdf set -u erlang 29.0    # user default; per-directory: `asdf set erlang 29.0` (asdf < 0.16: `asdf global erlang 29.0`)
    export PATH="${ASDF_DATA_DIR:-$HOME/.asdf}/shims:$PATH"
    erl -noshell -eval 'io:format("~s~n",[erlang:system_info(otp_release)]), halt().'
    ```
- **VS Code 1.91+** — required for the extension (optional for CLI-only use).

## Quick install (Linux and macOS)

The easiest way to install Beamtalk is with the install script:

```
curl -fsSL https://beamtalk.dev/install.sh | sh
```

This downloads the latest release for your platform, extracts it to
`~/.beamtalk`, and prints the line to add `~/.beamtalk/bin` to your shell profile
if it is not already on your `PATH` (it does not edit the profile itself).

The installer finds the latest release from the redirect of
`https://github.com/jamesc/beamtalk/releases/latest`, which does not count
against the GitHub API's rate limit, so a shared IP (CI runners, corporate NAT,
cloud shells) does not stop it. Only if that redirect cannot be read does it ask
the GitHub API, which allows 60 unauthenticated requests per hour per IP; set
`GITHUB_TOKEN` (or `GH_TOKEN`) to authenticate that fallback, or pass
`--version`.

To install a specific version or custom location:

```
curl -fsSL https://beamtalk.dev/install.sh | sh -s -- --version v0.7.0
curl -fsSL https://beamtalk.dev/install.sh | sh -s -- --prefix /usr/local
```

For CI or development against the latest unreleased code:

```
curl -fsSL https://beamtalk.dev/install.sh | sh -s -- --nightly   # last nightly build
curl -fsSL https://beamtalk.dev/install.sh | sh -s -- --edge      # latest main commit (linux-x86_64, macos-arm64)
```

The `--edge` channel (`BEAMTALK_EDGE=1` environment equivalent) installs the rolling build of the latest `main` commit, so downstream package CI can test against the current tip without waiting for a nightly. Edge is built for linux-x86_64 and macos-arm64 only; on any other target (linux-arm64, macos-x86_64) the installer stops with "edge is not built for <target>", so use `--nightly` there.

Every channel (`edge`, `nightly` and each tagged release, release candidates included) also attaches the `install.sh` it was built with, plus `install.sh.sha256`, to its GitHub release, so a release can be installed with its own installer. The `https://beamtalk.dev/install.sh` entry point above is unchanged and tracks `main`.

The installer verifies the archive's SHA-256 against the `.sha256` file published with each release and stops if that file cannot be fetched or does not match. Pass `--insecure-skip-checksum` only if you accept installing an unverified archive. Each install replaces the previous one, so files a newer release dropped do not linger, and `--uninstall` (with the same `--prefix`) removes it:

```
curl -fsSL https://beamtalk.dev/install.sh | sh -s -- --uninstall
```

### Installing from a mirror or a directory

To install a release that you downloaded before, or from a mirror in your own network,
set `BEAMTALK_RELEASES_URL` to its address. The installer then takes the archive
and its `.sha256` file from there and not from
`https://github.com/jamesc/beamtalk/releases`. The files lie as they do on GitHub:

```
<address>/download/<tag>/beamtalk-<version>-<platform>.tar.gz
<address>/download/<tag>/beamtalk-<version>-<platform>.tar.gz.sha256
```

`<tag>` is `v0.12.0` for version `0.12.0`; for the rolling builds, tag and version are
both `nightly` or both `edge`. For example, with a mirror, and with the directory `/srv/beamtalk`
of the same machine:

```
curl -fsSL https://beamtalk.dev/install.sh | BEAMTALK_RELEASES_URL=https://mirror.example.com/beamtalk sh -s -- --version 0.12.0
curl -fsSL https://beamtalk.dev/install.sh | BEAMTALK_RELEASES_URL=file:///srv/beamtalk sh -s -- --version 0.12.0
```

- The installer needs `curl` for this; `wget` isn't enough.
- The address starts with `https://`, or with `file:///` for a directory. Anything else, an empty value
  included, is an error, and nothing is installed.
- Say which release you want, with `--version`, `--nightly` or `--edge`. The latest release is
  looked up on GitHub only.
- The checksum is checked as always. It comes from the same place as the archive, so it finds a
  damaged file but not a mirror that serves something else: use only one that you trust.
- The setting is the installer's. `beamtalk` itself, such as `beamtalk ide` when it
  downloads the IDE, doesn't use it.

## Upgrading

Run the installer again. It replaces the previous install. If you unpack a release
archive yourself, delete the old Beamtalk folder and then extract the new archive. Your projects and workspaces
are not in that folder and stay as they are. To move a project from 0.11, follow
[Upgrading from 0.11 to 0.12](beamtalk-upgrading.md).

Save and stop your running workspaces first. A running workspace loads parts of
Beamtalk only when it first needs them, so replacing the install under it breaks
it, and then it can no longer save its edits. In each project folder:

1. Save the edits you made in the REPL or an IDE: start `beamtalk repl` and run
   `Workspace flush`, or `Workspace flushIncludingDestructive` if you renamed or
   removed a class or method. `Workspace changes` then lists what is left, if
   anything.
2. Run `beamtalk workspace stop`.

The installer checks this. If workspaces are running from the install that it
would replace or remove, whoever started them, it lists them, changes nothing and
exits with an error. `--ignore-running` (or `BEAMTALK_IGNORE_RUNNING=1`) goes on
regardless. If you unpack a release archive yourself instead,
nothing checks it for you: `beamtalk workspace list` shows what is running.

### If you extracted a release over an older one

Extracting over an old folder keeps the files that the new version no longer has.
Beamtalk 0.10.0 and earlier can then use an old module in place of a new one and
crash at startup, for example with `undef` and `beamtalk_native_text`. To repair the
install, delete the folder and extract the archive again.

From 0.11 on, Beamtalk removes the old modules the first time a command needs the
runtime, and names the files it removed. If one cannot be removed, because the folder is read-only
for example, and it would be used in place of a new one, the command stops and tells
you what to delete. `beamtalk doctor` reports this too. Delete the folder first all the
same: other old files stay in it.

### Getting back edits that were not saved

A workspace up to 0.11, or one with another protocol, refuses a command of another
version ("Version mismatch"). That
message and `beamtalk workspace stop` both list the edits that are in no file yet,
and say where their text is. In a terminal, `beamtalk workspace stop` asks before
it goes on.

Stopping the workspace takes the edits out of `Workspace changes`, but their text
stays on disk, in `~/.beamtalk/workspaces/<id>/changes/sources/`
(`beamtalk workspace list` shows the id):

- `000012-source.bt` is the text of edit 12, and `000012-prev.bt` the text it
  replaced.
- `~/.beamtalk/workspaces/<id>/changes/changes.jsonl` has a line for each edit
  that names its `class`, its `selector` and the file with its text
  (`source_ref`). `"flushed":false` marks an edit that was not saved.
- After more than 1000 edits, older ones move to `changes/archive/`: the lines to
  `changes-*.jsonl.gz`, the texts to `sources-*.tar.gz`.

A rename or a removal has no text to copy; make it again.

Copy the texts you want to keep into your source files. `beamtalk workspace prune`
keeps a workspace with such edits; `--discard-edits` deletes it and the texts.

What you typed for a method in the IDE and did not accept is not such an edit. The
IDE shows it again when you open the IDE the next time. It is in
`ide-drafts.json` in the directory of the workspace, and is deleted with the workspace.

## Manual install from release archive

Download the latest release for your platform from the
[GitHub Releases](https://github.com/jamesc/beamtalk/releases) page.

### Linux

```
beamtalk-<version>-linux-x86_64.tar.gz   # Intel and AMD
beamtalk-<version>-linux-arm64.tar.gz    # ARM, from 0.12.0 on
```

`uname -m` says which one you need: `aarch64` is ARM. The packages are built on
Ubuntu 24.04 and need a system with glibc 2.39 or newer. ARM includes a Linux virtual
machine or container on a Mac with Apple silicon.

Extract and add to your PATH:

```
tar xzf beamtalk-<version>-linux-<arch>.tar.gz
export PATH="$HOME/beamtalk-<version>/bin:$PATH"
```

### macOS

```
beamtalk-<version>-macos-arm64.tar.gz    # Apple Silicon
beamtalk-<version>-macos-x86_64.tar.gz   # Intel
```

Extract and add to your PATH:

```
tar xzf beamtalk-<version>-macos-<arch>.tar.gz
export PATH="$HOME/beamtalk-<version>/bin:$PATH"
```

### Windows

There is no Windows build since 0.12.0. Install Beamtalk in
[WSL](https://learn.microsoft.com/windows/wsl/install), which runs Linux inside Windows.
From PowerShell:

```powershell
wsl --install -d Ubuntu-24.04
```

Open Ubuntu and follow the Linux steps on this page there. Beamtalk is tested on Ubuntu 24.04,
not in WSL itself. The last release with a Windows build is
[0.11.2](https://github.com/jamesc/beamtalk/releases/tag/v0.11.2).

### Verify

```
beamtalk --version
beamtalk doctor
```

The `doctor` command checks all prerequisites (Erlang/OTP version, `erlc`,
runtime, stdlib) and prints actionable fix instructions for any problems.

## VS Code extension

The Beamtalk VS Code extension provides syntax highlighting, an integrated
REPL, live workspace bindings panel, and inline documentation.

The extension is not published to the VS Code Marketplace yet
(`docs/development/releasing.md` § The Marketplace switch). Install the `.vsix`
attached to the [GitHub Release](https://github.com/jamesc/beamtalk/releases):

```
code --install-extension beamtalk-vscode-<version>.vsix
```

Or open the **Extensions** panel (`Ctrl+Shift+X`), choose **Install from VSIX...**
in the `...` menu and pick the file. Reload the window when prompted.

Once installed, open any `.bt` file to activate the extension.
The status bar will show the Beamtalk workspace connection status.

## Quick start

Create a new project:

```
beamtalk new my_project
cd my_project
```

This sets up the standard project file structure. Package names use lowercase
letters, digits and underscores only: `beamtalk new my-project` is rejected.
Then start the REPL:

```
beamtalk repl
```

Or open the project folder in VS Code — the extension will start a workspace
automatically.

See [Language Features](beamtalk-language-features.md) for a tour of the language.

## Troubleshooting

If `beamtalk repl` or `beamtalk build` fails with cryptic errors, run:

```bash
beamtalk doctor
```

This checks your environment and reports any issues with clear instructions
on how to fix them. Common problems:

- **Wrong OTP version** — Beamtalk requires Erlang/OTP 28 or later. On an older
  OTP, `beamtalk doctor` reports `Erlang/OTP 27 is unsupported — Beamtalk needs OTP 28+`,
  and `beamtalk build`, `repl` and `run` stop with the same message. Upgrade Erlang.
- **Missing `erlc`** — usually installed alongside `erl`; reinstall Erlang if missing.
- **Missing stdlib (development)** — run `just build` from the repository root.
- **Missing stdlib (installed)** — reinstall Beamtalk via the install script or set `BEAMTALK_RUNTIME_DIR` to point to a valid sysroot.
- **"Version mismatch: this command is … but its runtime is …"** — the command and the
  runtime it uses were built from two versions, so no node was started. The message
  names both files and the command that puts it right: `just build` in a checkout,
  `just dist` for the copy in its `dist/` folder, the installer for an installed
  Beamtalk. If `BEAMTALK_RUNTIME_DIR` is set, it names the runtime; unset it.
