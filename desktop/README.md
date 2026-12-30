# Beamtalk desktop picker

A Tauri (Rust) shell over `beamtalk-desktop-broker` (ADR 0097, BT-2985) and
`beamtalk-desktop-shell` (BT-2986): a native window listing the
person's projects, and a window per open one.

See `docs/ADR/0097-desktop-attach-client-node-per-workspace.md` and
`docs/research/desktop-shell-spike.md` for the design and the spike that
settled (with caveats — see "Shell decision status" below) the window model
and single-instance policy this app implements.

## Layout

```
desktop/
  src-tauri/          Rust backend (NOT a Cargo workspace member — see below)
    src/
      main.rs          App setup: single-instance plugin, orphan-sweep, state,
                         detach-all cleanup when the system quits the app
      list_window.rs     The list's window: alone or over a project's, and when
                         the app ends with its last window — see "The list's
                         window" below
      commands.rs       Tauri commands around the workspace windows:
                         list_workspaces and attach; `quit_app`, the
                         detach-all-then-exit path of the menu's Quit and of
                         closing the last window
      projects.rs        The list's other commands (BT-7347): choose a folder,
                         new project, start, stop, restart, show the folder or the log,
                         open in the browser, hide
      ide.rs             Which IDE a project opens with: one that fits its
                         version, downloaded after asking, else the app's own
                         (BT-7348). Finding and downloading are the broker's
                         `ide_source`, shared with `beamtalk ide`
      failures.rs        What the app says when a project doesn't open, and
                         which buttons go with it; the details are in the logs
      mac.rs             The round corners of the list over a project (macOS)
      menu.rs            App-wide menu (BT-3244): swaps the native ⌘/Ctrl+W
                           "Close Window" item for a plain ⇧⌘W one, freeing
                           ⌘/Ctrl+W so the old screens of an IDE of 0.11 can
                           close the focused editor tab with it;
                           elsewhere ⌘W closes the window, and ⌘P opens the
                           list (⇧⌘P at those screens);
                           ⌘Q is an own item too, so that it can ask first
                           while an agent works
      state.rs          AppState: AttachManager + spawned Child handles, and
                         the PATH for the person's programs, which the broker's
                         `search_path` gets from the login shell
      launcher.rs        Resolves the bundled bt_attach launcher path
                           (`bin/server` on Unix, `bin\bt_attach.bat` on
                           Windows — BT-2988)
      links.rs           Which addresses a workspace window opens itself, and
                         which go to the person's browser (BT-7338)
      workspace_window.js  Runs in every page of a workspace window: the keys
                         for back and forward and for the list (on macOS the
                         menu has them), and the mark that the page is in
                         the app
      mac.rs             What only macOS can do: round corners, a swipe that
                         goes back
      dto.rs             JSON view models for the frontend
    beam-entitlements.plist  Hardened Runtime entitlements for the bundled
                         BEAM VM executable (beam.smp) only (BT-5194)
                         release (BT-2987 — see the packaging section below)
    icons/               Placeholder icon set (resized from
                         editors/vscode/images/icon.png — the existing
                         Beamtalk brand asset) so the bundler has something
                         to embed; swap for real desktop-app art before a
                         real release. icon.ico (BT-2988) is generated from
                         the same source (128x128@2x.png) — Tauri's Windows
                         MSI/NSIS bundlers need it; the placeholder-icon
                         provenance/swap note above applies equally to it
    tauri.conf.json
    capabilities/default.json
    Cargo.lock            Committed (unlike the main workspace's) — this is a
                         shipped binary application, not a library; see the
                         root .gitignore's Cargo.lock exception and its
                         comment
    tests/
      menu_main_thread.rs `harness = false` integration test (BT-3244):
                           `#[path]`-includes `src/menu.rs` into a plain
                           `fn main` so it runs on the real OS main thread,
                           the one thing `src/menu.rs`'s own `#[cfg(test)]`
                           unit tests can't do — see its doc comment
  ui/                  Frontend: plain HTML/CSS/JS, no build step
    list.js            The list: grouping, search, keys, drawing. It knows
                         neither Tauri nor the app's commands, so that another
                         page can use it (BT-7347)
    main.js            Feeds it from the commands and carries out what it asks,
                         and tells what is being opened or failed
    test/              `node --test`, part of `just test-desktop`
  e2e/                 BT-2989 E2E validation scripts (attach-cycle.sh +
                         eval-roundtrip.mjs) — see e2e/README.md for what
                         they cover and why, absent a working Tauri
                         toolchain in any sandbox to date, they validate the
                         broker's real spawn/readiness/detach contract and a
                         real browser eval round-trip rather than the
                         compiled picker binary itself
```

## Packaging (BT-2987)

There is no Windows build since 0.12.0 (BT-7532). What this file says about Windows goes with its code (BT-7533).

`.github/workflows/desktop-release.yml` builds this app for Linux x86_64,
and macOS arm64 + x86_64, bundling a freshly-built
`dist-liveview` release (`just dist-liveview`) as a Tauri resource —
`tauri.conf.json`'s `bundle.resources` maps repo-root `dist-liveview/` to
`dist-liveview/` inside the app's resource dir, exactly where `launcher.rs`'s
`BUNDLED_RELEASE` expects it. The app uses it for the projects it fits and those
with no better IDE (`ide.rs`). `bin/server`/`bin\bt_attach.bat`
are never modified — the workflow runs the same `just dist-liveview` recipe a
from-source dev uses (via a `[windows]`-tagged PowerShell variant of that
Justfile recipe on Windows, since `bin/server`'s bash-script role there has no
POSIX-shell counterpart to build).

On macOS, every nested Mach-O binary in that bundled release (`beam.smp`,
`epmd`, any NIF `.so`/`.dylib`) is signed by
`scripts/ci/sign-macos-nested-binaries.sh` *before* `cargo tauri build` copies
them in, because Tauri's own macOS bundler only reliably signs the top-level
`.app` — arbitrary resource binaries are a known gap
(tauri-apps/tauri#11992) and Apple's notary service rejects a bundle
containing any unsigned Mach-O. `beam-entitlements.plist` grants the
Hardened Runtime allowances BEAM needs (`allow-jit` +
`allow-unsigned-executable-memory` for BeamAsm's JIT, `disable-library-
validation` for independently-signed NIFs) to `beam.smp` alone; every other
nested binary and the top-level app are signed with the Hardened Runtime and
no entitlements (BT-5194). Without the Apple secrets, `tauri.conf.json`'s
`signingIdentity: "-"` gives the app an ad-hoc signature, which names nobody. With them,
`scripts/ci/verify-macos-notarization.sh` fails the build before any upload unless the
packaged app is signed by our team, notarized and stapled. See the workflow file's header
comment for the full signing/notarization flow and the required secrets.
Windows has no equivalent code-signing pass in this lane — the `.msi`/`.exe`
Tauri produces are unsigned; that's a real gap (unsigned installers trigger
SmartScreen warnings), tracked as follow-up rather than silently worked
around here.

On Linux, `bundle.linux.deb.depends` in `tauri.conf.json` declares
`libssl3t64` — Tauri's generated `.deb` metadata only covers the
webkit2gtk/gtk3 stack it needs directly, and has no idea the bundled
`dist-liveview` release also ships a full BEAM release whose `:crypto`
NIF (`crypto.so`) dynamically links `libcrypto.so.3`. That package name
and the rest of this list (BT-3017) came from running `ldd` against a real
`just dist-liveview` build's `erts-*/bin/beam.smp`, `erts-*/bin/epmd`, and
every NIF `.so` under `lib/*/priv/lib/` on Ubuntu 24.04 (`noble`) — the OS
`desktop-release.yml`'s `ubuntu-latest` runner used at the time. Every
other shared-library dependency those binaries have (`libc.so.6`,
`libm.so.6`, `libgcc_s.so.1`, `libstdc++.so.6`, `libtinfo.so.6`,
`libz.so.1`) is already pulled in transitively by the webkit2gtk/gtk3/
appindicator packages Tauri's bundler declares on its own, so they're
deliberately left off this list rather than declared redundantly. **This
list needs re-deriving (same `ldd` procedure) if the CI runner's Ubuntu
version ever changes** — package names and transitive-dependency
guarantees are specific to `noble`'s package set and aren't guaranteed to
hold on a future Ubuntu release.

**Verification status (BT-5006).** `desktop-release.yml` has been run end to
end via `workflow_dispatch` on every platform (Linux x86_64, macOS arm64 +
x86_64, Windows x86_64): each leg builds, packages and uploads its artifact,
and `release.yml`'s `desktop-app` job now calls it on every release. The
macOS legs were run with no Apple secrets, so they produced unsigned,
un-notarized bundles — the intended behaviour when the secrets are absent.
Still unverified: macOS signing/notarization against real Apple secrets
(owner provisions them), and the *installed* app on Linux and Windows (needs
a person at those machines).

### Windows-specific gaps (BT-2988, documented rather than silently worked around)

- **Broker spawn path is unverified against a real Windows `mix release`
  boot.** `beamtalk-desktop-broker`'s Windows `build_launch_command`
  (`crates/beamtalk-desktop-broker/src/spawn.rs`) resolves
  `BT_WORKSPACE_NODE`/`BT_WORKSPACE_COOKIE_FILE` from disk, generates an ephemeral
  `SECRET_KEY_BASE`, and invokes `bin\bt_attach.bat start` directly — the
  logic cross-checks against `bin/server`'s actual Unix behavior and
  `config/runtime.exs`'s env-var contract, and has unit test coverage, but
  has not been exercised against a real built `dist-liveview` release on
  Windows.
- **Orphan/process-tree cleanup is closed by construction, not just hoped
  for.** `bin\bt_attach.bat` can only run via `cmd.exe` (Windows cannot
  `CreateProcessW` a `.bat` directly), so `std::process::Child::kill` alone
  would always terminate `cmd.exe` and orphan `erl.exe` underneath it — not
  an unverified maybe, a certainty given how Windows executes batch files.
  `beamtalk_desktop_broker::winjob::JobHandle` (`JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE`)
  closes that: the spawned process tree is assigned to a job object that
  kills every process in it — including everything spawned after
  assignment — the moment the job handle closes, whether that's an explicit
  detach or this broker process itself dying uncleanly. The child is
  spawned `CREATE_SUSPENDED` and released only once it is inside the job
  (BT-3880 — see `winjob.rs`'s module doc comment), so `cmd.exe` cannot
  launch `erl.exe` before the assignment that covers it. What remains
  unverified is only whether
  `AssignProcessToJobObject`/`SetInformationJobObject` behave as documented
  against a real `mix release` boot (the crate's Windows CI test exercises
  them against a `.bat` that launches `ping.exe`); `reap`'s PID-file sweep
  remains the fallback net for whatever this mechanism still misses.
- **No code signing.** See the Packaging section above — the `.msi`/NSIS
  `.exe` this lane produces are unsigned.
- **CI build lane is verified; the installed app is not.** The Windows leg of
  `desktop-release.yml` has produced the `.msi` and NSIS `.exe` on a real
  `windows-2022` run (BT-5006), but nobody has installed and launched them.
  That run also fixed two real bugs: `mix release` omitted `bin\bt_attach.bat`
  (`include_executables_for` was `[:unix]`), and `assets.setup` could not spawn
  `npm.cmd` from `mix cmd`.
- **Console-window suppression and the CI build-lane's `--config` quoting
  were both real bugs, now fixed rather than open gaps.** Without
  `windows_subsystem = "windows"` (`desktop/src-tauri/src/main.rs`) a
  release build links console-subsystem, popping a visible window behind
  the picker's GUI on every launch; `crate::spawn::detach` additionally
  sets `CREATE_NO_WINDOW` so the console-subsystem `cmd.exe` wrapper (see
  the process-tree point above) doesn't pop one *per front* either. The
  `Justfile`'s `dist-desktop-platform` Windows recipe now writes its
  `--config` JSON to a temp file instead of inlining it, because Windows
  PowerShell 5.1 does not re-escape embedded quotes when building a native
  command's argv — the inline form silently reached `cargo-tauri.exe` as
  invalid JSON. None of this has been exercised on a real Windows build
  either (same caveat as everything else here), but these are code fixes,
  not open questions.
- **epmd/dist behavior differences were not independently investigated**
  beyond the process-tree point above — Windows epmd is the same `erl`-
  distributed epmd binary as Unix (no protocol difference expected), but this
  was not confirmed against a live Windows BEAM boot in this session.

## Why this crate is excluded from the root Cargo workspace

`desktop/src-tauri`'s `Cargo.toml` has its own `[workspace]` table and is
listed in the root `Cargo.toml`'s `exclude` — the same treatment `fuzz/` gets,
for the same kind of reason: it needs a toolchain the rest of the repo
doesn't. Concretely, `tauri` needs `webkit2gtk-4.1` + `glib`/`gtk3` dev
packages on Linux (WebView2 on Windows, WKWebView on macOS — no extra
packages needed there) and the `cargo-tauri` CLI. Requiring those for
`just build`/`just ci`'s `cargo build --workspace` would break the build for
everyone, not just this crate. Wiring an actual CI build lane that installs
the Linux/macOS toolchain is BT-2987's job (packaging); this issue (BT-2986)
only writes the picker's source.

### Unit test CI coverage (BT-3061)

Being excluded from the root workspace does NOT mean this crate's own
`#[cfg(test)]` unit tests go untested in CI — `.github/workflows/ci-by-path.yml`'s
`test-desktop` job installs the same Linux Tauri toolchain (Linux only;
macOS runners already ship what's needed) and runs `just
test-desktop` on a PR that touches the desktop app's paths, on Linux. `platform-checks.yml` runs it on
Linux and macOS nightly and on a PR with `ci:all-platforms`. That's a separate concern from the
packaging lane above: `test-desktop` only compiles and runs this crate's own
unit tests (fast, no `dist-liveview` release build required — an empty
placeholder directory satisfies `tauri.conf.json`'s `bundle.resources`
existence check that this crate's `build.rs` enforces via `tauri_build::
build()`), where `desktop-release.yml` builds and bundles the full shippable
app. Run it locally with `just test-desktop` once you have the same
prerequisites `cargo tauri dev` needs (below).

## Shell decision status (read before extending this app)

The BT-2984 spike (`docs/research/desktop-shell-spike.md`) leans Tauri but
says plainly it did **not** hands-on validate criterion (e) — webview
keybinding/rendering parity — because its sandbox had no display server, no
`cargo-tauri`, and no target OS. **This crate's development sandbox had the
identical constraint** (see "What was and wasn't verified" below), so nothing
in this implementation confirmed (e) at write time.

**Update — confirmed on macOS:** a real hands-on run of `cargo tauri dev`
(no sandbox constraint) exercised the picker, attach/detach, window-per-
workspace, `Cmd-W` interception, and WKWebView rendering under real LiveView
traffic — reported working well. Criterion (e) and the Tauri choice are now
**closed for macOS**. Linux (WebKitGTK) and Windows (WebView2) are still
unverified — the same exercise needs to run on those platforms before
treating the choice as closed there too.

## What was and wasn't verified

This app was written in a sandbox with **no display server, no `cargo-tauri`
CLI, and no `webkit2gtk-4.1`/`glib`/`gtk3` development packages** (and no
root/sudo access to install them). What that means concretely:

- **Verified**: `cargo check` in `desktop/src-tauri` successfully resolved
  the full dependency graph against real published crates (`tauri = "2"`,
  `tauri-plugin-single-instance = "2"`, `tauri-build = "2"`, plus every
  transitive dependency) and started compiling — it got as far as building
  several dozen crates before failing at `glib-sys`'s build script, which
  needs `pkg-config` to find `glib-2.0` (not installed here, and this
  environment has no root/sudo to add it either — re-confirmed identically
  in the BT-2987 packaging session, same missing-`glib-2.0` failure).
  `Cargo.lock` is now actually committed (BT-2987 — the BT-2986 session that
  first wrote this paragraph generated one locally but it was silently
  caught by the root `.gitignore`'s blanket `Cargo.lock` rule and never
  made it into git; see that file's `desktop/src-tauri/Cargo.lock`
  exception), so the dependency graph is genuinely pinned now, not just
  described as such.
- **Since BT-5006**: the crate compiles and bundles on real Linux, macOS
  (arm64 + x86_64) and Windows CI runners (`desktop-release.yml`); the
  paragraph below describes the earlier sandboxed state.
- **Not verified in any sandboxed session**: this crate's own Rust source
  (`main.rs`, `commands.rs`, `state.rs`, `launcher.rs`, `dto.rs`) was never
  type-checked by `rustc` in this repo's development sandboxes — none of them
  had a display server or the Tauri toolchain. The Tauri API usage (window
  building, event emission, the single-instance plugin's callback signature,
  command registration) was written from documented Tauri v2 APIs and
  cross-checked against `beamtalk-desktop-broker`'s actual public signatures
  (read directly from its source, not guessed).
- **Now verified on macOS, via a real hands-on `cargo tauri dev` run outside
  any sandbox**: the crate compiles; the picker lists workspaces; attach/
  detach opens and closes windows correctly; each workspace window shows the
  right title (`WebviewWindow::set_title` works); `Cmd-W` interception
  behaves as `menu.rs` intends; and WKWebView rendering under real LiveView
  traffic looks right — reported working well. Criterion (e)
  (keybinding/rendering parity) is confirmed **on macOS**.
- **Still not verified**: the same exercise on Linux (WebKitGTK stability,
  IPC payload shapes, single-instance focus behavior) or Windows (WebView2);
  see "Windows-specific gaps" below, which remain fully open.
- **On Linux (WebKitGTK 2.52, Ubuntu 24.04, a virtual display with openbox) since
  BT-7338**: list, attach, `/next` and the old screens, Ctrl+K, copy and
  paste, back and forward, a link to the outside, and size and place after closing
  a window and after quitting the app.
- **Specific risk flagged by adversarial review, worth checking first**:
  `commands.rs`'s post-attach monitor (`spawn_monitor`) is a raw
  `std::thread::spawn` loop that calls `WebviewWindow::set_title` (via
  `reflect_connection_state`) and `Child::try_wait` (via `reap_if_exited`)
  from that background thread, not Tauri's own command-dispatch thread pool.
  Tauri's window handles are documented as safe to call from any thread
  (internally proxied to the main event loop), so this is expected to be
  fine — and the macOS hands-on run above did not report title updates
  failing to apply or a hang/panic originating from `spawn_monitor`, so
  treat this as resolved on macOS. If Linux/Windows testing turns up title
  updates not applying, or a panic/hang originating from `spawn_monitor`,
  route the window-mutating calls through `AppHandle::run_on_main_thread`
  instead.
- **Fully verified**: the shell-agnostic decision logic
  (`beamtalk-desktop-shell`'s `attach` module) — that crate has
  no GUI dependency, is a normal workspace member, and its full test suite
  passes under `just test`.
- **A second adversarial review pass found, and this crate's source now
  fixes, several issues verified against the exact pinned Tauri source in
  `Cargo.lock`** (read directly from `~/.cargo/registry/src/`, not just
  documented API surface, since this environment still can't compile the
  crate to check any of it against `rustc`): every command is now
  `#[tauri::command(async)]` — a plain (non-`async`) command's body runs
  inline on the thread that delivered the IPC message, which desktop
  platforms bind to the webview's UI/main thread, so `attach`'s up-to-30s
  readiness wait would otherwise have frozen the whole app; `detach_internal`
  now uses `WebviewWindow::destroy()` instead of `.close()`, since `.close()`
  re-emits `CloseRequested` and this function is itself that event's handler
  (an unbounded reentrant loop on every workspace-window close); a claim a
  concurrent `quit` clears mid-attach can no longer produce a permanently
  stuck ghost `AttachManager` entry (`AttachManager::record_attached_if_claiming`);
  OS-level quit (`Cmd-Q`, `SIGTERM`, …) now runs the same detach-all cleanup
  as the menu's Quit via a `RunEvent::ExitRequested` handler in
  `main.rs`. None of
  this is a substitute for actually building and running the app — see
  "Before this ships" below — but it closes the gaps a real compiler and a
  real webview would otherwise have been the first to catch.
- **BT-3244 (the ⌘W/menu change) was written in a sandbox that, unlike every
  session above, *does* have a working `cargo`/`rustc` toolchain and Xcode
  Command Line Tools** — macOS needs no `pkg-config`/`glib-2.0` (that's a
  Linux/WebKitGTK-only build dependency), so `cargo check`, `cargo clippy
  --all-targets`, `cargo fmt --check`, and `cargo test` all ran for real
  against this crate (not just resolved dependencies) and passed, including
  `menu.rs` and its `main.rs` wiring. This also enabled real test coverage
  beyond what earlier sessions in this file could get: `menu.rs` builds a
  real `tauri::menu::Menu` against `tauri::test::mock_app`'s headless
  `MockRuntime` and asserts the custom "Close Window" item — not the native
  `PredefinedMenuItem` it replaces — is what actually ends up in the tree.
  That specific assertion needs a real OS main thread (`muda`, Tauri's menu
  backend, panics building native items off it, and the standard `#[test]`
  harness runs each test on its own worker thread) — see
  `tests/menu_main_thread.rs`'s own doc comment for how that's worked around
  (`harness = false`, `#[path]`-including `src/menu.rs` into a plain `fn
  main`) without turning this bin-only crate into a library. Still **not**
  verified: `cargo tauri dev` itself (no display server here either), so the
  menu's actual on-screen shape, and whether ⌘W really reaches the LiveView
  page once the native binding is gone, remain to be confirmed by hand on a
  real Mac — same as everything else under "Not verified at all" above. The
  `bundle.resources` path in `tauri.conf.json` also still needs a real
  `dist-liveview/` (from `just dist-liveview`) to build past the
  resource-copy step; there's none committed here, so a fresh `cargo tauri
  build`/`bundle` will fail on that alone until one is produced locally.
- **BT-3244's own first-pass implementation was adversarially reviewed
  (fresh Opus subagent) and two real issues it found were fixed before this
  landed, not just noted:** the menu handler originally used
  `Manager::get_focused_window`, gated behind Tauri's `unstable` cargo
  feature — enabling that feature turned out to silently change how *every*
  webview in the app gets created (`WebviewKind::WindowChild` instead of
  `WindowContent`, plus manual bounds tracking) and enabled the
  `create_webview` IPC command app-wide, far beyond what the feature name
  suggested for this one call site; replaced with the stable
  `Manager::webview_windows` + `WebviewWindow::is_focused`, which is exactly
  what the unstable method does internally anyway. Separately, `.menu(...)`
  was originally called unconditionally — but Tauri only auto-installs a
  default menu on macOS in the first place, so that would have *added* a
  File/Edit/Window/Help menu bar to Windows/Linux windows that never had
  one; now gated to `#[cfg(target_os = "macos")]` in `main.rs`. A
  lower-severity finding (the desktop picker window has no `CloseRequested`
  handler, so closing it — now more directly reachable via the global ⇧⌘W
  binding — can leave the app running with no visible window) was
  pre-existing, not introduced by this change; filed as BT-3252 and fixed
  there.

**Before this ships**, someone with a real Linux/Windows desktop needs to
repeat what's now done on macOS: install the Tauri prerequisites
(`https://v2.tauri.app/start/prerequisites/`), run `cargo tauri dev` from
this directory, fix whatever `rustc` errors surface, and manually exercise
the picker end-to-end against a real `beamtalk workspace create --background
--persistent` workspace. macOS is confirmed working (see "Shell decision
status" above); Linux and Windows are the remaining gap.

## Local development (once you have the Tauri toolchain)

```bash
# Point the broker at a from-source dist-liveview build instead of the
# resource-bundled one CI packages (BT-2987) — simplest for local iteration,
# since it skips a full `cargo tauri build`. Debug builds (`cargo tauri dev`)
# only: a release build ignores the override (BT-5194). Without it the app finds
# the build itself if your `beamtalk` comes from the same source tree:
just dist-liveview   # from editors/liveview/, produces bin/server
export BEAMTALK_ATTACH_LAUNCHER=/path/to/dist-liveview/bin/server

cd desktop
cargo tauri dev
```

On Windows (BT-2988), the equivalent points at `bin\bt_attach.bat` instead —
there is no `bin/server` there for the broker to shell out to, so it resolves
`BT_WORKSPACE_NODE`/`BT_WORKSPACE_COOKIE_FILE`/`SECRET_KEY_BASE` itself (see the
"Windows-specific gaps" section above):

```powershell
just dist-liveview   # from editors/liveview/, produces bin\bt_attach.bat
$env:BEAMTALK_ATTACH_LAUNCHER = "C:\path\to\dist-liveview\bin\bt_attach.bat"

cd desktop
cargo tauri dev
```

## Asked to open a project

`beamtalk-desktop --workspace <id>` opens that workspace, as a click in the list
does; `beamtalk ide --app` starts the app so (BT-7348). If the app runs, the
single-instance plugin hands the arguments over to it. The id is only noted
(`projects::Wanted`): the list picks it up with its next `list_workspaces`, once.
Without the argument, what is noted is the project that was opened last. If the
person stopped that by hand (`Projects::is_stopped_by_hand`), the list only offers it,
as its first row.

## Security note on capabilities

Workspace windows (label `ws-<id>`) load the attached front's own
`http://localhost:<port>/` LiveView page, which shows workspace- and
user-authored content. That content must not reach this app's Tauri commands
(`attach`, `stop`, `new_project`, `open_in_browser`, …), and
three things make sure of it (BT-5194):

- **An app manifest.** `build.rs` declares every command
  (`src/app_commands.rs`) in an `AppManifest`. Without one, Tauri 2 checks
  app commands against the capabilities only for remote origins: any window
  showing a local page (`tauri://localhost`) could call them, whatever the
  capability's `windows` list said.
- **Per-command grants to the picker only.** `capabilities/default.json`
  grants `allow-<command>` to the `picker` window and nothing to any other
  window, webview or remote URL.
- **No global API.** `withGlobalTauri` is off (it is app-wide, so it put
  `window.__TAURI__` in workspace windows too); the picker calls `invoke` and
  `listen` through `ui/tauri-bridge.js`. Tauri still injects
  `window.__TAURI_INTERNALS__` into every webview, so the ACL above, not the
  missing global, is the boundary.

`src/app_commands.rs`'s tests pin all three against Tauri's real ACL (a mock
app built from this crate's own `tauri.conf.json` and capabilities): the
picker may invoke every command; a workspace window may not, from its own page
or from a local one; the picker may not from a remote page. Detach/quit/
window-title updates for workspace windows are all driven from the Rust side,
never from JS running inside them.

## The list's window, and what ends the app (BT-7349)

`list_window.rs`; the reasons are in ADR 0097's amendment of 2026-12-29. There is
one window for the list, `picker`, and it is never closed, only hidden:

- **Alone**, a window like others. The app starts with it: it tells what is being
  opened, that it failed and why, or that there is no project.
- **Over** a project's window, without a frame, below the project's name. It goes
  when that window gets the focus.

The page in a project's window asks for it with the link `beamtalk-app:projects`
(`links::is_to_the_list`). It is compared as a whole, carries nothing and answers
nothing, and counts only from the window that has the focus. `workspace_window.js`
marks each page with `data-app` on its root, so that the IDE can show the link only
in the app.

After a window was closed or something was done with a project,
`list_window::settle` sees to it that the app doesn't run without a window that a
person can get at: on macOS it stays in the Dock, elsewhere it ends, or the list
comes back. It ends through `commands::quit_app`, as with the menu's Quit: no
`bt_attach` process stays, and no workspace is stopped.

## Back and forward (BT-7479)

The arrows are in the IDE's page (`steps.js` in `editors/liveview`), which shows them only
in the app. On macOS *View* has *Back* and *Forward* with ⌘[ and ⌘]: the menu sends the page
the event `beamtalk:go`, and the script leaves these keys alone, so that one press is one
step. When an editor has the focus, the key goes to the editor; a click on the item goes
back all the same. `menu.rs` tells the two apart by whether ⌘ is held.

**Not proven: what a Mac does.** The tests cover the script and that the menu builds. On a
Mac, in a project with a few classes:

1. Open three classes one after the other. ⌘[ goes back one, not two; ⌘] forward one.
2. *View*, *Back* does the same, also while the cursor is in the Workspace's box.
3. Edit a method and press ⌘[ in it: the line moves to the left, and the page stays.
4. Swipe to the right with two fingers: the page before comes, scrolled to where it was.
   Over code that is wider than its box, the swipe scrolls the code first.

## The sign while an agent waits (BT-7346)

`waits.rs`; the reasons are in ADR 0097's second amendment of 2026-12-29. The page in a
project's window begins its title with `● Waiting for you · ` while it is in the background
and its agent waits for an answer. The app reads that and shows a sign, as the page may not
ask it for anything.

What the tests cover is the title and the count of windows. **Not proven: what the systems
show.** On a Mac, with an agent switched on in a project:

1. Open two projects. In one, ask the agent for a change, and go to another app before it asks.
2. The Dock's icon of Beamtalk gets a red *1*. There is no sound, and macOS asks for no
   permission.
3. Do the same in the other project: *2*.
4. Click into one of the windows: *1*, although the question is still open. Go away again: *2*.
5. Answer both: the number is gone. Close or reload a window that waits: it doesn't count any more.

On Windows and Linux the window's button on the taskbar flashes or changes its colour in
place of the number, until the window gets the focus.
