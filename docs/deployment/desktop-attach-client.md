# The Beamtalk desktop app (attach client)

A native app that opens your Beamtalk projects, each in a window of its own: it
starts with the one you opened last, and a list leads to the others. It shows the same LiveView IDE that
`editors/liveview` serves, without a `localhost:4000` URL to remember or a
terminal to keep open. Design: [ADR
0097](../ADR/0097-desktop-attach-client-node-per-workspace.md). Source:
[`desktop/`](../../desktop/README.md). For the IDE in your browser instead, run
[`beamtalk ide`](../beamtalk-tooling.md#liveview-ide) in the project's folder.

> **Local only.** This app attaches to workspaces on the **same machine** it
> runs on — see [Security posture](#security-posture-local-only) below. For
> attaching to a *remote*, OIDC-authenticated LiveView IDE deployment, see
> [Deploying the LiveView IDE for non-localhost
> access](remote-liveview-ide.md) instead; that is a different topology this
> app does not implement (ADR 0097's "Scope boundary" section).

## Installing the app

**Current status:** the CI release lane
(`.github/workflows/desktop-release.yml`) builds Linux/macOS/Windows
installers, and `release.yml`'s `desktop-app` job attaches them, with `.sha256`
files, to each GitHub (pre-)release. Every leg has been run end to end via
`workflow_dispatch`. Still unverified (see
[`desktop/README.md`](../../desktop/README.md)'s "What was and wasn't
verified"): macOS signing and notarization with real Apple secrets, and the
installed app on Linux and Windows; Windows installers are never code-signed.
There are four ways to get the app:

1. **On macOS, `beamtalk ide --app`** in a project's folder: it installs the app
   and opens the project in it. See [below](#on-macos-from-the-terminal).
2. **Download the installer** from the GitHub release page. On macOS see [the
   question it asks](#what-macos-asks) first.
3. **Trigger the release workflow manually** (`gh workflow run
   "Desktop App Release"` or the Actions tab) and download the resulting
   `beamtalk-desktop-<version>-<platform>` artifact — a 7-day-retention CI
   artifact.
4. **Build it yourself**, on a machine with the [Tauri
   prerequisites](https://v2.tauri.app/start/prerequisites/) installed:

   ```bash
   # from the repo root
   cargo install tauri-cli --version "=2.11.5" --locked
   just dist-liveview                # builds editors/liveview into dist-liveview/ at the repo root
   just dist-desktop-platform appimage,deb   # Linux — see Justfile for the macOS/Windows bundle-target names
   ```

   The bundle lands in `desktop/src-tauri/target/release/bundle/`.

However you get it, the app bundles its own `bt_attach` ERTS release (Elixir/OTP
included) — it needs **no** Elixir/Mix installed to run. It does **not**
bundle the `beamtalk` compiler/CLI toolchain; that stays a separate install
(see the main [README](../../README.md)) because the desktop app *attaches*
to workspaces. When it starts or stops one, your installed `beamtalk` does it,
and the workspace keeps running when you quit the app (ADR 0097 "What this is
NOT").

### On macOS, from the terminal

`beamtalk ide --app` fetches the app that was published for the version of your
`beamtalk`, asks first (`--download` doesn't), checks it against its published
checksum and puts it into `~/Applications`. After you updated Beamtalk, the same
command updates the app: the new one takes the old one's place in one step, so
that a download that fails leaves the old one as it was. It then opens the
project in the app.

It replaces nothing else and never while it could hurt:

- An app that **runs** is not updated. The command says so, and opens the project
  in it; quit the app and run the command again for the update. An app older than
  0.12.0 can't be told which project to open: it shows its list, and the command
  says to pick the project there.
- Something in `~/Applications/Beamtalk.app` that is not the Beamtalk app, or a
  link, stays, and the command says so. So does a newer app.
- A copy in **`/Applications`** is not touched. If it is your `beamtalk`'s version
  or a newer one, and there is none in `~/Applications`, the command opens it and
  downloads nothing; else it says that the copy is there when it installs. If one
  of the two runs already, that one opens the project.

Only releases have a published app. With a nightly or a build from source, the
command opens the app that is installed, else it says how to get one. On Linux
and Windows it installs nothing: it opens a `beamtalk-desktop` on your `PATH`, on
Windows also the one that the installer put in its usual place, or says where the
installer is.

### What macOS asks

The app is not signed with an Apple developer certificate, only with an ad-hoc
signature, which names nobody. What macOS makes of that depends on how the app
got onto your Mac:

- **With `beamtalk ide --app`**, or built on your Mac, it opens without a
  question (tried with 0.11.0 on Apple silicon, fetched with `curl` as the command
  does).
- **With a browser**, the download is marked as *quarantined*, and macOS refuses
  to open it at first. If you trust it, allow it under *System Settings → Privacy
  & Security → Open Anyway*. Beamtalk never removes that mark, nor turns off a
  check of macOS.

## The list of projects

The app opens the project that you opened last in it, and starts that if it is
stopped. Until its window is there, a small one says *Opening …*; you can open the
list there and pick another project. `beamtalk ide --app` opens the project of its
folder instead. A project that you stopped in the list isn't started again: the app
shows the list, with that project first, and Enter opens it.

Over an open project you get the list with a click on the project's name at the top
left, or with **⌘P** or *File → Projects…*; elsewhere **Ctrl+P**. In a project of 0.11,
whose IDE prints a value with that key, it is ⇧⌘P or
Ctrl+Shift+P. The same key, Escape or a click into the project puts it away. Over a
project that fills the whole screen on macOS, the list opens as a window of its own.

It lists the projects of `~/.beamtalk/workspaces/`, also
those that you started in a terminal (`beamtalk run .`, `beamtalk repl`,
`beamtalk workspace start`):

- *Running* first, each with its version of Beamtalk; it is marked if [no IDE that
  fits it](#which-ide-it-opens) is to be had. One that has been running for an hour
  or more also says for how long.
- *Recent* below: the three that you opened last, with the day, and the others
  under *N more*.

Type to search names and folders. The arrow keys pick a project, and Enter or a
click opens it; a stopped one is started first. **→**, or a right click, shows
what else you can do with the picked one, and **←** hides it:

- **Stop**. If there are edits that are not in your files yet, or the [coding
  agent](../beamtalk-ide-agent.md) is at work, the app says so and asks first.
  *Cancel* has the focus, so Enter and Escape leave the project running.
- **Start without opening**.
- **Show the folder**.
- **Remove from the list**. This only hides it: the project, its edits and its
  drafts stay. It is back when you open its folder or when it runs.

**Open a folder…** (⌘O, elsewhere Ctrl+O) opens a project that is not in the
list. A folder without a `beamtalk.toml` is no project, and the app says so.

With no project at all, the app's window offers that and **New project…**, which makes
one like `beamtalk new --app` and opens it.

If a project does not open, the app says why and offers what may help. It doesn't
try again by itself. If that is the project it started with, the reason stands in the
app's window, where the list with the others is too. If the IDE failed, *Try again*
starts only that; *Stop and start again* also stops the project. If the versions
don't fit, *Open in the browser* takes the IDE of your installed Beamtalk, as
`beamtalk ide` does. Exit codes and the like are in the log (*Show the log*).

### A project whose application doesn't start

The project opens anyway. The list says *without its application*, and a line at the
top of its window says why, with *Try again* and the whole report. Code, tests, changes
and the Workspace work as usual, so you can fix the cause and start the application
from there. The line goes once it runs.

A project that you start in the app gets your `PATH`, but no other setting of your
shell (see below). If its application needs one, such as `SHOP_DB`, run this in the
project's folder, while the project is open or before:

```bash
beamtalk workspace start --env SHOP_DB
```

It passes on the variables that you name, and starts the application.

### How long a project runs

A project that you start in the app runs until you stop it, also after you close
its window or the app: it may have work to do while nobody looks. It uses memory
all that time, so stop the ones you no longer need. It ends with your computer's
shutdown too.

A project that you start in a terminal with `beamtalk repl`, `beamtalk ide` (also
with `--app`) or `beamtalk workspace start` stops by itself when nobody has used it
for four hours, unless you gave it another `--idle-timeout`. The list then says
*stopped when idle* (from Beamtalk 0.12 on). A service that you start with
`beamtalk run .` runs until you stop it. Opening such a project in the app while it runs changes nothing about
that; while its window is open, it doesn't stop.

## How the app finds your programs

An app started from the Dock, the Finder or a menu gets the system's short
`PATH`, not the one your shell sets up. If `beamtalk`, `erl` or `claude` is not
on it, the app asks your login shell once, when it starts, for its `PATH`
(`$SHELL -ilc`, at most five seconds), so that programs from
[mise](https://mise.jdx.dev), Homebrew or your own folders are found. It takes
nothing but `PATH` from the shell: keys and tokens that your profile sets don't
reach the app or the IDE. After the shell's folders it looks in
`~/.beamtalk/bin`, `~/.cargo/bin`, `~/.local/bin`, `~/.local/share/mise/shims`,
`/usr/local/bin` and `/opt/homebrew/bin`. `BEAMTALK_CLI_PATH` can name the
`beamtalk` to use.

If `beamtalk` or `erl` is missing, a line above the list says so. The agent's
panel in the IDE says so if Claude Code is missing.

## Open and close

A workspace is in the list by the name of its project's package, as in the
project's window, also one that `beamtalk run .` started. The folder stands beside
it, and gives the name where there is no `beamtalk.toml`. The id follows where it
tells more: when you chose it yourself, or when two folders have the same name.

When you open a project, the app spawns a dedicated `bt_attach` process for
**that one workspace**, waits for it to confirm it
can actually reach the workspace (not just that its own web server started —
see [Security posture](#security-posture-local-only) for why that distinction
matters), and opens a window once it's ready. **Window-per-workspace**: each
attached workspace gets its own OS window, so if one workspace crashes or is
stopped, only its window goes dark — the others are unaffected (ADR 0097's
crash-isolation property).

The window opens at `/next`, the page `beamtalk ide` opens in a browser. Its title is the
project's name; if another project has the same one, the folder stands behind it. In the window:

- **Back and forward**: the arrows at the left end of the bar, or ⌘[ and ⌘] on macOS,
  where *View* has both too, and Alt+← and Alt+→ elsewhere. In an editor these keys do
  what they do there. On a Mac, a swipe with two fingers does the same.
- **⌘W closes the window** on macOS, also that of the list. In a project of
  0.11 it closes the tab, and ⇧⌘W the window.
- **Links that lead out of the IDE** open in your browser.
- **Size and place** of each window are kept for the next time, unless the app is
  killed.

### Which IDE it opens

Projects may run different versions of Beamtalk, and the IDE has to fit. For the
version that the project's workspace runs, the app takes the first of these that
fits:

1. `dist-liveview` in Beamtalk's source tree, if your `beamtalk` comes from
   there (`just dist-liveview` builds it);
2. the download in `~/.beamtalk/ide/<version>`, which [`beamtalk
   ide`](../beamtalk-tooling.md#liveview-ide) uses too;
3. the one that the app brings with it;
4. the one published for that version. The app asks before it downloads it, and
   unpacks it only if it matches its published checksum.

A workspace of a version that doesn't say which it is gets the IDE of your
installed Beamtalk. The project opens with the IDE that the app brings with it if
you don't want the download, if none is published for that version (a build from
source, a nightly other than the one you have installed, Windows), or if the version is older than 0.11.0. The list marks such a
project. If the two can't work together, the app refuses and the app says why.
*Stop and start again* helps if you updated Beamtalk since the project started,
else *Open in the browser*. The app itself also speaks one version of the
protocol: a project with another one needs another version of the app, which on
macOS [`beamtalk ide --app`](#on-macos-from-the-terminal) installs.

Opening a project that is open already focuses its existing window rather
than opening a second one; attaching is otherwise idempotent per workspace.

**Closing its window** ends that workspace's `bt_attach` process; the workspace
goes on running. Closing the list only puts it away.

**Quitting** ends these processes for all open projects. On macOS, ⌘Q quits the app;
without a window it stays in the Dock, and a click there opens the last project
again. On Linux and Windows the app ends with its last window. Quitting also ends the
IDEs that *Open in the browser*
started, also what is only just starting. If the [coding agent](../beamtalk-ide-agent.md) is in the
middle of a turn, the app asks first, because closing stops it. It doesn't ask
when the system ends the app (logging out, *Quit* in the Dock's menu). If the
app itself is ever killed uncleanly (a crash, `SIGTERM`, `kill -9`),
its **next** launch sweeps and reaps any `bt_attach` process left over from
the previous run — see `desktop/README.md` and
`crates/beamtalk-desktop-broker/src/reap.rs` for the mechanism.

**Methods you typed and did not accept** are not lost with the window: they are there
again when you attach the next time, under *Changes*. This holds since 0.12, not for
a project of 0.11.

A workspace that goes away while attached (stopped from the CLI, or the BEAM
node crashes) shows as visibly disconnected — a marked window, and "connection
lost" in its row — rather than a wall of connection-error noise or
a silently-hung UI. If the workspace comes back (or the machine wakes from
sleep, which drops the connection), the window reconnects by itself: it tries after
two seconds, then less and less often, down to twice a minute.
A workspace that stopped while its window was open starts again when you pick it in the
list, and the window goes on with it.

**The attach front is a hidden Erlang node.** Each `bt_attach` process turns
distribution on lazily when it first connects, and it starts as a **hidden**
node (`:net_kernel.start/2` with `hidden: true`, the programmatic form of
`erl -hidden`; see `BtAttach.Workspace.dist_start_options/0`). On the
workspace node that means an attached window never shows up in `Node
connected` / `erlang:nodes()` (it's only in `erlang:nodes(hidden)`), attaching
and detaching never fire `NodeUp`/`NodeDown`, the front is excluded from
cluster shape-skew checks, and it never joins the workspace's `global` mesh
(ADR 0126 §9 item 5, BT-3616). Attach itself is unaffected: every IDE
operation is an explicit RPC to the named workspace node, which a hidden
connection supports exactly as a visible one does.

## Security posture (local only)

**What the app runs from your home folder.** It runs the installed `beamtalk`,
and the IDE from `~/.beamtalk/ide` or, if your `beamtalk` was built from source,
from its source tree. These files are yours, not part of the app: who can change
them can change what the app runs, as with `beamtalk` itself. A download is
fetched over HTTPS only, and unpacked only if its checksum and its version are
right. In a released app no environment variable names another IDE.

The desktop app is a **single-user, on-this-machine** tool, not a network
service — three things it pins itself, none of which the underlying
`bt_attach` release does on its own by default (its production defaults are
shaped for the *remote*, OIDC-authenticated topology in [the remote deployment
guide](remote-liveview-ide.md#the-shape)):

- **Loopback bind.** Every workspace window's web server binds `127.0.0.1`
  only — never `0.0.0.0` — so nothing on your LAN can reach it. This is
  enforced by the app itself (`BT_ATTACH_BIND_IP`), not left to the release's
  own default.
- **No OIDC / no login.** The app refuses to spawn a front at all if it finds
  OIDC configuration (`~/.beamtalk/ide.toml` or `BT_OIDC_*` env) — that
  configuration means *someone* intends the remote, authenticated topology,
  and silently half-enforcing it locally would be worse than refusing
  outright. Locally-attached windows have no login step: reaching the port at
  all is the only "authentication," which is why loopback-only matters.
- **A workspace's cookie is full eval/RCE access to it, same as running the
  CLI locally.** The desktop app does not change that threat model — it's
  the same trust boundary `beamtalk repl`/`just web` already have on your
  machine (ADR 0058, ADR 0091). What the app adds is *process isolation*:
  each attached workspace's `bt_attach` process holds only that one
  workspace's cookie, so a crash or compromise of one attached window's
  process can't reach a *different* attached workspace's cookie (ADR 0097
  Decision).

**On a shared host, loopback is not the same as single-user.** Any other
local account or process on the same machine can reach `http://127.0.0.1:<port>`
while a workspace window is open and eval as that workspace's owner — the
same as any other loopback-bound dev tool. This is the accepted trusted-
developer-tool stance (ADR 0058), not a gap specific to the desktop app; do
not run it, or any Beamtalk workspace, as a genuinely multi-user service.

## Troubleshooting

- **Logs** — the picker's own attach/spawn/readiness stages are logged to
  `~/.beamtalk/launcher.log.<date>`. A spawned
  front's own output (Elixir `Logger`/Phoenix, including exceptions and
  endpoint errors) goes to `~/.beamtalk/workspaces/<id>/attach.log` — check
  this first if a workspace window opens but never finishes connecting
  (stuck on "Connecting to workspace…"), since that means the front itself
  is up but something inside it is failing; *Show the log* in the row opens it. `launcher.log` is rotated
  automatically to prevent unbounded growth; `attach.log` accumulates
  across restarts.
- **"Did not open: …"** — the row says why in plain words. If the IDE
  started but did not reach the project, the technical reason is in
  `~/.beamtalk/launcher.log.<date>`, in the line "readiness failed":
  `EpmdAbsent` (no local epmd — the workspace's own boot should have started
  one; check `epmd -names`), `BadCookie` (the on-disk cookie file no longer
  matches what the workspace node is running with), or `DeadWorkspace` (the
  workspace process isn't there any more — `beamtalk workspace status
  <name>` will confirm). None of these should hang the list; if opening
  seems stuck past ~30s, that itself is worth filing as a bug.
- **A program is not found** although your terminal finds it: see [How the app
  finds your programs](#how-the-app-finds-your-programs). `~/.beamtalk/launcher.log.<date>`
  says if your login shell did not answer in time. The app asks once, so start
  it again after you installed something.

## See also

- [ADR 0097](../ADR/0097-desktop-attach-client-node-per-workspace.md) — full
  design and rationale.
- [`desktop/README.md`](../../desktop/README.md) — source layout, packaging
  internals, and current verification status.
- [`desktop/e2e/README.md`](../../desktop/e2e/README.md) — the BT-2989 E2E
  validation this doc's Attach/detach and Security sections were checked
  against.
- [Deploying the LiveView IDE for non-localhost access](remote-liveview-ide.md)
  — the separate, OIDC-authenticated remote topology.
