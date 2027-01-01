# Deploying the LiveView IDE for non-localhost (remote) access

This guide covers running the Beamtalk LiveView IDE **past localhost** — the
production auth/authz topology decided in
[ADR 0091](../ADR/0091-remote-workspace-access-phoenix-authenticated-front.md).
For the security model and trust path, see
[`docs/security/threat-model.md`](../security/threat-model.md).

> **Secure by default (BT-5065).** The front listens on **loopback only**
> (`127.0.0.1`) unless `BT_ATTACH_BIND_IP` is set. To serve other machines you
> must set `BT_ATTACH_BIND_IP` (e.g. `::` or `0.0.0.0`) **and configure OIDC**
> (below): a non-loopback bind with no OIDC (and no `BT_IDE_DEV_AUTH`) refuses
> to boot, because the front exposes eval and trusts every request as Owner when
> no auth gate is active. `BT_IDE_ALLOW_UNAUTHENTICATED=1` overrides the refusal
> on a network you fully trust; it logs a warning at every boot.

> **Local development is unchanged.** `just web <ws>`
> on localhost stays zero-config (cookie handshake, no OIDC). Everything here is
> opt-in and applies only when you expose the IDE beyond the local machine.

## Installing the IDE

**On your own machine** you need none of this guide: `beamtalk ide` in your project's
folder gets the IDE, starts it for the project's workspace on this machine only, and opens
the browser. See [LiveView IDE](../beamtalk-tooling.md#liveview-ide). The rest of this
guide is for an IDE that others reach over a network; `beamtalk ide` refuses to start one
that is set up for sign-in.

The IDE ships on its **own release lane** (separate from the `beamtalk-<version>`
toolchain bundle — it runs as its own BEAM node and attaches over distribution).
Three ways to get it, from most turnkey to most hands-on:

1. **Docker image** (recommended for remote/operator deployments) —
   `ghcr.io/jamesc/beamtalk-ide:<version>` bundles Elixir + OTP + the built
   assets; the host needs only Docker. See [Run with Docker](#run-with-docker).
2. **Release archive** — `beamtalk-ide-<version>-<platform>.tar.gz` from the
   [GitHub Release](https://github.com/jamesc/beamtalk/releases) is a
   self-contained, ERTS-embedded build that runs with no Elixir/Mix on the host:

   ```sh
   tar -xzf beamtalk-ide-<version>-<platform>.tar.gz
   cd beamtalk-ide-<version>

   # Workspace on this host: resolve its node + cookie by id, like `just web`
   # (generates an ephemeral SECRET_KEY_BASE if unset — fine for a local trial)
   bin/server <workspace-id>

   # Remote workspace / explicit config: provision everything via env
   PHX_SERVER=true SECRET_KEY_BASE="$(openssl rand -base64 48)" \
   PHX_HOST=ide.example.com \
   BT_WORKSPACE_NODE=... BT_WORKSPACE_COOKIE_FILE=/run/secrets/bt_cookie \
     bin/bt_attach start          # OIDC env per step 1 below
   ```

   Available for `linux-x86_64`, `linux-arm64`, `macos-arm64`, `macos-x86_64`. (Windows is a
   browser-only client — there is no IDE-host build for it.)
3. **From source** (contributors) — `just web <ws>` / `just web-remote <ws>`
   from a checkout; see [editors/liveview/README.md](../../editors/liveview/README.md).

All three run the same release and read the same configuration (below). The rest
of this guide configures the IDE for **non-localhost** access; it applies
identically however you installed it.

<a id="the-new-screen-at-next-preview"></a>

## The screens

The IDE opens at `/next`: the start page, for example `http://localhost:4000`, leads
there, as `beamtalk ide` does. The screens of 0.11 are gone. `/classic`, where they were
while 0.12 was made, leads to `/next` too.

It opens on the page of the project: where you were last (*Go on with*), that its
application runs, how many tests there are and how the last run ended, its README, main class and `AGENTS.md` (*Begin reading*), how much is not
saved or committed, and in a new project what to do first. If the application doesn't run, a
line above every page says so, in a narrow window only above this one. Without a project it opens on the first class.

**What you can do at `/next`:**

- **Code:** browse classes and methods, with links on class names and sent messages;
  see who has and who sends a message; edit methods; create, rename and remove
  classes and methods; change a file of the project that isn't code with *Open a file*, see
  [Files and comments](../beamtalk-ide-agent.md#files-and-comments); see which classes conform to a protocol, and which protocols a class
  conforms to. "declared" stands behind a protocol that the class names after `uses:`, which
  gives it the protocol's methods. The class list and *Go to anything* say "Protocol" beside
  each protocol. The list has the project
  on top, then the packages it asks for, those they need, and the standard library. In each
  are its classes, by the folders of their files if the project has folders, or else as a
  tree by superclass or from A to Z; then, folded, its type aliases, Erlang modules and
  tests. A click on a package's name opens a page about it: its version, description and
  licenses, links to its source and documentation, what it needs, what needs it, and how
  many classes it has. The arrow beside the name folds it. An Erlang module shows its source and the methods that call it, and a type alias
  the class whose file declares it and the methods, fields and aliases that use it. *Go to
  anything* (Ctrl-K or ⌘K) finds a class, a method, a type alias or an Erlang module, also by the beginnings
  of the words in its name: "fact store" finds `FactoryStore`.
- **Inspector:** the list shows what runs as a tree of supervisors and actors, with those that
  no supervisor started in a group below, and your named values. Search it by class, name or
  pid. It opens with an overview: how many actors there are and how much memory is in use, what
  needs a look (actors that crashed, and those with messages waiting, with the method they are
  in), and the five that use the most memory. Look inside actors and values, see which messages
  they understand, and stop an actor. *Send it a message* works for each at once; *Use it in the
  Workspace as* gives it a name there, if you want one. The transcript is here too. *Ended with
  an error* has the last 20 actors that crashed, as long as the project runs: open one for the
  reason, the method and line, and what it held. A red dot at Inspector says that there is a new one, and
  a line below a result that an actor crashed while the code ran or just after. If something
  in the project is declared secret, the text of the error is hidden.
- **Changes:** see what runs but is not on disk yet, save or undo it, see what changed
  in each file and commit it. The changes are sorted for reading: class by class, with
  what was removed or renamed first; then an edit that several methods have in common,
  shown once with a link to each and an undo for each; then the tests. An edit counts as
  the same only when the same lines changed and nothing else in any of the methods did.
  When a rename that waits writes to one of their files, that is said instead, because
  the rename can have changed the methods too.
  A file that you save there is ticked for the next commit, unless it already had changes
  that were not ticked. If that is so for the old file of a renamed class, neither its old
  nor its new file is ticked. A file that is alone needs no tick.
  *New branch…* beside the name of the branch makes a Git branch and goes to it; what is
  not committed comes along. When you commit to the main branch of the remote, a line above
  the commit says so. A branch that you check out in a terminal shows on the page too, and
  nothing is committed to a branch that the page didn't show yet. The page doesn't go to
  another branch that exists already, because that changes files under the running program:
  stop the project, switch in the terminal and start it again.
  *Push* sends the branch to the one of the same name on its remote, and *Open pull request*
  then opens the page for one, or the one that is open, in your browser (GitHub and GitLab,
  and other servers that print a link). See [Pushing from the IDE](#pushing-from-the-ide).
  *Fold all* leaves a line for each class and each such edit.
  *Callers to check* lists the methods that no longer fit what they call, because that
  changed since; the method itself says so too. The page also says when an accepted edit goes to its
  file: at once if autoflush is on, or else when you save it.
- **Tests:** ▶ beside the name of a test class runs it, and its result is shown there, with
  a link to each test that failed. The tab *Tests* has the number of failed tests and lists
  the test classes by folder, the failed ones first. Run all of them, one class, or only the
  classes with failed tests, or load them from disk. After an edit, earlier results are
  marked as old. The tab shows what you ran on this page, not the runs of the agent or of a
  terminal.
  The project opens without loading them, but the list, *Go to anything* and the senders of
  a message have them from the start, and running one loads it first. The page of a class
  lists the tests that name it, to be run from there. Loading says how far it is, goes on
  when you close the page, and can be stopped.
  The tests run in the system you are attached to, not in one of their own. When a
  supervisor of the project is running there, you are asked first, because a test can stop
  or replace what the application started; `beamtalk test` in a terminal runs them apart.
- **The Workspace panel** beside every page runs code the way a chat does. Enter runs
  what is finished and makes a new line where it is not, as in the terminal. Shift-Enter
  always makes a new line, and Ctrl-Enter always runs. Each statement shows its own result.
  Code that runs longer than 30 seconds is stopped. ↑ and ↓ bring
  back what you ran. On a touch keyboard Enter makes a new line; use the Run button.
  `:help Counter` shows the documentation of a class, `:help Counter increment` that of
  one method, and `:help Erlang lists` that of an Erlang module.
  `:test` loads the project's tests and runs them, or those of one class with
  `:test CounterTest`, and links to each that failed. `:sync` loads what changed on disk,
  `:bindings` lists the names you gave with their values, and `:clear` forgets
  them. Type `:` to see them all. The other commands of the
  terminal are not here; the panel names the page that does the same. A String with several lines is shown with its line breaks, and an answer of more
  than 15 lines is folded.
  What you ran, with its results as text, is listed again when you come back, as long as the
  project runs: the last 200. Nothing runs again. The names
  you gave are forgotten, and the line says so. An actor that still runs is a link, with
  which you get back to it, and any other object is gone. A second window begins with the same list and
  then has its own; *Clear the list* forgets what was kept for all of them. With sign-in, or
  for a project on another machine, nothing is kept and the list ends with the window.
  The *Try it* button on a Beamtalk example in the documentation of a class or a method puts
  the example into the panel, ready to run. The panel stays folded or open after a reload and
  in a new tab.
- **The agent:** on your own machine, Claude Code can work beside the Workspace. It is off
  by default and not available with sign-in; see [The Agent in the IDE](../beamtalk-ide-agent.md).

Every page has its own address, so back, reload and a copied link work.

When the project stops answering, the page says so and tries again by itself: after two
seconds, then less and less often, down to twice a minute. An edit you have open stays.

When the page has no connection to the IDE itself, a line at the top says so. Nothing on the
page can be pressed then, but what you type is kept, and it goes on by itself when the IDE is back.

**What the screens of 0.11 had and these don't:**

- editing native Erlang source: `/next` shows it; change the file and enter `:sync`;
- editing a class's definition (its header and fields) in place: evaluate the changed one
  in the Workspace panel, or change the file;
- adding and renaming the sections of a class: change the file;
- tabs for several classes, running only a selection, floating inspector windows, and
  freezing a live value;
- the processes of connected nodes, and the choice of themes, fonts and density. Light or
  dark and the size of the text are in the [settings](../beamtalk-ide-agent.md#settings).

**Tell us what you think:** open an issue at
[github.com/jamesc/beamtalk/issues](https://github.com/jamesc/beamtalk/issues) and say
that it is about `/next`.

## Pushing from the IDE

*Push* in Changes runs your own `git push`, with your Git configuration and the sign-in that
Git has on this machine: a credential helper (as on macOS, or the one that
`gh auth login` sets up), a key without a passphrase, or an ssh agent. It runs the
repository's `pre-push` hook, for at most 15 minutes, and shows what a failed one printed.

- A push is never forced. If the branch on the remote has commits that you don't have,
  nothing is sent; get them in a terminal first.
- A push to the main branch of the remote asks once more. So does one to a remote that
  doesn't say which branch that is, as an empty one.
- In a clone of a single branch (`--single-branch` or `--depth`) *Push* stays on the page
  after a push of another branch, because Git keeps no note of that one there.
- A remote that is set up as a mirror, or that pushes to several addresses, is refused.
- Git can't ask you anything there. If it needs a password, a passphrase or a yes to an
  unknown host, the push fails and shows the command for a terminal. Run it there once.
- The IDE keeps no token and asks for none. The page for the pull request opens in your
  browser, with the sign-in you have there.

The IDE uses the ssh agent that it was started with (`SSH_AUTH_SOCK`). On macOS an app
started from the Dock has the one of the system. On Linux an app started from the desktop
has one only if the session sets it. A credential helper that needs the session's D-Bus, as
the one for the GNOME keyring does, isn't reached, because the project runs with a cleared
environment; use ssh or a terminal there. A hook finds only the programs
that are on the IDE's `PATH`, which is short in an app started from the Dock.

**An IDE that others can reach doesn't push.** With a sign-in (OIDC), or listening beyond
the machine (`BT_ATTACH_BIND_IP`), whoever is let in would push with the keys of the person
at the machine. The page shows the command for a terminal instead, and the server refuses
the push as well. New branches and commits work there as before. The agent has no tool for
branches, commits or pushes.

## The shape

```text
   UNTRUSTED NETWORK              TRUSTED HOST / PRIVATE NETWORK
┌─────────┐  HTTPS + OIDC    ┌──────────────┐  internal dist    ┌─────────────┐
│ Browser │ ───────────────▶ │   Phoenix    │ ────────────────▶ │  Workspace  │
│ (user)  │  session cookie  │  LiveView    │  (loopback /      │  BEAM node  │
└─────────┘  (HttpOnly,      │  front       │   private iface,  │  (eval, RCE)│
             Secure, Strict)  └──────────────┘   never public)   └─────────────┘
   The ONLY untrusted hop is browser → Phoenix.   Cookie is an infra secret;
   Phoenix is the only node on the dist mesh.     it never reaches a browser.
```

The browser's trust boundary terminates at Phoenix (HTTPS + OIDC). Phoenix — and
only Phoenix — speaks Erlang distribution to the workspace, over a link kept off
untrusted networks **by deployment** (no overlay or TLS-dist dependency is
imposed).

## 1. Authentication (OIDC)

Configure OIDC once at boot via `~/.beamtalk/ide.toml` (every key has a
`BT_OIDC_*` env override; the client secret comes from env or a `chmod 600`
file, never inline):

```toml
# ~/.beamtalk/ide.toml
[oidc]
issuer            = "https://idp.example.com"     # env: BT_OIDC_ISSUER
client_id         = "beamtalk-ide"                # env: BT_OIDC_CLIENT_ID
redirect_uri      = "https://ide.example.com/oidc/callback"
groups_claim      = "groups"
client_secret_env = "BT_OIDC_CLIENT_SECRET"       # or client_secret_file = "/run/secrets/oidc"

[oidc.roles]                                       # IdP group -> role (fail-closed)
owner    = ["beamtalk-owners", "platform-admins"]  # execute + read + admin
observer = ["beamtalk-observers"]                  # read-only, no eval
# unmatched group -> DENY
```

Of TOML the IDE reads comments, `[table]` names, and keys with a text in double quotes or a list of
such texts on one line. It doesn't start with a file that has anything else, such as `oidc.issuer = "..."`,
a key in quotes, or a key that is there twice, and names the line.

Boot fails closed if OIDC is requested but a required key — or the role map — is
missing (it will not start with broken auth). Roles may also be supplied by env
(`BT_OIDC_ROLES_OWNER`, `BT_OIDC_ROLES_OBSERVER`, space/comma-separated) for a
12-factor deployment with no file.

**Owner = full RCE** (equivalent to the ADR 0058 authenticated user). Only
Observer is non-executing. Hand out Observer freely; hand out Owner as you would
shell access.

## 2. Transport posture — keep distribution internal

### Co-located (default, recommended)

Run Phoenix and the workspace on the **same host**. Distribution stays on
loopback and never leaves the machine; the only network-facing service is
Phoenix's HTTPS port.

The workspace launcher, like every other `erl` the `beamtalk` CLI starts
(including `beamtalk run`'s workspace RPC client and `beamtalk repl --node`), pins
`ERL_EPMD_ADDRESS=127.0.0.1` for an epmd it starts unless you set it yourself,
and **warns** at launch if it detects a pre-existing epmd already bound to a
non-loopback interface (epmd is a shared per-user daemon — loopback is not
automatic). If you see that warning, stop the stray epmd (`epmd -kill` when no
other Erlang nodes need it) and restart the workspace.

Every node the tooling starts is also pinned to loopback for its distribution
listener (`-kernel inet_dist_use_interface '{127,0,0,1}'`): the `beamtalk`
CLI's client nodes, the release launcher's `stop`/`ping`/`rpc`/`remote_console`
nodes, and this LiveView front. The front's `mix release` boots with
`RELEASE_DISTRIBUTION=none` (`rel/env.sh.eex`, and the Docker image) and starts
distribution lazily, pinned. **Multi-node opt-out:** exporting a non-loopback
`ERL_EPMD_ADDRESS` (below) lifts the pin from the CLI and the LiveView front
alike; release nodes keep the `vm.args` loopback pin unless you override it in
your own `vm.args`.

### Same trusted private network / VPC

Bind distribution and epmd to the **private interface**, never `0.0.0.0`:

```sh
export ERL_EPMD_ADDRESS=10.0.0.5        # the private-interface address
beamtalk workspace create ws --background --persistent
```

This is a standard private-cluster posture — no overlay or TLS-dist required.

### Untrusted split (discouraged)

If you *must* run Phoenix and the workspace across an **untrusted** network, you
own securing that hop. In order of preference: **keep them co-located instead**;
an SSH tunnel; a network overlay (Tailscale/WireGuard); or TLS distribution,
which releases support (`RELEASE_DISTRIBUTION=tls`; see [Deploying § Clustering
across hosts](../development/deploying.md#clustering-across-hosts)) but the
LiveView front and development workspaces do not (see the next section). The
platform does not depend on any of these.

### TLS-distributed nodes are not supported (BT-5729)

The front starts its own distribution with **short names over plain TCP**. It
cannot attach to a node started with a long name, and every release started
with `RELEASE_DISTRIBUTION=tls` is one (its `RELEASE_HOST` is fully qualified
or an IP address; see [Deploying](../development/deploying.md#clustering-across-hosts)).
When `BT_WORKSPACE_NODE` has a long name (`app@web1.example.com`,
`app@10.0.0.5`), the front refuses it before starting distribution: the IDE
shows *attach failed* with the reason, and `GET /readiness` answers `503` with
reason `long_name_target`, the node and a message, instead of a misleading
`bad_cookie`. A front you started with long names yourself
(`RELEASE_DISTRIBUTION=name`) is not refused: it can still reach a long-named
plain-TCP workspace.
For a TLS-distributed release, use its own `remote_console` (which joins
over TLS) instead.

## 3. Cookie provisioning (infrastructure secret)

The dist cookie is shared between the two **trusted hosts**, not a user
credential. It lives in `~/.beamtalk/workspaces/{id}/cookie` (mode 0600). Phoenix
gets the node name in `BT_WORKSPACE_NODE` and the **path** of a file holding the
cookie in `BT_WORKSPACE_COOKIE_FILE` (the workspace's own file, or a secret your
secret-management path mounts). Pass a path, not the cookie: an environment
variable is inherited by every process Phoenix starts. `BT_WORKSPACE_COOKIE`
(the cookie itself) is still accepted; Phoenix moves it out of its environment
when the application starts, but processes started before that (the release
scripts, the VM's own helpers) still see it, so prefer the file. **It is never sent to a browser** (browser ↔
Phoenix is HTTPS only; the cookie is used solely for the Phoenix ↔ workspace dist
link).

### Run it

```sh
export SECRET_KEY_BASE="$(cd editors/liveview && mix phx.gen.secret)"
export PHX_HOST=ide.example.com          # behind your TLS terminator
just web-remote ws                       # discovers node+cookie, starts prod Phoenix
```

`just web-remote` discovers the node + cookie file, exports their names,
and starts Phoenix in prod mode (server on `:8443` by default; put a TLS
terminator in front, or add `https:` to the endpoint). OIDC must be configured
(step 1) or boot fails closed.

### Run with Docker

The published image (`ghcr.io/jamesc/beamtalk-ide`) is the turnkey option — it
bundles Elixir + OTP + the built assets, so the host needs only Docker. It runs
the same ERTS-embedded release as `just dist-liveview`, configured by the same
env. Pin a version tag (it tracks the toolchain version) rather than `latest`:

```sh
docker run --network host \
  -e SECRET_KEY_BASE="$(openssl rand -base64 48)" \
  -e PHX_HOST=ide.example.com \
  -e BT_WORKSPACE_NODE="beamtalk_workspace_ws@localhost" \
  -v /srv/beamtalk-ide/bt_cookie:/run/secrets/bt_cookie:ro \
  -e BT_WORKSPACE_COOKIE_FILE=/run/secrets/bt_cookie \
  -e BT_OIDC_ISSUER=https://idp.example.com \
  -e BT_OIDC_CLIENT_ID=beamtalk-ide \
  -e BT_OIDC_CLIENT_SECRET="$BT_OIDC_CLIENT_SECRET" \
  ghcr.io/jamesc/beamtalk-ide:0.6.0
```

The container runs as uid 1000, and the workspace's own cookie file is
private to your user (mode 0600), so mount a copy that uid can read, for
example:

```sh
sudo install -D -m 0400 -o 1000 ~/.beamtalk/workspaces/ws/cookie /srv/beamtalk-ide/bt_cookie
```

Re-copy it when the cookie changes. A Docker or Kubernetes secret with the
same owner works too.

`--network host` co-locates the container with the workspace so the Phoenix ↔
workspace **Erlang distribution link stays on loopback** (ADR 0091 Decision 5);
the only network-facing service is Phoenix's HTTP(S) port. Do **not** publish
epmd/dist ports — keep distribution off untrusted networks (co-located or a
private interface). The cookie is an infrastructure secret mounted as a file; it
is never sent to a browser. Boot fails closed if OIDC is requested but
misconfigured. The image sets `BT_ATTACH_BIND_IP=::` (all interfaces), so it
**requires OIDC configuration to start**; for a loopback-only trial pass
`-e BT_ATTACH_BIND_IP=127.0.0.1`.

### Cookie rotation

Rotate with `beamtalk workspace rotate-cookie` (future CLI work, ADR 0020),
coordinated with a Phoenix reconnect: dist connections are long-lived, so
rotation needs a brief reconnect window (re-provision the cookie file and
restart/reconnect Phoenix), not a live re-key.

> **Caveat (ADR 0058):** rotating the cookie does **not** evict code already
> hot-loaded into the workspace. A fully compromised workspace must be stopped
> and restarted, not merely re-keyed.

## Checklist

- [ ] HTTPS terminates at Phoenix; `PHX_HOST` set; `SECRET_KEY_BASE` set.
- [ ] `BT_ATTACH_BIND_IP` set for remote access (default is loopback) and OIDC configured — boot refuses a non-loopback bind without it.
- [ ] OIDC `[oidc]` + `[oidc.roles]` configured; secret from env/file, not inline.
- [ ] Workspace + Phoenix co-located (or dist bound to a private iface, never `0.0.0.0`).
- [ ] No promiscuous-epmd warning at workspace launch.
- [ ] The cookie delivered as a file (`BT_WORKSPACE_COOKIE_FILE`) via secret management; never in a browser surface or an environment variable.
- [ ] Observer handed out for read-only audiences; Owner treated as shell access.
