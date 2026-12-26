# ADR 0165: SSH Transport for Remote Workspaces

## Status
Implemented (2026-12-26; accepted 2026-12-20). A first `/review-adr` (a factual and an adversarial review) changed the decision from a local-client bridge to running the tools on the workspace's host; the bridge is recorded under Future Work. Phase 0 (BT-6549) observed the behaviours that were marked *(to confirm in phase 0)* on Linux and found none that contradicts the Decision ([evidence](0165-ssh-wire-check-evidence.md)). The checks it left open confirmed it too: a macOS client and VS Code Remote-SSH (2026-12-21) and a Windows client (2026-12-26, which found one bug, fixed: a dropped link's exit status on Windows). The Windows check ran on Windows Server 2022 in a pseudo-console; Windows 10 and 11 themselves and the legacy console were not checked.

## Context

### Problem statement

A developer whose workspace runs on another machine (a build server, a cloud VM, a Raspberry Pi, a desktop at home) has no supported way to reach it, and neither does an AI agent working through MCP. Every client hard-codes loopback: `beamtalk-mcp` builds `ws://127.0.0.1:{port}/ws` at five sites (`crates/beamtalk-mcp/src/client.rs:200, 315, 502, 814, 1196`), the language server at one (`crates/beamtalk-lsp/src/runtime.rs:401`), VS Code at one (`editors/vscode/src/workspaceClient.ts:748`), and `workspace attach --port` always dials `127.0.0.1` (`crates/beamtalk-cli/src/commands/attach.rs:72-80`).

What we offer instead is a manual recipe (`docs/development/remote-access.md:11-28`):

```bash
# on the remote machine
beamtalk repl --port 49152
# locally
ssh -L 49152:127.0.0.1:49152 user@remote-host
beamtalk workspace attach --port 49152 --cookie <cookie>
```

That recipe has three problems:

1. **It copies the workspace cookie to the client.** The WebSocket cookie *is* the node's Erlang distribution cookie: `beamtalk_ws_cookie.erl:25-29` compares the provided value with `erlang:get_cookie()`, and ADR 0058 Part 1 records the conflation. A copy on another machine can join the workspace's distribution cluster, not just use the REPL.
2. **It skips the identity check.** BT-5188 lets a client prove it reached the workspace it meant to, using the nonce in the `port` file. A client on another machine has no `port` file.
3. **It works for one surface,** and only when client and workspace are the *identical build*: the workspace refuses a client whose `beamtalk_version` differs from its own, `-dev+<sha>` suffix included (`beamtalk_ws_handler.erl:890-894`; `docs/repl-protocol.md`). A laptop on one release cannot attach to a Pi on another.

The other option today is `--bind <address> --confirm-network`, which serves the REPL as cleartext `ws://` on a network interface, with a warning (`crates/beamtalk-cli/src/commands/repl/bind.rs:59-66`) that recommends "a Tailscale/WireGuard/SSH tunnel" instead.

### Current state

- **Transport.** The REPL protocol is JSON, one message per WebSocket text frame, on `ws://127.0.0.1:{port}/ws` (`beamtalk_repl_server.erl:116-151`; `docs/repl-protocol.md`).
- **Authentication.** `auth-required`, an optional `identify` (BT-5188), `auth` with the cookie, then `auth_ok` and `session-started` (`crates/beamtalk-repl-protocol/src/handshake.rs`). The cookie and port files are mode 0600 under `~/.beamtalk/workspaces/<id>/`.
- **Stdio tools.** `beamtalk-mcp` speaks MCP over stdio to its host, and `beamtalk-lsp` speaks LSP over stdio. Both reach the workspace over loopback WebSocket, and both take their project from the current directory, as does `beamtalk repl`.
- **Paths are local.** `beamtalk-mcp` canonicalises every path argument and confines it to the project root before sending it (`crates/beamtalk-mcp/src/server/mod.rs:157-221`, BT-5070); the language server resolves flushed files against its local roots and applies them as editor edits (`crates/beamtalk-lsp/src/server/flush.rs:517-528`). Client and workspace are assumed to share a filesystem.
- **Teams and browsers** use ADR 0091's Phoenix front: OIDC sign-in, per-operation RBAC and a curated op facade, reaching the workspace over Erlang distribution kept on loopback or a private network.

### What ADR 0020 decided about SSH

ADR 0020 considered "SSH tunneling for remote attach" and rejected it as a platform feature: "Adds SSH as a dependency, doesn't help with web terminal, doesn't integrate with Erlang distribution. Fine as a user-level workaround but not a platform feature." This ADR revisits that for the developer and agent route:

- **"Adds SSH as a dependency."** Only the OpenSSH *client*, which every machine that reaches a remote host already has, and which git, Mercurial, VS Code Remote-SSH and JetBrains all call for the same job. Beamtalk adds no SSH server and no SSH library.
- **"Doesn't help with web terminal."** Correct and not needed: browsers keep ADR 0091's front.
- **"Doesn't integrate with Erlang distribution."** Now the point: nothing here touches distribution, so it stays off the network as ADR 0091 requires.

### Constraints

- **Build on something strong and stable.** The owner's condition for revisiting the networking stance. The Erlang/OTP SSH *server* had an unauthenticated remote-code-execution bug in 2025 (CVE-2025-32433, CVSS 10.0, in CISA's known-exploited catalogue). The OpenSSH client has a far better record, and it already holds users' keys, agents and host trust.
- **ADR 0058's boundary does not move.** Authentication stays "can act as the workspace's OS user, and so read its cookie file", and the raw boundary stays single-user (ADR 0058 Principle 6, as amended by ADR 0091).
- **Surface parity** (`docs/development/surface-parity.md`): a remote workspace behaves exactly like a local one.
- **No image mechanics** (`docs/beamtalk-principles.md` §4): nothing whose meaning depends on where the client runs.

## Decision

**SSH is Beamtalk's remote transport, and the tools run on the workspace's host.** The local machine runs only the system's `ssh` client. `beamtalk repl`, `beamtalk workspace attach` and `beamtalk-mcp` run on the remote host, beside the workspace and its files, exactly as they run locally there; SSH carries their terminal or their stdio. This is the git and Mercurial shape (`ssh host git-upload-pack …`, `ssh host hg -R <path> serve --stdio`), applied to whole tools instead of a new protocol endpoint.

Because every Beamtalk process runs on one machine:

- the cookie never leaves the host, and nothing new listens on the network;
- paths mean the same thing they mean locally, so MCP's path confinement keeps working;
- the client and the workspace are the same build, so the exact-version check passes;
- the workspace, the runtime and the REPL protocol are unchanged.

### 1. `ssh://` addresses

```text
ssh://[user@]host[:port]/<path>
```

`<path>` follows Mercurial's rule, and an empty path means the remote home directory (where `beamtalk-mcp` then refuses to serve, as it refuses a home directory locally, BT-5893): `ssh://host/src/sicp` is `src/sicp` under the remote home directory, `ssh://host/~/src/sicp` the same, and `ssh://host//srv/sicp` the absolute path `/srv/sicp`. For `beamtalk repl` and `beamtalk-mcp` it names a project directory; for `beamtalk workspace attach` it names a workspace name or id, as `attach` accepts locally.

```bash
beamtalk repl ssh://pi.local/src/sicp            # REPL for the project on the Pi
beamtalk workspace attach ssh://build-01/7f3a9c  # attach to a running workspace by id
beamtalk-mcp --remote ssh://me@devbox:2222/api   # MCP server for an agent, on devbox
```

```text
$ beamtalk repl ssh://pi.local/src/sicp
✓ Connected to existing workspace: sicp_a1b2c3@pi
> scheme := Main start
> scheme eval: "(+ 1 2)"
"3"
```

An agent's `.mcp.json` names the remote server the same way:

```json
{ "mcpServers": { "beamtalk": { "command": "beamtalk-mcp", "args": ["--remote", "ssh://devbox/api", "--start"] } } }
```

### 2. What runs

The local `beamtalk` (or `beamtalk-mcp`) parses the address, runs one `ssh` child with inherited stdin, stdout and stderr, waits for it, and exits with its status, on every platform. It does not `exec`, so that it can add a hint after ssh exits with 127 or 255; ssh's own message has already gone to stderr and is neither captured nor repeated. While it waits, the parent catches `SIGINT` (console Ctrl-C on Windows) and only records it, so Ctrl-C ends or reaches ssh and the parent stays to exit with ssh's status; a caught signal, unlike an ignored one, is not inherited by the ssh child *(confirmed in phase 3 on Linux, [evidence](0165-ssh-wire-check-evidence.md#6-phase-3-ctrl-c-while-the-parent-waits), and on Windows on 2026-12-26, [evidence](0165-ssh-wire-check-evidence.md#9-windows-client-2026-12-26))*. ssh's own `-1`, which it ends with when the connection drops, is reported as 255 on every platform: Unix cuts it to that, and the OpenSSH client of Windows does not (amended, BT-6621). `beamtalk-mcp` disinherits its startup handles first thing (`main.rs:82`, BT-5376), so its `--remote` branch hands stdio to ssh explicitly. In stdio mode `beamtalk-mcp` does not hand over stdin and stdout (amended, BT-6655): both are pipes it relays, so that the guard can see the client's `initialize` request and answer it with a JSON-RPC error when the remote side fails.

```text
beamtalk repl ssh://u@h:2222/src/sicp
  → ssh -t -p 2222 -o ServerAliveInterval=15 -- u@h  beamtalk -C 'src/sicp' repl

beamtalk-mcp --remote ssh://h/api --start
  → ssh -T -o BatchMode=yes -o ServerAliveInterval=15 -- h  beamtalk-mcp -C 'api' --start

beamtalk workspace attach ssh://h/7f3a9c
  → ssh -t -o ServerAliveInterval=15 -- h  beamtalk workspace attach -- '7f3a9c'
```

For `attach` the path is a workspace name or id, not a directory, so no `-C` is sent; the `--` before it keeps a name that starts with `-` (names may, `storage.rs:98-100`) from being read as an option.

The argument vector is built so that nothing in the address can become an option or a command:

- **The destination comes after `--`.** A user or host that starts with `-`, or contains whitespace or control characters, is rejected when the address is parsed. Otherwise an address such as `ssh://-oProxyCommand=…/x` (which could arrive in a cloned repository's `.mcp.json`) would run a local command, the class of git's CVE-2017-1000117.
- **Every remote argument is single-quoted for a POSIX shell.** sshd runs the remote command through the user's login shell. A `'` inside an argument is written `'\''`. Remote hosts whose login shell is not POSIX-compatible (`cmd.exe`, PowerShell) are not supported in this version.
- **`-C <dir>`** is a new top-level option of `beamtalk` and `beamtalk-mcp` (neither has a `-C` today; `beamtalk`'s only global option is `-v`), like `git -C`: change to `<dir>` before doing anything, expanding a leading `~` itself (quoting stops the remote shell from expanding it). No `cd … &&` is sent, so the remote command stays one fixed shape.
- **The interactive REPL gets a terminal (`-t`) when local stdin is a terminal, and `-T` otherwise** (a piped `beamtalk repl ssh://…` gets no pty, as plain ssh would), so line editing, colour and Ctrl-C work: with a remote terminal, the local terminal is in raw mode and Ctrl-C travels to the remote pty as a byte, which the remote line discipline turns into `SIGINT` for the REPL during an evaluation and the REPL's line editor reads as a key at the prompt *(confirmed in phase 0, [evidence](0165-ssh-wire-check-evidence.md#1-ctrl-c-during-a-long-evaluation-under-ssh--t))*.
- **MCP gets no terminal (`-T`) and `BatchMode=yes`**, because no person is there to answer a passphrase or host-key prompt; it fails at once with ssh's message instead of hanging.
- **`ServerAliveInterval=15` on both,** so the local side notices a dead link in under a minute. The remote side notices only when sshd does (its own `ClientAliveInterval`, or TCP keepalive); sshd then closes the session, and the remote REPL exits on `SIGHUP` (it installs no handler, so the default action ends it) and `beamtalk-mcp` when its stdin closes; with sshd's defaults (no `ClientAliveInterval`) a silently dropped link leaves them running until TCP keepalive gives up, about two hours *(confirmed in phase 0, [evidence](0165-ssh-wire-check-evidence.md#2-dropping-the-repls-link))*. The workspace itself is a detached node and stays up, as it does after a local client exits, until its idle timeout, and `ssh` returns after `--start` rather than waiting on file descriptors the detached node holds *(confirmed in phase 0, [evidence](0165-ssh-wire-check-evidence.md#3-mcp-over-ssh--t--o-batchmodeyes-and-killing-that-link))*.

### 3. Choosing the programs

- **Local `ssh`:** `ssh` from `PATH`, so the user's `~/.ssh/config`, agent, `ProxyJump`, hardware keys and `known_hosts` all apply. `BEAMTALK_SSH_COMMAND` replaces it, split into words with POSIX-style quoting and no shell (git hands `GIT_SSH_COMMAND` to `sh`; Beamtalk does not, so it behaves the same on Windows). Beamtalk's `-o` options are on the command line, and ssh takes the first value it sees, so they override `~/.ssh/config` for those keys (`ServerAliveInterval`; `BatchMode` for MCP, deliberately). Options inside `BEAMTALK_SSH_COMMAND` come before Beamtalk's and win. Everything Beamtalk does not set (`ProxyJump`, `IdentityFile`, `User`, `Port` when the address has none) comes from the user's config.
- **Remote `beamtalk`:** `beamtalk` (or `beamtalk-mcp`) as found on the remote non-interactive `PATH`. `--remote-command <path>` and `BEAMTALK_REMOTE_COMMAND` name it explicitly, like git's `--upload-pack` and Mercurial's `--remotecmd`, for hosts where it lives in `~/.cargo/bin` or behind a version-manager shim that a non-interactive login does not load. It is quoted like every other remote argument, with one exception for a leading `~/`: that prefix is sent as `"$HOME"/` and the rest single-quoted, so `--remote-command ~/.cargo/bin/beamtalk` becomes `"$HOME"/'.cargo/bin/beamtalk'`. Only `$HOME` is expanded, so nothing else in the path can run; `~user/` forms are rejected.

### 4. What SSH access grants

An SSH login as the workspace's user could already read the cookie file, so this changes nothing in ADR 0058's model: a remote session is code execution as that user, exactly as a local one is. It follows that:

- **One person per account.** Several people's keys on one account share one raw boundary, which ADR 0058 Principle 6 (as amended by ADR 0091) allows only behind the Phoenix front. Teams use the front.
- **`authorized_keys` can pin what a key runs, not what it may do.** `restrict,command="beamtalk-mcp -C api"` stops the key being used for a shell, a tunnel or a different project, but the MCP session it opens can still evaluate code, including `Erlang os cmd:`. It narrows the door, not the room. A read-only mode for pinned keys would need the `access` scopes of BT-5727 imposed by the server side, and is left to the bridge work below.

### Errors

Each failure names the step and what to do. Errors found before ssh starts are Beamtalk's own; after it, ssh's or the remote shell's message comes first, unchanged, and Beamtalk adds a hint for exit status 255 (ssh's own failure) and 127 (command not found on the remote side).

```text
$ beamtalk repl ssh://-oProxyCommand=x/a
Error: not a valid ssh address: host may not start with '-'

$ beamtalk repl ssh://box/src/api
Error: cannot run ssh: no `ssh` program on PATH
Hint: install the OpenSSH client, or set BEAMTALK_SSH_COMMAND

$ beamtalk repl ssh://box/src/api
bash: line 1: beamtalk: command not found
Hint: `beamtalk` is not on the PATH of a non-interactive ssh login on box (exit 127); pass --remote-command /path/to/beamtalk, or set BEAMTALK_REMOTE_COMMAND

$ beamtalk-mcp --remote ssh://box/api
Host key verification failed.
Hint: ssh to box failed (exit 255). MCP runs ssh with BatchMode=yes, so connect once with `ssh box` to accept the host key or unlock your key
```

Everything after the connection (no such project, workspace start failures) is the remote tool's own error, unchanged.

## Prior Art

- **git and Mercurial** run a fixed command over the system `ssh` and speak over its stdio, with a local override for the ssh program (`GIT_SSH_COMMAND`, `ui.ssh`) and for the remote program (`--upload-pack`, `--remotecmd`). Mercurial insists on an exact command form so `hg-ssh` can restrict it in `authorized_keys`, and its `ssh://host//abs` rule separates home-relative from absolute paths. **Adopted:** all of it.
- **VS Code Remote-SSH** runs the editor's server, and every "workspace" extension, on the remote host over the system's OpenSSH client; only the UI runs locally. **Adopted:** the principle that tools run beside the files. VS Code users therefore need nothing from this ADR: under Remote-SSH, the Beamtalk extension and language server already run on the host and reach the workspace on that host's loopback.
- **Jupyter** (`jupyter console --existing --ssh`) forwards five ports to a kernel and needs its HMAC key on the client. **Not adopted:** port forwarding and shipping a secret to the client.
- **nREPL** binds to loopback and calls a public bind "an epic security hole"; **SLIME/Swank** documents an `ssh -L` tunnel and warns that anything else gives "the entire world access to your lisp image"; **Pharo** (TelePharo, Seamless) has no authentication and leaves security to a VPN or SSH. **Adopted:** the shared conclusion that a live-image REPL stays on loopback and SSH is the security layer, made built-in instead of a recipe.
- **Erlang/OTP** offers `-remsh` over distribution and `ssh:daemon`, which can serve the Erlang shell; **Nerves** uses it on devices. **Not adopted:** an SSH server inside the node is new attack surface (CVE-2025-32433), and distribution stays off the network.
- **Wish** (Go) serves terminal apps from an embedded SSH server; its SCP middleware had a severe path traversal in 2026. **Lesson adopted:** leave the protocol to OpenSSH.

## User Impact

- **Newcomer:** if `ssh host` works, `beamtalk repl ssh://host/project` works. The REPL is the same program they use locally, so nothing behaves differently.
- **Smalltalk developer:** a running image on another machine is one command away, with the full REPL: completion, line editing, interrupts.
- **Erlang/BEAM developer:** no distribution on the network, no epmd exposure, no cookie on the wire. `-remsh` stays available to operators who configure TLS distribution.
- **Production operator:** existing SSH keys, `sshd` logs and `authorized_keys` options; no new port, certificate or daemon. The remote host needs Beamtalk installed, which it already has if it runs a workspace. Releases (`bin/<name> remote_console`, `rpc`) are unchanged.
- **AI agents and their users:** an agent works on a remote workspace through an ordinary `.mcp.json` entry, its file paths resolved on the host where the files are. A forced-command key pins which project it reaches; it does not make the session read-only (Decision §4).
- **VS Code users:** Remote-SSH already gives a full remote setup; local VS Code against a remote workspace waits for the bridge (Future Work).
- **Tooling developer:** the clients' dialers are untouched; the new code is one address parser and one argv builder, shared by `beamtalk` and `beamtalk-mcp`.

## Steelman Analysis

### Alternative A: a local-client bridge (`beamtalk workspace bridge` relaying WebSocket frames over ssh)
- **VS Code user:** "My editor, extensions and keybindings stay local and fast; only the image is remote. That is what I actually want."
- **Language designer:** "One `ssh://` endpoint for every surface, through one shared dialer, is the cleanest model."
- **Why not now:** it puts the client and the workspace on different machines, which today's protocol does not support: the exact-version check fails across releases; MCP confines and normalises paths against the *local* project, and the language server writes workspace results into *local* files; `shutdown` carries the cookie in its body (`beamtalk_repl_ops_session.erl:106`), so the bridge would have to parse more than the `auth` frame. Each is solvable, and together they are a protocol change, not a transport change. Running the tools remotely gets the REPL and agents working now with none of them.

### Alternative B: a CLI-managed port forward (the VS Code server / Jupyter / SLIME shape)
- **Operator:** "It is the recipe we already document, automated; the least new code."
- **Why not chosen:** it copies the distribution cookie to the client, drops the identity check, needs `AllowTcpForwarding` (which `restrict` turns off), and inherits the split-filesystem and version problems of A.

### Alternative C: an SSH server inside the workspace (the Nerves / Wish shape)
- **Smalltalker / Lisper:** "`ssh` straight into the live image from any terminal, even a phone, with nothing installed locally."
- **Why not chosen:** it builds on the OTP SSH server and its 2025 CVSS 10 bug, adds a listening port with its own host keys and key management, and renders the REPL on the server, which splits REPL behaviour from the CLI's. It stays open as an opt-in *example* (an SSH-served Scheme demo), not as platform transport.

### Alternative D: an embedded Rust SSH client instead of the system `ssh`
- **Tooling developer:** "The same behaviour on every OS, and we control the version."
- **Why not chosen:** it loses `~/.ssh/config`, agents, `ProxyJump` and FIDO keys, and the Rust libraries have a weaker record than OpenSSH (russh fixed several CVEs in 2026; libssh2 has a steady stream). JetBrains moved toward an OpenSSH backend for the same reasons.

### Tension points
- VS Code users want A; everyone else is served sooner and more safely by running the tools remotely. Resolved by doing the remote run now and the bridge as a separate decision.
- Demo appeal favours C; platform safety rules it out.

## Alternatives Considered

### Status quo: document the manual recipes
Fix the docs only: `ssh -t host beamtalk repl` for people and `{"command": "ssh", "args": [...]}` in `.mcp.json` for agents. This already works today and is the core of this decision. Rejected as the whole answer because every user then hand-writes the argv, and the hand-written form is where the injection hole, the missing `BatchMode`, the missing `cd` and the quoting mistakes live. The CLI support is small and makes the safe form the easy one.

### A: local-client bridge
Deferred; see the steelman above and Future Work.

### B: CLI-managed port forward
Rejected; see the steelman above.

### C: OTP `ssh` daemon in the workspace
Rejected for the platform; see the steelman above.

### D: embedded Rust SSH client
Rejected; see the steelman above.

### An SSH subsystem instead of a command
Register a `Subsystem` in `sshd_config` (RFC 4254 §6.5). Rejected as the default: it needs root on every host, where a command works for any user. An operator may still map a subsystem to the same command.

## Consequences

### Positive
- REPL and agent access to remote workspaces with the user's existing SSH setup, and no new network listener anywhere.
- The distribution cookie never leaves its host; the recipe that copied it is retired.
- Paths, versions and files are all on one side, so every tool behaves exactly as it does locally on that host, including MCP's path confinement.
- No change to the runtime, the workspace, the REPL protocol or the clients' connection code.
- The injection-safe argv is built in one place, instead of in every user's hand-written config.

### Negative
- The remote host needs Beamtalk on a path the non-interactive login can find, or an explicit `--remote-command`.
- Remote hosts need a POSIX-compatible login shell; Windows *remote* hosts are out of scope for now. Windows *clients* need the OpenSSH client, which ships with Windows 10 1809 and later; where it has been removed, the error says how to add it back.
- Login scripts that print to stdout break MCP's stdio (the MCP host sees garbage before the first message). This is the same rule git and rsync impose; the docs must say so.
- Local editor features against a remote workspace (local VS Code, a local language server) are not covered; they wait for the bridge. VS Code Remote-SSH covers the gap meanwhile.
- One SSH connection per tool session: each MCP server or REPL opens its own. `ControlMaster` in `~/.ssh/config` shares connections and is the user's choice.

### Neutral
- ADR 0091's Phoenix front stays the route for browsers and teams; this ADR is the single-user developer and agent route beside it.
- `--bind … --confirm-network` stays; its warning now points at `ssh://` first.
- Releases keep `remote_console` and `rpc` over distribution, as configured by their operators.

## Implementation

0. **Wire check (S).** By hand, before any code, against a Linux host and from macOS and Windows clients:
   - `ssh -t host 'cd proj && beamtalk repl'`: Ctrl-C during a long evaluation interrupts it and leaves the REPL running;
   - kill the link (drop the network) and check the remote REPL process exits, and how long it takes;
   - an `.mcp.json` entry running `ssh -T -o BatchMode=yes host 'cd proj && beamtalk-mcp --start'`, used by an MCP host for a tool call; then kill the link and check `beamtalk-mcp` exits, the workspace survives, and `ssh` returned after `--start`; then a login script that prints to stdout, to record the failure;
   - a non-interactive `PATH` without `beamtalk` (exit 127) and an unknown host key under `BatchMode` (exit 255);
   - VS Code Remote-SSH with the Beamtalk extension on the remote side.

   Output: an evidence note beside this ADR. Each *(to confirm in phase 0)* item in the Decision is confirmed or the Decision is changed before phase 2, except the parent's signal handling and the Windows child, which need the phase 3 code and are confirmed there.
1. **`-C <dir>` for `beamtalk` and `beamtalk-mcp` (S).** Change directory before anything else, expanding a leading `~`. Tests: CLI tests that `-C` resolves the project and workspace as running from that directory would, including `~` and a missing directory.
2. **Address parsing and the argv builder (M).** A shared module in `crates/beamtalk-process` (which already owns program resolution through `ErlCommand`): parse `ssh://` addresses, reject unsafe destinations, quote remote arguments, add `-t`/`-T`, `BatchMode` and `ServerAliveInterval`, honour `BEAMTALK_SSH_COMMAND` and `--remote-command`/`BEAMTALK_REMOTE_COMMAND`, and map exit statuses 127 and 255 to the errors above. Tests: a conformance fixture, `tests/conformance/ssh_address_conformance.json` (address string → argv, or the error), covering home-relative, `~`, `//`-absolute, ports, users, IPv6 hosts, hostile inputs (leading `-`, quotes, `$()`, newlines), and `--remote-command` values (absolute, `~/`-relative, a rejected `~user/`). The fixture lives in `tests/conformance/` beside the other cross-surface fixtures, ready for a TypeScript consumer later.
3. **`beamtalk repl ssh://…`, `beamtalk workspace attach ssh://…` and `beamtalk-mcp --remote ssh://…` (M).** `beamtalk repl` gains its first positional argument. Spawn the built command and wait, ignoring `SIGINT` meanwhile, then add the 127 or 255 hint. Tests: end-to-end with `BEAMTALK_SSH_COMMAND` pointing at a stub script that checks the argv it receives and then runs the remote half locally, so CI exercises the whole path without an SSH server; plus one test against a real `sshd` on localhost in the `ci:uat` full-environment tier.
4. **Docs (S).** Rewrite `docs/development/remote-access.md` around `ssh://` (the manual tunnel stays as a fallback, without copying the cookie), add the `ssh://` forms to `docs/development/surface-parity.md` as a transport for existing operations, document the stdout-clean login requirement and VS Code Remote-SSH, update the `--bind` warning, and add "Amended by ADR 0165" to ADR 0020's SSH alternative and ADR 0058's remote-connections line (whose mTLS reference is already stale).

Affected components: `beamtalk-cli` (`repl`, `workspace attach`, `-C`), `beamtalk-mcp` (`--remote`, `-C`), `beamtalk-process` (address and argv), docs. Unchanged: the runtime, the workspace, the REPL protocol, `beamtalk-lsp`, the VS Code extension.

## Implementation Tracking

**Epic:** BT-6548
**Issues:** BT-6549 (phase 0, wire check), BT-6550 (phase 1, `-C`), BT-6551 (phase 2, address parser and argv builder; shares the option-like host check with git URLs, BT-5425), BT-6552 (phase 3, `ssh://` on `repl`, `attach` and `beamtalk-mcp --remote`), BT-6553 (phase 4, docs)
**Status:** Phases 0–4 implemented (BT-6549 to BT-6553). Verified by hand or by script from Linux (phase 0), macOS and VS Code Remote-SSH (BT-6556) and Windows (BT-6621). Not verified: Windows 10 and 11 themselves (the check ran on Windows Server 2022) and the legacy Windows console.

## Future Work: the local-client bridge

Local VS Code or a local language server against a remote workspace needs a client and a workspace on different machines. The design considered first, a `beamtalk workspace bridge` command run over ssh that relays WebSocket frames and adds the host's cookie, remains the right shape, and needs a separate ADR that settles:

- **versions:** relax the exact-build check to the protocol version for bridged clients, or require the same release on both ends;
- **paths:** per operation, whether path arguments are project-relative, translated (SLIME's pathname translations), or refused, and which side confines them;
- **frames beyond `auth`:** `shutdown` carries the cookie (`beamtalk_repl_ops_session.erl:106`); the bridge must consume `auth-required` and `identify` upstream, emit `auth-required` downstream, forward close codes (1008, 1009, 1013), and open its upstream only after the downstream upgrade so the 10-second auth deadline does not expire;
- **access:** a `bridge --access read` that the bridge imposes on the `auth` frame, so a pinned key can be genuinely read-only;
- **audit:** passing the SSH connection or principal into session metadata, since every bridged session would otherwise show peer `127.0.0.1`;
- **framing:** WebSocket over the ssh pipe (reusing the `Connection` core and close codes) or newline-delimited JSON (as `hg serve --stdio`), proven first by a wire check with `tokio-tungstenite` over child stdio and Node's `ws` with `createConnection`;
- **one dialer:** replacing the loopback dialers (five in MCP, one in the language server, one in VS Code, and the CLI's `ConnectSpec` callers such as `attach.rs:80`) with a shared endpoint type that can express re-discovery and the identity check.

## References
- Related ADRs: ADR 0020 (connection security; this ADR amends its "SSH tunneling" alternative), ADR 0058 (platform security model), ADR 0091 (remote workspace access through the Phoenix front), ADR 0097 (desktop attach; remote desktop attach stays out of scope)
- Related issues: BT-5070 (MCP path confinement), BT-5188 (workspace identity check), BT-5727 (`access` scopes); BT-6531 and BT-6532 (language examples whose sessions this makes reachable)
- Code: `crates/beamtalk-mcp/src/main.rs`, `crates/beamtalk-mcp/src/server/mod.rs`, `crates/beamtalk-cli/src/commands/attach.rs`, `crates/beamtalk-process/src/erl/`, `runtime/apps/beamtalk_workspace/src/beamtalk_ws_cookie.erl`, `runtime/apps/beamtalk_workspace/src/beamtalk_ws_handler.erl`
- Documentation: `docs/development/remote-access.md`, `docs/repl-protocol.md`, `docs/development/surface-parity.md`
- External:
  - Erlang/OTP SSH server CVE-2025-32433: https://github.com/erlang/otp/security/advisories/GHSA-37cp-fgq5-7wc2
  - OpenSSH security advisories: https://www.openssh.org/security.html
  - git CVE-2017-1000117 (ssh URL option injection): https://nvd.nist.gov/vuln/detail/CVE-2017-1000117
  - Git `core.sshCommand` and `GIT_SSH_COMMAND`: https://git-scm.com/docs/git-config#Documentation/git-config.txt-coresshCommand
  - Mercurial SSH command protocol: https://www.mercurial-scm.org/wiki/SshCommandProtocol
  - VS Code Remote-SSH: https://code.visualstudio.com/docs/remote/ssh
  - nREPL server security: https://docs.nrepl.org/nrepl/usage/server.html
  - RFC 4254 §6.5 (exec and subsystem requests): https://www.rfc-editor.org/rfc/rfc4254#section-6.5
  - OpenSSH on Windows: https://learn.microsoft.com/en-us/windows-server/administration/openssh/openssh-overview
