# ADR 0165: SSH Transport for Remote Workspaces

## Status
Accepted (2026-12-20)

## Context

### Problem statement

A developer whose workspace runs on another machine (a build server, a cloud VM, a Raspberry Pi, a laptop at home) has no supported way to reach it from the CLI REPL, MCP, the language server or VS Code. Every client hard-codes loopback: the MCP client builds `ws://127.0.0.1:{port}/ws` in five places (`crates/beamtalk-mcp/src/client.rs:200, 315, 502, 814, 1196`), the language server in one (`crates/beamtalk-lsp/src/runtime.rs:401`), VS Code in one (`editors/vscode/src/workspaceClient.ts:748`), and `workspace attach --port` always dials `127.0.0.1` (`crates/beamtalk-cli/src/commands/attach.rs:72-80`). Only the CLI's `Blocking` client takes a host parameter.

What we offer instead is a manual recipe (`docs/development/remote-access.md:11-28`):

```bash
# on the remote machine
beamtalk repl --port 49152
# locally
ssh -L 49152:127.0.0.1:49152 user@remote-host
beamtalk workspace attach --port 49152 --cookie <cookie>
```

That recipe has three problems:

1. **It copies the workspace cookie to the client.** The WebSocket cookie *is* the node's Erlang distribution cookie (`runtime/apps/beamtalk_workspace/src/beamtalk_ws_cookie.erl:25-29` compares the provided value with `erlang:get_cookie()`; ADR 0058 Part 1 records the conflation). Copying it to another machine hands that machine the right to join the workspace's distribution cluster, not just to use the REPL.
2. **It skips the identity check.** BT-5188 lets a client prove it reached the workspace it meant to (the `identify` challenge against the nonce in the `port` file). A client on another machine has no `port` file, so it cannot make that check.
3. **It works for one surface.** MCP, the language server and VS Code cannot be pointed at the forwarded port, because they hard-code their discovery and URL.

The alternative today is `--bind <address> --confirm-network`, which serves the REPL as cleartext `ws://` on a network interface, with a warning (`crates/beamtalk-cli/src/commands/repl/bind.rs:59-66`) that recommends "a Tailscale/WireGuard/SSH tunnel" instead.

### Current state

- **Transport.** The REPL protocol is JSON, one message per WebSocket text frame, on `ws://127.0.0.1:{port}/ws`, served by Cowboy (`beamtalk_repl_server.erl:116-151`; `docs/repl-protocol.md`). There is no stdio mode.
- **Authentication.** The shared handshake state machine (`crates/beamtalk-repl-protocol/src/handshake.rs`) is: server sends `{"op":"auth-required"}`; client optionally sends `identify` (BT-5188); client sends `{"type":"auth","cookie":…,"client":…,"resume":…,…}`; server replies `auth_ok`/`auth_error`, then `session-started`. Before the upgrade the handler checks `Host` and `Origin` against DNS rebinding (`beamtalk_ws_handler.erl:45-57, 97-120`).
- **Discovery.** `~/.beamtalk/workspaces/<id>/{port,cookie,node.info,metadata.json}`, read through `crates/beamtalk-workspace` (`read_port_file_under`, `read_cookie_file_under`). The cookie and port files are mode 0600.
- **Remote access for teams and browsers** is ADR 0091's Phoenix front: OIDC sign-in, per-operation RBAC, and a curated op facade, reaching the workspace over Erlang distribution that stays on loopback or a private network.

### What ADR 0020 decided about SSH

ADR 0020 considered "SSH tunneling for remote attach" and rejected it as a platform feature: "Adds SSH as a dependency, doesn't help with web terminal, doesn't integrate with Erlang distribution. Fine as a user-level workaround but not a platform feature." This ADR revisits that, for the developer route only, on these grounds:

- **"Adds SSH as a dependency."** The dependency is the OpenSSH *client*, which every developer machine that reaches a remote host already has, and which git, Mercurial, VS Code Remote-SSH and JetBrains all call for the same job. We add no server and no library.
- **"Doesn't help with web terminal."** Correct, and not needed: browsers keep ADR 0091's front.
- **"Doesn't integrate with Erlang distribution."** That is now the point. ADR 0091 keeps distribution off untrusted networks; a transport that carries only the REPL protocol, and never the distribution cookie, keeps it that way.

### Constraints

- **Build on something strong and stable.** The owner's condition for revisiting the networking stance. The Erlang/OTP SSH *server* had an unauthenticated remote-code-execution bug in 2025 (CVE-2025-32433, CVSS 10.0, public exploit the next day, in CISA's exploited-vulnerabilities catalogue), and a run of SFTP-daemon issues in 2026. The OpenSSH client has a far better record and is what users already trust with their keys.
- **The security boundary of ADR 0058 does not move.** Authentication is still "can read the cookie file as the workspace's OS user".
- **Surface parity** (`docs/development/surface-parity.md`): the REPL, `attach`, MCP, the language server and VS Code must reach a remote workspace the same way, with the same results.
- **No image mechanics** (`docs/beamtalk-principles.md` §4): a workspace behaves the same whether it is reached locally or remotely.
- **No duplicate implementations** (AGENTS.md): the five hard-coded `ws://127.0.0.1` dialers are already a duplication to remove, not one to copy for SSH.

## Decision

**Beamtalk reaches a remote workspace by running a bridge command on the remote host over the system's `ssh` client, and relaying the existing WebSocket protocol through it.** This is the git and Mercurial pattern (`ssh host git-upload-pack …`, `ssh host hg serve --stdio`).

### 1. `ssh://` workspace endpoints, on every surface

Anywhere a workspace can be named, an `ssh://` URL names a remote one:

```text
ssh://[user@]host[:port]/<workspace>
```

`<workspace>` is what `beamtalk workspace attach` accepts on that host: a workspace name or id, or a project directory when it starts with `/` or `~` (resolved on the remote host, the way a local `beamtalk repl` resolves the current directory).

```bash
beamtalk repl ssh://pi.local/~/src/sicp                  # REPL on the project's workspace
beamtalk repl ssh://pi.local/~/src/sicp --start          # start it there first if needed
beamtalk workspace attach ssh://build-01/7f3a9c          # by id
beamtalk-mcp --workspace ssh://me@devbox:2222/api        # MCP for an agent
```

The language server and VS Code take the same URL in their workspace setting. In the REPL nothing changes once connected:

```text
$ beamtalk repl ssh://pi.local/~/src/sicp
Connected to workspace sicp on pi.local (via ssh)
> scheme := Main start
> scheme eval: "(+ 1 2)"
"3"
```

### 2. The remote half: `beamtalk workspace bridge`

The client runs exactly one remote command:

```bash
ssh [user@]host [-p port] -- beamtalk workspace bridge '<workspace>' [--start]
```

The bridge:

1. Resolves `<workspace>` on its own host, starting it if `--start` is given, and reads that host's `port` and `cookie` files as the SSH user.
2. Opens the normal loopback WebSocket to the workspace, sends `identify` with the nonce from the `port` file (BT-5188), and so proves it reached the right node. `Host` is `127.0.0.1`, so the DNS-rebinding checks pass unchanged.
3. Serves a WebSocket on its own stdin/stdout to the client (RFC 6455 framing runs over any byte stream), with the same frame limits as the workspace (4 KiB before authentication, 1 MiB after).
4. Relays frames both ways without reading them, except one: the client's `auth` frame arrives **without a cookie**, and the bridge adds the host's cookie before forwarding it. Every other field (`client`, `resume`, `join`, `access`, `protocol_version`) passes through, so version checks, session resume and joining still run end to end between client and workspace.
5. Exits when either side closes.

The cookie never crosses SSH, and the workspace itself is unchanged: to it, the bridge is one more loopback client with a valid cookie.

### 3. The local half: one shared dialer

`crates/beamtalk-repl-protocol` gains an endpoint type and one dial function that every Rust client uses:

```rust
pub enum Endpoint {
    /// Today's path: loopback WebSocket with a cookie read from local files.
    Local { host: IpAddr, port: u16, cookie: Cookie },
    /// `ssh://…`: spawn the ssh command, run the WebSocket over its stdio.
    Ssh { target: SshTarget, workspace: String, start: bool },
}

pub fn dial(endpoint: &Endpoint, client: ClientInfo) -> Result<Connection, DialError>;
```

The CLI's `Blocking` client, `beamtalk-mcp` and `beamtalk-lsp` switch to `dial`, which removes their hard-coded `ws://127.0.0.1` strings. For `Ssh`, `dial` spawns the ssh command with piped stdio, runs the WebSocket client handshake over the pipe, and then runs the existing `AuthHandshake` with the cookie left out (the `identify` step is skipped: SSH's host-key check is what proves the client reached the right machine).

VS Code (TypeScript) parses the same URL and spawns the same command. The URL grammar crosses the Rust/TypeScript boundary, so both sides are checked against one conformance fixture (`crates/beamtalk-repl-protocol/tests/fixtures/workspace_endpoints.json`: input string → parsed target, or the error), per the Shared-Leaf-Module rule in `docs/development/architecture-principles.md`.

### 4. Which ssh: the system client, overridable

`dial` runs `ssh` from `PATH`, so the user's `~/.ssh/config`, agent, `ProxyJump`, hardware keys and `known_hosts` all apply. `BEAMTALK_SSH_COMMAND` replaces it, as `GIT_SSH_COMMAND` does for git:

```bash
BEAMTALK_SSH_COMMAND="ssh -i ~/.ssh/beamtalk_ed25519 -o IdentitiesOnly=yes" beamtalk repl ssh://box/api
```

Beamtalk embeds no SSH library and runs no SSH server.

### 5. Operators can pin the command

Because the remote command has one fixed form, an operator can give a key access to one workspace and nothing else, with OpenSSH's own controls:

```text
# ~/.ssh/authorized_keys on the workspace host
restrict,command="beamtalk workspace bridge api" ssh-ed25519 AAAA… agent-key
```

`restrict` turns off port forwarding, agent forwarding and the PTY, so the key cannot be used for a shell or a tunnel.

### Errors

Each failure names the step that failed and what to do:

```text
$ beamtalk repl ssh://box/api
Error: cannot reach ssh://box/api: no `ssh` program on PATH
Hint: install the OpenSSH client, or set BEAMTALK_SSH_COMMAND

$ beamtalk repl ssh://box/api
Error: ssh://box/api: `beamtalk` is not on the remote PATH for this login (exit 127)
Hint: install Beamtalk on box, or put it on the PATH of non-interactive ssh sessions

$ beamtalk repl ssh://box/api
Error: ssh://box/api: no workspace "api" on box
Hint: add --start to start it

$ beamtalk repl ssh://box/api
Error: ssh://box/api: ssh failed (exit 255): Permission denied (publickey).
```

A protocol-version mismatch between the client and the remote workspace is reported by the existing handshake, unchanged.

## Prior Art

- **git and Mercurial** run a fixed command over `ssh` and speak their own protocol on its stdio (`git-upload-pack`; `hg -R <path> serve --stdio`, which Mercurial requires in exactly that form so `hg-ssh` can restrict it in `authorized_keys`). **Adopted:** the whole shape: system `ssh`, a fixed remote command, `GIT_SSH_COMMAND`-style override, forced-command restriction.
- **VS Code Remote-SSH** installs a server on the host that listens on a random localhost port with a random key, and forwards that port over SSH; it requires a local OpenSSH-compatible client and reads the user's OpenSSH config. **Adopted:** relying on the system client. **Not adopted:** port forwarding. It needs the server to allow TCP forwarding and would carry our cookie to the client.
- **Jupyter** (`jupyter console --existing --ssh`) opens five SSH port forwards to a kernel's ZeroMQ ports, with the HMAC key from the connection file. **Not adopted**, for the same reasons.
- **nREPL** binds to loopback, calls a public bind "an epic security hole", and offers TLS or Unix sockets. **SLIME/Swank** documents an `ssh -L` tunnel and warns that anything else gives "the entire world access to your lisp image". **Pharo** (TelePharo, Seamless) has no authentication and leaves security to a VPN or SSH. **Adopted:** the shared conclusion that a live-image REPL stays on loopback and SSH is the security layer; this ADR makes that layer built-in instead of a recipe.
- **Erlang/OTP** offers `-remsh` over distribution (cleartext unless TLS distribution is configured, and the cookie is "not cryptographically secure"), and `ssh:daemon`, which can serve the Erlang shell; **Nerves** uses it for IEx on devices. **Not adopted** for the platform: an in-node SSH server is new attack surface (CVE-2025-32433), and distribution stays off the network.
- **Wish** (Go, Charm) serves terminal apps from an embedded SSH server; its SCP middleware had a CVSS 9.6 path traversal in 2026. **Lesson adopted:** let OpenSSH handle the protocol.

## User Impact

- **Newcomer:** `beamtalk repl ssh://host/project` works like a git remote. Nothing new to configure if `ssh host` already works.
- **Smalltalk developer:** connecting to a running image on another machine is a one-liner, and the session is the same live workspace, browsers and all.
- **Erlang/BEAM developer:** no distribution on the network, no epmd exposure, no cookie on the wire or on the client. `remsh` remains available for operators who want distribution and configure TLS for it.
- **Production operator:** remote access uses existing SSH keys, `sshd` logs and `authorized_keys` restrictions. No new port, certificate or daemon. Releases are unaffected (their `remote_console` and `rpc` stay as they are).
- **Tooling developer:** one `Endpoint`/`dial` replaces five hand-rolled dialers; adding a transport later means one new variant.
- **AI agents (MCP):** an agent can work on a remote workspace with a key restricted to that workspace's bridge, which is a tighter grant than a shell account.

## Steelman Analysis

### Alternative B: CLI-managed port forward (the VS Code / Jupyter / SLIME shape)
- **Operator:** "It is the recipe we already document, automated. Least new code, and VS Code ships this model to millions."
- **Pragmatist:** "Works when the remote host has only an old Beamtalk, or a workspace started by something else; no bridge command to version."
- **Why not chosen:** it moves the distribution cookie to the client, drops the BT-5188 identity check, and needs `AllowTcpForwarding` on the server. The bridge is small, and the remote host already needs Beamtalk to run the workspace.

### Alternative C: an SSH server inside the workspace (the Nerves / Wish shape)
- **Smalltalker / Lisper:** "Connect straight into the live system from any terminal, even a phone, with nothing installed locally."
- **Embedded BEAM developer:** "This is how Nerves devices already work."
- **Why not chosen:** it builds on the OTP SSH server and its 2025 CVSS 10 bug; it opens a new port with its own host keys and key management; and it renders the REPL on the server, splitting REPL behaviour from the CLI's, which surface parity forbids. It remains reasonable as an opt-in *example* (an SSH-served Scheme demo), not as platform transport.

### Alternative D: an SSH library in the CLI instead of the system client
- **Tooling developer:** "No dependency on what is on PATH, the same behaviour on every OS, and we control the version."
- **Why not chosen:** it loses `~/.ssh/config`, agents, `ProxyJump` and FIDO keys that users rely on, and the Rust options are weaker than OpenSSH (russh fixed several CVEs in 2026 and has no published audit; libssh2 has a steady CVE stream). JetBrains moved toward an OpenSSH backend for the same reasons.

### Tension points
- Demo appeal favours C; platform safety favours A. Resolved by keeping C out of the platform but open to examples.
- B is the easiest to build; its cost (the cookie leaving the host) falls on security, which the owner made the condition for this change.

## Alternatives Considered

### Status quo: document the manual tunnel
Keep `docs/development/remote-access.md` as it is. Rejected: it copies the distribution cookie, covers one surface, and every user re-derives the same steps.

### B: CLI-managed port forward
Run `ssh -N -L <local>:127.0.0.1:<remote> host` (or `ssh -W 127.0.0.1:<remote> host` on stdio) and fetch the port and cookie with `ssh host cat …`. Rejected; see the steelman above.

### C: an OTP `ssh` daemon in the workspace
`ssh:daemon` with key-only authentication, `exec` and `shell` off and one subsystem serving the REPL protocol, or a CLI-rendering shell. Rejected for the platform; see the steelman above.

### D: an embedded Rust SSH client
russh or the libssh2 bindings inside `dial`. Rejected; see the steelman above.

### An SSH subsystem instead of a command
Register `beamtalk-workspace` as an `sshd` `Subsystem` (RFC 4254 §6.5) instead of running a command. Rejected as the default: it needs root to edit `sshd_config` on every host. A remote command works for any user. An operator who wants a subsystem can map one to `beamtalk workspace bridge`, and the client gains a `?subsystem` option later if anyone asks.

## Consequences

### Positive
- Remote workspaces work from every surface with the user's existing SSH setup.
- The distribution cookie never leaves the workspace's host; the documented recipe that copied it is retired.
- No new listening port, daemon, certificate or crypto code in Beamtalk; OpenSSH carries the security.
- The security boundary of ADR 0058 is unchanged: an SSH login as the workspace's user could already read the cookie file.
- Five duplicated loopback dialers become one `dial`, with one URL grammar checked across Rust and TypeScript.
- Operators get per-key restriction to a single workspace through `authorized_keys`.

### Negative
- The remote host needs Beamtalk on the non-interactive SSH `PATH`, at a version whose bridge accepts the client's `auth` frame. Mitigation: the bridge forwards unknown fields, and the error for a missing `beamtalk` says what to fix.
- Windows clients need the OpenSSH client. Microsoft documents it as an optional feature on Windows 10 1809 and later; whether it is installed by default varies, so the error must say how to add it.
- One SSH process per connection. Fine for a REPL, MCP or language server; a client that opens many short connections would pay SSH setup each time (connection sharing with `ControlMaster` in `~/.ssh/config` helps, and is the user's choice).
- MCP and language-server features that read files in their own process (offline lint, example search, diagnostics) still read the *client's* files; only workspace operations go over SSH. Users editing on the remote host should run those tools there, or keep a synced checkout.

### Neutral
- ADR 0091's Phoenix front stays the route for browsers and teams, with its RBAC; this ADR is the developer route beside it.
- `--bind … --confirm-network` stays, with its warning now pointing at `ssh://` first.
- Releases (`bin/<name> remote_console`, `rpc`) keep using distribution, as configured by their operators.

## Implementation

Phases, each its own issue and PR:

1. **Shared dialer, local only.** Add `Endpoint::Local` and `dial` to `crates/beamtalk-repl-protocol`, and move the CLI's `Blocking`, `beamtalk-mcp` (`client.rs`, five sites) and `beamtalk-lsp` (`runtime.rs`) onto it. No behaviour change; it removes the hard-coded URLs. (Refactor, M.)
2. **`beamtalk workspace bridge`.** The remote half: resolve or start the workspace, upstream `identify` and `auth` with the host's cookie, a WebSocket server on stdio with the same frame limits, a relay that rewrites only the `auth` frame. Tests: a corpus of client frames through the bridge against a real workspace, including resume and join. (Feature, M.)
3. **`Endpoint::Ssh` and `ssh://` on every Rust surface.** URL parsing, `BEAMTALK_SSH_COMMAND`, spawning ssh, the cookie-less handshake, and the error messages above, for `beamtalk repl`, `workspace attach`, `beamtalk-mcp --workspace` and the language server. CI tests need no SSH server: `BEAMTALK_SSH_COMMAND` points at a script that drops the host arguments and runs the bridge locally, so the whole path is exercised end to end. (Feature, M.)
4. **VS Code**, against the shared URL fixture. (Feature, S.)
5. **Docs.** Rewrite `docs/development/remote-access.md` around `ssh://` (keeping the manual tunnel as a fallback, without copying the cookie), add the transport to `docs/development/surface-parity.md` as a transport, not a new op, update the `--bind` warning, and add an "Amended by ADR 0165" note to ADR 0020's SSH alternative and to ADR 0058's remote-connections line (whose mTLS reference is already stale). (Documentation, S.)

Affected components: `beamtalk-repl-protocol`, `beamtalk-cli` (`repl`, `workspace attach`, new `workspace bridge`), `beamtalk-mcp`, `beamtalk-lsp`, `editors/vscode`. The runtime and the workspace are unchanged.

## Migration Path

Nothing breaks. The manual tunnel keeps working. Users who copied a workspace cookie to another machine should stop, and may rotate it once a `workspace rotate-cookie` command exists (ADR 0020 notes it as future work).

## References
- Related ADRs: ADR 0020 (connection security; this ADR amends its "SSH tunneling" alternative), ADR 0058 (platform security model), ADR 0091 (remote workspace access through the Phoenix front), ADR 0097 (desktop attach)
- Related issues: BT-5188 (workspace identity check); BT-6531 and BT-6532 (language examples whose sessions would be reachable this way)
- Code: `crates/beamtalk-repl-protocol/src/handshake.rs`, `crates/beamtalk-cli/src/commands/attach.rs`, `crates/beamtalk-mcp/src/client.rs`, `crates/beamtalk-lsp/src/runtime.rs`, `runtime/apps/beamtalk_workspace/src/beamtalk_ws_cookie.erl`
- Documentation: `docs/development/remote-access.md`, `docs/repl-protocol.md`, `docs/development/surface-parity.md`
- External:
  - Erlang/OTP SSH server CVE-2025-32433: https://github.com/erlang/otp/security/advisories/GHSA-37cp-fgq5-7wc2
  - OpenSSH security advisories: https://www.openssh.org/security.html
  - Git SSH configuration (`GIT_SSH_COMMAND`, `core.sshCommand`): https://git-scm.com/docs/git-config#Documentation/git-config.txt-coresshCommand
  - Mercurial SSH command protocol: https://www.mercurial-scm.org/wiki/SshCommandProtocol
  - VS Code Remote-SSH: https://code.visualstudio.com/docs/remote/ssh
  - nREPL server security: https://docs.nrepl.org/nrepl/usage/server.html
  - RFC 4254 §6.5 (exec and subsystem requests): https://www.rfc-editor.org/rfc/rfc4254#section-6.5
  - OpenSSH on Windows: https://learn.microsoft.com/en-us/windows-server/administration/openssh/openssh-overview
