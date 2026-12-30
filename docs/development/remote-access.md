# Remote Access

This guide covers how to use a Beamtalk workspace that runs on another machine.

## Overview

The recommended way is an `ssh://` address ([ADR 0165](../ADR/0165-ssh-transport-for-remote-workspaces.md)). The local `beamtalk` (or `beamtalk-mcp`) runs the same command on the workspace's host over your system `ssh`, so:

- the workspace cookie, which is also the Erlang distribution cookie, never leaves the host;
- nothing new listens on the network, and no `--bind` flag is needed;
- your `~/.ssh/config`, agent, `ProxyJump` and `known_hosts` apply as they do for git;
- paths mean the same thing they mean locally, and the command that talks to the workspace is the one installed on its host.

The host needs Beamtalk installed and an SSH server; the client needs the OpenSSH `ssh` program. Beamtalk adds no SSH server or library.

By default the REPL WebSocket server binds to `127.0.0.1`, so only local processes can connect. The `--bind` options further down are for the cases `ssh://` does not cover.

## `ssh://` workspaces

```text
ssh://[user@]host[:port]/<path>
```

The path follows Mercurial's rule: `ssh://host/src/sicp` and `ssh://host/~/src/sicp` are `src/sicp` under the remote home directory, and `ssh://host//srv/sicp` is the absolute path `/srv/sicp`. For `repl` and `beamtalk-mcp` it names a project directory. For `workspace attach` it names a workspace name or id.

### The REPL

```bash
# A REPL for the project on the remote host:
beamtalk repl ssh://pi.local/src/sicp

# Attach to a running workspace by name or id:
beamtalk workspace attach ssh://build-01/7f3a9c
```

Both get a terminal when your stdin is one, so line editing, colour and Ctrl-C work as they do locally.

### An agent's `.mcp.json`

```json
{
  "mcpServers": {
    "beamtalk": {
      "command": "beamtalk-mcp",
      "args": ["--remote", "ssh://devbox/api", "--start"]
    }
  }
}
```

`--start` starts the project's workspace if it is not running. MCP runs with no terminal and `BatchMode=yes`: no one is there to type a passphrase or accept a host key, so it fails at once with ssh's message. Connect once by hand (`ssh devbox true`) to accept the host key, and use an agent or an unencrypted key for the login.

### Choosing the programs

- **Local `ssh`:** `ssh` from `PATH`. `BEAMTALK_SSH_COMMAND` replaces it; it is split into words with POSIX-style quoting and no shell, like `GIT_SSH_COMMAND` but identical on Windows. Options in it come before Beamtalk's own and win.
- **Remote program:** `beamtalk` (`beamtalk-mcp` for MCP) as found on the remote non-interactive `PATH`. `--remote-command <path>` or `BEAMTALK_REMOTE_COMMAND` names it explicitly. A leading `~/` is expanded to the remote `$HOME`; `~user/` is rejected.

```bash
beamtalk repl ssh://devbox/api --remote-command '~/.cargo/bin/beamtalk'
export BEAMTALK_REMOTE_COMMAND=/opt/beamtalk/bin/beamtalk
```

A non-interactive ssh login often has not read the files that set your `PATH` (a version manager's shim, `~/.cargo/bin`). On a GitHub runner, neither OTP nor `beamtalk` was found that way. If you see exit status 127, use `--remote-command` with a full path, or set `PATH` in a file the non-interactive shell reads (for bash, `~/.bashrc` above its "return if not interactive" line, or `~/.ssh/environment` where `PermitUserEnvironment` allows it).

#### `erl` or `erlc` was not found over ssh

Erlang can be installed and still be missing from the remote login's `PATH`. zsh reads `~/.zshrc` only in interactive shells, and bash's `~/.bashrc` usually stops at an "if not interactive" line, so a non-interactive `ssh host cmd` finds `beamtalk` (named by `--remote-command`) but not `erl`. The error names the program and the `PATH` it searched:

```
`erl` was not found on PATH.
PATH searched: /Users/me/dist/bin:/usr/bin:/bin:/usr/sbin:/sbin
This is a non-interactive ssh login: it does not read ~/.zshrc (or the part of ~/.bashrc after its interactive check). Set PATH in ~/.zshenv (zsh) or at the top of ~/.bashrc (bash). See docs/development/remote-access.md.
```

Fix it on the remote host: put the `PATH` line that reaches your Erlang (the version manager's shims, or its `bin`) in `~/.zshenv` for zsh, or above the interactive check at the top of `~/.bashrc` for bash. Check with `ssh devbox 'command -v erl erlc'`. The same hint appears when a package dependency fails to compile for this reason (the warning lists the cause under the failure).

### Login scripts must not print to stdout

MCP speaks over ssh's stdout. Anything the remote login writes there (`echo` in `.bashrc` or `.profile`, a banner script) reaches the MCP host before the first message. Output without a trailing newline corrupts the `initialize` reply. This is the same rule git and rsync impose: send such output to stderr, or only when the shell is interactive.

`beamtalk-mcp --remote` watches for this until the server's first message starts (a `{` at the start of a line):

- **A whole line** of output (`echo hello`, ending in a newline) is skipped, with a `Warning: skipped a line the remote login printed to stdout: "hello\n"` on stderr, and the connection goes on.
- **Output with no trailing newline** (`printf hello`) is glued to the front of the server's first message, which can then not be read. `beamtalk-mcp` stops `ssh` at once and exits with status 1, printing the first bytes seen (escaped and cut at 64 characters), the likely culprits (`~/.zshenv`, `~/.zprofile`, `~/.bashrc`, `~/.profile`, an ssh banner script) and a link to this section:

  ```text
  Error: the remote login printed to stdout without a trailing newline, in front of the server's first message, which can no longer be read.
    First bytes seen: "hello{\"jsonrpc\":\"2.0\", ..."
  ```

- **Output with no trailing newline and no message after it** for 10 seconds gets the same error, instead of a hang. A remote that has printed nothing is never failed: a slow `--start` just waits.

The error goes to stderr (Claude Code and other MCP hosts show a failed server's stderr), and a client that has sent `initialize` also gets it as the JSON-RPC error reply to that request, for hosts that hide stderr. Fix the remote login script as above; `ssh host true` printing anything shows the problem.

### Exit statuses

The command exits with ssh's status, and adds a hint after ssh's own message for two of them:

| Status | Meaning |
|---|---|
| 127 | The remote program was not found: see `--remote-command` above. |
| 255 | ssh itself failed (connection, host key, authentication). Also what ssh returns after Ctrl-C under `-T`, so no hint is printed after an interrupt. |
| 2 | The address was rejected before ssh started. |

### When the link drops

The local side sends keepalives every 15 seconds and notices a dead link in under a minute. The remote side notices only when sshd does. After a silent drop (cable pulled, laptop asleep) the remote REPL keeps running until sshd's keepalive gives up: set `ClientAliveInterval` (and `ClientAliveCountMax`) in `sshd_config` to bound it, otherwise TCP keepalive ends it after about two hours. Killing the local `ssh` process ends the remote REPL in about 1.5 seconds. The workspace itself is a detached node and keeps running, as it does when any client exits.

### Pinning a key to one project

In the host's `authorized_keys`, `restrict,command=…` fixes what a key runs:

```text
restrict,command="beamtalk-mcp -C api --start" ssh-ed25519 AAAA... agent@laptop
```

This stops the key being used for a shell, a port forward or a different project. It pins **which project a key reaches, not what the session may do**: the MCP session it opens can still evaluate code, including `Erlang os cmd:`. It narrows the door, not the room. Give such a key only to someone you would give a shell. One account is one person; teams use the Phoenix front ([ADR 0091](../ADR/0091-remote-workspace-access-phoenix-authenticated-front.md)).

### VS Code

Use [VS Code Remote-SSH](https://code.visualstudio.com/docs/remote/ssh) for editor use. The editor server, the Beamtalk extension and the language server then run on the host and reach the workspace on its loopback; nothing here is needed. A local VS Code or language server against a remote workspace is not supported yet (see Future Work in the ADR).

### What has been verified

The REPL and MCP over `ssh://` have been checked from Linux, macOS and Windows clients (Windows with its own OpenSSH client, in a pseudo-console as Windows Terminal uses), and VS Code Remote-SSH with the Beamtalk extension from macOS ([evidence](../ADR/0165-ssh-wire-check-evidence.md)). The Windows check ran on Windows Server 2022; Windows 10 and 11 themselves and the legacy console have not been checked. Remote hosts whose login shell is not POSIX-compatible (`cmd.exe`, PowerShell) are not supported.

## Fallback: a manual SSH tunnel

If you cannot run Beamtalk's `ssh://` (for example a tool that only speaks the WebSocket), forward the port, but do not copy the cookie off the host. Attach from a shell **on the host**, where the cookie file is already readable:

```bash
# On the host (default localhost binding; pin the port, since the default is OS-assigned):
beamtalk repl --port 49152

# On your machine, forward the port:
ssh -L 49152:127.0.0.1:49152 user@remote-host
```

A client on your machine would need the workspace cookie to authenticate, and that cookie is the Erlang distribution cookie, so copying it elsewhere widens who can run code as the workspace owner. Prefer `beamtalk workspace attach ssh://remote-host/<name>`, which runs `attach` on the host. A tunnel is only useful when the other end is a WebSocket client you control that holds its own copy of the cookie; treat that copy like an SSH private key.

### Tailscale (Recommended for Teams)

[Tailscale](https://tailscale.com/) provides a zero-config WireGuard mesh VPN. The `--bind tailscale` flag auto-detects your Tailscale IPv4 address:

```bash
# Bind to Tailscale overlay network:
beamtalk repl --bind tailscale --confirm-network

# The REPL is now reachable by any peer on your Tailscale network
# (add --port to pin the port; the default is OS-assigned).
```

**Prerequisites:**
- Tailscale installed and running: `tailscale status`
- The `tailscale ip -4` command must return a valid IPv4 address

### Custom IP Address

Bind to a specific network interface:

```bash
# Bind to a specific IP:
beamtalk repl --bind 192.168.1.5 --confirm-network

# Bind to all interfaces (use with caution):
beamtalk repl --bind 0.0.0.0 --confirm-network
```

### Safety Warning

Non-loopback binding requires `--confirm-network` to acknowledge the security implications:

```bash
# This will ERROR without --confirm-network:
beamtalk repl --bind 0.0.0.0
# ⚠️  Binding to 0.0.0.0 exposes the workspace to the network.
#    Use --confirm-network to proceed, or use --bind tailscale for secure remote access.

# Acknowledge the risk:
beamtalk repl --bind 0.0.0.0 --confirm-network
```

## Reverse Proxy Setup

For production or shared environments, a reverse proxy can provide TLS termination and access control in front of the REPL WebSocket server.

### Caddy (Recommended)

[Caddy](https://caddyserver.com/) provides automatic HTTPS with minimal configuration.

```
# Caddyfile
repl.example.com {
    reverse_proxy localhost:49152
}
```

Caddy automatically provisions TLS certificates via Let's Encrypt. For WebSocket support, no additional configuration is needed — Caddy handles `Upgrade: websocket` headers automatically.

**With Tailscale:**

```
# Caddyfile — bind Caddy to Tailscale interface
repl.example.com {
    bind 100.64.x.x
    reverse_proxy localhost:49152
}
```

### nginx

```nginx
server {
    listen 443 ssl;
    server_name repl.example.com;

    ssl_certificate     /path/to/cert.pem;
    ssl_certificate_key /path/to/key.pem;

    location /ws {
        proxy_pass http://127.0.0.1:49152;
        proxy_http_version 1.1;
        proxy_set_header Upgrade $http_upgrade;
        proxy_set_header Connection "upgrade";
        proxy_set_header Host $host;
        proxy_set_header X-Real-IP $remote_addr;
        proxy_read_timeout 3600s;
        proxy_send_timeout 3600s;
    }
}
```

The WebSocket handler refuses any `Host` or `Origin` name that is not loopback
or the bound IP, to block DNS rebinding (ADR 0020). A proxy that forwards
`Host $host` — or a client that dials a name such as a Tailscale MagicDNS host —
must be listed, or the upgrade gets `403`:

```bash
# Comma-separated hostnames, no ports; matched case-insensitively against both
# the Host and Origin headers. Set it in the environment of the workspace node.
export BEAMTALK_WS_ALLOWED_HOSTS=repl.example.com,mybox.tailnet-1234.ts.net
```

The same list can be set as the `beamtalk_workspace` application env
`ws_allowed_hosts`. Cookie authentication still applies; the list only widens
which names pass the rebinding check. Alternatively, have the proxy send
`proxy_set_header Host 127.0.0.1:49152;` and forward no `Origin`.

**Connection caps:** unauthenticated and authenticated WebSockets have separate
budgets. At most 32 sockets may be waiting to authenticate (`beamtalk_workspace`
app env `ws_max_preauth_connections`); when that budget is full, a new socket
takes the slot of the oldest unauthenticated one, which is closed with code
1013, so idle unauthenticated sockets cannot lock a client out. A socket whose
auth message the server has already received is still admitted, even if its
slot was taken meanwhile; only a flood of new sockets faster than a client's
round trip can close it before its auth arrives. At most 256
sockets may be authenticated (`ws_max_connections`); one more is closed with
code 1013 right after it authenticates. If the REPL server restarts, its open
WebSockets are closed with code 1012 and clients reconnect. A name in
`BEAMTALK_WS_ALLOWED_HOSTS` that is not valid Unicode is ignored.

**Important nginx notes:**
- `proxy_http_version 1.1` is required for WebSocket upgrade
- `proxy_read_timeout` / `proxy_send_timeout` should be set high to avoid premature disconnects during long evaluations
- The `Upgrade` and `Connection` headers must be forwarded for WebSocket connections

## Security Considerations

- **`ssh://`** keeps the cookie on the host and adds no listener; it is the preferred remote path.
- **Cookie authentication** is always active regardless of bind address. The WebSocket connection requires a valid cookie handshake before any REPL operations (see [ADR 0020](../ADR/0020-connection-security.md)).
- **Localhost binding** (`127.0.0.1`, the default) limits the attack surface to local processes only.
- **Tailscale binding** is preferred over other network binding because traffic is encrypted and authenticated by the Tailscale mesh.
- **All-interfaces binding** (`0.0.0.0`) should only be used behind a firewall or reverse proxy. The `--confirm-network` flag is required to prevent accidental exposure.
- Consider **TLS termination** via a reverse proxy (Caddy, nginx) for any non-Tailscale remote access.
