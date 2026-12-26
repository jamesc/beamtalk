# ADR 0165 Evidence: Wire-Checking the SSH Remote Run by Hand

This file holds the phase 0 results behind [ADR 0165](0165-ssh-transport-for-remote-workspaces.md) (BT-6549). It is a snapshot. It is not kept up to date. The checks that phase 0 left open were run later: macOS and VS Code Remote-SSH on 2026-12-21 ([§8](#8-macos-client-and-vs-code-remote-ssh-2026-12-21)) and Windows on 2026-12-26 ([§9](#9-windows-client-2026-12-26)).

Phase 0 runs today's tools by hand over the system `ssh`, before any `ssh://` code exists, to check the behaviours the ADR marked *(to confirm in phase 0)*. Because `-C` does not exist yet (phase 1), the remote command is `cd proj && beamtalk …`, as the issue specifies.

## Summary

Every item that could run on Linux behaved as the ADR expects. **No result contradicts the Decision**, so the Decision is unchanged apart from two things: the *(to confirm in phase 0)* markers now point here, and the Ctrl-C sentence names the mechanism that was observed (the remote pty turns the byte into `SIGINT`) instead of "a byte to the REPL's interrupt handler".

| Item | Result | ADR |
|---|---|---|
| Ctrl-C under `ssh -t` during a long eval | Interrupted at once; the REPL keeps working | Confirmed |
| Link drop, REPL: local `ssh` killed | Remote REPL killed by `SIGHUP` (default action) in 1.4–1.8 s | Confirmed |
| Link drop, REPL: network silently dropped | Local `ssh` exits 255 after ~57 s. The remote REPL exits only when sshd notices: 15 s with `ClientAliveInterval=5`, still running after 100 s with sshd's defaults | Confirmed (as the ADR says, the remote side depends on sshd) |
| MCP over `ssh -T -o BatchMode=yes`, tool call | `initialize` and `evaluate` (`3 + 4` → `7`) work, with a Python client and with the TypeScript MCP SDK client | Confirmed |
| Kill the MCP link | `beamtalk-mcp` exits within ~1.5 s, the workspace keeps running | Confirmed |
| `ssh` returns after `--start` | `ssh` returned 0.01 s after stdin EOF, in a run where `--start` had just started the workspace | Confirmed |
| Noisy login script | A newline-terminated line is skipped by the MCP SDK (an `onerror`, then normal operation); output with no newline merges with the `initialize` response and the host times out | Not in the Decision; recorded for the phase 4 docs |
| `beamtalk` not on the remote `PATH` | Exit 127, `bash: line 1: beamtalk-mcp: command not found` (dash: `sh: 1: beamtalk-mcp: not found`) | Confirmed |
| Unknown host key under `BatchMode=yes` | Exit 255, `Host key verification failed.` | Confirmed |
| VS Code Remote-SSH | Language server and workspace features work, no difference from a local window seen | Confirmed ([§8](#8-macos-client-and-vs-code-remote-ssh-2026-12-21)) |
| macOS client | REPL, Ctrl-C, closing the window, MCP in Claude Code and the noisy login behave as on Linux; a network drop was not repeated | Confirmed ([§8](#8-macos-client-and-vs-code-remote-ssh-2026-12-21)) |
| Windows client (Windows OpenSSH), including Ctrl-C | REPL, Ctrl-C, closing the terminal and MCP work in a pseudo-console; a dropped link gave status 4294967295 and no hint, now 255 with the hint. The legacy console was not covered | Confirmed after that fix ([§9](#9-windows-client-2026-12-26)) |
| Phase 3: Ctrl-C reaching `ssh` while `beamtalk` waits | Under `-t`, Ctrl-C reaches the remote program as `SIGINT` and `beamtalk` exits with ssh's 130; under `-T`, the local ssh ends (255) and `beamtalk` exits 255 with no hint; a `SIGINT` to the parent alone leaves it waiting | Confirmed on Linux ([§6](#6-phase-3-ctrl-c-while-the-parent-waits)) |
| Phase 3: the Windows ssh child | Run on Windows: ssh gets the terminal or the MCP client's pipes, and its status is passed on | Confirmed ([§7](#7-phase-3-the-windows-child), [§9](#9-windows-client-2026-12-26)) |

## Setup

- **Client and host:** the same Linux container (Ubuntu, kernel 6.18), `ssh localhost`. OpenSSH 9.6p1 (`OpenSSH_9.6p1 Ubuntu-3ubuntu13.20, OpenSSL 3.0.13`), client and server.
- **sshd:** three instances, all with key-only login for the test user (login shell `bash`):
  - port 22 and port 2222: the distribution's defaults (`ClientAliveInterval 0`, `TCPKeepAlive yes`; the kernel's `tcp_keepalive_time` is 7200 s);
  - port 2223: `-o ClientAliveInterval=5 -o ClientAliveCountMax=2`.
- **Beamtalk:** `beamtalk 0.10.0-edge+1a744a3 (2026-12-20)`, installed in `/usr/local/bin`, which is on the non-interactive `PATH` of an ssh login. Erlang/OTP 28.5.
- **Project:** a fresh `beamtalk new proj` in `~/wc/proj` on the host.
- **Client side flags:** every run used `-o BatchMode=yes -o ServerAliveInterval=15`, as the ADR's argv does, plus `-t` (REPL) or `-T` (MCP).
- **Drivers:** small Python scripts. The REPL runs were driven through a pty (`pty.fork`), so `ssh` saw a terminal on stdin exactly as it does under a person. The MCP runs used a line-oriented JSON-RPC client (`initialize`, `notifications/initialized`, `tools/list`, `tools/call evaluate`), and then the TypeScript MCP SDK's own `StdioClientTransport` and `Client` (`@modelcontextprotocol/sdk` 1.17.0, the client library MCP hosts such as Claude Code are built on). A silent network drop was made with `iptables -I INPUT -i lo -p tcp --dport P -j DROP` plus the same rule on `--sport P`, for the port of the sshd under test.

## Results

### 1. Ctrl-C during a long evaluation under `ssh -t`

```text
ssh -t -o BatchMode=yes -o ServerAliveInterval=15 localhost 'cd wc/proj && beamtalk repl'
> 3 + 4
7
> Timer sleep: 30000
^CInterrupted                      ← sent 3 s into the 30 s sleep; printed at once
> 6 * 7
42
> ^C                               ← at the idle prompt: a new line, no exit
> 1 + 1
2
> ^D
Goodbye!
Connection to localhost closed.    ← ssh exit 0
```

The mechanism, observed rather than assumed:

- `ssh -t` puts the local terminal in raw mode: after connecting, the local pty had `ISIG` and `ICANON` off. So the local Ctrl-C reaches neither the local `ssh` nor any local parent as a signal; it is sent as the byte `0x03`.
- During an evaluation, the remote REPL is not reading the line (rustyline is not in raw mode), so the remote pty's line discipline turns the byte into `SIGINT` for the remote foreground process group. `strace -p <remote repl> -e signal=SIGINT` showed `--- SIGINT {si_signo=SIGINT, si_code=SI_KERNEL} ---` at the Ctrl-C, and the REPL's existing `SIGINT` flag (`commands/util::sigint_flag`) cancelled the evaluation.
- At the idle prompt, rustyline has the remote pty in raw mode and reads `0x03` itself (`ReadlineError::Interrupted`); no signal was delivered, and the REPL printed a new line.

So the ADR's expectation holds. Its wording, "Ctrl-C travels as a byte to the remote REPL's own interrupt handler", is right about the local side; on the remote side the byte becomes `SIGINT` during an evaluation and is read as a key at the prompt. The ADR sentence now says that.

### 2. Dropping the REPL's link

The remote REPL's pid was taken with `pgrep`, the link was dropped, and both the local `ssh` and the remote `beamtalk repl` were polled every 0.2 s.

| How the link dropped | REPL state | Local `ssh` exits | Remote `beamtalk repl` exits |
|---|---|---|---|
| Local `ssh` killed with `SIGKILL` (sshd sees the TCP close) | idle prompt | at once (killed) | 1.8 s |
| Local `ssh` killed with `SIGKILL` | in `Timer sleep: 600000` | at once (killed) | 1.4 s |
| `iptables` drop, sshd with `ClientAliveInterval=5`, `ClientAliveCountMax=2` | idle prompt | 57.7 s, status 255 | 15.0 s |
| `iptables` drop, sshd defaults | idle prompt | 57.3 s, status 255 | still running at 100 s |

- **How the REPL exits.** In the last row, `strace -p <remote repl> -e signal=all` was attached and the sshd session process was then killed, which closes the pty: strace printed `+++ killed by SIGHUP +++`. The REPL installs no `SIGHUP` handler, and the default action ends it, as the ADR expects. It does not say goodbye to the workspace; the workspace was still running after every row above (`beamtalk workspace list`).
- **The local side.** `ServerAliveInterval=15` with ssh's default `ServerAliveCountMax=3` ended the local `ssh` in 57–59 s across four runs (this one and the MCP runs below): "under a minute", as the ADR says, but only just. A shorter bound would need a smaller interval or `ServerAliveCountMax`.
- **The remote side** follows sshd's own configuration, as the ADR says. With sshd's defaults, the remote REPL stays until TCP keepalive gives up (7200 s plus the probes, about 2 h 11 min, with Linux's defaults); it was not waited out. The phase 4 docs should tell host administrators that `ClientAliveInterval` bounds how long an orphaned REPL or `beamtalk-mcp` lingers.

### 3. MCP over `ssh -T -o BatchMode=yes`, and killing that link

The MCP host's command line was the one from the issue:

```text
ssh -T -o BatchMode=yes -o ServerAliveInterval=15 localhost 'cd wc/proj && beamtalk-mcp --start'
```

| Run | `initialize` | `tools/call evaluate {"code":"3 + 4"}` | End | `ssh` returned | Remote `beamtalk-mcp` | Workspace |
|---|---|---|---|---|---|---|
| Workspace stopped first, so `--start` starts it | 1.7 s | `{"content":[{"type":"text","text":"7"}],"isError":false}` | stdin closed (EOF) | 0.01 s after EOF, status 0 | gone at once | running |
| Workspace already running | 0.2 s | same | local `ssh` killed (`SIGKILL`) | — | gone within 1.7 s | running |
| Workspace stopped first, so `--start` starts it | 1.6 s | same | local `ssh` killed (`SIGKILL`) | — | gone within 1.2 s | running |
| TypeScript MCP SDK client (`StdioClientTransport`, `Client.callTool`) | 247 ms | same | `client.close()` | — | — | running |
| `iptables` drop, sshd with `ClientAliveInterval=5` | — | — | — | 58.7 s, status 255 | gone after 16.0 s | running |
| `iptables` drop, sshd defaults | — | — | — | 58.7 s, status 255 | still running at 100 s (then killed by hand) | running |

- **`ssh` returns after `--start`.** In the first row the workspace was started by this very `beamtalk-mcp --start`, and `ssh` still returned 10 ms after its stdin closed, so the detached node holds none of the session's file descriptors. Its open pipes were checked: apart from `/dev/null` and its log file, every pipe it held was shared only with its own `beamtalk-compiler-port` child. The node had parent pid 1 and a session of its own.
- **The workspace survives** every way the link ended, as it does after a local client exits.
- **`beamtalk-mcp` exits when its stdin closes**, and on a killed link sshd closes it within about a second. On a silent drop it lingers exactly as the REPL does, for as long as sshd takes to notice.

### 4. A login script that prints to stdout

A non-interactive ssh login with `bash` sources `~/.bashrc`, so a line was put at its top (before any interactive-only guard), and the MCP run repeated.

| Login script output | Line-oriented strict client | TypeScript MCP SDK client |
|---|---|---|
| `echo "Welcome to devbox"` (ends in a newline) | Fails: the first line read is `Welcome to devbox`, not JSON | `onerror` with `SyntaxError: Unexpected token 'W', "Welcome to"... is not valid JSON`, then skips the line; `initialize` and the tool call succeed |
| `printf 'Welcome to devbox'` (no newline) | Fails | `onerror` with the same `SyntaxError`; the noise and the `initialize` response are one line, so the response is lost and `connect` fails after its timeout: `McpError: MCP error -32001: Request timed out` (15 s in this run) |

The SDK's `processReadBuffer` catches a parse error per line, reports it through `onerror` and carries on (`dist/esm/client/stdio.js`, 1.17.0), which is why the first case survives. How a particular host shows the `onerror` (Claude Code's own log or UI) was not observed. A login script that writes to stdout is therefore a hazard with two faces: harmless-looking noise when it ends in a newline, and a hang until the host's request timeout when it does not. The ADR already plans to document the stdout-clean login requirement in phase 4; this is the failure that text should describe. The REPL is unaffected in practice (the noise is printed before the banner).

### 5. Exit statuses 127 and 255

```text
# remote PATH without beamtalk (export PATH=/usr/bin:/bin at the top of ~/.bashrc)
$ ssh -T -o BatchMode=yes localhost 'cd wc/proj && beamtalk-mcp --start'
bash: line 1: beamtalk-mcp: command not found
exit=127
$ ssh -T -o BatchMode=yes localhost "beamtalk-mcp -C 'wc/proj' --start"     # the ADR's future shape
bash: line 1: beamtalk-mcp: command not found
exit=127
$ ssh -T -o BatchMode=yes localhost 'cd wc/proj && beamtalk repl'
bash: line 1: beamtalk: command not found
exit=127
# the same with a user whose login shell is /bin/sh (dash)
sh: 1: beamtalk-mcp: not found
exit=127

# unknown host key under BatchMode
$ ssh -T -o BatchMode=yes -o UserKnownHostsFile=/dev/null -o GlobalKnownHostsFile=/dev/null localhost '…'
Host key verification failed.
exit=255

# for comparison, other failures that are also 255
nobody@localhost: Permission denied (publickey,password).          exit=255
ssh: connect to host localhost port 2999: Connection refused      exit=255
$ ssh -T -o BatchMode=yes localhost 'exit 255'                     exit=255
```

- The 127 message depends on the remote login shell, so the phase 2 hint must key on the status alone, never on the text. The ADR already does.
- 255 is ssh's own failure for host keys, authentication and connections, which is what the ADR's hint says ("ssh to box failed"). A remote command that itself exits 255 is indistinguishable from it. Neither `beamtalk` nor `beamtalk-mcp` exits 255 today (no `exit(255)` or `halt(255)` in `beamtalk-cli`, `beamtalk-mcp` or the runtime), so the hint is not misleading for Beamtalk's own tools; a future change that made one of them exit 255 would make it so.
- A missing project directory (`cd wc/nope`) gives the shell's `No such file or directory` and exit 1. With `-C` (phase 1) this becomes Beamtalk's own error.

### 6. Phase 3: Ctrl-C while the parent waits

With the phase 3 code (`beamtalk_process::ssh_run`, BT-6552), on Linux, against a private `sshd` on localhost. The remote program was a script that traps `SIGINT`, prints `remote got SIGINT` and exits 130, named with `--remote-command`. A pty played the terminal and sent `^C` two seconds in:

```text
# stdin a terminal: ssh -t
$ beamtalk repl ssh://root@127.0.0.1:2299/x --remote-command …/slow.sh
remote running: -C x repl
^Cremote got SIGINT
Connection to 127.0.0.1 closed.
exit 130

# stdin a pipe inside the same terminal: ssh -T
remote running: -C x repl
^C
exit 255
```

Under `-t` the local terminal is in raw mode, so Ctrl-C travels as a byte and becomes `SIGINT` on the remote pty, as in §1; `beamtalk` passes ssh's 130 on. Under `-T` the terminal sends `SIGINT` to the local foreground process group: ssh dies (255) and `beamtalk`, which caught the signal, stays to exit with that status.

One change from the ADR's wording came out of this. The ADR said the parent *ignores* `SIGINT`. It catches it instead, with a handler that only records it, for two reasons. An ignored `SIGINT` is inherited across `exec` (and an ignored console Ctrl-C on Windows is inherited by a child created afterwards), so ignoring it before the spawn would stop Ctrl-C from ending `ssh`, and ignoring it after the spawn leaves a window. A caught signal is reset to the default in the child. And the record lets the parent drop the "ssh failed (exit 255)" hint after a Ctrl-C under `-T`, where 255 is the interrupt, not a connection failure; with the first version the hint appeared there.

`cli_ssh::sigint_to_the_parent_while_ssh_runs_does_not_end_it` pins the parent's part: a `SIGINT` to the parent alone, while a stand-in ssh that ignores it runs, does not end the parent, which then exits with the stand-in's 255 and prints no hint. It fails with the handler removed.

### 7. Phase 3: the Windows child

Phase 3 itself did not run it on Windows (no Windows host; the PR CI has no Windows leg for these crates); [§9](#9-windows-client-2026-12-26) did, later. What the code does there, checked in phase 3 by building and running clippy for `x86_64-pc-windows-gnu`:

- `ssh` is spawned with `Stdio::inherit()` set explicitly for all three handles (since BT-6655, `beamtalk-mcp` relays stdin and stdout through pipes instead, on every platform). `beamtalk-mcp` has cleared the inherit flag on its startup handles (BT-5376); `Stdio::inherit()` duplicates each into a fresh inheritable handle for this one child, so ssh gets the MCP client's pipes and nothing else does.
- The parent waits on the child and exits with its code; no `exec`.
- Ctrl-C: `SetConsoleCtrlHandler` registers a routine that records `CTRL_C_EVENT` / `CTRL_BREAK_EVENT` and returns `TRUE`, so the parent survives while the console delivers the event to ssh too. Handler routines are not inherited by a child (only the ignore attribute is, which is not set).

### 8. macOS client and VS Code Remote-SSH (2026-12-21)

Run by a maintainer, by the steps under H1 and H2 below, from macOS to `ssh://localhost` on the same Mac, with an edge build (2949d08) and the phase 3 commands (`beamtalk repl ssh://…`, `beamtalk-mcp --remote ssh://… --start`) in place of the hand-written ones.

| Step | Result |
|---|---|
| H1.1 REPL | Connects; Ctrl-C, Ctrl-D and the prompt behave as expected; the workspace still runs after the exit |
| H1.2 close the Terminal window | No `beamtalk repl` left on the host; the workspace keeps running |
| H1.3 network drop | Not repeated on macOS, and closed with the Linux result (§2). The local side's timing comes from ssh's own `ServerAliveInterval=15`, which Beamtalk sets the same everywhere, and macOS's client is OpenSSH too; the remote side depends on the host's `sshd`, not on the client. So no difference is expected |
| H1.4 MCP in Claude Code | `3 + 4` → `7` through the Beamtalk tool; after quitting Claude Code no `beamtalk-mcp` is left on the host, and the workspace keeps running |
| H1.5 noisy login (`~/.zshenv`) | `echo hello`: MCP connects. `printf hello` (no newline): Claude Code hung on connecting, with no message, as §4 predicts. `beamtalk-mcp --remote` has since learned to stop with an error instead (BT-6620) |
| H2 VS Code Remote-SSH | With the Beamtalk extension installed on the remote side (from a checkout), the language server and the workspace features work; no difference from a local window was seen |

One setup snag: a non-interactive zsh login does not read `~/.zshrc`, so `erl` and `erlc` from a version manager were not on `PATH`, and the first start failed with "Is Erlang/OTP installed?". Putting the version manager's shims on `PATH` in `~/.zshenv` fixed it, and the error now names the cause (BT-6617).

### 9. Windows client (2026-12-26)

Run by a script on a GitHub-hosted `windows-2022` runner (BT-6621), from a temporary branch that was not merged.

- **Client:** Windows Server 2022 (10.0.20348), Windows' own OpenSSH client (`OpenSSH_for_Windows_9.5p2`), no Erlang/OTP set up for it. The first full run used the released `beamtalk.exe` and `beamtalk-mcp.exe` (nightly ab4c309); the second used a build with the fix below.
- **Terminal:** a pseudo-console (ConPTY), the layer Windows Terminal is built on. The script wrote the keys into it and read what it drew. "Closing the window" is `ClosePseudoConsole`, which is what a terminal calls when its window or tab closes.
- **Host:** Ubuntu 24.04 in WSL 1 on the same runner, with its own `sshd` (OpenSSH 9.6p1), Erlang/OTP 28.5 and the Linux nightly of the same commit.
- **MCP client:** a line-oriented JSON-RPC client over pipes, as in §3.

| Check | Result |
|---|---|
| Ctrl-C 3 s into `Timer sleep: 30000` | `Interrupted` within 0.1 s; `6 * 7` → `42` afterwards |
| Ctrl-C at the prompt | No exit; the prompt goes on working |
| Ctrl-D | `Goodbye!`, exit status 0 |
| Line editing | Up recalls the last line, Left moves the cursor (`12`, Left, `5` gives `152`), Backspace deletes, `é` and `✓` arrive intact |
| Colour | The REPL's colour codes reach the terminal |
| Close the terminal, at the prompt and during an evaluation | The remote REPL is gone at the first look (0.1 s), no local `ssh.exe` or `beamtalk.exe` stays, and the workspace keeps running |
| `beamtalk-mcp --remote … --start`, workspace stopped | `initialize` after 1.6 s, `evaluate` `3 + 4` → `7` |
| The MCP client closes its pipes | `beamtalk-mcp` exits 0 at once |
| The MCP client kills `beamtalk-mcp`, or dies itself | Nothing hangs: no local `ssh.exe` or `beamtalk-mcp.exe` and no remote `beamtalk-mcp` stays, and the workspace keeps running |
| Exit status 127 (no such remote program) | Status 127 and the hint, for the REPL and for MCP |
| Exit status 255 (connection refused; unknown host key under `BatchMode`) | Status 255 and the hint |
| Ctrl-C under `-T` (stdin a pipe) | `ssh` and `beamtalk` end in 0.1 s with no hint, as on Linux (§6) |
| The server side of the connection is killed | **Bug:** status 4294967295 and no hint, for the REPL and for MCP. Fixed: status 255 and the hint |

The same REPL steps with a hand-written `ssh -t host 'beamtalk -C … repl'` gave the same results.

**The bug.** When the connection ends without a remote exit status, ssh exits with `-1`. Unix cuts an exit status to 8 bits, so everything else sees 255. The Windows client hands over the whole value, so `beamtalk` missed the hint for 255 and exited with 4294967295 itself. Ctrl-C under `-T` ended with the same number. `ssh_run` now reads `-1` as 255; `a_dropped_connection_status_is_255_and_others_are_kept` pins that on every platform and `a_dropped_connection_is_255_on_windows` with a real child process on Windows.

**Not covered:**

- the legacy console (`conhost` with its own window), and how the REPL looks to a person, in it or in Windows Terminal: the script checked the text and the codes, not the picture;
- Windows 10 and 11 themselves (the runner is Server 2022), and a host across a real network: the host was on the same machine, so a silent network drop was not tried. Its timing comes from `ServerAliveInterval`, as in §2.

## The steps for a person (H1–H3)

These were written in phase 0 for machines the agent did not have. H1 and H2 were run on 2026-12-21 (§8), except H1.3, and H3 by a script on 2026-12-26 (§9), on Windows Server 2022: Windows 10 and 11 themselves and the legacy console were not covered. They stay here for anyone who repeats them: against a Linux host that has `beamtalk` on its non-interactive `PATH` and a project at `~/src/proj` (`beamtalk new proj`).

### H1. macOS client

From macOS Terminal (and iTerm2 if available), with the system `/usr/bin/ssh`:

1. `ssh -t -o ServerAliveInterval=15 host 'cd src/proj && beamtalk repl'`. Evaluate `Timer sleep: 30000`, press Ctrl-C after a few seconds: expect `Interrupted` at once and a working prompt (`6 * 7` → `42`). Press Ctrl-C at the empty prompt: expect a new line, no exit. Exit with Ctrl-D: expect `Goodbye!` and ssh status 0.
2. Repeat 1, and instead of exiting, close the Terminal window. On the host, `pgrep -lf 'beamtalk repl'` should show nothing within a few seconds (over ssh, write `ssh host "pgrep -lf 'beamtalk repl'"`: with single quotes only, the local shell strips them and `pgrep` matches every `beamtalk` process; and macOS's `pgrep -a` also lists the process's ancestors); `beamtalk workspace list` should still show the workspace running.
3. *(Closed with the Linux result, §2; see §8.)* Repeat 1, and turn Wi-Fi off. Record how long the local ssh takes to exit (expect under a minute) and, from another route to the host, how long the remote `beamtalk repl` lingers (depends on the host's sshd `ClientAliveInterval`).
4. In Claude Code on the Mac, add to the project's `.mcp.json`:
   `{ "mcpServers": { "beamtalk": { "command": "ssh", "args": ["-T", "-o", "BatchMode=yes", "-o", "ServerAliveInterval=15", "host", "cd src/proj && beamtalk-mcp --start"] } } }`.
   Ask it to evaluate `3 + 4` with the beamtalk tool: expect `7`. Quit Claude Code: on the host, `beamtalk-mcp` should be gone and the workspace still running.
5. Repeat 4 with `echo hello` and then with `printf hello` at the top of the host's `~/.bashrc`. Record what Claude Code shows in each case (`claude --debug` or `/mcp`); expect the first to work and the second to fail to connect after the host's timeout.

### H2. VS Code Remote-SSH

1. On the Mac (or any desktop), install VS Code and the Remote-SSH extension. Connect to `host` and open `~/src/proj`.
2. In the remote window, install the Beamtalk extension (it installs on the remote side, "Install in SSH: host"). Confirm the extension finds `beamtalk-lsp` on the host (the Output panel, "Beamtalk Language Server").
3. Open `src/*.bt`: expect diagnostics, hover and go-to-definition. Start the workspace from the extension (or `beamtalk repl` in the remote terminal) and use the extension's workspace features (evaluate a selection, the workspace views).
4. Record anything that works differently from a local window. The ADR expects no change to the extension or the language server, because both run on the host.

### H3. Windows client

From Windows 10/11 with the built-in OpenSSH client, in Windows Terminal and then in the legacy console (`conhost`):

1. `ssh -t -o ServerAliveInterval=15 host "cd src/proj && beamtalk repl"` (double quotes, as `cmd.exe` and PowerShell pass them). Repeat the steps of H1.1: Ctrl-C during `Timer sleep: 30000` interrupts and leaves the REPL running; Ctrl-C at the prompt does not exit; Ctrl-D exits. Check that line editing (arrows, history) and colour work.
2. Close the terminal window and check on the host that `beamtalk repl` is gone and the workspace runs.

## Leftovers

- The legacy Windows console (`conhost` with its own window), and how the REPL looks to a person on Windows, were not checked, nor were Windows 10 and 11 themselves (§9).
- The silent-drop rows with sshd's defaults were not waited out (about 2 h 11 min by the kernel's keepalive). They show only that the remote processes outlive the 100 s observed.
- A REPL or `beamtalk-mcp` orphaned by a silent drop holds its workspace connection until sshd notices. Whether such a connection keeps the workspace from reaching its idle timeout was not checked.
