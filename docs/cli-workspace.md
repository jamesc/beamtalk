# `beamtalk workspace`

Generated from the clap help of the `beamtalk` binary by `scripts/gen_cli_reference.py`;
`just check-cli-reference` fails when this page is out of date. Regenerate with
`just gen-cli-reference`. Workspace state lives under `BEAMTALK_HOME` (default `~/.beamtalk`);
see [environment-variables](development/environment-variables.md).

## `beamtalk workspace`

```text
Manage workspaces (list, stop, status, attach, transcript, logs, create, prune)

Usage: beamtalk workspace [OPTIONS] <COMMAND>

Commands:
  list        List all workspaces
  stop        Stop a running workspace
  status      Show detailed workspace status
  attach      Attach a REPL to a running workspace (without starting one)
  transcript  Stream Transcript output from a running workspace
  logs        View workspace log files
  start       Start (or reuse) this project's workspace and report where it listens
  create      Create a new named workspace
  prune       Delete on-disk state for stopped and stale workspaces
  help        Print this message or the help of the given subcommand(s)

Options:
  -v, --verbose...  Increase logging verbosity (-v: debug, -vv+: trace)
  -h, --help        Print help
```

## `beamtalk workspace list`

```text
List all workspaces

Usage: beamtalk workspace list [OPTIONS]

Options:
      --format <FORMAT>
          Output format (`text` or `json` for machine-readable consumption)
          
          [default: text]

  -v, --verbose...
          Increase logging verbosity (-v: debug, -vv+: trace)

      --status <STATUS>
          Only show workspaces with this status (`running`, `starting`, `stopped`, `stale` or `unresponsive`)

          Possible values:
          - running:      The workspace BEAM node is alive and reachable
          - starting:     The node is starting: its application is not up yet
          - stopped:      The workspace has no running BEAM node
          - stale:        The node exited without `workspace stop` (killed or crashed); `prune` removes it
          - unresponsive: The node's process is alive but not answering; `stop --force` kills it

      --project <PROJECT>
          Only show workspaces whose project path or ID contains this substring (case-insensitive). A path to an existing directory, such as `.`, names the project that contains it: the nearest enclosing directory with a `beamtalk.toml` or `.beamtalk`, else the directory itself

      --nested
          With a directory `--project`, also match every project at or below that directory, not only the project that contains it

  -h, --help
          Print help (see a summary with '-h')
```

## `beamtalk workspace stop`

```text
Stop a running workspace

Lists the edits that `Workspace flush` has not written to your files, and where their text is. In a terminal it then asks before it stops the workspace, unless `--force` is given.

Usage: beamtalk workspace stop [OPTIONS] [NAME]

Arguments:
  [NAME]
          Workspace name or ID to stop (default: current project's workspace)

Options:
      --force
          Force stop without graceful shutdown

  -v, --verbose...
          Increase logging verbosity (-v: debug, -vv+: trace)

  -h, --help
          Print help (see a summary with '-h')
```

## `beamtalk workspace status`

```text
Show detailed workspace status

Usage: beamtalk workspace status [OPTIONS] [NAME]

Arguments:
  [NAME]  Workspace name or ID (default: current project's workspace)

Options:
  -v, --verbose...  Increase logging verbosity (-v: debug, -vv+: trace)
  -h, --help        Print help
```

## `beamtalk workspace attach`

```text
Attach a REPL to a running workspace (without starting one)

Usage: beamtalk workspace attach [OPTIONS] [NAME]

Arguments:
  [NAME]  Workspace name or ID (default: current project's workspace), or `ssh://[user@]host[:port]/<name-or-id>` to attach to a workspace on another host over the system `ssh` (ADR 0165)

Options:
      --port <PORT>            Connect to a workspace at an explicit localhost port
  -v, --verbose...             Increase logging verbosity (-v: debug, -vv+: trace)
      --cookie <COOKIE>        Erlang cookie for authentication (required with --port)
      --session <ID>           Join an existing session instead of starting a new one: this shell shares the session's bindings and eval queue, and the session ends when its last shell disconnects. Session ids are listed by `beamtalk workspace status`
      --no-color               Disable colored output (also respects `NO_COLOR` environment variable)
      --remote-command <PATH>  The remote `beamtalk` program for an `ssh://` name (default: `beamtalk` on the remote PATH, or `BEAMTALK_REMOTE_COMMAND`)
  -h, --help                   Print help

Bindings: this shell has its own session, so `x := ...` stays here. To share a value with other shells, use `Workspace bind: x as: #name`.
```

## `beamtalk workspace transcript`

```text
Stream Transcript output from a running workspace

Usage: beamtalk workspace transcript [OPTIONS] [NAME]

Arguments:
  [NAME]  Workspace name or ID (default: current project's workspace)

Options:
      --recent <RECENT>  Display last N entries from ring buffer on connect
  -v, --verbose...       Increase logging verbosity (-v: debug, -vv+: trace)
  -h, --help             Print help
```

## `beamtalk workspace logs`

```text
View workspace log files

Shows the most recent workspace's log file. Defaults to the last 50 lines. Use `--follow` to stream new lines, `--level` to filter by severity, or `--path` to print the log file path.

Usage: beamtalk workspace logs [OPTIONS] [NAME]

Arguments:
  [NAME]
          Workspace name or ID (default: the most recent workspace)

Options:
  -f, --follow
          Stream new log lines as they appear (like `tail -f`)

  -v, --verbose...
          Increase logging verbosity (-v: debug, -vv+: trace)

      --level <LEVEL>
          Filter by minimum severity level (debug, info, notice, warning, error)

      --log-format <LOG_FORMAT>
          Format of the log file, used for level filtering
          
          [possible values: text, json]

      --path
          Print the log file path and exit

  -h, --help
          Print help (see a summary with '-h')
```

## `beamtalk workspace start`

```text
Start (or reuse) this project's workspace and report where it listens

Starts the detached workspace node for the current project, or reuses the one already running, then prints its port and workspace id. With `--format json` stdout is exactly one `{"port": N, "workspace_id": "..."}` object (see docs/cli-json-output.md); it is what `beamtalk-mcp --start` reads. Unlike `beamtalk repl`, it opens no REPL.

Usage: beamtalk workspace start [OPTIONS]

Options:
  -v, --verbose...
          Increase logging verbosity (-v: debug, -vv+: trace)

      --workspace <WORKSPACE>
          Start this workspace (name or id) instead of the current project's; see `beamtalk workspace list`

      --format <FORMAT>
          Output format (`text` or `json` for machine-readable consumption)
          
          [default: text]

      --idle-timeout <IDLE_TIMEOUT>
          Max idle seconds before a newly started workspace auto-stops (default: 4 hours). Ignored when the workspace is already running

      --env <NAME>
          Pass this environment variable of the shell on to the workspace; may be given more than once. A workspace gets only a few on its own (`PATH`, `HOME`, the language, ...), and the value is not stored. If the workspace runs already and its application doesn't, the application is started

      --no-application
          Open the project without starting its application. Its code is still built and loaded, which can run parts of it

  -h, --help
          Print help (see a summary with '-h')
```

## `beamtalk workspace create`

```text
Create a new named workspace

Usage: beamtalk workspace create [OPTIONS] <NAME>

Arguments:
  <NAME>  Name for the workspace

Options:
      --background                   Start the workspace node in the background after creation
  -v, --verbose...                   Increase logging verbosity (-v: debug, -vv+: trace)
      --port <PORT>                  TCP port for the workspace WebSocket server (0 = OS-assigned) [default: 0]
      --bind <BIND>                  Network bind address (default: 127.0.0.1)
      --persistent                   Keep workspace running indefinitely (no idle timeout)
      --idle-timeout <IDLE_TIMEOUT>  Max idle seconds before auto-stop (default: 4 hours)
      --confirm-network              Confirm binding to a non-loopback network address
  -h, --help                         Print help
```

## `beamtalk workspace prune`

```text
Delete on-disk state for stopped and stale workspaces

`stop` leaves the workspace directory behind, so stopped entries accumulate in `workspace list`, as do stale ones (their node exited without `stop`). Prune removes them, including a stopped workspace whose `metadata.json` is corrupt. Running workspaces and releases are never touched. A workspace with edits that are in no file is kept too, as its directory has the only copy of their text, unless `--discard-edits` is given.

Usage: beamtalk workspace prune [OPTIONS]

Options:
      --dry-run
          Show what would be removed without deleting anything

  -v, --verbose...
          Increase logging verbosity (-v: debug, -vv+: trace)

      --project <PROJECT>
          Only prune workspaces whose project path or ID contains this substring (case-insensitive). A path to an existing directory, such as `.`, names the project that contains it: the nearest enclosing directory with a `beamtalk.toml` or `.beamtalk`, else the directory itself. A path that does not exist is an error

      --nested
          With a directory `--project`, also prune every project at or below that directory, not only the project that contains it

      --discard-edits
          Also prune workspaces with unsaved edits, and delete the text of those edits

  -h, --help
          Print help (see a summary with '-h')
```
