# REPL Internals

How the REPL works today: the pieces, how an expression is evaluated, where
session state lives, and how requests and edits are scheduled.

For the wire format see [repl-protocol.md](../repl-protocol.md), the
authoritative reference. For the workspace model see
[ADR 0004](../ADR/0004-persistent-workspace-management.md).

## The pieces

```
 client (CLI, MCP, LSP, IDE)          BEAM node (the workspace)
 ┌──────────────────────┐  WebSocket  ┌───────────────────────────────┐
 │ beamtalk repl, ...   │────────────►│ beamtalk_repl_server (cowboy) │
 └──────────────────────┘  /ws, JSON  │   │ one handler per socket    │
                                      │   ▼                           │
                                      │ beamtalk_repl_shell (session) │
                                      │   │ one eval worker at a time │
                                      │   ▼                           │
                                      │ beamtalk_compiler (OTP port)  │
                                      └───────────────────────────────┘
```

| Piece | Where | Job |
|---|---|---|
| Clients | `crates/beamtalk-cli/src/commands/repl/`, `crates/beamtalk-mcp`, `crates/beamtalk-lsp` | Line editing, history, tools. They speak the REPL protocol. |
| Transport and ops | `runtime/apps/beamtalk_workspace/src/beamtalk_repl_server.erl`, `beamtalk_repl_ops_*.erl` | WebSocket listener (ADR 0020), auth, one module per op family. |
| Session | `beamtalk_repl_shell.erl`, `beamtalk_session_sup.erl`, `beamtalk_repl_state.erl` | Per-session bindings, eval counter, alias table. |
| Evaluation | `beamtalk_repl_eval.erl`, `beamtalk_repl_compiler.erl` | Compile an expression, load it, run it, shape the result. |
| Compiler | `runtime/apps/beamtalk_compiler/`, `crates/beamtalk-compiler-port` | The Rust compiler as an OTP port (ADR 0022). There is no compiler daemon. |
| Live edits | `beamtalk_repl_loader*.erl`, `beamtalk_workspace_edit_executor.erl`, `beamtalk_workspace_install_job.erl` | Install code and store source. See below. |

The REPL server runs inside the workspace node. It loads bytecode into the
running VM, so evaluated code shares processes and actors with everything else
in the workspace.

## Starting and stopping

`beamtalk repl` finds the workspace for the project, starts its node if none is
running, reads the port and cookie from the workspace directory, and opens the
WebSocket. The handshake is in `repl-protocol.md`. The port is OS-assigned unless
`--port` or `BEAMTALK_REPL_PORT` says otherwise. Command-line behaviour is in
`docs/cli-workspace.md`.

A workspace node outlives its clients. Closing a client closes its socket, not
the node. `beamtalk workspace stop` connects as the version-exempt `shutdown`
client.

## Sessions

Each connection starts a session: one `beamtalk_repl_shell` process under
`beamtalk_session_sup`. A dropped connection keeps its session so the client can
`resume` it. The session stops after its idle period
(`beamtalk_repl_shell:session_idle_seconds/0`) or on `close`. A second shell can
`join` a live session and share its bindings and eval queue.

Session state (`beamtalk_repl_state`):

- **Bindings.** A map from atom to value. `x := 42` adds or replaces `x`.
  There is no scoping inside a session.
- **Eval counter.** Increments on every evaluation. It numbers the listings of
  `show-codegen`, not the modules of evaluations.
- **Alias table.** Session-local type aliases (ADR 0108).
- **Client metadata.** `kind`, `peer` and similar, fixed at creation.

Sessions do not isolate actors. An actor spawned in one session is a normal
process and any session that holds its reference can message it.

## Evaluating an expression

1. The shell starts an eval worker under the per-evaluation limits (heap and
   output budget, `spawn_eval_worker/1`). One eval runs at a time per session;
   another gets `eval_busy`.
2. `beamtalk_repl_eval:do_eval/2` asks the compiler port to compile the
   expression, passing the session's bindings and known type aliases.
3. The compiler runs the normal pipeline (parse, `analyse_full`, codegen; see
   [semantic-analysis.md](semantic-analysis.md)) and returns BEAM bytecode.
4. The worker loads the bytecode as a module named `beamtalk_repl_eval_<N>`.
   The name comes from `beamtalk_eval_module_pool`, which all sessions and the
   Inspector's `evaluate:` share: no two evaluations have the same name while
   one of them runs. Names are used again after 10,000, so that the atoms stay
   bounded. The moduledoc says in which order, and what happens to a block or a
   process that still uses the old code.
5. The module runs against the current bindings. It returns the value and the
   new bindings.
6. The worker hands both back. The shell stores the bindings. The server
   formats the value as JSON for the client.

Bindings thread through the generated code as a `StateAcc`-style map (the
`Bindings` family, see [actor-state-cell.md](../development/actor-state-cell.md)).
This is for REPL locals. It is not actor state.

`interrupt` kills the eval worker. The shell then answers `interrupted`.

## Live edits

A method save, a class definition, a file or inline load, a reload and a
rewrite all install code and store source. ADR 0157 gives them one owner.

- **Edit executor.** `beamtalk_workspace_edit_executor:run/2` is the only entry
  point. It is a single writer. Edits run one at a time, first come first
  served. There are no per-class locks. The one writer is what keeps "read stored
  source, compile, load, store source" a single critical section.
- **Install job.** The executor runs each edit in an install job
  (`beamtalk_workspace_install_job`). The job is not linked to its caller. A
  killed eval, a closed socket or an interrupt cannot stop it part-way. It has
  its own heap bound and deadline.
- **Journal and recovery.** `beamtalk_workspace_install_journal` records how far
  a job got. If a job dies after `code:load_binary/3`, the watcher rolls the edit
  forward. If it dies before, the edit is dropped.
- **Interrupt after commit.** If an interrupt arrives after the install
  committed, the edit stays. The reply carries `edit_landed: true`.
- **Waiting.** A submitter that dies drops its queued edits that have not
  started. A `ClassBuilder` registration uses a non-waiting mode, because it
  runs inside a 5 s call.
- **Re-entry.** An edit submitted from inside an edit runs inline. A class
  process (a process-bound selector body) takes the executor's slot and runs
  the edit itself. An edit of its own class is refused with a structured
  `load_error`.

## Request jobs

By default a connection serves one request at a time. A connection that sets
`request_jobs` in `auth` (ADR 0157 Part B) runs each request, except a short
list (`eval`, `run-entry`, `stdin`, log subscriptions, `shutdown`, `close`,
`interrupt`, `cancel-tests`), as a job process.

- `beamtalk_repl_jobs` registers each job under its session and request `id`.
- Replies can arrive in any order. The client matches them by `id`.
- `interrupt {target}` kills any live job by `id`. `cancel-tests` is an alias
  for a test run's `run` id.
- A duplicate live `id` is refused with `duplicate_request_id`.
- A job dies with its connection. A `flush` job does not, because it writes
  files. An install job a request was waiting on never does.
- A job that waits on an edit is only a waiter. Killing it does not stop the
  edit.

The wire details are in `repl-protocol.md` § Per-request jobs.

## Where state lives

| State | Home |
|---|---|
| Session bindings, eval counter, alias table | `beamtalk_repl_shell` process (`beamtalk_repl_state`) |
| Class facts (the class row) | The class-keyed ETS row. It is the single store (ADR 0158). See [class-keyed-ets-tables-investigation.md](class-keyed-ets-tables-investigation.md) for the history. |
| Stored method source, ChangeLog, signatures | `beamtalk_workspace_meta`, the changelog and signature stores, written only inside an edit |
| Actor fields | The actor's state cell for the length of a method call (ADR 0156). See [beamtalk-protocols.md](beamtalk-protocols.md). |

## Implementation files

| File | What |
|---|---|
| `crates/beamtalk-cli/src/commands/repl/` | CLI REPL client |
| `crates/beamtalk-repl-protocol/` | Rust client side of the wire protocol |
| `runtime/apps/beamtalk_workspace/src/beamtalk_repl_server.erl` | Listener and op dispatch |
| `runtime/apps/beamtalk_workspace/src/beamtalk_repl_shell.erl` | Session process, eval worker |
| `runtime/apps/beamtalk_workspace/src/beamtalk_repl_eval.erl` | Evaluation |
| `runtime/apps/beamtalk_workspace/src/beamtalk_repl_compiler.erl` | Compiler port calls from the REPL |
| `runtime/apps/beamtalk_workspace/src/beamtalk_repl_jobs.erl` | Request jobs |
| `runtime/apps/beamtalk_workspace/src/beamtalk_workspace_edit_executor.erl` | Single-writer edit executor |
| `runtime/apps/beamtalk_workspace/src/beamtalk_workspace_install_job.erl` | Install job |
| `runtime/apps/beamtalk_workspace/src/beamtalk_workspace_install_journal.erl` | Journal and recovery rule |

## See also

- [repl-protocol.md](../repl-protocol.md)
- [beamtalk-architecture.md](../beamtalk-architecture.md)
- [ADR 0020](../ADR/0020-connection-security.md), [ADR 0022](../ADR/0022-embedded-compiler-via-otp-port.md), [ADR 0157](../ADR/0157-one-owner-for-live-image-edits-and-request-jobs.md)
