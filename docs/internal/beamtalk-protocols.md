# Beamtalk Internal Protocols

The protocols Beamtalk components use to talk to each other: the REPL wire
protocol, the compiler port, the actor message protocol, and the future
protocol.

## Overview

| Protocol | Transport | Reference |
|---|---|---|
| Clients ↔ workspace (REPL, MCP, LSP, IDE) | WebSocket, JSON | [repl-protocol.md](../repl-protocol.md) (authoritative) |
| Runtime ↔ compiler | OTP port, `{packet, 4}`, ETF | [Below](#compiler-port) |
| Actor messages | BEAM messages to a `gen_server` | [Below](#actor-message-protocol) |
| Futures (FFI only) | BEAM messages to a future process | [Below](#future-protocol) |

There is no compiler daemon and no Unix-socket JSON-RPC protocol. The compiler
daemon was replaced by the OTP port (ADR 0022).

## REPL wire protocol

`docs/repl-protocol.md` owns the format. Two points matter for internals.

**Request handling (ADR 0157 Part B).** A connection serves one request at a time
unless it sets `request_jobs` in `auth`. With it, each request other than
`eval`, `run-entry`, `stdin`, log subscriptions, `shutdown`, `close`,
`interrupt` and `cancel-tests` runs as a job process. Replies may arrive out of
order, so the client matches them by `id`. `interrupt {target}` kills any live
job by `id`. A duplicate live `id` is refused. `beamtalk_repl_jobs` holds the
registry. See [repl-internals.md](repl-internals.md) § Request jobs.

**Edits (ADR 0157 Part A).** Ops that install code (`save-method`, `save-class`,
loads, reloads, rewrites) go through `beamtalk_workspace_edit_executor:run/2`.
It is a single writer with no per-class locks. Each edit runs in an install job
that an interrupt or a closed connection cannot stop part-way. See
[repl-internals.md](repl-internals.md) § Live edits.

## Compiler port

**Transport:** an OTP port to the `beamtalk-compiler-port` binary
(`crates/beamtalk-compiler-port`), `{packet, 4}` framing, ETF-encoded requests
and replies (`crates/beamtalk-etf`).
**Runtime side:** `runtime/apps/beamtalk_compiler/`.

| Module | Job |
|---|---|
| `beamtalk_compiler_port` | Opens the port. One function per request kind (`compile_expression/4`, `find_all_sends_in_source/2`, `resolve_method_span/5`, and so on). |
| `beamtalk_compiler_server` | `gen_server` that owns the port. Default call budget is 30 s. |
| `beamtalk_compiler_sup` | Supervises the server. A crash budget is shared by all users. |
| `beamtalk_build_worker` | Build-time compilation of files. |

A request that exceeds the budget answers a timeout error. A port crash is
restarted by the supervisor. The port runs the same pipeline as `beamtalk build`
(see [semantic-analysis.md](semantic-analysis.md)).

## Actor message protocol

**Transport:** BEAM messages to a generated `gen_server`.
**Implementation:** each compiled actor class generates its own callbacks
(`crates/beamtalk-codegen/src/core_erlang/gen_server/`). Shared runtime code is in
`runtime/apps/beamtalk_runtime/src/beamtalk_actor.erl`.

Message sends are synchronous (ADR 0043). A send compiles to a `gen_server:call`.

| Form | Message | Use |
|---|---|---|
| Call | `{Selector, Args}` | Ordinary send. Blocks until the reply. |
| Cast | `{cast, Selector, Args}` | Fire-and-forget (`!`). The result is dropped. An error crashes the actor (ADR 0134). |

The generated `dispatch` selects the method. An unknown selector tries
inherited methods and extensions, then the superclass walk, then
`doesNotUnderstand:args:`. With no handler it answers a
`#beamtalk_error{kind = does_not_understand}`.

`handle_call` answers `{reply, Result, NewState}`. A raised error is answered as
a structured `#beamtalk_error{}`.

### Actor state

The `gen_server` state is a map. Besides the user's fields it holds the class tag
and the class module:

```erlang
#{
  '$beamtalk_class' => 'Counter',
  '__class_mod__'   => counter,
  value             => 0
}
```

**Fields live in the cell (ADR 0156).** While a method runs, its fields live
in one place: the actor-state cell, the `'$bt_actor_state'` process-dictionary
entry. A method stores the `State` it was given in the cell on entry, reads and
writes fields through the cell, and answers the cell as `NewState` for its
reply. Nothing threads actor fields through method locals. Self-sends, blocks
at home, loops and `ensure:` all see the same cell. A compiled method entered
with no cell is a bug.

Locals a loop or conditional writes are still threaded, through the
`Bindings` family (`StateAcc`). Value types thread `Self`. Class methods have
no cell. The full design is in
[actor-state-cell.md](../development/actor-state-cell.md).

## Future protocol

Futures are an **FFI-only** library (BT-5909). Ordinary Beamtalk code never
produces one, because sends are synchronous. The compiler emits no async send
and no `await`. Erlang code and Beamtalk code that calls the module through FFI
can still use `runtime/apps/beamtalk_runtime/src/beamtalk_future.erl`.

A future is a process with three states: pending, resolved, rejected. A
completed future ends after 5 minutes. A pending future nobody settles is
rejected after an hour.

| Message to the future | Meaning |
|---|---|
| `{resolve, Value}` | Move to resolved |
| `{reject, Reason}` | Move to rejected |
| `{await, Pid}` / `{await, Pid, Timeout}` | Ask to be told when done |
| `{add_callback, resolved \| rejected, Fun}` | Run `Fun` when it settles |

| Message from the future | Meaning |
|---|---|
| `{future_resolved, FuturePid, Value}` | Resolved |
| `{future_rejected, FuturePid, Reason}` | Rejected |
| `{future_timeout, FuturePid}` | Await timed out |

Use the API (`new/0`, `resolve/2`, `reject/2`, `await/1,2`, `when_resolved/2`,
`when_rejected/2`), not raw messages. The REPL still awaits a future value it
is handed.

## References

- [repl-protocol.md](../repl-protocol.md)
- [ADR 0022: Embedded compiler via OTP port](../ADR/0022-embedded-compiler-via-otp-port.md)
- [ADR 0043](../ADR/0043-sync-by-default-actor-messaging.md), [ADR 0134](../ADR/0134-errors-in-no-reply-handlers-crash-the-actor.md)
- [ADR 0156](../ADR/0156-single-home-for-actor-state-in-compiled-methods.md), [ADR 0157](../ADR/0157-one-owner-for-live-image-edits-and-request-jobs.md)
