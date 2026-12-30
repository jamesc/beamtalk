# REPL Op Term Contract

**Status:** Active · **Introduced:** BT-2399 · **Context:** ADR 0017 Phase 3
(Browser Connectivity), ADR 0085 (read-surface), ADR 0082 (write-surface)

This is the cross-surface API boundary for the curated REPL op layer. It lets
the **browser** (WebSocket), **Phoenix LiveView** (Erlang distribution / Attach
topology), and runtime-attached **LSP / MCP** clients share one op contract,
while only the WebSocket edge pays the JSON cost.

## Why terms, not JSON

The op layer (`beamtalk_repl_server:handle_protocol_request/2` →
`beamtalk_repl_ops:dispatch/4`) does the dispatch, validation, and
error-wrapping every surface needs. Historically it also encoded JSON inline,
which makes it the JSON boundary.

Over Erlang distribution, JSON is both overhead and **lossy in the way that
matters**: `Counter spawn` is a live term —
`{beamtalk_object, 'Counter', bt@counter, <0.369.0>}` carrying a real,
messageable remote pid — that JSON flattens to the dead string
`"Actor(Counter, …)"`. An inspector, "send a message to this object", or
reference-following all need the term, not its `printString`. That liveness is
the whole point of a live-image IDE.

So the op layer is split:

```text
                       ┌─ Phoenix / LSP / MCP (dist): consume terms directly
  dispatch/4 ─ term ───┤
                       └─ encode/2 ─ JSON ─ WebSocket (browser)
```

* `beamtalk_repl_ops:dispatch/4` returns a structured **term** (`op_result()`),
  never JSON.
* `beamtalk_repl_ops:encode/2` encodes that term to the protocol JSON binary
  at the **WebSocket transport edge only**. The browser wire format is
  unchanged.

## The `op_result()` contract

`op_result()` is a small, deliberately stable tagged union — not raw internal
shapes — so the contract does not leak compiler/runtime internals. Phoenix
matches on the `beamtalk_error` record tag, so no shared `.hrl` is required.

| Tag | Shape | Produced by |
|-----|-------|-------------|
| result | `{ok, Value, Output, Warnings}` | `eval`, `unload`, tracing read ops |
| trace | `{trace, Steps, Output, Warnings}` | `eval` (trace mode) |
| script_exit | `{script_exit, Code, Output, Warnings}` | `eval` (connected `Program exit:`) |
| actors | `{actors, [ActorMeta]}` (`ActorMeta` = `#{pid, class, module, spawned_at, system}`; wire `system` only when `true`) | `actors` |
| children | `{children, #{<<"children">> => [Row], <<"truncated">> => boolean()}}` | `children` |
| inspect | `{inspect, map() \| binary()}` | `inspect` |
| status | `{status, ok}` | `kill`, `interrupt`, `close`, `shutdown` |
| value | `{value, JsonValue}` | `nav-query`, `nav-symbols`, `export-traces`, `list-tests`, `reload-findings`, `statements`, `input-finished`, `command` |
| loaded | `{loaded, [LoadedClass], Warnings}` | `load-source` |
| load_project | `{load_project, Classes, Errors, Summary, Warnings}` | `load-project` |
| sessions | `{sessions, [SessionMeta]}` | `sessions` |
| health | `{health, WorkspaceId, Nonce}` | `health` |
| completions | `{completions, [binary()]}` | `complete`, `erlang-complete` |
| diagnostics | `{diagnostics, [map()]}` | `diagnostics` |
| docs | `{docs, binary()}` | `erlang-help`, `hover` |
| codegen | `{codegen, CoreErlang, Warnings}` | `show-codegen` |
| methods | `{methods, Methods, StateVars}` | `methods` |
| inherited_methods | `{inherited_methods, Methods}` | `inherited-methods` |
| class_list | `{class_list, [ClassInfo]}` | `list-classes` |
| test_results | `{test_results, TestResult}` | `test`, `test-all` |
| describe | `{describe, Ops, Versions}` | `describe` |
| error | `{error, #beamtalk_error{}}` | any op |
| error+io | `{error, #beamtalk_error{}, Output, Warnings}` | `eval`, `show-codegen` |

The canonical copy of this table is the module doc of `beamtalk_repl_ops`
(the `op_result()` type); the inner map shapes are in `docs/repl-protocol.md`
§ "Inner shapes", checked by `beamtalk_repl_op_term_contract_tests`.

* `Value` and the `inspect` payload are **live terms** — over distribution they
  retain messageable pids and structure; only `encode/2` flattens them.
* The `value` tag is distinct from `result`: its payload is *already* a
  wire-shaped JSON value (a map/list of binaries, integers, booleans, and
  `null`), so `encode/2` passes it through with the identity function rather
  than `term_to_json/1`. This is what lets `nav-query` / `nav-symbols` hand the
  LSP typed rows with no inspect-string round-trip.
* `Output` is captured stdout (`binary()`); `Warnings` is `[beamtalk_repl_protocol:warning()]` (a binary or a structured compiler-port warning).
* Errors are the structured `#beamtalk_error{}` record (tag `beamtalk_error`),
  the same record used everywhere else in the runtime for user-facing errors.
  A reply from `request/3,4` carries its full display text in
  `details.formatted` (`beamtalk_error:format/1`, computed on the workspace;
  BT-5801), so a distribution-attached client renders it without a remote call.
  When that text ends in "Did you mean …?", `details.near` has the misspelt name and the
  near ones (`#{name => <<"Acount">>, near => [<<"Account">>]}`), so that a client can offer
  them (BT-7377).
  A request that omits a required param (the op table's `params`) is refused by
  `dispatch/4` with kind `missing_parameter` and `details` holding `op` and
  `parameter` (BT-6243), before the handler runs.
  Every handler **returns** `{error, #beamtalk_error{}}` for user-facing
  failures — handlers never raise them across the seam. (The tracing ops'
  internal filter/export helpers raise a structured `#beamtalk_error{}`, but
  `beamtalk_repl_ops_perf:handle_term/4` catches and normalises it into the
  term contract.) Unexpected, non-structured crashes still propagate as
  exceptions — they are bugs, and the WebSocket edge logs them via
  `beamtalk_repl_server:handle_protocol_request/2`.

## Porting status

**Complete (BT-2402).** Every curated protocol op returns a native
`op_result()` term shape: the core path (`eval`), the actor read-surface
(`actors`, `inspect`, `kill`, `interrupt`), the write-surface
(`load-source` / `load-project` / `unload`, ADR 0082), the session ops
(`sessions` / `close` / `health` / `shutdown`; `clone` was removed in BT-5199), the developer
read-surface (`complete` / `describe` / `methods` / `list-classes` /
`show-codegen` / `test` / `test-all` / `erlang-help` / `erlang-complete`,
ADR 0085), the tracing ops, and the navigation ops
(`nav-query` / `nav-symbols`).

The `{json, Binary}` escape tag used during the incremental port (BT-2399) has
been removed. Every op flows through the one `dispatch/4` → `encode/2` seam, and
dist-attached clients consume the live terms directly with no JSON step.

## Live push streams: the subscription facade

`dispatch/4` covers request/response ops. The workspace also pushes **live
streams**. These are owned by `beamtalk_repl_subscriptions`, the stable
subscription facade — a client calls the facade and the **calling process** (or
an explicit pid) becomes the subscriber. Over distribution a LiveView process
subscribes its own location-transparent pid and receives the push messages
natively.

Since BT-2531 the actor/class/bindings/flush streams ride the typed
**SystemAnnouncer** bus (`beamtalk_announcements`, ADR 0093). The facade
registers the subscriber pid against each stream's announcement class(es) with an
**inert handler term**; the bus delivers the native announcement tuple to the
subscriber's mailbox:

```erlang
{beamtalk_announcement, SubRef, EventClass, Handler, Event}
```

`EventClass` is the announced class atom and `Event` is the typed announcement
payload (a tagged map). Consumers discriminate on `EventClass`. The `transcript`
stream is line-rate and stays bespoke on the `TranscriptStream` actor (ADR 0093
§5) — it is *not* on the bus.

`ChangeLogChanged` (no fields) means that a write to the ChangeLog can now be read. An edit
announces `ClassLoaded` before its ChangeLog entry is written, so read the ChangeLog on
`ChangeLogChanged`. `ApplicationChanged` (no fields) means that the project's application has
started, or has not: ask `info` how it is (BT-7373). `NativeModuleLoaded` (`module`, and
`replaced`: whether it was loaded before) means that an Erlang module of the project was loaded
with other code than before, for which no `ClassLoaded` comes (BT-7473). The WebSocket sends no frame for these.

| Stream | Announcement class(es) | Native push message |
|--------|------------------------|---------------------|
| `transcript` | _(bespoke, not on the bus)_ | `{transcript_output, Text :: binary()}` |
| `actors` | `ActorSpawned`, `ActorStopped` | `{beamtalk_announcement, SubRef, Class, Handler, Event}` |
| `classes` | `ClassLoaded`, `ClassRemoved`, `ChangeLogChanged`, `ApplicationChanged`, `NativeModuleLoaded` | `{beamtalk_announcement, SubRef, Class, Handler, Event}` |
| `bindings` | `BindingChanged` | `{beamtalk_announcement, SubRef, 'BindingChanged', Handler, Event}` |
| `flush` | `FlushCompleted` | `{beamtalk_announcement, SubRef, 'FlushCompleted', Handler, Event}` |

```erlang
%% Subscribe the calling process to everything the browser sees:
beamtalk_repl_subscriptions:subscribe_all().
%% …or a single stream:
beamtalk_repl_subscriptions:subscribe(transcript).
```

The browser edge (`beamtalk_ws_handler`) re-encodes these push messages to JSON
push frames; dist clients consume the messages directly.

**Reconnect (D5):** no replay — a dist-attached subscriber's rows are
monitor-pruned on disconnect and the client re-subscribes on reconnect (the rule
`beamtalk_object_watch` documents).

**Ordering (D6):** dispatch is caller-side per announcer, so there is no
cross-announcer ordering guarantee. Acceptable — every consumer is
refresh-trigger driven.

### Subscribing a remote pid over RPC (Attach topology)

The `subscribe_all/0` / `subscribe/1` forms register `self()`. That is correct
on the workspace node (the WebSocket handler *is* the consumer), but a
dist-attached client calling over `rpc:call/4` would register the short-lived
RPC proxy rather than its own pid. The explicit-pid forms take the subscriber
pid directly, so a Phoenix LiveView registers its own location-transparent pid:

```erlang
%% Run on the workspace node via rpc:call/4, passing the LiveView pid:
beamtalk_repl_subscriptions:subscribe_all(LiveViewPid).
beamtalk_repl_subscriptions:subscribe(transcript, LiveViewPid).
```

The facade still owns every registration — the bus subscribe call for the
actor/class/bindings/flush streams, the transcript `gen_server:cast`. Clients pass
only a `stream()` name and a pid, never a raw `beamtalk_announcements:subscribe/4`
call or an internal `{subscribe, …}` tuple (BT-2407, BT-2531). It is the
sanctioned entry point and the future ADR 0091 RBAC seam.

## Where this lives

| Concern | Module |
|---------|--------|
| Dispatch + term contract + JSON edge | `beamtalk_repl_ops` |
| `eval` term handler | `beamtalk_repl_ops_eval:handle_term/4` |
| Actor read-surface term handlers | `beamtalk_repl_ops_actors:handle_term/4` |
| Write-surface term handlers (`load-*`, `unload`) | `beamtalk_repl_ops_load:handle_term/4` |
| Session term handlers | `beamtalk_repl_ops_session:handle_term/4` |
| Developer read-surface term handlers | `beamtalk_repl_ops_dev:handle_term/4` |
| Tracing term handlers | `beamtalk_repl_ops_perf:handle_term/4` |
| Navigation term handlers | `beamtalk_repl_ops_nav:handle_term/4`, `beamtalk_repl_ops_nav_symbols:handle_term/4` |
| Other op families (system browser, edits, git, processes, state, watches) | `beamtalk_repl_ops_browse`, `_edit`, `_git`, `_process`, `_state`, `_watch` (`handle_term/4` each) |
| Per-tag JSON encoders | `beamtalk_repl_protocol:encode_*` |
| Subscription facade | `beamtalk_repl_subscriptions` |
| WebSocket transport edge | `beamtalk_repl_server:handle_op/4`, `beamtalk_ws_handler` |

Each per-op module keeps a thin `handle/4` =
`beamtalk_repl_ops:encode(handle_term(...), Msg)` wrapper for the WebSocket
transport, so `dispatch/4` (terms, for dist clients) and `handle/4` (JSON, for
the browser) share one implementation.

## References

* `docs/research/phoenix-topology-spike.md` — "API shape: return terms, encode
  JSON only at the WebSocket edge".
* ADR 0017 (Browser Connectivity — Phase 3).
* ADR 0085 (read-surface), ADR 0082 (write-surface).
