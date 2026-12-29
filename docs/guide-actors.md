# Actors

Part of the [language guide](beamtalk-language-features.md): definition, messages, timeouts, names and what an actor may send.

**On this page:** [Actor Definition](#actor-definition) · [A Spawned Actor Has No Supervisor](#a-spawned-actor-has-no-supervisor) · [When the Other Actor Is Gone (`ConcurrencyError`)](#when-the-other-actor-is-gone-concurrencyerror) · [Actor Lifecycle Hooks](#actor-lifecycle-hooks) · [Secret State and Selectors (BT-4567)](#secret-state-and-selectors-bt-4567) · [Hibernating Idle Actors (BT-6858)](#hibernating-idle-actors-bt-6858) · [Sendability Tiers (ADR 0103)](#sendability-tiers-adr-0103) · [Showing an actor on the Transcript](#showing-an-actor-on-the-transcript) · [Actor Message Passing](#actor-message-passing) · [Named Actor Registration (ADR 0079)](#named-actor-registration-adr-0079)

## Actor Definition

```beamtalk
Actor subclass: Counter
  state: value = 0

  increment => self.value := self.value + 1
  decrement => self.value := self.value - 1
  getValue => self.value
  incrementBy: delta => self.value := self.value + delta
```

## A Spawned Actor Has No Supervisor

`spawn`, `spawnWith:`, `spawnAs:` and `spawnWith:as:` start an actor that has no supervisor and isn't linked to its creator. That holds for a `native:` actor too. If it crashes, the crash is logged and the actor stays gone: nothing restarts it, and the process that created it carries on. A later synchronous send to it raises an `actor_dead` error.

- **To have it restarted**, make it a child of a supervisor: list it in a `Supervisor subclass:`'s `childSpecs` and start the tree with `supervise`, or start it under a `DynamicSupervisor` (see [Supervision Trees](guide-supervision.md#supervision-trees-adr-0059)).
- **To be told when it stops**, write `self watch: job then: #ended:reason:` in an actor (see [When Another Actor Ends](guide-servers-and-timers.md#when-another-actor-ends)). A `Server` that wants the raw message uses `monitor` on the actor, or `spawnMonitored` / `spawnMonitoredWith:` to create the monitor together with the process. The `spawnMonitored` forms are described under [Actor Lifecycle Hooks](#actor-lifecycle-hooks).

## When the Other Actor Is Gone (`ConcurrencyError`)

A send to an actor that is gone or doesn't answer raises a `ConcurrencyError`, a subclass of `RuntimeError`. Catch it around a send when the other actor may be gone:

```beamtalk
gone := Counter spawn
gone stop
[gone getValue] on: ConcurrencyError do: [:_ | 0]
// => 0
```

**Don't write `on: Error do:` for this.** It also catches a misspelt message (`does_not_understand`) and every error of the receiver, and hides them. `ConcurrencyError` lets both through.

| `e kind` | What happened |
|---|---|
| `actor_dead` | the actor has stopped or crashed |
| `no_such_process` | no process has the name that the actor was looked up by |
| `name_not_registered` | `named:` found nothing under that name |
| `node_down` | the other node can't be reached; the actor may still run |
| `timeout` | an actor, a supervisor (`stopWithin:`) or another node didn't answer in time; the work may still be done |

- **Any other `timeout` is a plain `Error`**: a program that ran too long (`OS run:timeout:`), `Parallel all:timeout:`, a class that is still loading.
- **Also not included:** `deadlock_detected`, which is a bug in the program, and `stale_handle`, a supervisor that isn't running any more.
- **Questions:** the `Result error:` that `self ask:then:` brings holds the same exception, and `timeoutError` of its `PendingCall` answers one. Ask `result error isKindOf: ConcurrencyError`.
- **Other nodes:** the class is the same for a local and a remote actor, and also for an error that a remote actor passes on.

## Actor Lifecycle Hooks

Actors support two optional lifecycle hooks:

- **`initialize`** — called automatically after `spawn`, before the actor is returned to the caller. Use it to set up resources or compute derived state.
- **`terminate: reason`** — called automatically during graceful shutdown (`stop`) and supervisor-initiated shutdown (cascade or direct `aSupervisor terminate: aClass`). Use it to clean up resources. The `reason` parameter indicates why the actor is stopping (e.g., `#normal`, `#shutdown`).

```beamtalk
Actor subclass: ResourceActor
  state: handle = nil

  initialize =>
    self.handle := Resource open

  terminate: reason =>
    self.handle isNil ifFalse: [self.handle close]

  doWork => self.handle process
```

**Key behaviour:**

| Aspect | `initialize` | `terminate:` |
|--------|--------------|--------------|
| Called on | `spawn` / `spawnWith:` | `stop`, `stopWith:`, supervisor shutdown (`rest_for_one`/`one_for_all` cascade, direct `terminate:`), linked exit |
| Error effect | Spawn fails with `InstantiationError`; its `reason` is the original error | Shutdown proceeds anyway |
| Called on `kill`? | N/A | No — `kill` bypasses `terminate:` |
| Side effect | — | Overriding `terminate:` causes the actor to trap exits (`process_flag(trap_exit, true)`); actors without an override keep untrapped link semantics |
| Actor state | Accessible via `self.field` | Accessible via `self.field` |

Both hooks are optional — actors without them work normally.

**When `initialize` raises** — the caller of the spawn gets an `InstantiationError`. Its `hint` shows the original error as text, and its `reason` answers the error itself: the exception object if a Beamtalk error was raised, with its class, `message` and `reason`, otherwise the Erlang term (`#badarith`). So a caller can tell "port in use" from "permission denied" without reading text:

```beamtalk
Actor subclass: PortListener
  state: port = 80

  initialize => Error signal: "cannot listen" reason: #eaddrinuse
```

```beamtalk
e := [PortListener spawn] on: InstantiationError do: [:ex | ex]
e reason message   // => "cannot listen"
e reason reason    // => #eaddrinuse
(PortListener spawnAs: #web) error reason reason   // => #eaddrinuse
```

It is the same for `spawnWith:`, `spawnMonitored`, `spawnAs:` and its variants, a spawn on another node (`spawnOn:`), and the forms that answer a `Result`. If a supervisor does not start because a child's `initialize` raised, the `reason` of the supervisor's own error (`#supervisor_start_failed`, or `#child_start_failed` from a pool) is the child's original error. `spawnMonitoredAsync` has no error to raise: the failure arrives in the `#DOWN` message.

A field that `initialize` left without a value of its type is such a failure too. A key given to `spawnWith:` that the class does not declare is not: it is the caller's mistake, so the spawn raises the `#unknown_field` error itself.

**Stopping with a reason** — `stop` stops an actor with reason `#normal`. `stopWith: reason` (and `stopWith: reason timeout: ms`) stops it with any reason you choose; `terminate:` receives exactly that reason, and so does every `onExit:` block. This lets an actor route its cleanup on *why* it stopped, OTP-style:

```beamtalk
Server subclass: Connection
  handleInfo: msg =>
    msg == #tcp_closed ifTrue: [self stopWith: {#shutdown, #peer_closed}]

  terminate: reason =>
    reason =:= #normal ifTrue: [^nil]
    // e.g. {shutdown, peer_closed}, {shutdown, read_timeout}, or an error
    self logClose: reason
```

- Sent to `self` from inside one of the actor's own methods, the stop takes effect **after the current message has been handled** — a pending caller still gets its reply — then the actor terminates. (The same applies to `self stop`.) From another process it is `gen_server:stop/3`: the call returns once the actor has terminated (default timeout 5 seconds), and stopping an already-stopped actor succeeds silently.
- `stop`, `stopWith:` and `kill` through a name (`Counter named: #c`) succeed silently too if nobody holds the name. That is also so after `unregister`, although the actor still runs: stop it through a direct reference.
- `#normal`, `#shutdown` and `{shutdown, term}` tuples are **clean** stops: no crash report, and a `#transient` supervised child is not restarted. Any other reason — a Symbol like `#boom`, an exception — is a **crash**: it is logged, a `#transient` child is restarted, and any process linked to the actor (its supervisor, for a supervised child — `spawn`, `spawnWith:`, `spawnAs:` and `spawnWith:as:` do not link the actor to its creator) receives the exit signal, as with any OTP process exit.
- Stopping itself from `initialize` (`self stop` or `self stopWith:`) makes the `spawn` fail, since the actor is gone before it is handed back.
- A stop requested earlier in a method still happens if the method then raises: the caller gets the error, then the actor stops.

**Spawn with a monitor (BT-4104).** `Worker spawnMonitored` and `Worker spawnMonitoredWith: initArgs` answer a `{actor, ref}` Tuple (`at: 1` / `at: 2`) whose monitor is created atomically with the process. A separate `X spawn` followed by `monitor` reports `{#DOWN, ref, #process, pid, #noproc}` for an actor that exits straight after `initialize` (for example a `continueWith:` step ending in `stopWith: #normal`); `spawnMonitored` delivers the real reason (`#normal` here). Failures raise `instantiation_error` like `spawn`, leaving no stray monitor. The actor is not linked, and supervisor classes do not support these selectors (OTP has no atomic supervisor start plus monitor).

**The monitor belongs to the process that runs the spawn.** That is the sender, for a static send (`Worker spawnMonitored`) and a dynamic one (`cls spawnMonitored`, `perform:`) alike, and for a class method the sender calls: sent from an actor or Server method, the `#DOWN` reaches that process's `handleInfo:`. Linked and named-and-monitored variants are follow-ups.

**Spawn with a monitor, without waiting (BT-4477).** `Worker spawnMonitoredAsync` and `Worker spawnMonitoredAsyncWith: initArgs` answer the same `{actor, ref}` Tuple as `spawnMonitored`, but at once: the caller does not wait for the new actor's `init/1` or `initialize`. A process that starts a short-lived worker per request (an HTTP/2 connection with one process per stream) pays no start-up wait in its own loop. The monitor is still created atomically with the process, so a worker that ends immediately delivers its real reason, never `#noproc`.

- An `initialize` or `init/1` failure cannot be raised to the caller, which has already moved on. It arrives as the `{#DOWN, ref, #process, pid, reason}` message.
- Messages sent to the actor before `initialize` finishes queue in its mailbox and are handled after it, as with any actor.
- The actor is not linked, the monitor belongs to the process that runs the spawn (same rule as `spawnMonitored`), and supervisor classes and `native:` actors do not support it. A non-Dictionary `initArgs` and an abstract class still raise at the call.
- Only the monitored form exists: the `#DOWN` is the only way the caller learns of a failed start. A plain asynchronous `spawn` can follow if needed.

**Initialization chaining** — `initialize` methods defined on ancestors run automatically, parent-first, before the child's own `initialize`. State threads through each call so the child sees the parent's mutations. Do **not** write `super initialize` yourself — the compiler warns on redundant `super initialize` sends inside an Actor's `initialize`. After the full chain runs, any typed `state:` field without a default (on the child or any ancestor, including cross-file parents) must have been assigned, or the actor crashes with `UninitializedStateError` naming the owning class. See [ADR 0078](ADR/0078-actor-initialize-inheritance.md).

**When a superclass changes in a running system** (a reload, `>>`, a new superclass), its subclasses follow without being recompiled, unless it becomes [another kind of class](known-limitations.md#a-superclass-that-becomes-another-kind-of-class) or an inherited field becomes `late`; a workspace then compiles them again. Each actor start reads which `initialize` methods run and which fields must be assigned, and whether the actor traps exits because a class above it has a `terminate:` or an `onLinkedExit:reason:`. An actor that is already running has done its `initialize`, and keeps trapping exits or not as when it started: a `terminate:` that a superclass gains later runs at `stop`, but at a supervisor's shutdown only for actors started after the change.

## Secret State and Selectors (BT-4567)

An actor holding secrets (tokens, PKCE verifiers, passwords) can keep them out of OTP status output and crash reports by declaring them with two class-side methods:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Actor subclass: SessionStore
  state: verifier :: String | Nil = nil

  /// State slots redacted in the formatted state of status and crash reports.
  class secretState -> List(Symbol) => #(#verifier)

  /// Messages whose arguments and replies are redacted in formatted status, sys logs and crash reports.
  class secretSelectors -> List(Symbol) => #(#create:boundTo:, #consume:boundTo:)
```

Every actor has a compiled `format_status/1` that applies the declarations:

| Where | What is redacted |
|-------|------------------|
| `sys:get_status` state, and a crash report's state | each `secretState` slot's value becomes `"[redacted]"`; other slots are unchanged |
| a crash report's last message | a send of a `secretSelectors` selector keeps its selector, but its arguments become `"[redacted]"` (also for `perform:` of that selector) |
| `sys:get_status` logged events and a crash report's log (with `sys:log` on) | incoming secret sends, the reply to a secret call, and the state in each entry, as above |
| the same logged events, last message and mailbox, when `secretSelectors` lists `#handleInfo:` | every plain message (see below) |
| `inspect` (the Inspector), and the REPL, MCP and workspace views of an actor's state | each `secretState` slot's value becomes `"[redacted]"`; for a `native:` actor, each slot its backing module exports (see below) |
| the separate `proc_lib` crash report a crashing actor also writes | secret sends still queued in its mailbox (`messages`), and in its process dictionary (`dictionary`) secret-selector entries in the pending `continueWith:` queue and in the messages that the actor sent itself later (`(self after: ms) look`), the reason of a watched actor's end for a secret selector (`watch:then:`), and secret slots in any actor state still held there, redacted as above by a logger filter the runtime installs |
| a supervisor's reports about a child (start, crash, restart, failed start), the report of a supervisor that itself crashes, and the Inspector's view of a supervisor | in the child's start arguments (`withArgs:`, `startChild:`), the value given for each `secretState` slot becomes `"[redacted]"`, by the same filter (BT-6768). This includes `startChild:` requests still queued when a dynamic supervisor crashes |
| the same logged events, last message and mailbox, for the answer to `self ask:then:` or of a `PendingCall` | nothing needs declaring: the answer becomes `"[redacted]"` in every actor, because the message does not say which selector it answers ([ADR 0168](ADR/0168-pending-calls.md)) |
| the caller of a send that fails (dead actor, timeout, unreachable node) | nothing needs declaring: the `actor_dead`, `timeout` or `node_down` error names the selector and holds no arguments, for any selector, and the dispatch telemetry events and traces of that send leave the request out. If the actor crashed, its own crash reason is still in those events and traces, with any value that reason carries (see below). Erlang code that uses `gen_server:call` on the actor's pid itself gets OTP's exit reason, which holds the whole request |

- **Another node gets the redacted report (BT-6958).** OTP also sends a log event to the node that started the process: a release's `remote_console`, any `erl -remsh`, an attached IDE. The runtime redacts the event before it leaves this node, so that node needs neither the classes nor any filter. If it cannot do that (an OTP release that changed its logger), it logs a warning at start and sends such events to no other node; this node's log has them, redacted. For a moment while the runtime starts, and after OTP stopped its forwarding process for overload (off by default), events meant for another node can be lost. They are never sent unredacted, and this node's log has them.
- Both methods default to `#()` on `Actor`, which leaves status output as it is, except for the answers of pending calls. A subclass's lists **add to** its superclass's.
- The body must be a **literal list of symbols**: the compiler reads it at compile time and bakes it into the actor module, so no user code runs while OTP formats a status or crash report. Anything else is a compile error. A `secretState` name that is not a state slot, or a `secretSelectors` name the class does not understand, is a compile warning. Calling `SessionStore secretState` still answers the class's own list.
- **Plain messages (BT-6762).** A message sent with `aServer pid send: msg`, `Timer send:to:after:` or `monitor` has no selector to list. (`self watch:then:` has: list the method that it names.) List `#handleInfo:` in `secretSelectors` to redact all of them for that server: `{#loaded, definition}` shows as `{#loaded, "[redacted]"}`, a Value shows its class name in the same form, a message that is a bare symbol (`#tick`) is unchanged, and anything else (a String, a List, a tuple that does not start with a symbol) shows only `"[redacted]"`. It applies to every plain message, so one nobody thought to list is covered too.
- **This protects logs and views; it is not an access control.** Anyone with Erlang access to the node (a remote shell, `observer`, or FFI calls such as `Erlang sys get_state:`) can read an actor's memory. `sys:get_state`, `sys:log(Pid, get)`, `sys:log(Pid, print)`, `sys:log_to_file`, `sys:trace`, and the raw process dictionary and debug terms that `sys:get_status` returns beside the formatted status all show raw values, and with `sys:log` on that debug term holds the whole raw log. Don't print or log those results for an actor with secrets.
- The crash **reason** and its stacktrace are not redacted by these declarations in the actor's own `gen_server` crash report, or in the dispatch telemetry and trace of the send that failed. The `proc_lib` report and a supervisor's reports redact only a value stored under a secret slot's name in a Dictionary there. Don't raise an error whose message or value carries a secret. A raw Erlang error inside a method (a failed match, a `function_clause`) can also carry slot values in its reason or stacktrace.
- **A declaration also hides error texts in the IDE's Inspector (BT-7386).** The Inspector lists the actors that ended with an error. The text of an error can quote anything, and nothing shows where a value in it came from. So as soon as one class of the project, or of a package it uses, declares `secretState`, `secretSelectors` or `secretFields`, the Inspector shows no error's text, for any actor. The kind of error, the method and the line stay, and the log has the text.
- Native actors (`native:`, ADR 0056) are not covered: their backing gen_server is hand-written, so declaring either method on one is a warning. Implement `format_status/1` in the backing module instead. To redact its state in the Inspector and the `inspect` views, and its start arguments in a supervisor's reports, export `'__beamtalk_secrets'/0` from the backing module. Only values under a listed key of a Dictionary are found, so a state kept in an Erlang record is shown as it is; see [Native Erlang Integration](beamtalk-native-erlang.md#key-rules).
- **A `printString` that hides a field does not protect a crash log.** A crash log writes a value as its raw Erlang term, not its `printString`. Declare the field in the value's `class secretFields`: it is then redacted wherever the value is, also in a slot, a message or a crash reason that these two lists do not name (see [Secret Fields of a Value](guide-classes-and-values.md#secret-fields)).
- A supervisor class declares no secrets, so its own start arguments (`superviseWith:`) are not covered. Don't log or inspect a supervisor that is started with a secret under a name no child's `secretState` lists.
- Declare both methods in the class's own file (in the class body, or as a same-file `SessionStore class >> secretState => ...`). The compiler bakes the list in from that file; a `class >> secretState` in another file is a compile error (cross-file extension methods were removed, ADR 0152).
- `fieldAt:` and an actor's own accessors answer the real value.

## Hibernating Idle Actors (BT-6858)

An actor that waits keeps the heap its last work left behind, garbage included. A program with many waiting actors can get that memory back: a class asks for its actors to hibernate after being idle for a while.

```beamtalk
Actor subclass: WaitingWorkflow
  state: step = 0

  /// Hibernate after five idle seconds.
  class hibernateAfter -> Timeout => 5000

  advance => self.step := self.step + 1

WaitingWorkflow hibernateAfter
// => 5000
Actor hibernateAfter
// => #infinity
```

A hibernating actor has had a full garbage collection, and its heap holds only its live data. Any message wakes it, and it keeps its state. The value is OTP's `hibernate_after`: the time restarts with each message, so a busy actor never hibernates.

- **The value** is a literal: a whole number of milliseconds from 0 to 4294967295, or `#infinity` (never), the default. The compiler reads it at compile time, as it does `secretState`, so no user code runs when an actor starts. Anything else, `60 * 1000` included, is a compile error. A subclass inherits the value, and can turn it off with `#infinity`.
- **What it saves.** 10,000 idle actors that had done some work took 21.0 KiB each, and 1.4 KiB each when hibernating (OTP 28, `runtime/perf/bench_hibernate.escript`). How much you save depends on the garbage your actors leave: an actor with a large live state keeps that state.
- **What it costs.** In the same measurement the first message to a hibernating actor took about 9 µs instead of 4 µs, and one that did some work about 25 µs instead of 13 µs, since the heap has to grow again. Going into hibernation costs a full collection.
- **When not to use it.** Leave the default for an actor that gets messages all the time, for a few long-lived actors whose memory does not matter, and for one with a large live state, which every hibernation copies. Don't choose a time shorter than the usual gap between two messages, or the actor pays for hibernating again and again: seconds are a better start than milliseconds.
- **Every way to start an actor** uses it: `spawn`, `spawnWith:`, the monitored and named variants, `spawnOn:`, a supervisor's children, and the generated `start_link/1,2` that an Erlang or Elixir host calls. A `native:` class that declares or inherits a number needs a backing module that exports `start_link/2`, otherwise it cannot start; see [Native Erlang Integration](beamtalk-native-erlang.md#key-rules).
- **Reload.** The value is taken when an actor starts, because a running `gen_server` cannot change it. A reload that changes it applies to actors started afterwards, restarts by a supervisor included; running actors keep the value they started with. Replacing the code of a class does not depend on it: hibernating actors are migrated and run the new methods like any other. A migration wakes them, and they hibernate again once they have been idle for the same time.
- **Everything else wakes it as a message does:** a `continueWith:` step, a timer, the answer of a `PendingCall`, a monitor's `#DOWN`, `sys:suspend`, and looking at the actor with `inspect` or `sys:get_state`. An actor that waits inside a method, for the reply to a send, is not idle and does not hibernate.

## Sendability Tiers (ADR 0103)

Because a BEAM send *copies* the term, whether a value survives crossing a
process boundary depends on its class kind. The type checker derives a
**sendability tier** for every inferred type and warns (advisory only, per ADR
0100) when a value's tier is too weak for the boundary it crosses. No new
annotations are required for the common case — the class kind *is* the
annotation.

| Tier | What it is | Boundary behaviour |
|---|---|---|
| `Sendable` | Value kinds, primitives, symbols, `Reference` | copies perfectly — always fine |
| `SendableRef` | Actor kinds and the builtin `Pid` | copies the reference; identity preserved (hover-visible; no v1 diagnostic) |
| `HandleScoped(#scope)` | Object kinds wrapping a scoped runtime handle | `#process` handles warn when sent; `#node` handles are silent in v1 |
| `Unknown` | `Dynamic` / untyped FFI / unclassified Object | silent (nothing to grade on) |

A `Value` composes structurally, inheriting the **weakest** tier of its fields,
and generic collections inherit their element tier (`List(Port)` is
`HandleScoped`). The builtin table classifies the canonical hazards directly:
`Pid` → `SendableRef`, `Port`/`FileHandle` → `HandleScoped(#process)`,
`Reference` → `Sendable`, `Subscription` → `HandleScoped(#node)`.

**Checked boundaries** (a `HandleScoped(#process)` value warns): actor message
arguments, `spawnWith:` initial-state maps, blocks sent to actors (including
`Timer every:do:` and postfix `!` casts), and Announcement payloads. Local
blocks (`do:`, `collect:`, `ifTrue:`) and self-sends do not warn.

### Declaring handle scope

A user `Object subclass:` that wraps runtime state may declare its scope with a
class-side `handleScope:` clause. The value is symbol-valued and the set is
open (`#process` and `#node` ship first); undeclared Object kinds stay
`Unknown` (silent).

```beamtalk
// node-global handle: fine to send within the node, not across nodes
sealed typed Object subclass: MetricsTable
  handleScope: #node
```

`handleScope:` is only meaningful on `Object`-kind classes (a `Value`/`Actor`
declaration is an advisory no-op). A companion lint nudges FFI-wrapping
(`native:`) Object classes that carry instance behaviour but declare no scope.
Suppress a sendability finding with `@expect sendability`.

Header clauses are parsed in a fixed order — write them as:
`modifiers` → `Superclass subclass: Name(TypeParams)` → `native: module` →
`handleScope: #scope`. In particular `native:` must precede `handleScope:`;
reversing them (`handleScope: #process native: pb`) silently drops the
`native:` clause (it falls into the class body).

## Showing an actor on the Transcript

`Transcript show:`, `showCr:` and the console render an actor the way
`displayString`, string interpolation and the REPL do (ADR 0094,
[BT-5894](https://linear.app/beamtalk/issue/BT-5894)): through its
`printString`, so an override is shown, also when the actor is nested in a
collection.

- An actor with no override shows `Actor(Class, pid)`.
- A `printString` that raises, answers a non-String, or does not answer in
  time, a dead actor, and an exhausted budget all show `Actor(Class, pid)`.
  The Transcript never hangs on them.
- All actors in one `show:` share a single 250 ms budget; once spent, the
  remaining actors show the label without being messaged.
- `Transcript show: self` inside the actor's own method runs the override
  in-process on the current state. It sends nothing, so it cannot deadlock.
  That in-process override is the actor's own code and is not time-limited.

The rule lives in `beamtalk_actor_print`, shared with the REPL result encoder.

## Actor Message Passing

Beamtalk uses **sync-by-default** actor message passing (ADR 0043). The `.` message send operator uses `gen_server:call`, which blocks the caller until the actor processes the message and returns a value. This is the same natural synchronous feel as Smalltalk, while preserving full process isolation and fault tolerance.

### Default: Sync with Direct Return

```beamtalk
// Load the Counter actor
Workspace load: "examples/getting-started/src/counter.bt"

// Spawn an actor — returns a reference
c := Counter spawn

// Messages to actors return values directly
c increment             // => 1
c increment             // => 2
c getValue              // => 2
```

The method's return value is the reply. A sync method can instead **defer** its reply with `self deferReply` (OTP `{noreply, State}` + `gen_server:reply/2`) and answer the caller later; see [Deferred Replies](guide-servers-and-timers.md#deferred-replies-deferreply). An actor that must not wait for an answer asks with `(self ask: agent then: #answered:) run: prompt`; see [When the Answer Comes Later](guide-servers-and-timers.md#when-the-answer-comes-later).

### REPL and Compiled Code

Actor sends behave identically in REPL and compiled code — both return values directly:

```text
> c := Counter spawn
Actor(Counter, _)

> c increment
1

> c increment
2

> c getValue
2
```

### Explicit Async Cast (`!`)

For fire-and-forget scenarios, use the `!` (bang) operator, which uses `gen_server:cast` and returns immediately:

```beamtalk
// Fire-and-forget — does not block; the statement evaluates to nil
c increment!
```

The `!` is **postfix** — it terminates the send it follows; it is not an infix
operator. A cast (`receiver selector!`) is a statement, not an expression. It is
legal as a bare statement, including as the last statement of a method or block,
and it evaluates to `nil`: a method or block that ends in a cast answers `nil`,
the same as an empty block. A cast anywhere its value would be used (an
assignment right-hand side, an argument, parentheses, a cascade, a `^` return,
or the end of a pipeline) is a compile error: "Cast (!) has no return value and
cannot be used in an expression. Use . for a synchronous call."

Use `!` when you intentionally don't need the result and don't want to block.

An error raised by a method sent with `!` has no caller to go to, so it
crashes the actor, as in OTP (ADR 0134): `terminate:` runs with the error as
its reason, `onExit:` observers receive it, and a supervisor restarts the
actor according to its policy. If a failure is expected and should not stop
the actor, handle it inside the method with `on:do:`. A sync send (`.`) is
unaffected: its error is returned to the caller and the actor carries on.

A cast that the actor has **no method for** is different (ADR 0172). None of the
actor's code ran, and the mistake is the sender's. It is an error in the log, with
the class and the selector, and the actor carries on with its state:

```text
[error] Counter does not understand 'incremnt', sent with !. It had no effect
```

- The compiler checks a cast like the same send without `!`: a wrong name, a
  wrong number of arguments or a wrong type gets the same diagnostic. If it
  doesn't know the receiver's type, it says nothing.
- `worker perform: name!` is a cast of `name`.
- A class that has or inherits a `doesNotUnderstand:args:` gets the message there. An
  error raised in it crashes the actor.
- An unknown message sent *inside* the method crashes the actor, like any other
  error there. So does an unknown step of `continueWith:`.
- A `Pid` is not an actor reference. `aPid foo!` has no effect: it is a
  compile-time hint, and an error in the log.
- `beamtalk test` fails a test during which such a cast was logged. See
  [Messages that nobody understands](guide-tests-and-warnings.md#messages-that-nobody-understands).

`self foo!` inside an actor's own method is a real cast to the actor's own
mailbox: `foo` runs after the current message finishes, and its field writes
are kept. It does not run inline, so the rest of the current method does not
see its effects.

A send to a local bound to `self` (`other := self. other setX: 7`) works
like a self-send on the live state (ADR 0137): it runs against the actor's
current fields and its writes are kept, whether `self` got there by
assignment, as an argument, via `yourself`, or out of a collection. It is an
ordinary send, not a statically resolved self-send, so it pays the dispatch
cost; prefer `self` directly where that matters.

### Deadlock Prevention

Because `.` sends block the caller (gen_server:call), two actors calling each other would deadlock. A cycle of synchronous calls (A calls B, B calls A) is detected immediately through the call stack and raises `#deadlock_detected`. A call that is simply not answered raises `#timeout` after the default **5000ms**:

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// DeadlockA calls DeadlockB, which calls DeadlockA — detected at once, no 5s wait
self should: [a callPeer] raise: #deadlock_detected
```

**In `initialize`:** whoever spawns an actor waits for its `initialize`. If that sends to the spawner, or to an actor that waits for the spawner, it is the same cycle and raises `#deadlock_detected`, which the spawner gets as the `reason` of the `InstantiationError`. Send with `!` there, or call back in a `self continueWith:` step, which runs when the spawn has returned.

Not detected are cycles through a process that is no actor's own method: an `initialize` that calls its supervisor, or the actor that asked the supervisor for the child, and one that calls back from another node (`spawnOn:`). Those end in `#timeout`.

Design actor interactions to avoid circular synchronous calls. Use `!` (cast) when an actor needs to notify another without expecting a response.

### Custom Timeouts

The default `.` send timeout is 5000ms. For actors that may take longer (database queries, HTTP calls), use `withTimeout:` to create a timeout proxy:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Wrap an actor with a custom timeout (milliseconds)
slowDb := db withTimeout: 30000
slowDb query: sql              // forwarded with 30s timeout
slowDb stop                    // stop the proxy when done

// Infinite timeout (use with care — blocks indefinitely)
infDb := db withTimeout: #infinity
infDb query: sql
infDb stop
```

`withTimeout:` returns a `TimeoutProxy` — a lightweight actor that forwards ordinary messages to the target via `doesNotUnderstand:args:` using the specified timeout. Lifecycle messages such as `stop` apply to the proxy itself, not the target. This is pure message passing with no special syntax or reserved keywords. The timeout is an Integer or a `Duration` from 0 to 4294967295 ms, or `#infinity`; anything else raises a `type_error` at `withTimeout:`.

**Lifecycle:** The proxy is a separate actor process. Capture the reference and call `stop` when finished to avoid leaking processes.

### Static Typing of Actor Protocols (ADR 0104)

An `Actor subclass:`'s public method set *is* its message protocol — the checker types actor sends exactly as ordinary method sends, with no parallel channel type and no new syntax. Four typing rules apply (all advisory per [ADR 0100](ADR/0100-open-world-diagnostic-policy.md), and static-only — no runtime, codegen, or wire change):

1. **A sync send types as the method's return.** `c increment` on a `Counter` whose `increment` declares (or infers) `-> Integer` types as `Integer`, and forwards its declared/inferred return to callers:

   ```beamtalk
   c := Counter spawn
   c increment          // :: Integer — the method's declared/inferred return
   ```

2. **A bare cast (`!`) types as `Nil`.** It is checked like the same send without `!`. The fire-and-forget `gen_server:cast` has no synchronous reply, so a cast *statement* evaluates to `Nil` regardless of the target method's return type. (Using a cast's value in an assignment, return, or argument is already a compile error — see **Explicit Async Cast** above). One consequence: a method declaring a non-`Nil` return whose body *ends* in a bare cast now warns "body returns Nil" — usually a genuine bug where a mutator returns nothing:

   <!-- btskip: method or declaration shown without its enclosing class -->
   ```beamtalk
   c increment!         // :: Nil — no reply is awaited

   // ⚠️ Method 'bump' declares return type Integer, but body returns Nil
   bump -> Integer => c increment!
   ```

3. **`spawnWith:` keys are checked against `state:` slots.** The keys of a literal init-state map are validated against the actor's declared `state:` slots; an unknown key is a Warning (a provably-failing construction, not merely an unresolved selector) with a typo suggestion naming the nearest slot. When a slot is typed, the literal value's type is checked against it too:

   <!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
   ```beamtalk
   Counter spawnWith: #{#count => 0}     // :: Counter — key `count` is a declared slot
   Counter spawnWith: #{#cuont => 0}     // ⚠️ unknown state key `cuont` — did you mean `count`?
   ```

   Only a *literal* map is inspected; a `spawnWith:` argument flowing in through a variable is not key-checked. The rule fires only for `Actor subclass:` receivers.

   **Supplying a `late` slot by key counts as assigned.** `spawn`'s `init/1` merges the declared defaults with the caller's map, caller winning, so `CodexClient spawnWith: #{#proc => aFakeSubprocess}` puts `proc` in the state map even though it is declared `late` — this is legitimate dependency injection (substituting a value for a slot normally acquired by a lifecycle call), not a violation of `late`'s "absent until assigned" contract, and it also satisfies the [Definite Assignment](guide-types.md#fields-without-a-default) construction-site check the same way supplying any other unassigned slot does. See [`late` Slots](guide-types.md#late-slots) above.

4. **`withTimeout:` is transparent; cross-process DNU grades like a local send.** `withTimeout:` returns a value typed as the *wrapped* actor (not the opaque `TimeoutProxy`), so forwarded calls resolve the wrapped class's real return types. A timeout raises rather than returning, so method return types are unchanged. An unknown selector on a statically-known actor gets the same knowledge-graded [ADR 0100](ADR/0100-open-world-diagnostic-policy.md) diagnostic as a local send — the process boundary is invisible to the checker:

   <!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
   ```beamtalk
   (db withTimeout: 30000) query: sql    // resolves query:'s real return, not Dynamic

   logger := Logger spawn
   logger logg: "hi"                     // ⚠️ Logger does not understand 'logg:' — did you mean 'log:'?
   ```

See [ADR 0104](ADR/0104-typed-actor-protocols.md) for the full rationale, prior art, and the metaclass-aware constructor inference (ADR 0083) that types `spawn` / `spawnWith:`.

### BEAM Mapping

| Beamtalk | BEAM |
|----------|------|
| `.` send (sync) | `gen_server:call` — blocks until reply |
| `!` send (async cast) | `gen_server:cast` — returns immediately |
| Timeout | `gen_server:call` default 5000ms timeout |
| `withTimeout:` | Proxy wrapping `gen_server:call/3` with custom timeout |

### Caller-Process Class Method Dispatch

A class method runs in the caller's process ([Class-Side Methods](guide-classes-and-values.md#class-side-methods)), so a long-running class method (batch processing, report generation) does not block other messages to the class, and no special send is needed. `perform:withArguments:` follows the same rule:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
MyClass computeReport                              // runs in the caller
MyClass perform: #add:to: withArguments: #(3, 7)   // so does this
```

`performLocally:withArguments:` is removed (ADR 0153); use `perform:withArguments:`.

### PersistentTerm: build-once computed constants (ADR 0153)

`PersistentTerm` is a sealed, class-side facade over Erlang's `persistent_term`, beside `ProcessDictionary`. It holds a value that is expensive to build and read many times, such as a lookup table. There is no `at:put:`.

```beamtalk
Object subclass: HpackHuffman
  class tables -> Tuple =>
    PersistentTerm at: #hpack_huffman_tables ifAbsentPut: [self buildTables]
```

| Method | Answers |
|---|---|
| `PersistentTerm at: key ifAbsentPut: block` | The stored value. On a miss it runs `block`, stores the result and answers it |
| `PersistentTerm at: key ifAbsent: block` | The stored value, or the block's value. Stores nothing |
| `PersistentTerm includesKey: key` | Whether a value is stored (a stored `nil` counts) |
| `PersistentTerm erase: key` | `true` if a value was removed. **Forces a global GC** |

Rules:

- **Build-once only.** Reads copy nothing; `erase:` makes the VM scan every process heap. Use an Actor or `Ets` for anything that changes.
- **One build per key; the first value wins (BT-5191).** A miss takes a node-local lock for its key, reads again, and only then runs the block and stores. A process that misses while another is building waits and answers the stored value without running its own block, so every caller answers the one stored value and nothing is replaced. Hits take no lock. A block that hangs holds up every other caller of that key for up to 60 s, after which each waiter raises a `runtime_error` (if the builder dies, the next waiter builds); a block that asks for its own key, directly or through another process that waits on it, raises a `runtime_error`. A raising block stores nothing and is run again on the next call.
- **Do not store a pid, port, actor, class, `Ets` handle or block.** On a miss, a value that is itself a pid, an actor or a class raises a `type_error` naming the key; store a registered name and look the process up. A process identity nested inside a larger value is not detected.
- **Keys are node-global; namespacing is by convention only.** Two packages that use the same key share one value: whichever builds first wins and the other silently gets it. Prefix every key with your package name (`#mypkg_tables`). The helper stores under `{beamtalk_persistent_term, Key}`, so a key cannot collide with the runtime's own `persistent_term` keys.
- **Nothing is cleared on reload.** A value stays until `erase:` or the node stops. When its shape changes, change the key (`#mypkg_tables_v2`); in the REPL, `PersistentTerm erase:` rebuilds it on the next read. This is a deliberate exception to principles §4: after the builder method is edited at the REPL the stored value is stale, while `beamtalk run` builds it fresh.
- **Tests.** The store is node-global: a test class that uses fixed keys overrides `class serial -> Boolean => true`, or uses keys unique to the test.

### Passing Blocks Through Class Methods

*See also:* `class-method-process-resource` flags process-tied resources created in a class method that runs in the caller (see [Class-Side Methods](guide-classes-and-values.md#class-side-methods)).

**Class methods run in the caller, and so do their blocks ([ADR 0142](ADR/0142-class-process-owns-only-class-state.md), [ADR 0153](ADR/0153-remove-class-variables.md)).** A class has no state and no process of its own, so a class method, a constructor included, runs in the caller's process, however it is reached: statically, through a variable, `perform:`, `Beamtalk classNamed:`, or a class passed as an argument. A block passed into it runs where it was written (inside an actor, that is at home in the [ADR 0137](ADR/0137-actor-closures-see-live-state.md) sense), `self()` and the process dictionary are the caller's, links, monitors, timers and FFI resources it creates belong to the caller, there is no `class_send` timeout, an `exit` inside the method exits the caller, and messaging the same class from inside does not raise `dispatch_error`. Calls are not serialised: two callers run the method at once. `self` is still the class object (the real class reference, even for an inherited method), so `self new`, `self new:`, `self spawn`, `self spawnWith:`, `self class` and class-side self-sends behave as in any other class method (BT-4029). This matters most when building a `Collection` subclass: implementing `do:` by delegating to a class-side helper works, and so does a helper that reaches back into its own class.

```beamtalk
Object subclass: Driver
  class run: aBlock over: aList -> Nil =>
    aList do: [:x | aBlock value: x]    // aBlock runs in the caller
    nil

Collection subclass: Batch
  field: items :: List = #()
  class withAll: list :: List -> Batch => self new: #{#items => list}
  size -> Integer => self.items size

  do: block :: Block -> Nil =>
    Driver run: block over: self.items
    nil

  printString -> String => "Batch"
```

Sends to a class from its own methods:

- **Re-entrant class sends.** A block can message the class whose method it was passed to, and a class method, a constructor included, can message its own class: no process waits for itself. A class method or a constructor can also remove its own class. The class is gone then, but unless the removal is the last thing that the method does, `removeFromSystem` raises a `runtime_error`: code that still runs can't be unloaded. In a constructor of a development build it always raises, because the development check runs after the body.
- **Naming a class sends to that class.** `Base foo` inside a class method that a subclass `C` inherits runs `Base`'s `foo` with `self` bound to `Base`, not to `C` ([BT-4317](https://linear.app/beamtalk/issue/BT-4317)).

Non-local return (`^`) from such a block unwinds the enclosing method, as anywhere else.

For state shared between callers, use an Actor, `AtomicCounter`, `Ets` or `PersistentTerm`; see [A class has no state](guide-classes-and-values.md#a-class-has-no-state).

**Hot-patching and direct calls.** A literal send of a class method the class defines or inherits compiles to a *guarded* direct call. While nothing that the call relies on has changed since the node started, a class module calls the method after one check of the class's guard ([ADR 0166](ADR/0166-type-guided-guarded-sends.md), decision 6b). After such a change (until the node restarts), and always in code typed at the prompt or in a script, it reads one `persistent_term` key for that call target, holding the class reference the method receives, which the runtime installs only while the class's direct-call flag holds (`beamtalk_class_shadow_flags:direct_call_ok/2`, which a runtime class-method fun on the class turns off: the fun, not the compiled method, answers), a dynamic send would run that same compiled method in the caller and the method is still exported; otherwise it falls back to the ordinary class send, which answers what a dynamic send answers. For an inherited method the call goes to the class that defines it, with the class you named as `self`; when that class, or one between the two, comes to define the selector, the send runs that method instead. A few methods inherited from `Actor`, `Supervisor`, `DynamicSupervisor` and `TestCase` are answered by the runtime, so sends of methods inherited from those four stay ordinary class sends. Reloading a class, re-parenting it, `removeSelector:`, a runtime class-method fun or the removal of the class all erase the flag and those keys, so code compiled earlier follows the change without being recompiled. A reload erases them while the old code is still current, so a static send of a method the reload dropped answers what a dynamic send answers, never `undef`. The key also names the class, so after `renameTo:` (or when a removed class's module name is reused) a call site that still names the old class does not reach the new one. A descendant's flag is erased just after an ancestor's change is written, so for a moment a descendant's static send can still run in the caller: the same window a reload has for its own new code.

The `new`/`new:` direct-construction verdicts of `Value` classes are baked into each compiled module, and the runtime checks them against the class's ancestors. If a class gains a class-side `new` or `new:`, also at run time through `ClassBuilder classMethods:`, its subclasses use it from the next send, without being recompiled.

**Errors.**

| Error kind | Raised when |
|---|---|
| `abi_mismatch` | The loader refuses a compiled class module built for a different runtime ABI (every module compiled before ADR 0153 included): recompile. See below. |
| `restart_required` | The loader refuses a new version of a stdlib class that changes a method which compiled code runs in place of a send. See below. |

**Class-module ABI.** Every compiled class module records the runtime ABI it was built for as `module_abi` (currently `10`) in `__beamtalk_meta/0`. The loader (class registration, hot reload, and the release upgrade preflight) refuses a module whose `module_abi` is missing or differs from the running runtime's, with a structured `abi_mismatch` error that names the module and says to recompile. Every module compiled before ADR 0153 declares no `module_abi` (it declared `class_var_abi` instead) and is refused this way, not with an `undef` from a deleted runtime module. This gate is the backstop behind the build stamp: a normal build is invalidated when `BEAMTALK_VERSION` changes, so a stale BEAM rarely reaches it. Hot upgrades across a release that changed the ABI are not supported: recompile every package (`beamtalk clean --all`, then `beamtalk build`) and restart the node. A refused load leaves the class's current code and its actors as they are, and a send to a class that never loaded names the refusal. The loader checks a module when it is loaded, not the ones that already run.

**Stdlib methods that need a restart.** A running node loads a new version of any class of yours, and of the stdlib with one exception. The compiler runs some stdlib methods in place, without a send: the loops of `Integer`, `List` and `Dictionary`, folds whose block assigns a captured variable (`count:`, `inject:into:` and the like, on any collection), arithmetic, comparisons, `++`, conditionals such as `ifTrue:` and `ifNil:`, the messages of a `Block`, and reads of a receiver declared a `List` (`first`, `rest`, `isEmpty`, `size`) or a `Tuple` (`at:`, `size`). A new `List>>do:` would answer some call sites and not others, so a stdlib module that changes the source of such a method is refused with a structured `restart_required` error that names the method. The running version stays in place. To use the new one, restart the node or the workspace from the new build. A change to comment lines only, or to any other method, loads. The list is derived from the compiler and is in `runtime/apps/beamtalk_runtime/include/beamtalk_inlined_methods.hrl` ([BT-7071](https://linear.app/beamtalk/issue/BT-7071)).

### Actor-to-Actor Coordination

Because `.` sends are synchronous, when an actor method calls another actor internally, the caller **waits** for the nested call to complete before continuing. The sync barrier pattern (explicit round-trip queries) is generally no longer needed:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// With sync-by-default: bus notify: calls receive: on each subscriber
// synchronously. When notify: returns, all subscribers have processed it.
bus notify: "hello".
col eventCount          // => 1 (already processed)
```

The sync barrier pattern is only needed when using `!` (cast) sends internally:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// If bus uses `!` internally to forward to subscriber:
bus notify: "hello".    // bus sends subscriber ! receive: "hello" internally
col events.             // barrier: ensures col processed the cast message
col eventCount          // => 1 (now correctly reflects the event)
```

## Named Actor Registration (ADR 0079)

Named actor registration gives a process a **stable identity** (a `Symbol`) that survives supervised restarts. A name-resolving proxy re-resolves the name on every message send, so a held reference keeps working even when the underlying actor is restarted with a fresh pid.

Under the hood this maps directly to OTP's process registry (`erlang:register/2`, `gen_server:start_link({local, Name}, ...)`), so registered Beamtalk actors show up in `observer`, `recon`, and `erlang:registered/0` with the names you chose.

### API Surface

| Method | Kind | Returns | Semantics |
|--------|------|---------|-----------|
| `Class spawnAs: name` | class-side | `Result(Self, Error)` | Atomic spawn + register: the name is registered during process startup, as by `gen_server:start_link({local, Name}, ...)`, but the new actor is then unlinked from the caller, so it outlives the process that started it. |
| `Class spawnWith: initArgs as: name` | class-side | `Result(Self, Error)` | Same as `spawnAs:` but with initialization arguments. |
| `Class named: name` | class-side | `Result(Self, Error)` | Look up a registered actor. `Self` resolves to the receiver class at the call site, so `Counter named:` returns a `Counter`. |
| `Actor allRegistered` | class-side | `List(Actor)` | Enumerates currently-registered Beamtalk actors. Excludes raw OTP-registered processes (`kernel_sup`, `logger`, …). |
| `actor registerAs: name` | instance | `Result(Self, Error)` | Register an already-spawned actor. Non-atomic — prefer `spawnAs:` when the name is known up front. |
| `actor unregister` | instance | `Symbol` | `#ok`. Idempotent — unregistering an unregistered actor is not an error. |
| `actor registeredName` | instance | `Symbol` or `nil` | Currently-registered name, or `nil`. |
| `actor isRegistered` | instance | `Boolean` | Whether the actor currently has a registered name. |

Supervised children gain naming through `SupervisionSpec withName:`, which tells the runtime to start the child with `{local, Name}` registration so the name is re-established every time the supervisor restarts the child:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
EventStore supervisionSpec withName: #eventStore withRestart: #permanent
```

### Errors

Registration returns `Result(Self, Error)` rather than raising — callers branch explicitly on outcome:

| Condition | Result |
|-----------|--------|
| `spawnAs:` / `registerAs:` — duplicate registration | `Result error: name_registered error` |
| `spawnAs:` / `registerAs:` — name is in the reserved list | `Result error: reserved_name error` |
| `spawnAs:` / `registerAs:` — non-Symbol name | `Result error: Type error in 'spawnAs' on Actor` |
| `Class named:` — no actor registered under this name | `Result error: name_not_registered error` |
| `Class named:` — name is registered but the actor is not a `Class` or subclass | `Result error: wrong_class error` |
| `Class named:` — the actor (or supervisor) is still starting | `Result ok:`; a send waits until its `initialize` is done |
| `Class named:` — the actor was killed, and its supervisor has not started it again yet | `Result error: name_not_registered error` |
| `Class named: … scope: #global` — the actor's node cannot be reached | `Result error: node_down error` (or `timeout`); the actor may still run there |
| Send to a proxy whose name is *not currently registered* (the target died or was unregistered after lookup) | Raises `beamtalk_error no_such_process`, except `isAlive` (`false`) and `stop`, `stopWith:`, `stopWith:timeout:` and `kill` (`#ok`) |

The asymmetry is deliberate: `named:` returns a Result because name-absence is an expected outcome the caller must branch on; sending to a vanished proxy raises because the caller has already committed to a send.

### Worked Example — Migrating from `Supervisor which:`

#### Before named registration

The pre-ADR pattern uses a supervisor-local lookup (`which:`) and an `initialize` hook to re-wire dependencies after each restart:

```beamtalk
typed Supervisor subclass: ExduraSupervisor
  strategy -> SupervisionStrategy => #restForOne
  childSpecs -> List(SupervisionSpec) =>
    storeSpec := EventStore supervisionSpec withRestart: #permanent
    poolSpec := ActivityWorkerPool supervisionSpec withRestart: #permanent
    engineSpec := WorkflowEngine supervisionSpec withRestart: #permanent
    #(storeSpec, poolSpec, engineSpec)

  // Runs after the initial start to cache pids (not after restarts).
  initialize -> Nil =>
    store := (self which: EventStore) unwrap
    pool := (self which: ActivityWorkerPool) unwrap
    engine := (self which: WorkflowEngine) unwrap
    engine initWithStore: store pool: pool
    nil
```

#### After named registration

Naming each child eliminates the `initialize` hook, and the supervisor strategy is freed from the rewire-on-restart constraint:

```beamtalk
typed Supervisor subclass: ExduraSupervisor
  strategy -> SupervisionStrategy => #oneForOne
  childSpecs -> List(SupervisionSpec) => #(
    EventStore supervisionSpec withName: #eventStore withRestart: #permanent,
    ActivityWorkerPool supervisionSpec withName: #workerPool withRestart: #permanent,
    WorkflowEngine supervisionSpec withName: #workflowEngine withRestart: #permanent
  )
  // No initialize hook — WorkflowEngine looks up its dependencies by name.
```

`WorkflowEngine` now calls `(Actor named: #eventStore) unwrap` at use-time — automatically picking up the current pid across restarts — and cross-tree consumers (HTTP handlers, REPL workspaces, tests) can reach supervised actors directly without routing through the supervisor.

### Proxy Semantics

`Class named:` returns a lightweight **name-resolving proxy**. The proxy does not cache a pid; each message send re-resolves the name via the Erlang runtime. This is the key restart-survival property:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
engine := (WorkflowEngine named: #workflowEngine) unwrap
engine runWorkflow: w1    // resolves #workflowEngine, sends to that pid
// (#workflowEngine crashes; the supervisor restarts it under the same name)
engine runWorkflow: w2    // re-resolves #workflowEngine, sends to the NEW pid
```

A few caveats the proxy intentionally does *not* paper over:

- **`watch:then:`, `monitor` and `onExit:` are pid-level** — they watch the *current* pid, not the name. A monitor does not re-arm when the supervisor restarts the process under the same name. A future "watch a name" API can be added separately; for now, prefer `isAlive` polling via the proxy when you need restart-aware liveness.
- **Equality is identity-shape-based.** Two proxies with the same name are equal. A proxy and a direct-pid reference are **not equal**, even if they currently resolve to the same pid — the whole point of a name proxy is to be a *different kind of reference*.
- **`unregister` makes the proxy dead.** After unregistering, further sends through a proxy raise `#no_such_process` even if the underlying actor is still running, and `stop` and `kill` answer `#ok` without ending it. Re-register under a new name if you want to keep routing messages through a name-resolving proxy.

### Reserved Names

A static blocklist of OTP-kernel atoms is rejected at registration time, regardless of whether the corresponding process is currently running. Attempting `spawnAs: #logger` or `spawnAs: #kernel_sup` returns `Result error: reserved_name error`.

The reserved set covers:

- OTP kernel and stdlib processes: `application_controller`, `code_server`, `erl_prim_loader`, `erl_signal_server`, `error_logger`, `erts_code_purger`, `file_server_2`, `global_group`, `global_group_check`, `global_name_server`, `inet_db`, `init`, `kernel_refc`, `kernel_safe_sup`, `kernel_sup`, `logger`, `logger_handler_watcher`, `logger_proxy`, `logger_std_h_default`, `logger_sup`, `net_kernel`, `net_sup`, `rex`, `socket_registry`, `standard_error`, `standard_error_sup`, `standard_error_writer`, `user`, `user_drv`, `user_drv_reader`, `user_drv_writer`.
- Any atom prefixed with `beamtalk_` (reserves the namespace for runtime infrastructure).

See `beamtalk_actor_registry:reserved_name/1` in the runtime for the authoritative list and the policy rationale (ADR 0079 §Errors).

### Scope

Registration is local (per-node) by default. `spawnAs: name scope: #global`, `named: name scope: #global` and `SupervisionSpec withName: n scope: #global` register cluster-wide through OTP `global` (ADR 0126). Pluggable `{via, Module, Term}` scopes are not supported.

### BEAM Mapping

| Beamtalk | BEAM |
|----------|------|
| `Class spawnAs: #foo` | `gen_server:start_link({local, foo}, Module, #{})`, then `unlink` |
| `Class spawnWith: args as: #foo` | `gen_server:start_link({local, foo}, Module, args)`, then `unlink` |
| `actor registerAs: #foo` | `erlang:register(foo, Pid)` |
| `actor unregister` | Beamtalk-wrapped idempotent `erlang:unregister(foo)` — Beamtalk catches the `badarg` raw Erlang raises when the name is absent and returns `ok`, so repeated/unnecessary unregisters are safe |
| `Class named: #foo` | `erlang:whereis(foo)` + Beamtalk class check via `'$beamtalk_actor'` process-dict marker |
| `Actor allRegistered` | `erlang:registered/0` filtered by the process-dict marker |
| Proxy send (`proxy foo`) | `gen_server:call(foo, ...)` — name-resolved per send |
| `SupervisionSpec withName:` | Child MFA uses `{beamtalk_actor_registry, spawnAs, [Name, Module, ...]}` so the supervisor re-registers the name on every restart |
