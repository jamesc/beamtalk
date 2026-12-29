# ADR 0168: Pending Calls: a Send Whose Answer Arrives as a Message

## Status
Implemented (2026-12-22), BT-6742. Accepted 2026-12-22. Amended by ADR 0172 (2026-12-28).

The owner accepted it with three decisions on the points this ADR raised:

1. The arguments keyword is `withArguments:`, not the `args:` of the first proposal (§1).
2. `timeoutError` is part of the class (§2).
3. The answer of a pending call is always hidden in every actor's crash log, with nothing to declare (§8).

> **Amended by [ADR 0172](0172-messages-between-actors-arrive-at-methods.md) (accepted 2026-12-28, built with BT-7318), how an answer arrives.** With `(self ask: anActor then: #selector:) message` the answer arrives at a method of any `Actor`. `PendingCall send:to:` and `answerIn:` are deprecated and go on working as described here. The class stays as the handle of a question, with `cancel` and `timeoutError`. For a question `cancel` answers `true` also when the answer was in the mailbox already, since what counts is whether its method runs.

## Context

A sync send (`agent run: prompt`) keeps the sending actor inside its own method until the answer comes. When the answer takes minutes, that has two costs:

- the actor answers nobody else meanwhile;
- its class can't be reloaded twice. The VM kills a process that is still inside code from two versions ago.

A cast (`!`) avoids both but gives no answer, and tells nobody when the receiver dies. The one way out today is Erlang FFI: `gen_server:send_request` plus `check_response`. beamtalk-factory does this in a 40-line `BackendCall` class used by three actors (BT-6742). It has to build the runtime's internal request tuple by hand, so it bypasses the wire encoding for other nodes, the caller's trace context, and the mapping of failures to structured errors.

ADR 0043 made sends sync by default and named `send_request` as the candidate for a later explicit mechanism. BT-5909 removed async sends from the language.

**Settled before this ADR** (owner, 2026-12-22, BT-6742): a small stdlib class, no new syntax, for a `Server`, with the answer picked up in `handleInfo:`. This ADR decides what that left open. Owner rule: hot code loading keeps working in every case.

## Decision

Add `PendingCall`: a handle for a request that has been sent and not yet answered.

```beamtalk
typed Server subclass: Reviewer
  state: agent :: Agent
  state: call :: PendingCall | Nil = nil
  state: outcome :: String = "none"

  review: prompt :: String -> Nil =>
    call := PendingCall send: #run: to: self.agent withArguments: #(prompt)
    Timer send: {#tooSlow, call} to: self after: (Duration seconds: 600)
    self.call := call
    nil

  outcome -> String => self.outcome        // answered at once, also while waiting

  handleInfo: msg :: Object -> Nil =>
    call := self.call
    call isNil ifTrue: [^nil]
    (call answerIn: msg) match: [
      Result ok: value -> self finish: "done: {value}";
      Result error: e -> self finish: "failed: {e message}";
      _ -> msg =:= {#tooSlow, call} ifTrue: [
        call cancel
        self finish: "gave up: {call timeoutError hint}"
      ]
    ]
    nil

  finish: outcome :: String -> Nil =>
    self.call := nil
    self.outcome := outcome
    nil
```

No method runs between `review:` and the answer.

### 1. Names

| Message | Answers | Why this name |
|---|---|---|
| `PendingCall send: sel to: actor` | `PendingCall` | reads like `Timer send:to:after:` |
| `PendingCall send: sel to: actor withArguments: args` | `PendingCall` | `perform:withArguments:` and `continueWith:withArguments:` already pair a selector with `withArguments:`. The proposal said `args:`, which the stdlib uses only for a program's arguments |
| `answerIn: msg` | `Result(Dynamic, Exception) \| Nil` | asks whether `msg` holds this call's answer |
| `cancel` | `Boolean` | as `Timer>>cancel`: `true` if the call was still waiting, `false` if its answer had already arrived (and is now dropped) |
| `timeoutError` | `Exception` | the `timeout` error a sync send to this receiver would raise now (§2); does not cancel |

`Timer send:` takes a raw message and `PendingCall send:` a selector. The class doc has to say so.

`PendingCall` is a `sealed typed Object subclass` with `handleScope: #process`: a runtime-made handle, like `ReplyTo`. It holds the request id, the selector, the receiver and the process that made it. It never holds the arguments or a block. It never changes, so the owner sets its slot to `nil` when done.

**One internal request format.** The request is built by the code that builds a sync send's request (`beamtalk_actor_send`), local and remote, and the reply is read by the same unwrapping. Nothing outside that module knows the format.

### 2. What `answerIn:` answers

The rule: `Result error:` holds the exception that `on:do:` around the same sync send would have given.

| Case | Answer |
|---|---|
| Message about something else | `nil` |
| The method answered a value, `nil` included | `Result ok: value` |
| The method raised, or doesn't exist | `Result error:` with that exception (`does_not_understand`, ...) |
| Receiver died while working, or was dead at send time | `Result error:` `actor_dead` |
| Receiver given by a name nobody holds | `Result error:` `no_such_process` |
| Receiver's node disconnects or can't be reached | `Result error:` `node_down` |
| An answer from another node that can't be decoded | `Result error:`, as a sync send, `direction => reply` |
| Receiver's class removed | its actors are stopped, so `actor_dead` |
| Receiver's method hit a class that is still loading | that error, as raised in the receiver |
| Receiver being reloaded | nothing yet; the answer comes once it is migrated |
| Receiver suspended by a failed migration | nothing until a later reload fixes it; then the normal answer |
| A block argument that ran `^` | `Result error:`. A sync send would unwind the method that wrote the block; here that method has returned |

**Failures of the receiver always arrive as a message**, also when it is already dead, so there is one place to handle them. **`send:to:` raises only for a mistake in the call itself**, before anything is sent:

- the receiver is not an actor (a value, a class object, a supervisor): `type_error`. A class method runs in the caller (ADR 0142), so there is nothing to wait for;
- an argument that can't go to another node: `not_serialisable`, as for a sync send;
- **the receiver is the sender itself**: `invalid_pending_call`. OTP's request would never be answered (measured below). Use `self foo!` or `continueWith:`;
- a selector that a sync send answers in the caller (`kill`, `pid`, `monitor`, `onExit:`, `stop`, ...): `unsupported_operation`. The runtime already has this list (`needs_resolved_pid/1`), and the new check reads it.

**No timeout of its own.** A call waits until it is answered, cancelled, or the receiver dies. Use a `Timer`, as above. A suspended receiver is the case where nothing ever arrives; there the `hint` of `timeoutError` says why, with the text a timed-out sync send gives: *"Worker <0.1022.0> is suspended because its migration failed during a reload: ..."*. It asks the receiver's node, for 200 ms at most.

**Only the process that made a call can use it.** `answerIn:` and `cancel` elsewhere raise `invalid_pending_call`. Unchecked, a `cancel` from another process looks successful and the answer still arrives.

### 3. Late answers

`send_request` uses the monitor of the receiver as the reply address (an alias with the `demonitor` option). When the monitor ends, the VM drops anything still sent there. `cancel` is `gen_server:receive_response(Id, 0)`, OTP's own way to abandon a request: it ends the monitor, then takes an answer or death notice that is already in the mailbox. So after `cancel` no message of that call reaches `handleInfo:`. It scans the mailbox once.

A timer can also fire late. Tagging its message with the call, as in the example, keeps an old timer from ending a newer call.

### 4. Reloads, migration, restarts

| Event while a call is pending | Result |
|---|---|
| The waiting actor's class is reloaded, any number of times | the call goes on; the answer is handled by the newest code |
| Its state is migrated | the slot moves like any other. The process is the same, so the call stays valid, and a migration method may `cancel` it |
| The migration drops the slot | the answer comes as an unknown message and falls to `_ -> nil` |
| Its own migration fails | the answer waits in its mailbox until a reload fixes it |
| It crashes and a supervisor restarts it | new process, fresh state, no pending call. The old answer is dropped and never reaches the new process, also under the same registered name. The receiver may still do the work, so a retry can do it twice |
| The **receiver's** class is reloaded twice during its method | the receiver is killed, as today, and the call answers `actor_dead`. A slow receiver needs to be written this way too, with `deferReply` |

**Pass data, not blocks.** A block argument is code of the sender's class. After two reloads of that class it can no longer be called ([ERTS docs](https://www.erlang.org/doc/apps/erts/erlang.html#check_process_code/3)), and the receiver's method raises. The same is true of a cast today. The class doc says so.

Nothing here uses the per-class process, so ADR 0167 doesn't affect it.

### 5. In a plain `Actor`

A plain `Actor` ignores these messages, so its call is never answered. The compiler warns when `PendingCall send:...` is written in an instance method of:

- an `Actor` subclass that is not a `Server`: *"`Foo` is not a Server, so it never sees the answer; subclass Server and define `handleInfo:`"*;
- a non-abstract `Server` with no `handleInfo:` in it or an ancestor (the default ignores everything).

It uses the class hierarchy check that `handleinfo-no-catch-all` uses (`is_server_subclass`). It can't see a call made in a class method or in a `Value` on the actor's behalf, one sent through a variable or `perform:`, or a `handleInfo:` that never calls `answerIn:`. There is no run-time check: the ignored answer does no harm. At the REPL and in a script nothing receives the answer either; use a sync send there.

### 6. Several calls at once

Keep them in a collection. A message belongs to at most one call, and answers come in any order:

```beamtalk
handleInfo: msg :: Object -> Nil =>
  self.calls keysAndValuesDo: [:name :call |
    (call answerIn: msg) ifNotNil: [:answer | self take: answer from: name]
  ]
  nil
```

Each check is one pattern match. A collection class for hundreds of calls can come later if someone needs it.

### 7. The receiver may call back

The sender is not blocked, so the receiver may send to it, sync included. A sync send records its sender in the call chain, and the deadlock check refuses a send back to it. A pending call therefore passes the context a cast passes (trace, author) without the chain. With the chain, the callback was refused with a false `deadlock_detected` (measured).

### 8. Secrets

- **Arguments:** the request in the receiver's mailbox, log and crash report has the shape of a sync send, so the receiver's `secretSelectors` covers it. The handle holds no arguments, so the sender's state, its crash log and `inspect` can't show them.
- **The answer** is new exposure. A sync send's reply never shows in the sender's crash log, but here it is the last message, and today it is shown in full. The sender can't tell which selectors of a receiver on another node are secret. So `beamtalk_actor_redaction` hides the body of every reply-shaped message (`{[alias | Ref], _}`) in the status, log and crash report of every actor, with nothing to declare.
- **A death notice** can't be told from an ordinary monitor's, and its reason can carry values. As today, list `#handleInfo:` in `secretSelectors` to hide those.
- What the actor does with the answer is covered by `secretState`, as usual.

### 9. Receivers

Anything a sync send reaches: compiled actors, `native:` actors, a `TimeoutProxy` (whose own timeout then arrives as an error), registered and global names, and actors on other nodes. A method that uses `deferReply` answers through its `ReplyTo`; a second `reply:` is never sent (BT-6793).

### 10. Types

The answer is `Dynamic` at first, as for `perform:`. A later `PendingCall(T)` would need:

1. a type parameter on the class, with a bare `PendingCall` still meaning `PendingCall(Dynamic)`;
2. a checker rule for a literal selector and a receiver of known class: `T` is the method's return type, and a literal argument list is checked against its parameters;
3. acceptance that `T` is advisory: the receiver may be reloaded or run another version before it answers.

None of this changes the messages above, so it can be added without breaking code.

### Evidence

Probed on OTP 28.5 with the edge toolchain at `edad2d0` and a prototype of the class over the same OTP calls. Both code samples above were run (with test names for the receiver).

| Probe | Result |
|---|---|
| `cancel` before the answer; answer sent later | mailbox stays empty |
| `cancel` with the answer, the death notice, or both already in the mailbox | mailbox empty afterwards |
| `cancel` from another process | answers "timeout", the answer still arrives |
| Call to the sender itself | never answered: the reply address of a monitor on oneself is never active |
| Node disconnects, reconnects, receiver then answers | one `noconnection` notice; the late answer is dropped |
| Sender's class changed twice while it waits | pending call: alive, answered later. Sync send of 25 s: killed at the second change |
| Sender's state migrated while a call is pending | alive, new slot filled, answer received |
| Receiver suspended by a failed migration, asked, then fixed | nothing until the fix, then the value |
| Named sender killed and started again under its name | new process sees nothing |
| Receiver's class removed | death notice; a sync send gives `actor_dead` |
| Sender's code replaced twice, then the receiver runs its block | receiver alive, the block raises `badfun` |

Not probed: a full send between two Beamtalk nodes, and `native:` receivers. The first uses the sync send's encoding, the second the same reply format. The build tests both.

## Prior Art

- **Erlang/OTP:** `gen_server:send_request/2` and `check_response/2` (reply aliases since OTP 24) are exactly this mechanism, and we wrap them.
- **Elixir:** `Task.async` in a GenServer, with the answer in `handle_info`, needs an extra process and gives the user the reference and the `DOWN` message to match by hand. `answerIn:` hides both.
- **Gleam:** `process.call` blocks. Without blocking, a subject is added to a selector: the same idea, typed.
- **Akka:** typed `context.ask` turns the reply or a timeout into a message to the asking actor. Closest in spirit, but it takes a function, which here would be a block tied to old code.
- **Pharo:** TaskIt futures and callbacks run in one image and have no counterpart to a process killed by a reload.

## User Impact

- **Newcomer:** one class and one place to look. The warning catches the likely mistake (a plain Actor).
- **Smalltalk developer:** an ordinary object that answers messages. The selector as a symbol is `perform:`.
- **Erlang/Elixir developer:** `send_request` with structured errors; standard messages and monitors, visible to the usual tools.
- **Operator:** a slow call no longer blocks an actor or stands in the way of a reload. In the dispatch statistics it counts as a cast (time to hand it over), not as a call of ten minutes.
- **Tooling developer:** no syntax. The selector is a symbol, so rename and "senders of" treat it as they treat `perform:`.

## Steelman Analysis

- **A `Future` value.** *Newcomer:* "I know promises." But waiting on it blocks in the same way, a callback on it is a block of old code, and it needs its own process. BT-5909 removed it for these reasons.
- **New send syntax.** *Language designer:* "A third kind of send belongs next to `.` and `!`, and the checker could type it at once." True, and the reason §10 keeps typing open. It is a large change for a rare need.
- **An answer method** (`... then: #onAnswer:`). *Smalltalk developer:* "Don't make me match messages." It is attractive and reload-safe, since it names a method. But the actor would need hidden routing state for the runtime to keep across migrations. It could be built on `PendingCall` later.
- **Tension:** convenience asks for the runtime to route answers; BEAM developers and operators want to see the message. This ADR chooses the visible message.

## Alternatives Considered

- **`Future`**, **new syntax**, **answer method:** above.
- **Raise at send time for a dead receiver**, as a sync send does. Rejected: the receiver can die a moment later anyway, so every user would handle the same failure in two places.
- **A built-in timeout** (`send:to:withArguments:timeout:`). Rejected: a second mechanism beside `Timer`.
- **Let `cancel` answer a value that has already arrived.** Rejected: a caller that cancels has moved on, and `Boolean` matches `Timer`.

## Consequences

### Positive
- An actor can wait minutes for an answer, serve others, and survive any number of reloads.
- The factory drops its FFI, and the request format has one owner in the runtime.
- Failures look the same as for a sync send.

### Negative
- More to write than a sync send: a slot, a `handleInfo:` and usually a timer.
- The compiler doesn't check the selector or the arguments, and the answer is `Dynamic`.
- A receiver suspended by a failed migration stays silent, so a caller without a timer waits until it is fixed.
- Answers no longer show in crash logs, which can cost a clue when debugging.

### Neutral
- Sync sends and casts don't change.
- `handleinfo-no-catch-all` also fires on `(call answerIn: msg) match:` when the last arm is `nil ->`. The documented form ends in `_ ->`, so the lint stays as it is.

## Implementation

One PR, size M:

1. **Runtime:** split "build the request" and "read the reply" out of the sync path in `beamtalk_actor_send`, and add `beamtalk_pending_call` on top. Death notices are classified as in `raise_call_exit/5`, except that a receiver whose own exit reason is `timeout` is `actor_dead`.
2. **Redaction:** the reply rule of §8 in `beamtalk_actor_redaction`.
3. **Stdlib:** `stdlib/src/pending_call.bt`.
4. **Compiler:** the warning of §5.
5. **Tests:** each row of §2 and §4, including two real reloads of a waiting actor, two connected nodes, a `native:` receiver, and a cancel racing an answer.
6. **Docs:** the actor chapter of the language features, next to `deferReply` and `Timer`.

Then beamtalk-factory replaces `BackendCall` (its own PR).

## Migration Path

None in this repository. For `BackendCall` in the factory: `args:` becomes `withArguments:`, and `Result error:` always holds an exception, never a text.

## References
- Related issues: BT-6742, BT-5909, BT-6793, BT-6762, BT-6766
- Related ADRs: ADR 0043 (sync by default), ADR 0065 (`Server`, `handleInfo:`), ADR 0103 (handle scope), ADR 0123 (state migration), ADR 0126 (distribution), ADR 0134 (errors in `handleInfo:`), ADR 0142 (class methods in the caller), ADR 0167 (no per-class process)
- OTP: [`gen_server:send_request/2`](https://www.erlang.org/doc/apps/stdlib/gen_server.html#send_request/2), [`erlang:monitor/3`](https://www.erlang.org/doc/apps/erts/erlang.html#monitor/3)
