# Servers, Timers and Later Answers

Part of the [language guide](beamtalk-language-features.md): `Server`, `handleInfo:`, timers, monitors and deferred replies.

## Server — OTP Interop (ADR 0065)

`Server` is an **abstract** subclass of `Actor` for BEAM-level OTP interop. The class hierarchy expresses the abstraction boundary:

```text
Object
  └── Actor           # Beamtalk objects — messages, state, Timer
        └── Server    # BEAM processes — handleInfo:, raw OTP interop (abstract)
```

- **`Actor`** — Beamtalk-level: message-passing, state, Timer API, lifecycle (`initialize`, `terminate:`). Most users, most of the time.
- **`Server`** — BEAM-level: raw message handling (`handleInfo:`) and linked-exit handling (`onLinkedExit:reason:`).

### Defining a Server

Use `Server subclass:` when you need to receive raw Erlang messages (from ports, sockets and libraries, or about a process that is no actor). For a message later, or about the end of another actor, a plain `Actor` is enough: see [Messages to Itself, Later](#messages-to-itself-later) and [When Another Actor Ends](#when-another-actor-ends). All existing Actor methods continue to work — Server inherits everything from Actor.

```beamtalk
Server subclass: PeriodicWorker
  state: count = 0

  initialize =>
    Timer send: #tick to: self after: 1000

  handleInfo: msg =>
    msg match: [
      #tick -> self tick;
      _ -> nil
    ]

  tick =>
    self.count := self.count + 1
    Timer send: #tick to: self after: 1000

  getValue => self.count
```

`Timer send:to:after:` delivers the message to the server's mailbox exactly as `erlang:send/2` would, so it arrives in `handleInfo:` (see § Message Timers).

A `match:` arm body is an expression, so an arm that needs more than one statement calls a method (`#tick -> self tick`). Do not write `#tick -> [ ... ]`: that arm answers the block itself without running it (a block that writes a field or sends to `self` fails to compile; see § Match Expression).

### handleInfo: Semantics

- Defined on `Server` with a **default no-op** implementation — messages are ignored unless you override it.
- **Error handling:** an error raised in `handleInfo:` crashes the server, as in OTP (ADR 0134): `terminate:` runs with the error as its reason, `onExit:` observers receive it, a crash report is logged, and a supervisor applies its restart policy. A method sent with `!` and a `continueWith:` step behave the same way (see § Explicit Async Cast and § Continuations); a sync call is the only send whose error goes back to a caller. Unmatched messages are still harmless: the default `handleInfo:` ignores everything, and a `match:` over the message should end with a `_ -> nil` arm so an unexpected message does not raise `#pattern_mismatch`.
- Sending `handleInfo:` to a plain `Actor` raises `doesNotUnderstand` — only Server subclasses have this method.
- **Sending a raw message:** `aServer pid send: msg` (`Pid>>send:`, `erlang:send/2`) puts `msg` in the server's mailbox, where `handleInfo:` receives it. It is not a method call: it is asynchronous, answers `nil`, and sending to a dead pid is a silent no-op. Use `Reference new` (`erlang:make_ref/0`) for a unique tag to correlate replies or timers, and `self processLabel: term` (`proc_lib:set_label/1`) to name an actor's process in observer and crash reports; `self processLabel` reads it back (`nil` when unset).
- **Reading the backlog:** `aServer pid mailboxSize` answers how many messages wait for the server, or `nil` once it has ended. It is a snapshot, taken without the server's help, so a busy server answers too. The node of a pid on another node is asked, and `node_down` or `timeout` raised if it cannot answer, as for `isAlive`.
- **Lint `handleinfo-no-catch-all`** (ADR 0134): a `handleInfo:` whose body is a `match:` with no catch-all arm warns at compile time, because `match:` with no matching arm raises `#pattern_mismatch` on every message no arm names, and that error crashes the server. Add `_ -> nil` as the last arm to ignore unexpected messages. A tuple-pattern arm (`{tag, payload}`) is not a catch-all. Configure it under `[diagnostics]` as `handleinfo-no-catch-all`; it has no dedicated `@expect` category.

  <!-- btskip: method or declaration shown without its enclosing class -->
  ```beamtalk
  handleInfo: msg =>
    msg match: [
      {#tick, n} -> self.count := self.count + n;
      _ -> nil
    ]
  ```

### onLinkedExit:reason: Semantics

By default a `Server` that traps exits (see `Actor>>terminate:`) treats a linked process's `EXIT` like an untrapped link would: a non-`#normal` reason stops the server with that reason, and `#normal` is ignored. A server that links worker processes on purpose (for example `Erlang erlang spawn_link:`) can handle their exits itself by overriding `onLinkedExit: source reason: reason`:

- Defined on `Server` with a **default no-op**. Overriding it (in the class or any ancestor other than `Server`) is the opt-in; there is no class-side flag.
- **All** non-parent `EXIT`s — normal (`reason` is `#normal`) and abnormal — go to the hook, and only to the hook: they are never also delivered to `handleInfo:`. `EXIT` from the server's parent (supervisor/spawner) stays with the `gen_server` loop: `terminate:` runs and the server stops.
- Overriding the hook makes the server trap exits; no `terminate:` override is needed.
- **Error handling** is the same as `handleInfo:` (ADR 0134): a raise crashes the server. `continueWith:` and `stopWith:` work from the hook.
- **`source` is a `Pid | Port`**: a trapping server also receives `EXIT` from linked ports (`open_port`, `gen_tcp`/`ssl` sockets), so annotate the parameter `Pid | Port`.
- **Hot reload**: whether a server traps exits is decided when it starts, so adding the override, in the class or in one above it, applies to servers started after the change (same as `terminate:`). A server that traps exits already, for a `terminate:`, uses the new hook at once. Once the override is removed, exits are handled as in a server without one.
- **Server-only.** Plain ``Actor`s` keep the default behaviour and never receive the hook.

  <!-- btskip: sketch with `...` placeholders instead of method bodies -->
  ```beamtalk
  Server subclass: StreamHost
    state: resets = 0
    onLinkedExit: _source :: Pid | Port reason: reason :: Object =>
      reason == #normal ifFalse: [self.resets := self.resets + 1]
  ```

### Migration: Actor to Server

Promoting an Actor to a Server is a one-word change. All existing methods continue to work:

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// Before
Actor subclass: MyThing
  // ...

// After — all existing methods still work, handleInfo: now available
Server subclass: MyThing
  handleInfo: msg => ...
```

### Messages to Itself, Later

An actor sends itself a message after a delay with `(self after: ms) message` (ADR 0172). It arrives at the method, as any message does, so a plain `Actor` is enough: no `Server`, no `handleInfo:`, no block.

```beamtalk
Actor subclass: Watch
  state: looks = 0
  state: next :: Timer | Nil = nil

  look =>
    self.looks := self.looks + 1
    self.next := (self after: 500) look      // answers a Timer

  pause => self.next cancel

  note: text at: place => Transcript showCr: "{text} at {place}"

  later => (self after: (Duration seconds: 5)) note: "tea" at: 4
```

- The message is checked as a send to `self`: a wrong name, number or type of arguments shows as for `self look`. Completion, "senders of" and rename find it.
- The delay (Integer milliseconds or a `Duration`) and the arguments are evaluated now; only the message is later.
- The method runs as for a cast (`!`): its answer is dropped, `self deferReply` isn't possible, and an error in it crashes the actor.
- `cancel` is final. It answers `true` if the message had not reached the method yet, even when it was in the mailbox already, and `false` after that. Only the actor itself can use `cancel` and `isActive` of such a timer; another process gets an `unsupported_operation` error.
- It holds a selector and no code. After any number of hot reloads, and after a state migration, it arrives at the newest method. If a reload removed the method, the message is logged as one that the actor doesn't know, and the actor carries on.
- It carries neither the trace context nor the session author of the message that set it.
- An actor that ends takes its messages to come along.
- `SupervisionNode>>status` lists the selectors an actor waits for, as `#waitsFor`.
- For a selector in `secretSelectors`, the arguments are redacted in crash reports. `sys:get_status/1` and `process_info/2` show the process dictionary as it is, so pass a key and not a secret.

The two sends are compiled as one, so there is nothing that `self after: ms` alone could answer:

| Written | What happens |
|---|---|
| `self after: 500` alone, in a variable, as an argument, or with a cascade | compile error |
| `(self after: 500) look!` | compile error, with a fix that removes the `!` |
| `(self after: 500) pid`, or `kill`, `monitor`, `isAlive`, `class`, `respondsTo:`, … | compile error: these are no messages to the actor. Neither are `continueWith:` and `deferReply`. `stop` is allowed |
| `(self after: 500) perform: name` | the name is checked when the timer is set, by the same rules |
| `self after: 500 \|> look` | the same as `(self after: 500) look` |
| `(worker after: 500) look` | raises: only for `self` |

It is for the literal `self` in an instance method of an `Actor` subclass, or a block in one. On the class side, in a script and in the REPL there is no actor to send it to: use `Timer after:do:`.

### When Another Actor Ends

An actor is told that another one has ended with `self watch: job then: #ended:reason:` (ADR 0172). The message arrives at the method that you name, so a plain `Actor` is enough: no `Server`, no `handleInfo:`, no `#DOWN` tuple.

```beamtalk
Actor subclass: Crew
  state: jobs = #()

  start: job =>
    self.jobs := self.jobs add: job
    self watch: job then: #ended:reason:      // answers a Reference

  ended: job reason: reason =>
    self.jobs := self.jobs reject: [:each | each =:= job]
    reason kind =:= #crashed ifTrue: [Transcript showCr: "{job} crashed: {reason error message}"]

  jobs => self.jobs
```

The method gets the actor, the same reference that you gave to `watch:`, and an `ExitReason`:

| `reason kind` | The actor |
|---|---|
| `#normal` | stopped by itself or by `stop` |
| `#shutdown` | was stopped by its supervisor, or with `stopWith: #shutdown` or `stopWith: {#shutdown, why}` |
| `#crashed` | ended with an error, or with any other reason. `reason error` is the exception |
| `#killed` | was stopped by `kill`, or because it didn't end in time |
| `#gone` | had ended before the watch started. Nobody knows why any more |
| `#disconnected` | is on another node, and the connection to it is lost. It may still run |

`reason error` is `nil` unless the actor crashed. `reason raw` is the reason as Erlang gave it.

- The compiler checks the method that `then:` names: that the actor has it, that it takes two arguments, and their types. Completion, "senders of", go to definition, hover and rename know the name. A computed selector is checked for its form when the watch starts.
- The message always comes, once per watch: also for an actor that has ended already (`#gone`). An actor watched twice gives two messages.
- What the other actor sent before its end comes first.
- The method runs as for a cast (`!`): its answer is dropped, `self deferReply` isn't possible, and an error in it crashes the actor.
- `aReference demonitor` ends the watch, and is final: the message doesn't come, even when it was in the mailbox already. Only the actor itself can do it.
- The watch holds a selector and no code. It goes on through any number of hot reloads and a state migration, and the message arrives at the newest method. If a reload removed the method, the message is logged as one that the actor doesn't know, and the actor carries on.
- It is about the process, not the name. When a supervisor restarts the actor, watch the new one.
- `SupervisionNode>>status` lists the selectors an actor waits for, as `#waitsFor`.
- For a selector in `secretSelectors`, the reason is redacted in crash reports.
- An actor can't watch itself: clean up in `terminate:`.

It is for `self` in an instance method of an `Actor` subclass. Sent to another actor (`worker watch: job then: …`), or from a process that isn't the actor, it raises `unsupported_operation`. Outside an actor use `job onExit: [:reason | …]`.

To hear of it **and** end together, link the actors instead (`spawnLinked`). A `Server` that watches many processes that aren't actors keeps using `monitor` and `handleInfo:`.

### When the Answer Comes Later

An ordinary send keeps the sender inside its method until the answer comes. When that takes minutes, the sender serves nobody else meanwhile, and it is killed if its class is reloaded twice. `(self ask: agent then: #answered:) run: prompt` (ADR 0172) sends the same message and goes on at once. The answer arrives at the method that you name, as a `Result`:

```beamtalk
Actor subclass: Reviewer
  state: call = nil
  state: limit = nil
  state: outcome = "none"

  review: prompt with: agent =>
    self stopWaiting
    self.call := (self ask: agent then: #answered:) run: prompt
    self.limit := (self after: 600000) tooSlow

  answered: answer =>
    self stopWaiting
    answer
      ifOk: [:text | self.outcome := "done: {text}"]
      ifError: [:e | self.outcome := "failed: {e message}"]

  tooSlow =>
    self.outcome := "gave up: {self.call timeoutError hint}"
    self stopWaiting

  stopWaiting =>
    self.call ifNotNil: [:open | open cancel]
    self.limit ifNotNil: [:timer | timer cancel]

  outcome => self.outcome
```

- **The message** is written as an ordinary send and checked as one to the actor that you ask: its name, its arguments and their types. Completion, hover, "senders of" and rename know it too. Any actor can be asked: compiled or `native:`, one with a name, or one on another node.
- **The answer** is a `Result(T, Exception)`, where `T` is what the asked method answers. The compiler checks the method that `then:` names against it.
- **A failure is an answer.** `Result error:` holds the exception that the ordinary send would have raised: the actor's own error, `does_not_understand`, `actor_dead`, `no_such_process` or `node_down`, also when the actor had ended before.
- **More arguments** for the method that gets the answer: `(self ask: agent then: #answered:for: withArguments: #(ticket)) run: prompt`. They come after the answer, and never leave this actor.
- **No limit of its own.** If the actor lives on and never answers, nothing comes. Set a limit with `self after:`, as above, and cancel it when the answer is here: it would else end the next question. For the same reason `perform:withArguments:timeout:` can't ask: it is an error.
- **It answers a `PendingCall`.** Its `cancel` stops waiting, and is final: the answer doesn't come, even when it was in the mailbox already. The other actor isn't told and may still do the work. `timeoutError` is the error that an ordinary send would raise now, and its `hint` says so if a failed migration has suspended the actor. Only the actor that asked can `cancel`.
- The method runs as for a cast (`!`): it waits its turn, its answer is dropped, `self deferReply` isn't possible, and an error in it crashes the actor.
- The question goes on through any number of hot reloads and a state migration, and the answer arrives at the newest method. If a reload removed the method, the answer is logged as a message that the actor doesn't know, and the actor carries on. Pass data, not blocks: a block is code of the class that wrote it.
- The other actor can call back meanwhile, since this one isn't waiting inside a method.
- The answer is hidden in every actor's crash log, with nothing to declare. The further arguments are for a selector in `secretSelectors`.
- What an actor doesn't answer by a message, such as `stop` or `pid`, can't be asked for, and an actor can't ask itself. A mistake in the call raises at once: `unsupported_operation`, or `type_error` for something that is no actor.

It is for `self` in an instance method of an `Actor` subclass. The two sends are compiled as one, so `self ask: agent then: #answered:` alone is a compile error, as are a cascade on it and a `!`.

### Timer Lifecycle

A timer that runs a block (`Timer every:do:`, `Timer after:do:`) **ends with the actor that made it**:

- It ends however the actor ends: by `stop`, `stopWith:`, a supervisor's shutdown, `kill` or a crash. An `after:do:` that has not fired yet doesn't run its block any more. A block that runs at a `stop` is finished. A timer that such a block makes ends with the actor too
- For work that has to be done after the actor has ended, let another actor do it
- A script, a test and an evaluation in the REPL are no actors. Their timer goes on until `cancel`, or until the program or the workspace ends
- `cancel` still works for explicit lifecycle control
- An error in a Timer block does not end the Timer. It is logged as a warning with its stack trace; a block that fails at every tick is logged the 1st, 2nd, 4th, 8th time and so on, with the count
- A block belongs to the version of the class that made it, and only the last two versions are kept. Once its class was loaded again twice, or removed, the block can't run any more, and the log says so. A block that is running at that moment is killed, with its Timer and the process that set it; so is one that is inside a method of another class whose version is dropped. Set the Timer again after a reload, or use a message timer (below), which holds no block

```beamtalk
Actor subclass: Ticker
  state: count = 0

  initialize =>
    Timer every: 1000 do: [self tick!]   // async cast: the block runs away, so it messages the actor

  tick => self.count := self.count + 1
  getValue => self.count
```

A timer block runs in a process of the timer's own, away from the actor (ADR 0137): a
field read there sees the value from when the block was made, a field write
raises `actor_state_unreachable`, and a self-send is an ordinary message to
the actor. Prefer the `!` cast: a synchronous `self tick` from the timer
works, but it delays the timer's next tick until the actor answers.

`cancel` never waits for a block: it answers `true` if it stopped a firing that
had not started, `false` if there was nothing left to stop. A repeating timer
cancelled while its block runs answers `true`, and the block finishes but does
not run again.

No `state:` for the timer reference and no `terminate:` cleanup is needed, since the timer ends with the actor.

### Message Timers

For a message at a method, use `(self after: ms) look` (above). When a `Server` wants a raw message in `handleInfo:`, or the target is another process, deliver the message directly with a **message timer**:

<!-- btskip: method-body code shown outside a method -->
```beamtalk
t := Timer send: #tick to: self after: 1000          // one-shot; answers a Timer
t := Timer send: {#readTimeout, tag} to: self after: (Duration seconds: 5)
t := Timer send: #tick to: self every: 1000          // repeating
t cancel                                             // => Boolean
t isActive                                           // => Boolean
```

- `to:` takes an Actor (including a Server) or a `Pid`. The message is delivered exactly as `erlang:send/2` would deliver it: a Server receives it in `handleInfo:`, and a plain Actor ignores it.
- The delay is Integer milliseconds or a `Duration`, as for `after:do:`, up to 4294967295 ms.
- A one-shot message timer maps to `erlang:send_after/3`, with no extra process; `cancel` is `erlang:cancel_timer/1` and answers `true` only if the message had not been sent yet. `isActive` is `erlang:read_timer/1`. A target on another node uses a small process instead, because `send_after/3` only accepts local targets.
- A repeating message timer runs in a small process that is **not** linked to the caller. It stops on `cancel`, or when the target dies, so a supervisor-restarted named Server does not inherit the old ticks. Ticks follow fixed deadlines and do not drift; ticks missed while the system was busy are skipped, not replayed. Because the timer is not tied to its creator, a caller that targets another process owns the Timer: keep it and `cancel` it, or it runs for as long as the target lives.
- A timer whose target has died does nothing, as in OTP.
- A message sent just before `cancel` may already be in the mailbox. When a stale tick matters, tag the message with a fresh `Reference new` (`{#tick, ref}`), keep the current tag in state, and ignore messages carrying an old one.

```beamtalk
Server subclass: Poller
  state: timer = nil

  initialize => self.timer := Timer send: #poll to: self every: 5000

  handleInfo: msg =>
    msg match: [
      #poll -> self poll;
      _ -> nil
    ]

  poll => nil

  pause => self.timer cancel
```

### Continuations (`continueWith:`)

`self continueWith: #selector` (or `self continueWith: #sel: withArguments: #(arg)`) asks the actor to run a follow-up step **after the current message has been handled and before any other message in its mailbox**. It is OTP's `{noreply, State, {continue, Term}}` / `handle_continue/2`. Neither alternative gives this ordering: `self foo` is a direct call that runs immediately, and `self pid send: #foo` (a raw message for `handleInfo:`) queues behind everything already in the mailbox.

```beamtalk
Server subclass: Connection
  state: sock = nil

  handleInfo: msg =>
    msg match: [
      {#ready, s} -> self onReady: s;
      _ -> nil
    ]

  onReady: s =>
    self.sock := s
    self continueWith: #handleConnection   // runs before any queued #tcp message

  // Set up the socket here, before the first #tcp message is handled.
  handleConnection => self.sock
```

Both methods are defined on `Actor` and answer `#ok`.

- **Where it works:** any of the actor's own methods, including `initialize`, `handleInfo:`, sync methods, `!` casts, and helper methods they call. A request made in a nested self-send joins the same queue.
- **Ordering:** several requests in one message run in request order. A continuation that requests more queues them **after** the ones already waiting. All of them run before the next mailbox message.
- **Sync methods:** the caller gets its reply first, then the continuation runs. Its state changes are visible to the next message.
- **Arguments:** `continueWith:` takes a unary selector. `continueWith:withArguments:` takes a `List` whose size must match the selector's arity. A non-Symbol selector raises `type_error` at the call site, and a wrong argument count raises `arity_mismatch`. Whether the actor understands the selector is checked only when the step runs.
- **Stop wins:** if the same message also calls `self stopWith:` (in either order), the actor stops and no queued continuation runs. A continuation that itself calls `self stopWith:` stops the actor after that step, and the rest of the queue is dropped.
- **Errors:** if a sync method that requested continuations fails with an error, the caller gets the error and the continuations it requested are dropped. An error inside a continuation is handled exactly like an error in a `!` cast or `handleInfo:` (ADR 0134): it crashes the actor, so no later step runs; `terminate:` and `onExit:` see the error.
- **`initialize`:** a continuation requested in `initialize` runs after `spawn` returns, before any later message (OTP `{continue, _}` after `init/1`). Startup ends when `initialize` returns: `spawn`, `spawnWith:` and supervisor child starts do not wait for the continuation chain, and only `initialize` itself counts against the 5-second initialization timeout. An error in such a continuation is not a spawn failure — `spawn` has already returned — but it crashes the running actor like any other continuation error. This is where slow setup, or a supervised child's first call to its parent, belongs.
- **Starvation:** the continue chain runs before every other message, including system messages such as supervisor shutdown. A continuation that re-requests itself forever starves the mailbox, as in OTP.
- **Only on `self`:** `actor continueWith: #x` sent from another process (by a send or `!`) raises `invalid_continuation` in the caller.

### Deferred Replies (`deferReply`)

`self deferReply` takes the reply token of the sync call being handled and returns a `ReplyTo`. The method returns without answering: the caller stays blocked until the token is answered with `reply:` or `replyError:`, from any later method of the same actor (`handleInfo:`, another sync method, a `continueWith:` step). It is OTP's `{noreply, State}` with the `From` kept for `gen_server:reply/2`, and it is how a Server implements a blocking read or a flow-control wait without a `receive`.

```beamtalk
Server subclass: Connection
  state: waiting :: Dictionary(Integer, ReplyTo) = #{}

  readData: streamId :: Integer -> Binary =>
    self.waiting := self.waiting at: streamId put: self deferReply
    nil   // ignored: the caller is answered later

  onDataFrame: streamId :: Integer data: data :: Binary =>
    (self.waiting at: streamId) reply: data
    self.waiting := self.waiting removeKey: streamId
```

- **A value:** `ReplyTo` can be stored in state (a field, a `Dictionary`, a `List`). Many callers can be parked at once and answered in any order. `reply: value` makes the caller's send return `value`; `replyError: anError` makes it raise. Both answer `#ok`.
- **Return value ignored:** after deferring, the method's return value is neither encoded nor delivered. A `typed` class needs no `@expect`: the checker skips the return-type check of a method whose body sends `self deferReply` (a conditional deferral also skips it for the non-deferred path).
- **Raise after deferring:** the caller gets that error instead of hanging, unless the method had already answered its `ReplyTo` (then the caller keeps that answer). Either way the method's state change is rolled back as for any failed sync call.
- **Silent no-ops:** replying to a caller that already timed out or died does nothing. So does a second reply to the same caller (the first wins): it is never sent, so nothing reaches the caller's mailbox or `handleInfo:`, and it answers `#ok` like the first. This is counted on the actor's own node only: a `reply:` made on another node, with a handle passed to it, is always sent, and does not count against a later one.
- **Stopping:** if the actor stops (`stopWith:`, `kill`, a crash) with callers parked, they raise `actor_dead`. `terminate:` may still `reply:` to rescue them.
- **`continueWith:`:** composes; defer in the method and reply from the step.
- **Only on `self`, in a call:** `actor deferReply` from another process (a send, `!` or `perform:`) raises `invalid_defer`, as does `self deferReply` from a cast, `handleInfo:`, a continuation, or any code with no sync call in flight. A helper that a sync method calls may defer the outer caller.
- **Cost:** one process-dictionary put/erase per sync call; nothing otherwise.

### Pending Calls (`PendingCall`)

`PendingCall send:to:` and `answerIn:` ([ADR 0168](ADR/0168-pending-calls.md)) are **deprecated**: use `(self ask: worker then: #answered:) add: 3 to: 4` ([When the Answer Comes Later](#when-the-answer-comes-later)), which needs no `handleInfo:`. An editor offers to rewrite such a call; what `handleInfo:` did with the answer moves to the method `answered:`. They go on working. The class stays: it is what `ask:then:` answers.

`send:to:` sends the same request as an ordinary send and returns at once; the answer arrives in `handleInfo:`. It is the caller's side of what `deferReply` is for the receiver, and OTP's `gen_server:send_request/2`.

```beamtalk
typed Server subclass: Asker
  state: call :: PendingCall | Nil = nil
  state: outcome :: String = "none"

  ask: worker :: Actor -> Nil =>
    call := PendingCall send: #add:to: to: worker withArguments: #(3, 4)
    Timer send: {#tooSlow, call} to: self after: (Duration seconds: 600)
    self.call := call
    nil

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

- **`send:to:` and `send:to:withArguments:`** take the selector, the actor and a `List`. The receiver is any actor: compiled or `native:`, named, on another node, or behind `withTimeout:`. They raise only for a mistake in the call itself: something that is not an actor (`type_error`), the sender itself (`invalid_pending_call`), an argument that can't go to another node (`not_serialisable`), or a selector that is answered in the caller, such as `stop` or `pid` (`unsupported_operation`).
- **`answerIn: msg`** answers `nil` when `msg` is about something else, so one `handleInfo:` can hold many calls. Otherwise it answers `Result ok:` with the value, or `Result error:` with the exception the ordinary send would have raised, also when the receiver was already dead.
- **No timeout of its own.** Use a `Timer`, as above. `cancel` guarantees that no answer reaches `handleInfo:` afterwards; the receiver is not told and may still do the work. `timeoutError` is the error an ordinary send would raise now, and its `hint` says so if a failed migration has suspended the receiver.
- **Reloads:** the call goes on across any number of reloads and a state migration of the sender's class, and the newest code gets the answer. Pass data, not blocks: a block is code of the sender's class.
- **Only the process that made a call can use it.** `answerIn:` and `cancel` raise `invalid_pending_call` in another process, and a call can't be sent to another node.
- **Only a `Server` gets the answer.** The lint `pending-call-unanswered` warns about a `PendingCall send:` in an actor class that is no `Server`, or in a `Server` with no `handleInfo:` in it, an ancestor or a known subclass. It says nothing in an abstract `Server`, a `native:` actor or a class that is no actor.
- **Hidden in crash logs:** the answer of a pending call is redacted in every actor's status and crash reports, with nothing to declare.

### BEAM Mapping

| Beamtalk | BEAM |
|----------|------|
| `Server subclass:` | gen_server with `handle_info/2` dispatch |
| `self deferReply` / `replyTo reply:` | `{noreply, State}` / `gen_server:reply(From, _)` |
| `PendingCall send:to:` / `answerIn:` / `cancel` | `gen_server:send_request/2` / `check_response/2` / `receive_response(_, 0)` |
| `handleInfo: msg` | `handle_info(Msg, State)` callback |
| `self continueWith: #sel` | `{noreply, State, {continue, _}}` + `handle_continue/2` |
| `(self after: ms) look` | `erlang:send_after/3`, and a table of what is to come in the actor |
| `self watch: job then: #ended:reason:` | `erlang:monitor/3` with a tag, and the same table |
| `(self ask: agent then: #answered:) run: x` | `gen_server:send_request/2` / `check_response/3` with a collection of requests, and the same table |
| `Actor subclass:` | gen_server with `handle_info/2` ignore stub |
| Timer `spawn_link` | Timer process linked to calling process |
