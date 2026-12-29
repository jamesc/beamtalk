# Servers, Timers and Later Answers

Part of the [language guide](beamtalk-language-features.md): messages that an actor gets later, and raw messages from Erlang.

| You want | Use |
|---|---|
| a message to yourself after a delay | `(self after: 500) look` |
| to hear that another actor has ended | `self watch: job then: #ended:reason:` |
| to ask something that takes long, and go on meanwhile | `(self ask: agent then: #answered:) run: prompt` |
| a block that runs later or repeatedly | `Timer after:do:`, `Timer every:do:` |
| raw Erlang messages: ports, sockets, libraries | a `Server` with `handleInfo:` |
| a step right after this message, before the next one | `self continueWith: #step` |
| to answer a caller later | `self deferReply` |

Only `handleInfo:` needs a `Server`. Everything else works in any `Actor`.

## Messages to Itself, Later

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

- The delay is Integer milliseconds or a `Duration`. The delay and the arguments are evaluated now; only the message is later.
- `cancel` answers `true` if the message had not reached the method yet, and `false` after that.
- An actor that ends takes its messages to come along.
- The message carries neither the trace context nor the session author of the message that set it.
- `(self after: 500) stop` and `perform:` work too. What the actor doesn't get as a message can't be sent later: `pid`, `kill`, `isAlive`, `continueWith:` and the like.
- `self after: 500` and the message are one expression: you can't keep `self after: 500` in a variable or send it a cascade.

[The three have more in common](#what-the-three-have-in-common).

## When Another Actor Ends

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

The method gets the actor, the same reference that you gave, and an `ExitReason`:

| `reason kind` | The actor |
|---|---|
| `#normal` | stopped by itself or by `stop` |
| `#shutdown` | was stopped by its supervisor, or with `stopWith: #shutdown` or `stopWith: {#shutdown, why}` |
| `#crashed` | ended with an error, or with any other reason. `reason error` is the exception |
| `#killed` | was stopped by `kill`, or because it didn't end in time |
| `#gone` | had ended before the watch started. Nobody knows why any more |
| `#disconnected` | is on another node, and the connection to it is lost. It may still run |

`reason error` is `nil` unless the actor crashed. `reason raw` is the reason as Erlang gave it.

- The message always comes, once per watch, after everything that the other actor had sent.
- `aReference demonitor` ends the watch.
- The watch is about the process, not its name. When a supervisor restarts the actor, watch the new one.
- An actor can't watch itself: clean up in `terminate:`.
- Outside an actor use `job onExit: [:reason | …]`. To hear of the end **and** end together, link the actors with `spawnLinked`. For a process that is no actor, a `Server` uses `monitor` and `handleInfo:`.

## When the Answer Comes Later

An ordinary send keeps the sender inside its method until the answer comes. If that takes minutes, the sender serves nobody else meanwhile, and it is killed if its class is reloaded twice. `ask:then:` sends the same message and goes on at once:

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

- **The answer is a `Result(T, Exception)`.** `T` is what the asked method answers. The error is the exception that the ordinary send would have raised: the actor's own error, `does_not_understand`, `actor_dead`, `no_such_process` or `node_down`.
- **There is no time limit.** Set one with `self after:`, as above, and cancel it when the answer is here, or it ends the next question.
- **More arguments** for your own method come after the answer, and never leave this actor: `(self ask: agent then: #answered:for: withArguments: #(ticket)) run: prompt`.
- **It answers a `PendingCall`.** `cancel` stops waiting. The other actor isn't told and may still do the work. `timeoutError` is the error that an ordinary send would raise now; its `hint` says so if a failed migration has suspended the actor.
- **Any actor can be asked:** compiled or `native:`, by name, or on another node. It can call back meanwhile, since this one isn't waiting.
- **Pass data, not blocks.** A block is code of the class that wrote it, and that version may be gone when the block runs.
- `stop`, `pid` and other sends that the caller answers itself can't be asked for, nor can `perform:withArguments:timeout:`. An actor can't ask itself. Such a mistake raises at once: `unsupported_operation`, `type_error` for something that is no actor, or `not_serialisable` for an argument that can't go to another node.

## What the Three Have in Common

`self after:`, `self watch:then:` and `self ask:then:` hold the name of a method and no code.

- **The method runs as for a cast (`!`):** it waits its turn, its answer is dropped, `self deferReply` isn't possible, and an error in it crashes the actor.
- **`cancel` and `demonitor` are final:** the message doesn't come, even if it was in the mailbox already. Only the actor itself can use them, and `isActive`. Another process gets `unsupported_operation`, or `invalid_pending_call` for a `PendingCall`.
- **They survive hot reloads and a state migration.** The message arrives at the newest method. If a reload removed the method, the message is logged as one that the actor doesn't know, and the actor carries on.
- **The compiler checks the message or the method's name,** its arguments and their types, as for an ordinary send. Completion, "senders of" and rename find it.
- **Only for `self`, in an instance method of an actor.** On the class side, in a script and in the REPL use `Timer after:do:` or `onExit:`.
- `SupervisionNode>>status` lists what an actor waits for, as `#waitsFor`.
- **Secrets:** for a selector in `secretSelectors`, the arguments and the exit reason are redacted in crash reports; the answer to an `ask:then:` always is. `sys:get_status/1` and `process_info/2` show the arguments of a message to come as they are, so pass a key and not a secret.

## Timers

Every delay, also that of `self after:`, is Integer milliseconds or a `Duration`, at most 4294967295 ms (about 49 days). A longer one raises `type_error`.

### Timers That Run a Block

```beamtalk
Actor subclass: Ticker
  state: count = 0

  initialize => Timer every: 1000 do: [self tick!]

  tick => self.count := self.count + 1
  getValue => self.count
```

The block runs in the timer's own process, not in the actor:

- Send the actor a message, and with `!`: a synchronous `self tick` works, but holds up the next tick until the actor answers. A field that the block reads has the value from when the block was made, and a field write raises `actor_state_unreachable`.
- **The timer ends with the actor that made it,** however that ends: `stop`, `kill`, a crash or its supervisor. An `after:do:` that hasn't fired by then never does; a block that is running at a `stop` finishes. A timer that the block makes ends with the actor too. For work that has to happen after the actor has ended, let another actor do it.
- A script, a test and the REPL are no actors. Their timer goes on until `cancel`, or until the program or the workspace ends.
- An error in the block doesn't end the timer. It is logged with its stack trace; for a block that fails every time, the 1st, 2nd, 4th, 8th time and so on, with the count.
- `cancel` never waits for a block. It answers `true` if it stopped a firing that had not started, and `false` if nothing was left to stop. A repeating timer that is cancelled while its block runs answers `true` too; the block finishes, and doesn't run again.
- **A block lives for one reload.** Only the last two versions of a class are kept. When its class has been loaded twice again, or removed, the block no longer runs, and the log says so. A block that is running at that moment is killed, with its timer and the process that set it; so is one that is inside a method of another class whose version is dropped. Set the timer again after a reload, or use `self after:`, which holds no block.

### Message Timers

For a raw message to `handleInfo:`, or a message to another process:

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

- `Timer send: message to: target after: delay` sends once, `every:` repeatedly. The target is an actor or a `Pid`. A `Server` gets the message in `handleInfo:`; a plain `Actor` ignores it, and the lint `raw-message-unseen` warns.
- `cancel` answers `true` only if the message had not been sent yet; `isActive` tells whether one is still to come.
- A message sent just before `cancel` may be in the mailbox already. If that matters, send `{#tick, ref}` with a new `Reference new` each time, keep the current one in state, and ignore the others.
- A repeating timer isn't tied to the process that made it. It ends with `cancel` or when its target ends, so if you send to another process, keep the timer and cancel it. A supervised server that is restarted doesn't inherit the old ticks. Ticks don't drift, and those missed while the system was busy are skipped.

## Servers and Raw Messages

`Server` is an abstract subclass of `Actor` that also receives raw Erlang messages, from ports, sockets and libraries, or about a process that is no actor. To turn an actor into a server, write `Server subclass:` instead of `Actor subclass:`; everything else goes on working.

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

### handleInfo:

- **End the `match:` with `_ -> nil`.** Without it, a message that no arm names raises `#pattern_mismatch` and crashes the server. The lint `handleinfo-no-catch-all` warns about it; an arm such as `{tag, payload}` is no catch-all. Configure the lint under `[diagnostics]`; it has no `@expect` category.
- **An arm is one expression.** For more, call a method, as `#tick -> self tick` does. `#tick -> [ ... ]` answers the block without running it.
- **An error crashes the server.** `terminate:` runs with a Tuple of the error and its stack trace as the reason, `onExit:` observers get it, a crash report is logged, and a supervisor applies its restart policy. The same holds for a method sent with `!` and for a `continueWith:` step. Only a synchronous send gives the error to its caller.
- Without an override, every message is ignored. A plain `Actor` doesn't have the method: sending it `handleInfo:` raises `does_not_understand`.

Around the mailbox:

- `aServer pid send: msg` puts a raw message in it. That answers `nil` at once, and does nothing if the process has ended. `Reference new` makes a unique tag to match a reply.
- `aServer pid mailboxSize` is how many messages wait, or `nil` once the server has ended. A busy server answers too. For a pid on another node it raises `node_down` or `timeout` if that node can't answer.
- `self processLabel: term` names the process in the observer and in crash reports. `self processLabel` reads it back, `nil` if unset.

### onLinkedExit:reason:

When a process that is linked to a server ends with a reason other than `#normal`, the server ends too. A server that links workers on purpose, for example with `Erlang erlang spawn_link:`, overrides `onLinkedExit:reason:` to handle their end itself:

```beamtalk
Server subclass: StreamHost
  state: resets = 0

  onLinkedExit: _source :: Pid | Port reason: reason :: Object =>
    reason == #normal ifFalse: [self.resets := self.resets + 1]
```

- It gets the end of every linked process and port, with `#normal` too, and those never reach `handleInfo:`. The end of the server's parent (its supervisor or spawner) doesn't come here: `terminate:` runs and the server stops.
- An error in it crashes the server. `continueWith:` and `stopWith:` work in it.
- Whether a server handles such exits is decided when it starts. An override that a reload adds applies to servers started after it, unless the server has a `terminate:` already: then it applies at once. When the override is removed, exits are handled as in a server without one.
- Only a `Server` gets it, not a plain `Actor`.

## A Step Before the Next Message

`self continueWith: #selector` runs a step after the current message has been handled and before any other that waits. A direct `self foo` runs at once, and a raw message to yourself queues behind the others.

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

- It works in every method of any `Actor`, also in helper methods and in `initialize`, and answers `#ok`. Sent to another actor it raises `invalid_continuation`.
- `continueWith: #add:to: withArguments: #(3, 4)` passes arguments. A wrong count raises `arity_mismatch` at once and a non-Symbol `type_error`; whether the method exists is checked only when the step runs.
- Several steps run in the order in which they were asked for, and a step asked for by a step comes last. All of them run before the next message, also before a supervisor's shutdown: a step that asks for itself forever blocks the actor.
- In a synchronous method the caller gets its answer first, then the steps run. If the method fails, the caller gets the error and the steps are dropped.
- `self stopWith:` in the same message or in a step drops the steps that are left.
- An error in a step crashes the actor.
- **Slow setup belongs here:** a step asked for in `initialize` runs after `spawn` has returned, so it doesn't count against the 5 seconds that `initialize` has. It is also the place for a supervised child's first call to its parent. An error in it isn't a failed `spawn`: it crashes the running actor.

## Answering a Caller Later

`self deferReply` answers a `ReplyTo`, and the method then returns without answering. The caller stays blocked until some later method of the actor uses the `ReplyTo`. A blocking read works like this:

```beamtalk
Server subclass: StreamReader
  state: waiting :: Dictionary(Integer, ReplyTo) = #{}

  readData: streamId :: Integer -> Binary =>
    self.waiting := self.waiting at: streamId put: self deferReply
    nil   // ignored: the caller is answered later

  onDataFrame: streamId :: Integer data: data :: Binary =>
    (self.waiting at: streamId) reply: data
    self.waiting := self.waiting removeKey: streamId
```

- `reply: value` makes the caller's send return `value`, `replyError: anError` makes it raise. Both answer `#ok`.
- A `ReplyTo` is a value: keep as many as you like, and answer them in any order.
- The method's own answer is ignored, so a `typed` class needs no `@expect` for it. That holds for every path of the method, also one that doesn't defer.
- If the method raises after deferring, the caller gets that error, unless it has been answered already. The state change is rolled back, as for any failed synchronous call.
- A reply to a caller that has given up or ended does nothing, and neither does a second reply. (Only the actor's own node counts replies: one made on another node is always sent.)
- If the actor stops while callers wait, they get `actor_dead`. `terminate:` may still answer them.
- It works in a synchronous call only, also in a helper method. In a cast, in `handleInfo:`, in a step or from another process it raises `invalid_defer`.

## PendingCall in handleInfo: (Deprecated)

Before `ask:then:` there was `PendingCall send:to:`, whose answer comes to `handleInfo:`. It goes on working, and an editor offers to rewrite it. The class itself stays: it is what `ask:then:` answers.

```beamtalk
typed Server subclass: Asker
  state: call :: PendingCall | Nil = nil
  state: outcome :: String = "none"

  ask: worker :: Actor -> Nil =>
    self.call := PendingCall send: #add:to: to: worker withArguments: #(3, 4)
    nil

  handleInfo: msg :: Object -> Nil =>
    self.call ifNotNil: [:open |
      (open answerIn: msg) match: [
        Result ok: value -> self.outcome := "done: {value}";
        Result error: e -> self.outcome := "failed: {e message}";
        _ -> nil
      ]
    ]
    nil
```

- `answerIn: msg` answers `nil` if the message is about something else, so one `handleInfo:` can serve many calls.
- Only the process that made the call can use it: `answerIn:` and `cancel` raise `invalid_pending_call` elsewhere. It can't be sent to another node.
- `send:to:` raises only for a mistake in the call: `type_error` for something that is no actor, `invalid_pending_call` for the sender itself, `not_serialisable` for an argument that can't go to another node, `unsupported_operation` for `stop`, `pid` and the like.
- The lint `pending-call-unanswered` warns about a `PendingCall send:` in an actor that is no `Server`, or in a `Server` with no `handleInfo:` in it, an ancestor or a known subclass. It doesn't look at an abstract `Server` or a `native:` actor.
- Time limits, `cancel`, reloads and crash logs are as for [`ask:then:`](#when-the-answer-comes-later).

## What It Is in OTP

| Beamtalk | BEAM |
|----------|------|
| `(self after: ms) look` | `erlang:send_after/3`, and a table in the actor of what is to come |
| `self watch: job then: #ended:reason:` | `erlang:monitor/3` with a tag, and the same table |
| `(self ask: agent then: #answered:) run: x` | `gen_server:send_request/2`, `check_response/3`, and the same table |
| `Timer every:do:`, `after:do:` | a process linked to the one that made it, which also monitors it if that is an actor |
| `Timer send:to:after:` | `erlang:send_after/3`; for a target on another node, a small process |
| `Timer send:to:every:` | a small process, linked to nobody |
| `handleInfo: msg` | `handle_info/2` |
| `self continueWith: #sel` | `{noreply, State, {continue, _}}` and `handle_continue/2` |
| `self deferReply`, `replyTo reply:` | `{noreply, State}`, `gen_server:reply/2` |
| `PendingCall send:to:`, `answerIn:`, `cancel` | `gen_server:send_request/2`, `check_response/2`, `receive_response(_, 0)` |
| `processLabel:` | `proc_lib:set_label/1` |
