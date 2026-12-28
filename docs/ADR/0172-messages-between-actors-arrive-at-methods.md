# ADR 0172: Every Message Between Actors Arrives at a Method

## Status
Implemented (2026-12-28), BT-7317 (steps 1 and 2) and BT-7318 (steps 3 and 4). Accepted 2026-12-28, BT-7285. Proposed 2026-12-27.

The owner accepted it with three decisions on the points this ADR raised:

1. A message that the actor doesn't know is logged and the actor carries on, for all four kinds, together with casts that the compiler checks (§5).
2. The form is `(self after: 500) look`, with the names `after:`, `watch:then:` and `ask:then:` (§2 to §4).
3. `PendingCall send:to:` and `answerIn:` are deprecated once `ask:then:` is there.

## The decision in short

**Whatever an actor gets from Beamtalk arrives as an ordinary message at one of its methods.** `Server` and `handleInfo:` are for what comes from Erlang: sockets, ports, libraries, linked exits.

Four kinds of message break that rule today. Each gets a form that starts at `self`:

```beamtalk
(self after: 500) look                                 // later
self watch: job then: #jobEnded:reason:                // it has ended
(self ask: self.agent then: #reviewed:) run: prompt    // the answer comes later
self.run turnOver: 3 tag: self.tag!                    // news for another actor: a cast, as today
```

In the last line `self.run` is the slot that holds the other actor, and the `!` belongs to the whole send, not to `self.tag`.

A message that **you** send is written as a message, with its arguments in place. A message that **the runtime** sends you, with a value of its own, is named by its selector. The compiler checks both.

**Before** (runs today):

```beamtalk
typed Server subclass: Reviewer
  state: agent :: Agent
  state: call :: PendingCall | Nil = nil
  state: outcome :: String = "none"

  review: prompt :: String -> Nil =>
    call := PendingCall send: #run: to: self.agent withArguments: #(prompt)
    Timer send: {#tooSlow, call} to: self after: 600000
    self.call := call
    nil

  handleInfo: msg :: Object -> Nil =>
    call := self.call
    call isNil ifTrue: [^nil]
    (call answerIn: msg) match: [
      Result ok: text -> self finish: "done: {text}";
      Result error: e -> self finish: "failed: {e message}";
      _ -> msg =:= {#tooSlow, call} ifTrue: [
        call cancel
        self finish: "gave up"
      ]
    ]
    nil

  finish: outcome :: String -> Nil =>
    self.call := nil
    self.outcome := outcome
    nil
```

**After** (proposed; `after:` and `ask:then:` don't exist yet):

```beamtalk
typed Actor subclass: Reviewer
  state: agent :: Agent
  state: call :: PendingCall | Nil = nil
  state: limit :: Timer | Nil = nil
  state: outcome :: String = "none"

  review: prompt :: String -> Nil =>
    self stopWaiting
    self.call := (self ask: self.agent then: #reviewed:) run: prompt
    self.limit := (self after: 600000) tooSlow
    nil

  reviewed: answer :: Result(String, Exception) -> Nil =>
    self stopWaiting
    self.outcome := answer match: [
      Result ok: text -> "done: {text}";
      Result error: e -> "failed: {e message}"
    ]
    nil

  tooSlow -> Nil =>
    self stopWaiting
    self.outcome := "gave up"
    nil

  stopWaiting -> Nil =>
    self.call match: [nil -> nil; call -> call cancel]
    self.limit match: [nil -> nil; timer -> timer cancel]
    nil
```

One more rule belongs to it. **A cast that the receiver doesn't understand no longer ends the receiver.** It is an error in the log, and the actor carries on. In return the compiler checks casts, which it doesn't do today (BT-7289).

With this, none of the 13 classes in beamtalk-factory that handle raw messages has to be a `Server`, as far as reading the code can tell.

## Context

### The problem

Sending messages between actors is what the language is about. But four kinds of message don't reach a method. They land as raw Erlang terms in `handleInfo:`, which only a `Server` has:

| Kind | Today |
|---|---|
| Later | `Timer send: #look to: self after: 500` |
| It has ended | `job monitor`, then `{#DOWN, ref, #process, _, reason}` |
| The answer comes later | `PendingCall send:to:`, then `call answerIn: msg` on every message |
| News for another actor | `run send: {#event, tag, event}` |

In `handleInfo:`:

- **A typing mistake is silent.** `Timer send: #lok to: self after: 10` with an arm for `#look` compiles without a word. The actor lives on and never looks.
- **A plain `Actor` drops the message.** The same timer in a plain `Actor` compiles without a word and does nothing.
- **Arguments have no types.** An arm takes a tuple apart; nothing compares it with the sender.
- **Cancelling is not enough.** A timer's message or a monitor's notice that is already in the mailbox still arrives. Classes tag their messages by hand to ignore stale ones.
- **The reason is raw**: `#normal`, `#noproc`, `{#shutdown, x}`, or an exception with a stack trace, typed `Object`.
- **It has no selector**, so `secretSelectors` can hide all raw messages of a class or none.

### How often it matters

beamtalk-factory at `59345d5` has 15 `Server` classes and 12 plain actors. 13 of the 15 define `handleInfo:`:

- 12 set timers, in 31 places. None repeats.
- 11 have monitors.
- 5 wait for a `PendingCall`. `Task` alone has seven slots for them and asks each in turn about every message.
- 5 get raw messages from actors of the same program: `Run`, `RunAttempt`, `Task`, `QuestionJob` (which ignores them), and `Missions` from itself.

### Why they send raw

`Run` says so in a comment:

> No cast […]: this is news that an owner of an earlier build ignores, while a cast that an actor doesn't know ends it.

That is the reason to settle the unknown cast here. As long as it kills the receiver, careful people will avoid the ordinary message.

### Three things that are not as one might think

Found while testing, with `0.12.0-edge+2c17467`:

1. **Casts are not checked.** `self nonsense!`, and `self take: "x"!` for an `Integer`, compile in silence in a `typed` class. The same sends without `!` give a hint and a warning.
2. **`continueWith:` is not checked** either. `self continueWith: #lok` crashes the actor when the step runs. BT-7285 assumed a compile error.
3. **A wrong sync send doesn't hurt the receiver.** The sender gets the error. Only a wrong cast kills the one who did nothing wrong.

### The way without `Server` today

`Timer after: 500 do: [self look!]` and `job onExit: [:r | self jobEnded: r!]` work in a plain `Actor`. But a block is code of the class. After the class had changed three times, neither ever arrived, and the actor waited for ever. A message that names a selector still arrived. The project's rule is that hot code loading works in every case.

### Constraints

- An error while handling a message without a reply crashes the actor; a raw message that nothing matches is tolerated ([ADR 0134](0134-errors-in-no-reply-handlers-crash-the-actor.md)).
- [ADR 0168](0168-pending-calls.md) rejected an answer method because "the actor would need hidden routing state for the runtime to keep across migrations". A design here has to answer that.
- An unknown selector is a hint by default, and a project can make it an error ([ADR 0100](0100-open-world-diagnostic-policy.md)).

## Decision

### 1. The four kinds

| Write | Answers | Your method gets |
|---|---|---|
| `(self after: ms) look: x` | `Timer` | `x` |
| `self watch: actor then: #ended:reason:` | `Reference` | the actor, an `ExitReason` |
| `(self ask: actor then: #answered:) run: p` | `PendingCall` | a `Result` |
| `(self ask: actor then: #answered:for: withArguments: #(id)) run: p` | `PendingCall` | a `Result`, then `id` |
| `actor news: x!` | nothing | `x` |

The runtime's value comes first, then yours. `ms` is Integer milliseconds or a `Duration`.

What holds for all four:

- **The method runs as for a cast.** It waits its turn, its answer is dropped, an error in it crashes the actor, `deferReply` isn't allowed.
- **Cancelling is final.** After `timer cancel`, `ref demonitor` or `call cancel` the message does not arrive, not even if it was in the mailbox already. So nobody needs tags for that. But what you don't cancel still comes: before you ask again, cancel the old question, as `review:` does at the top, or pass a key with `withArguments:` to tell the answers apart.
- **No code in the message.** It names a selector, so any number of reloads is fine, and the newest method runs. (A block passed as an argument is old code, as in any cast.)
- **Nothing for you to keep.** The runtime remembers what the actor waits for (§7), through reloads and state migrations. A slot for the handle is only needed to cancel.
- **Unknown when it arrives:** an error in the log, and the actor carries on (§5).

`after:`, `watch:then:` and `ask:then:` are only for `self`, in the actor's own process, as `continueWith:` is. From another process, such as a timer's block, they raise a structured error. So does `cancel` there: only the actor can reach its own table. They work in a `Server` too, beside its own `handleInfo:` (§7). A `native:` actor has its own Erlang module and can't use them, but it can be asked and watched.

### 2. `after:` and `ask:then:` are forms, not objects

`after:` and `ask:then:` say *how* a message is sent. The message itself follows, as an ordinary send. The checker already does this for `(db withTimeout: 30000) query: sql`: it types the send as one to `db`. Here `look` is checked as a send to `self`, and `run:` as a send to `self.agent`. So a wrong name, a wrong count and a wrong type show as for any send, and "senders of", rename and completion find it.

At run time it is not like `withTimeout:`, which starts a proxy process. There is no object behind the form: the compiler turns the two sends into one call of the runtime. We tried it with a plain object that forwards what it doesn't understand, and it has a trap: `(self after: 5) printString` was answered by the object, and nothing was scheduled.

When it is the form: the receiver is literally `self`, in an instance method (or a block in one) of an `Actor` subclass or an extension of one. The selectors are sealed there, so nobody can define them otherwise. In a `Value` or on the class side, `after:` is a method like any other.

| Case | What happens |
|---|---|
| `self after: 500` alone, in a variable, as an argument, or with a cascade | compile error: *"send a message to it: `(self after: 500) look`"* |
| `(self after: 500) look!` | compile error; the fix removes the `!`. The form answers a handle, which you may ignore |
| `(worker after: 500) look`, or by `perform:` | an ordinary send to a method that raises: *"only for `self`"* |
| Order | the time or the actor first, then the arguments, all now. Only the message is later |
| A computed name | `(self after: ms) perform: name`. The runtime checks the name when the timer is set, and sends `name`, not `perform:` |
| `self after: 500 \|> look` | the same form: `\|>` builds the same sends. The formatter leaves it as written |
| REPL, script, class side | no actor there. Use `Timer after:do:`, or a sync send |

Some messages never go through the mailbox, so they can't be sent later or asked for: `kill`, `pid`, `monitor`, `onExit:`, `isAlive`, `class`, `respondsTo:` and their like. The compiler refuses them where it can see them, and the runtime always, as `PendingCall` does today. `after:` allows `stop`, but not `continueWith:` or `deferReply`.

`ask:then:` also checks the answer method: its first parameter has to take `Result(T, Exception)`, where `T` is what `run:` returns. ADR 0168 §10 left this open. If the compiler doesn't know the class of `self.agent`, it checks nothing there, as for any send.

A literal name gets one rule, wherever a message takes one: `then:`, `continueWith:`, `perform:`. An unknown one is a hint by default, as for `self lok`, because in a live session you may write the send before the method.

### 3. It has ended: `watch:then:`

The method gets the actor, the same reference that you gave, and an `ExitReason`. No references to compare. Two jobs can share a method (`job =:= self.first`).

`ExitReason` is a sealed value. `kind` answers one of six symbols, `error` the `Exception` of a crash or `nil`, `raw` the reason as Erlang gives it.

| `kind` | When | Raw reason |
|---|---|---|
| `#normal` | it stopped by itself or by `stop` | `#normal` |
| `#shutdown` | its supervisor stopped it, or `stopWith: {#shutdown, x}` | `#shutdown`, `{#shutdown, x}` |
| `#crashed` | an error, or any other `stopWith:` | all else |
| `#killed` | `kill`, or a supervisor that lost patience | `#killed` |
| `#gone` | it had ended before the watch began | `#noproc` |
| `#disconnected` | its node can't be reached; it may still run | `#noconnection` |

- The watch is on the process. If a named actor restarts, watch the new one.
- Watched twice means two messages. Its last messages to you come before the notice.
- `self watch: self …`, or something that is no actor, raises.
- **To be sure of the reason of a short job,** start it, watch it, then give it work. That replaces `spawnMonitored`:

```beamtalk
job := Job spawn
self watch: job then: #jobEnded:reason:
job run!
```

An actor that ends itself with `stopWith: #killed`, `stopWith: #noproc` or `stopWith: #noconnection` looks killed, gone or disconnected. Erlang can't tell them apart either.

`ref demonitor` ends the watch. For a reference from `watch:then:` it is final. A plain `monitor` keeps today's behaviour, where a notice that has arrived still comes.

### 4. The answer comes later: `ask:then:`

This revises ADR 0168. What stays from it: a failure is a `Result error:`, never an exception; there is no timeout of its own, use `after:`; `cancel`; no asking yourself; the answer is hidden in crash logs.

What changes: the answer comes to a method, any `Actor` can ask, and nobody calls `answerIn:`.

**The objection was hidden state that has to survive migrations.** There is such a record, but no migration touches it: the runtime keeps it beside the actor's state, not in it (§7). It already keeps the steps of `continueWith:` there.

We built this as a prototype on a plain `Actor` and ran it. The two rows marked \* go beyond that:

| Case | Result |
|---|---|
| Asks, and answers others meanwhile | works |
| Asker's class changed 3 times while waiting, each time with a new slot and a state migration | the answer arrives |
| Receiver raises, or doesn't know the message | `Result error:` with the real exception |
| Receiver uses `deferReply` | works |
| Receiver is written in Erlang, answering at once or by `gen_server:reply/2` | works |
| Receiver calls the asker back, sync | works, no deadlock |
| Receiver answers and then stops, 50 times | 50 answers, nothing else |
| Receiver answers twice (possible in Erlang) | the method runs once, and a plain `Actor` ignores the second answer. \*A `Server` will get it in `handleInfo:`; not tried |
| Receiver killed, or dead before the question | one `Result error:` |
| `cancel` while waiting, with the answer or the death notice in the mailbox | nothing arrives |
| \*Another node: answers, stops, dies, cut off, not there | one message each. Tried in plain Erlang only |

**An actor that waits for an answer has no limit by itself.** If the receiver never answers, neither does anything else. Use `after:`, as at the top.

**`PendingCall send:to:withArguments:` and `answerIn:`** are deprecated, with a fix-it. Beamtalk has no deprecation warning (BT-5113), so their doc comments say it, and an editor offers the rewrite at each `PendingCall send:to:` in an actor. The class stays as the handle, with `cancel` and `timeoutError`. The latter is for a method like `tooSlow`: it is the error that a sync send would raise now, and it says so if the receiver is suspended after a failed migration.

### 5. A message that the actor doesn't know

A cast that the receiver doesn't understand is **an error in the log, and the receiver carries on**. The log names its class, the selector, and what was waited for: the timer, the watched actor or the question.

| | Today | Proposed |
|---|---|---|
| Sync send, unknown | the sender gets the error | the same |
| Cast, unknown | the receiver crashes | error in the log, carries on |
| Timer, notice, answer, unknown | (new) | the same as the cast |
| `continueWith:`, unknown | crashes | crashes: a step of the actor's own work is missing, now |
| Error **inside** the method, also an unknown message sent there | crashes | crashes |
| Class with its own `doesNotUnderstand:args:` | gets it; an error in it crashes | the same |

Why:

- **It punishes the wrong one.** The mistake is the sender's. The receiver loses its state, and everyone who waits for it.
- **It is not a state that went wrong.** "Let it crash" is for an actor that can no longer trust its state. Here no line of it has run. ADR 0134 already says so for a raw message that nothing matches.
- **It keeps people from using messages.** See the comment in `Run`.
- **Old and new versions can talk.** A new sender may tell an old receiver something it doesn't know yet.
- A timer whose method a reload has removed was right when it was set. ADR 0134 names "a stale timer tick after a hot reload" as something to tolerate.

Against it, and it weighs:

- **A crash is loud, a log line isn't.** With a crash, a supervisor restarts and a test fails. With a line in the log, a feature may just not work.
- So this goes **together with checking casts at compile time** (BT-7289), never alone. A literal wrong name is then a hint while you type, which is earlier and clearer than a crash.
- **For what the actor set up itself, the first reason doesn't hold.** It is the sender. If `reviewed:` is gone, nobody handles the answer, and the actor may wait for ever. A crash would start it afresh. So a reload that removes a method which something waits for has to warn at once. The runtime knows what waits, so it can.
- What is left are receivers whose class the compiler doesn't know. There the log line is all. `beamtalk test` should therefore fail a test during which an unknown cast was logged, unless the test expects it.

It costs nothing on the normal path: it is decided where a failed cast is handled today. What counts is the error itself: `does_not_understand`, for the very selector that was sent, and not raised inside a method. Two cases need care, and a test each. `worker perform: name!` counts as a cast of `name`. And a block that leaves through `^` also comes back at that place, but is not an unknown message. `continueWith:` uses the same code and needs a branch of its own.

This amends ADR 0134, which lets every error in a cast crash, this one included.

### 6. `aPid send:`

It stays, as the lower level for Erlang processes. For an actor it is the wrong tool, so a lint says so where it can see it:

- `anActor pid send: …`: *"send a message: `anActor news: x!`"*.
- `Timer send: … to: self` and `x monitor` in an `Actor`: points to `after:` and `watch:then:`. In a plain actor these do nothing at all today, silently.

Built (BT-7317), it warns only where the actor never sees a raw message: in a plain `Actor`, or a `Server` that isn't abstract and has no `handleInfo:` of its own, inherited, or in a known subclass. A `Server` with `handleInfo:` is the place for raw messages and may use all three.

It can't see a `Pid` that came in a slot. A class that means an actor should hold the actor, not its `Pid`.

The reverse is a trap today: **`aPid news: x!` does nothing, without a word.** That has to become a compile-time hint and an error in the log, or moving from `send:` to casts loses messages.

### 7. How it works

**The runtime keeps a table per actor of what it waits for**, in the process dictionary, where it already keeps the steps of `continueWith:`.

| Kind | What is sent | Entry in the table |
|---|---|---|
| Later | `erlang:send_after/3` to itself: a reference and the selector | reference → selector, arguments |
| It has ended | `erlang:monitor/3` with its `tag` option: the notice carries our mark and the selector in place of `'DOWN'` | reference → selector, actor |
| The answer | `gen_server:send_request/2`; the question goes into a request collection with a label (`reqids_add/3`) | the label: selector, extra arguments, what was asked |

- **When a message comes,** its entry is taken out and the class's own `handle_cast/2` is called directly.
- **When there is no entry:** a timer's message or a notice with our mark is dropped. An answer can't be told from one that belongs to a `Server`'s old `PendingCall`, so it goes on to `handleInfo:`, as today. So does a plain `'DOWN'`, which comes from the actor's own `monitor`.
- **To cancel** takes the entry out, and also ends what was set up: the timer is stopped; a watch ends with `demonitor(Ref, [flush])`; a question with `gen_server:receive_response(Id, 0)`, as `PendingCall` does today. The last two also remove a message that is already in the mailbox.
- **What stays:** a timer's entry goes when it fires, a watch's when the actor ends. A question that is never answered, by a receiver that lives on, keeps its entry and its extra arguments until you cancel it. So a question needs a limit. The table goes with the process.
- It survives reloads, migrations and hibernation, because it is not in the state.
- Your extra arguments never leave the actor.
- To send, watch and ask it uses only documented functions of OTP.

What `cancel` answers: `true` if the message will not come because of this call; `false` if it has come already or was cancelled before. `isActive` answers whether it is still to come.

**Secrets.** Crash reports and Beamtalk's own views (`status`, the inspector) hide the arguments in the table by the selector of each entry, as they do for the steps of `continueWith:`. A death notice can carry values in its reason. It has the selector in its mark, so it can be hidden also if the method that handles it crashes. Answers are hidden already.

**Not covered:** `sys:get_status/1` and `process_info/2`. They show the process dictionary as it is, and OTP offers no way to change that. `sys:get_status/1` does hide secret slots, so an extra argument is less safe than a slot. Pass a key, not a secret.

**The warning at a reload** has to ask every live actor of the class. The selectors that something waits for are kept under a key of their own, so that no argument is copied to another process.

**Traces.** A question carries the trace of its sender, as a sync send does. A timer carries neither a trace nor the session's author: one that sets itself again would carry them for ever.

**Where it plugs in.** Both arrive in `handle_info/2`. A plain `Actor` already passes that to the runtime. A `Server` needs the call first in its generated code.

- **`module_abi` has to go up**, for two reasons. An unknown cast is handled in generated code, so a class compiled before keeps the crash. And a `Server` compiled before can inherit a method with these sends from a parent that was compiled later. Its old `handle_info/2` doesn't know the new messages and would pass them to `handleInfo:`. A new number makes the old class unusable until it is compiled again.

### 8. What stays

`continueWith:` (a next step, before other messages), `!`, `deferReply`. `Timer after:do:`, `every:do:`, `sleep:` and `onExit:`, for scripts and the REPL. `Timer send:to:after:`, `monitor`, `spawnMonitored`, as the documented lower level. `Server`, for what comes from Erlang.

### 9. What it leaves out

- **Repeating timers.** The method sets the next one.
- **Named timers.** `cancel` and a slot do it.
- **Extra arguments for `watch:then:`.** You get the actor, which can be a key in a `Dictionary`.
- **A limit for an answer**, such as `(self ask: a then: #m: within: ms) run: p`, which would answer a `Result error:` with the timeout error. ADR 0168 rejected it as a second mechanism beside `Timer`. With one table that reason is gone, and it would save the second handle and its `cancel`. But of the factory's five classes that ask, we found only `RunGuard` setting a limit. It can be added later without breaking code.
- **Waiting for several answers together.** Count them.
- **A clock for tests.** The methods are ordinary, so a test calls them: `watch look`.

## The form: what else we weighed

The question was whether a later message can be written *as a message*. Ways to say "`look: x` in 500 ms":

| Form | For | Against |
|---|---|---|
| **`(self after: 500) look: x`** | a real send: checked, renamed, completed, types in place. No new syntax. The checker has it for `withTimeout:` | looks as if it runs now, until you read the front. Two sends that the compiler joins |
| `self after: 500 send: #look: withArguments: #(x)` | an ordinary method, nothing for the compiler to know. As in Pharo | the arguments in a list, the name in a symbol. Every tool needs a special case to see a send |
| `self look: x! after: 500` | the message comes first | `!` ends a statement; new syntax for one use. No place for the answer's method |
| `self look: x after: 500!` | short | that is the selector `look:after:` |
| `self after: 500 do: [self look: x!]` | what many write first | a block is old code after two reloads. The compiler could demand exactly one send to `self` in it. Then it is safe, but it is a block unlike any other: nothing else may be in it, and `x` is taken now, not when it runs. For an answer it has no place for the question |
| `x := self later look: x` with options | extensible | one more object, and a builder for one number |
| `Timer send: #look …` with typed `handleInfo:` | one mailbox, one function, all visible | still tuples, tags and `Server` |

The first wins on what the language is about: a send looks like a send. For an answer the gain is bigger: `(self ask: agent then: #reviewed:) run: prompt` keeps the types of `run:`, which `PendingCall send: #run: to: agent withArguments: #(prompt)` loses.

What decides against the symbol there speaks **for** it in `then:`. You can't write `reviewed:` as a send, because its argument doesn't exist yet. So a symbol means: "the runtime will fill this in".

If the form is not wanted, `after:send:withArguments:` is the fallback. Everything else in this ADR stands with it.

## `Run`, completely

`Run` is the hardest: seven arms in `handleInfo:`, eighteen more inside `#attempt`, nine named timers, four kinds of monitor. This is a sketch from reading the code. We didn't build it.

**Timers.** Its table of named timers keeps only the handles. The tags and `onDeadline:ref:` go.

```beamtalk
// Before:  self arm: #turn after: self.spec turnTimeoutMs
// After:
self keep: ((self after: self.spec turnTimeoutMs) turnTimedOut) as: #turn

keep: timer :: Timer as: name :: Symbol -> Nil =>
  self disarm: name
  self.timers := self.timers at: name put: timer
  nil

disarm: name :: Symbol -> Nil =>
  (self.timers at: name ifAbsent: [nil]) match: [nil -> nil; timer -> timer cancel]
  self.timers := self.timers removeKey: name
  nil
```

So the compiler checks each of the nine. `disarmTurn` stays as it is.

| Timer today | Method |
|---|---|
| `#run`, `#start`, `#stall`, `#retry` | `runTimedOut`, `startTimedOut`, `checkStall`, `launch` (all exist) |
| `#turn`, `#unread`, `#report`, `#orphans`, `#opening` | `turnTimedOut`, `unreadTimedOut`, `reportTimedOut`, `orphansGone`, `openingTimedOut` (one line each, from the arms) |

**Watches.** `ownerRef`, `guardRef` and `onDown:` go.

```beamtalk
initialize -> Nil =>
  self watch: self.owner then: #ownerEnded:reason:
  // ... as today
  self continueWith: #launch
  nil

/// Without its owner nobody can journal or stop this run.
ownerEnded: _owner :: Actor reason: _reason :: ExitReason -> Nil => self cancel

guardEnded: guard :: Actor reason: reason :: ExitReason -> Nil =>
  guard =:= self.guard ifFalse: [^nil]
  self.guard := nil
  self.phase =:= #stopping ifTrue: [^self stopOrphans]
  err := self errorOf: #resource_error hint: "the run's guard ended unexpectedly"
  reason kind =:= #killed ifTrue: [self killed: err] ifFalse: [self failed: err retryable: true]

orphanEnded: actor :: Actor reason: _reason :: ExitReason -> Nil =>
  (self.dying includes: actor) ifFalse: [^nil]
  self.dying := self.dying reject: [:a | a =:= actor]
  self.dying isEmpty ifTrue: [
    self keep: ((self after: self.spec leaseGraceMs) orphansGone) as: #orphans
  ]
  nil
```

- `dying` holds actors instead of references. The check at the top stays, since `dropAttempt` empties the list and lets late notices pass.
- `launch` starts the guard, watches it, then sends `begin!`. Today the guard starts by itself and `spawnMonitoredWith:` closes the gap. Its `initialize` gives up `continueWith: #acquire` for that.

**News from the attempt and the guard.** Each raw arm becomes a method, sent with `!`. They keep their tag: it says which attempt speaks, not which message is stale.

```beamtalk
// RunAttempt, before:   self.run send: {#attempt, self.tag, {#workspace, path}}
// RunAttempt, after:    self.run workspace: path tag: self.tag!

/// From the current attempt, and not one that is being stopped.
hears: tag :: Reference -> Boolean =>
  tag =:= self.tag and: [self.phase =/= #stopping]

workspace: path :: String tag: tag :: Reference -> Nil =>
  (self hears: tag) ifTrue: [self onWorkspace: path]
  nil
```

| Raw today | Method of `Run` |
|---|---|
| `{#event, tag, event}` | `onEvent:tag:` (exists) |
| `{#guard, tag, #reaped}` | `onReaped:` (exists) |
| `{#using, tag, actor}`, `{#opening, tag, actor}` | `onUsing:tag:`, `onOpening:tag:` (exist) |
| `{#attempt, tag, …}` with `#workspace` `#ready` `#session` `#said` `#refused` `#activity` | `workspace:tag:`, `ready:session:tag:`, `session:tag:`, `said:tag:`, `refused:tag:`, `activity:tag:` |
| … `#turnOver` `#unread` `#unreported` `#turnDone` | `turnOver:tag:`, `unread:turn:tag:`, `unreported:tag:`, `turnDone:usage:transcript:tag:` |
| … `#cannotResume` `#failed` `#lacks` `#killed` `#busy` `#signedOut` `#serversMissing` `#sessionGone` | `cannotResume:tag:`, `failed:retryable:tag:`, `lacks:retryable:tag:`, `killed:tag:`, `busy:tag:`, `signedOut:tag:`, `serversMissing:tag:`, `sessionGone:tag:` |
| `{#deadline, …}`, `{#DOWN, …}` | gone, see above |

- `handleInfo:` is empty then, and `Run` is an `Actor`.

It gets longer: eighteen small methods for eighteen payloads. (One method `attempt: payload tag: tag` would be shorter, but then the payload is unchecked again.) What it buys is that a payload with a wrong shape is a warning, and not an arm that never matches.

## The raw sends: more than renaming

The factory has 16 places that send raw to an actor. Besides the methods, moving them needs:

- **Actors in place of pids.** `RunGuard`, `RunAttempt`, `RunEventSink` and `CheckWatcher` hold a `Pid`. A cast to a `Pid` does nothing (§6), so they need the actor first.
- **Two of these are values that outlive a reload.** `RunEventSink` sits in the backend and `CheckWatcher` in the runner of a check. No migration of an actor reaches them. The old ones go on sending raw until their run has ended, so `Run`, `RunAttempt` and `Task` keep the old arms for that long.
- **The tag stays.** It says which attempt speaks. That is a question of the program, not of stale messages.
- **Every owner of a run needs the method.** `Run` tells its owner `{#activity, …}`, up to twice a second. `QuestionJob` ignores it today, without a word. It needs an empty method, or the log fills up.
- `RunEventSink` reads the length of the attempt's mailbox and needs its `pid` for that.

## The factory's thirteen

| Class | Later | Ended | Answer | Raw from actors | Left for `Server` |
|---|---|---|---|---|---|
| `PullWatch`, `MergeWatch` | ✓ | ✓ | | | nothing |
| `CheckGuard`, `Dashboard`, `FactoryStore` | ✓ | ✓ | | | nothing |
| `QuestionJob` | | ✓ | | ignored today | nothing |
| `MachineLook` | ✓ | | | | nothing |
| `Dispatcher`, `RunGuard` | ✓ | ✓ | ✓ | | nothing |
| `Missions` | ✓ | | ✓ | from itself | nothing |
| `Task`, `RunAttempt` | ✓ | ✓ | ✓ | ✓ | nothing |
| `Run` | ✓ | ✓ | | ✓ | nothing |

Two more, `ContainerKeeper` and `ServiceEntry`, are a `Server` without `handleInfo:` and could be plain actors today.

How sure this is: `PullWatch` and `MergeWatch` were changed with a prototype, and the factory's 32 tests for them passed. The rest is from reading. These need more than a replacement:

- `RunAttempt` and `Task` route many answers through one method by a step name. `then:` names the method instead.
- `Missions` finds the task of an answer by looking through a table. `withArguments: #(task)` brings it along.
- `FactoryStore` and `RunGuard` use `spawnMonitoredWith:`. They ignore the reason, or can start, watch, then give work.

## Prior Art

- **Erlang, Elixir:** `send_after`, `monitor` and `send_request`; all come to `handle_info`. *We take* the mechanism. An unknown cast crashes there, by the missing clause; `use GenServer` in Elixir raises for a cast, but logs and ignores an unknown `handle_info`. *We differ* for the cast.
- **[Gleam](https://gleam-erlang.hexdocs.pm/gleam/erlang/process.html):** `send_after(subject, delay, msg)`, typed by the subject; `ExitReason` is `Normal`, `Killed` or `Abnormal(…)`. *We take* the typed reason. A closed message type rules out unknown messages, but needs one declared per actor.
- **Akka typed:** ["a message from a canceled timer … will not be received by the actor, even though the message might already be enqueued"](https://doc.akka.io/api/akka-core/current/akka/actor/typed/scaladsl/TimerScheduler.html); [`watchWith`](https://doc.akka.io/libraries/akka-core/current/typed/actor-lifecycle.html) sends a message you choose; its ask pattern turns an answer into a message of your own. *We take* all three.
- **Squeak, Pharo:** [`self addAlarm: #sel after: ms`](https://lists.squeakfoundation.org/pipermail/squeak-dev/2013-August/172838.html), a selector sent to the object itself. *We take* the idea and write the message out.
- **Beamtalk:** `(db withTimeout: 30000) query: sql`, whose types the checker takes from `db` (ADR 0104). *We take* that, not the proxy process behind it.

## User Impact

- **Newcomer:** an actor that waits, watches or asks is an `Actor`. No raw tuples. Concern: `(self after: 500) look` must be learnt.
- **Smalltalk developer:** everything is a message to a method. Concern: `after:` alone is not an expression, so it is less a message than it looks.
- **Erlang and Elixir developer:** `send_after`, `monitor` and `$gen_call` underneath, one message each. Concern: the selector of a notice or an answer is in the actor's table, not in the trace; and an unknown cast no longer crashes.
- **Operator:** crash reports name a method. Reloads lose nothing. Concern: watch the log for unknown messages.
- **Tooling developer:** real sends to find and rename. Concern: two forms that each tool gets through the checker's types.

## Steelman Analysis

**Leave `Server` as it is and check more.** *Erlang developer:* "One mailbox, one function, everything visible. Type `handleInfo:` and you get checks for all four kinds, with no form and no table behind your back." This is the best case against the whole ADR. It fails on the principle: a Beamtalk message would still be a tuple that you take apart.

**Leave the unknown cast alone.** *Operator:* "A crash I see. A log line among thousands I don't. You trade a loud mistake for a quiet one, to spare a restart that takes a millisecond." True for every receiver the compiler can't type. That is why checked casts are part of the decision, and the failing test.

**Use symbols throughout.** *Language designer:* "`after:send:` is a method anyone can read and write. Your form is a rule in the compiler that looks like a message to an object that doesn't exist. Smalltalk has no such thing." Also true. The gain is that the message itself is one.

**Only add blocks that the compiler makes safe.** *Newcomer:* "`Timer after: 500 do: [self look!]` is what I would write anyway." With a compiler that allows only one send in it, this is safe, and nobody has to learn a new form for timers. But it is a block that isn't one, and answers would still need another form.

**Tension.** Erlang developers and operators want to see raw messages and crashes. Newcomers and Smalltalk developers want methods. ADR 0168 chose the first for answers; this ADR chooses the second for everything.

## Alternatives Considered

### Timers first, decide the rest later
Building in that order is right, deciding in that order is not. `after:send:` would have fixed a form that doesn't carry over to answers.

### A real object behind `after:`
An object with `doesNotUnderstand:args:`. No work in the compiler. But it answers what every object understands (`printString`, `class`, `=:=`) itself, in silence, and it can be kept in a slot and used later from another process.

### No table: the message carries its destination
OTP lets a question carry a tag with something behind its reference, and the receiver sends it back. A monitor can carry one too. We built this first, and it works without any record. We dropped it: the tag isn't in OTP's manual, your extra arguments would travel to the receiver and into its logs, a second answer could run the method twice, and cancelling a timer has to search the mailbox.

### A timer as an ordinary cast sent later
It works on today's runtime without a change. But cancelling has to search the mailbox, and the log couldn't say that it was a timer. With the table, one rule covers all kinds.

### Drop an unknown cast silently, as a raw message
Fits old and new versions best, and hides every typing mistake. No.

### Two rules for the unknown message
- **Crash for a cast, log for the rest.** Today's behaviour stays, but the factory goes on sending raw.
- **Log for a cast from another actor, crash for what the actor set up itself.** This follows the reason in §5 to the letter: who made the mistake pays. A timer whose method a reload removed would then end an actor that worked until then. We think a warning at the reload is better. It is the closest call in this ADR (question 1).

### `ExitReason` as a raw term
No new class. But then every class has to know that `#noproc` means "had ended before".

## Consequences

### Positive
- One rule for what arrives at an actor. `Server` means: this class talks to Erlang.
- The compiler sees the messages between actors, with their types.
- Cancelling is final, and waiting survives reloads.
- A wrong message from outside can't kill an actor.

### Negative
- Two forms that the compiler has to know, and people have to learn.
- An unknown message that the compiler didn't catch is only a line in the log.
- The runtime keeps one more thing per actor that you don't see in its state. `status` has to show it, and `sys:get_status/1` shows it with nothing hidden.
- An actor whose answer method is gone may wait for ever.
- `PendingCall`'s own way of sending, five days old, is deprecated.
- Four selectors are taken on every `Actor`: `after:`, `watch:then:`, `ask:then:`, `ask:then:withArguments:`. We found no actor in this repository or the factory that defines them.
- The reason of an actor that ended before the watch is lost.
- Classes with many raw messages get many small methods.

### Neutral
- `Object>>then:` (pipelines) shares a word with these, and nothing else.

## Implementation

Small steps, each useful alone. **1 and 2 ship in one release**, since each raises `module_abi`, and everything has to be compiled again for that:

1. **`(self after: ms) …`** for a plain `Actor` and a `Server`, with the table, `cancel` and redaction. *It proves the riskiest assumption: that the form holds in the parser, checker, code generation, editor and REPL.* If it doesn't hold, `after:send:withArguments:` takes its place and nothing else changes. To decide that by facts and not by the work already done, any one of these is enough to fall back:
   - the form needs a rule of its own anywhere but in the checker and in code generation, such as in the parser or the formatter;
   - completion, rename or "senders of" doesn't find the message in it without special code;
   - a wrong name, count or type in it gives another diagnostic than the same send without the form.

   **Checked (BT-7317): the form stays.** The parser and the formatter are unchanged, a wrong send gets the diagnostic of the plain send, and completion, "senders of", references and "go to definition" find the message without special code. Rename is the exception: it listed the send only as a candidate, because the receiver isn't written `self`. So rename now asks the recognizer that the checker and code generation share (`actor_send_forms.rs`), in the editor and in a running system, and takes the message along in both directions. `ask:then:` goes to another receiver, so that rule isn't for it.

   Covers the 31 timers. Until step 2 is in, a removed method crashes as any unknown cast does.
2. **Casts are checked (BT-7289), and an unknown one is logged.** Never apart. With them the cast to a `Pid`, the lint for `anActor pid send:`, the warning at a reload, and the failing test. Then `Run`, `RunAttempt`, `Task` and `Missions` can use casts.
3. **`watch:then:`** with `ExitReason`, on the same table.
4. **`ask:then:`** on the same table, with the check of the answer method. Then the deprecation in `PendingCall`.

The prototype has tried the table for all three, so it need not come first. For each step: tests in `stdlib/test/`, two real reloads while waiting, the docs and the guide. A test for "answers, then stops" and one for a suspended actor belong to step 4. Steps 1, 3 and 4 each need a test in a `Server` that has a `monitor`, a raw timer and an old `PendingCall` of its own, to show that each message finds its place. Steps 1 and 4 also need the form in completion and in `surface-parity.md`.

## Migration Path

Nothing has to change at once. What breaks: a class that defines one of the four names; a test or supervisor that relies on an unknown cast crashing.

**A running system needs two releases** per class. What the old code has set up still arrives raw.

1. Use the new forms, and keep `handleInfo:` with the old arms and the slots they need. Stay a `Server`. An old timer ends by itself. An old monitor lasts as long as the actor it watches, and a state migration can't replace it, since it runs on the class side. A slot that held `{timer, ref}` needs a migration step.
2. When nothing old can be waiting any more, remove `handleInfo:` and change the superclass.

If restarting the actor is fine, one release is enough. We haven't tried step 2 on a running actor.

## Questions for the owner

Answered on 2026-12-28; the answers stand under Status. The questions stay here with what else was possible.

1. **A message that the actor doesn't know: log and carry on?** This draft says yes for all four kinds, together with checked casts. Other answers: crash as today, and then `Run` and its helpers keep a reason to send raw; or log what comes from others, and crash for what the actor set up itself.
2. **The form: `(self after: 500) look`, or `self after: 500 send: #look`?** This draft takes the first, and with it two forms that the compiler knows. The names `after:`, `watch:then:` and `ask:then:` are part of this question.
3. **`PendingCall send:to:` and `answerIn:`: deprecate them?** This draft says yes. The other answer is to keep them as a second, visible way.

## References
- Related issues: BT-7285, BT-7289 (casts are not checked), BT-7290 (swallowed errors in timers), BT-6742 (`PendingCall`), BT-7067 (monitor race), BT-3968 (`continueWith:`)
- Amends: [0134](0134-errors-in-no-reply-handlers-crash-the-actor.md) (an unknown cast), [0168](0168-pending-calls.md) (how an answer arrives). Both carry a note since this was accepted
- Related ADRs: [0065](0065-complete-otp-primitives-actor-lifecycle.md) (`Server`), [0100](0100-open-world-diagnostic-policy.md) (diagnostics), [0104](0104-typed-actor-protocols.md) (`withTimeout:`), [0126](0126-distribution-location-transparent-actors.md) (other nodes)
- Real use: [beamtalk-factory at `59345d5`](https://github.com/jamesc/beamtalk-factory/tree/59345d5d54258ffe50df7489f4040475f8f7df08)
- OTP: [`gen_server:send_request/4`](https://www.erlang.org/doc/apps/stdlib/gen_server.html#send_request/4)

## Appendix: what we ran

Run on 2026-12-27 with `beamtalk 0.12.0-edge+2c17467` on OTP 28. All probes were thrown away.

**As it is today**

| Probe | Result |
|---|---|
| "Before" at the top | compiles, its test passes |
| The methods `reviewed:`, `tooSlow` and `stopWaiting` of "after" | compile, their test passes. The two sends in `review:` don't exist yet |
| `Server` with a mistyped timer symbol | no diagnostic; alive; never looks |
| `Timer send:` and `monitor` in a plain `Actor` | no diagnostic; ignored |
| `self continueWith: #lok`; an unknown cast | no diagnostic; the actor crashes |
| `demonitor`, `cancel` with the message in the mailbox | the message still arrives |
| A cast to a `Pid` | dropped; no error, no log line |
| `Timer after:do:` and `onExit:`, class changed 3 times while waiting | alive; neither ever arrives |

**The prototype.** One clause in the runtime's `handle_info/2` that calls `handle_cast/2`, and a small Erlang module with the table. The asker was a plain `Actor`. It used a plain `monitor` and dropped nothing on its own: a plain `Actor` ignores what it doesn't know. So it doesn't show how this works beside a `Server`'s own messages.

| Probe | Result |
|---|---|
| The cases on one node in the table of §4 | as listed there |
| Timer, watch and question of one actor; class changed 3 times while they wait, with `shapeVersion:` 2, 3, 4 and a new slot each | all three arrive, at the newest method; the table is empty afterwards |
| `cancel` of a timer that has fired; end of a watch with the notice in the mailbox | nothing arrives |
| `after:` as an object that forwards | works for the class's own methods; `printString` is answered by the object |
| The first design, with a tag in place of the table | the same cases work, except a second answer |
| A timer as an ordinary cast by `send_after` | arrives, with no change to the runtime |

**In plain Erlang**

| Probe | Result |
|---|---|
| Questions to another node with `send_request/4`, asker hibernating in between | as in §4. The receiver was a plain `gen_server`, so Beamtalk's encoding for other nodes was not involved |
| A monitor with a mark beside a plain one in the same process | two messages that can be told apart; `demonitor` with `flush` removes the marked one |
| A receiver that answers twice, in a process that keeps no other record | the second answer stays in the mailbox as a plain message |
| `sys:get_status/1` | shows the process dictionary unchanged |
| 5000 processes that send 20 messages and end | no message came after the notice |

**Not tried:** the form in the compiler; the checks; redaction of the table; OTP 29; an actor suspended by a failed migration; classes made with `ClassBuilder`; the generated `handle_info/2` of a `Server`; the log rule for unknown casts; two Beamtalk nodes; a running `Server` that becomes an `Actor`; any factory class but `PullWatch` and `MergeWatch`.
