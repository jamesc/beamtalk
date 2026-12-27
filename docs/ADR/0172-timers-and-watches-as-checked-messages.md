# ADR 0172: Timers and "Tell Me When It Ends" as Ordinary Messages to Any Actor

## Status
Proposed (2026-12-27), BT-7285. For the owner to read. Nothing is built.

## The decision in short

An actor can ask for two things, and each arrives as a normal message to one of its own methods:

```beamtalk
self after: 500 send: #look                  // later
self watch: job then: #jobEnded:reason:      // when job has ended
```

**Before** (runs today). This needs a `Server`, a `match:` on raw Erlang messages, and a slot for the monitor:

```beamtalk
typed Server subclass: PullWatch
  state: taskRef :: Reference | Nil = nil

  run: owner :: Task -> Nil =>
    self.taskRef := owner monitor
    Timer send: #look to: self after: 500
    nil

  handleInfo: msg :: Object -> Nil =>
    msg match: [
      #look -> self look;
      {#DOWN, ref, #process, _, _} -> ref =:= self.taskRef ifTrue: [self stop];
      _ -> nil
    ]
    nil
```

**After** (proposed). Any `Actor`:

```beamtalk
typed Actor subclass: PullWatch

  run: owner :: Task -> Nil =>
    self watch: owner then: #taskEnded:reason:
    self after: 500 send: #look
    nil

  taskEnded: _task :: Task reason: _reason :: ExitReason -> Nil =>
    self stop
    nil
```

`look` itself doesn't change. The compiler checks `#look` and `#taskEnded:reason:`, with a hint in the editor by default. After `cancel`, the message never comes. After a reload it still comes.

New: three methods on `Actor` and one small class, `ExitReason`. No syntax. `Server` stays, for raw Erlang messages.

## Context

### The problem

Most classes should be an `Actor`. But an actor that wants to wait, or to notice that another one has ended, has to be a `Server` and pick raw messages apart in `handleInfo:`. There:

- **A typing mistake is silent.** `Timer send: #lok to: self after: 10` with an arm for `#look` compiles without a word. The actor lives on and never looks.
- **A plain `Actor` drops the message.** The same timer, or `other monitor`, in a plain `Actor` compiles without a word and does nothing.
- **The reason is raw.** It is `#normal`, `#killed`, `#noproc`, `{#shutdown, x}`, or a tuple of an exception and a stack trace, typed `Object`.
- **Cancelling is not enough.** A timer's message or a monitor's notice that is already in the mailbox still arrives after `cancel` or `demonitor`. Classes tag their messages by hand to ignore stale ones.
- **It has no selector.** `secretSelectors` can hide only all raw messages of a class or none (`#handleInfo:`).

### How often it matters

beamtalk-factory at `59345d5` has 15 `Server` classes and 12 plain actors. 13 of the 15 define `handleInfo:`. Of those, 12 set timers and 11 have monitors. None uses a repeating timer (`every:`).

### Two things that are not as one might think

Found while testing this ADR, with `0.12.0-edge+2c17467`:

1. **`continueWith:` is not checked.** BT-7285 assumed that a wrong literal selector is a compile error there. It isn't: `self continueWith: #lok` compiles in silence and crashes the actor when the step runs.
2. **Casts are not checked.** `self nonsense!` and `self take: "x"!` (for an `Integer`) compile in silence in a `typed` class. The same sends without `!` give a hint and a warning.

So "checked" is new work, not something to connect up.

### There is a way without `Server` today

```beamtalk
Timer after: 500 do: [self look!]
job onExit: [:reason | self jobEnded: job reason: reason!]
```

Both work in a plain `Actor`. Why that is not enough:

- **They don't survive reloads.** The block is code of the class. After the class had changed three times, the timer never called the actor, and the watch never told. The actor waited for ever. A message that names a selector still arrived. (A timer also swallows every error of its block without a log line. That is a bug of its own, BT-7290.)
- A cancelled timer's cast can still arrive.
- `onExit:` can't be cancelled at all, and gives the raw reason.
- Each needs a process of its own.

This is the strongest reason for the ADR. The project's rule is that hot code loading works in every case, and today only the `Server` form does.

### Constraints

- An error while handling a message without a reply crashes the actor. A message that nothing matches is tolerated: ADR 0134 names "a stale timer tick after a hot reload" ([ADR 0134](0134-errors-in-no-reply-handlers-crash-the-actor.md)).
- [ADR 0168](0168-pending-calls.md) chose a visible message for the answer of a pending call, and rejected an answer method because "the actor would need hidden routing state for the runtime to keep across migrations". A design here must not need such state.
- An unknown selector is a hint by default, and a project can make it an error ([ADR 0100](0100-open-world-diagnostic-policy.md)).

## Decision

### 1. The messages

| Message | Answers | Meaning |
|---|---|---|
| `self after: ms send: #sel` | `Timer` | send me `sel` after `ms` |
| `self after: ms send: #sel:with: withArguments: #(a, b)` | `Timer` | the same with arguments |
| `self watch: actor then: #sel:reason:` | `Reference` | send me `sel:reason:` with the actor and an `ExitReason` once it has ended |

They are `sealed` instance methods of `Actor`. `ms` is Integer milliseconds or a `Duration`, as for `Timer`. `withArguments:` is the keyword of `perform:` and `continueWith:`.

**Only on `self`, in the actor's own process**, as for `continueWith:`. From elsewhere, a timer's block included, they raise a structured error.

**The method runs as for a cast.** What is known about `self look!` holds: it waits its turn in the mailbox, its answer is dropped, an error crashes the actor, `deferReply` isn't allowed. And like a cast, a timer that a method has set stays set if the method then raises. There is one difference: a method that a reload has removed (§5).

Some selectors raise when you set the timer: `continueWith:` and `deferReply`, which are refused through the mailbox today, and those that never go through the mailbox, such as `kill`, `pid` and `monitor`. `#stop` can be used: `self after: 60000 send: #stop`.

### 2. Checking

A literal selector is checked **as if the send were written out**. `self after: 500 send: #lookAgain` is checked like `self lookAgain`, with the same categories:

| Mistake | At compile time | Category |
|---|---|---|
| The class doesn't understand it | hint | `dnu` |
| Wrong number of arguments | warning | `arity-mismatch` |
| A literal argument, the watched actor or `ExitReason` doesn't fit the parameter | warning | `type` |

```text
× PullWatch does not understand 'lok'
 14 │     self after: 500 send: #lok
    │                           ──┬─
    │                             ╰── hint here
```

A project that wants an error for the first row sets `dnu = "error"` or builds with `--warnings-as-errors`, as today. (That flag leaves out `arity-mismatch`, unless the project sets it.) A hint and not an error, because in a live session you may write the send before the method.

**At run time** the call raises at once if the selector is no Symbol (`type_error`), the count is wrong (`arity_mismatch`), or the actor doesn't understand it (`does_not_understand`). So a mistake with a computed selector fails where it was made, not an hour later. A class with its own `doesNotUnderstand:args:` accepts any selector.

`continueWith:` gets the same compile-time check. It is the same rule and the same code.

### 3. Cancelling

**After `cancel` the message does not arrive.** Not even if it was in the mailbox already.

```beamtalk
self.timer := self after: 5000 send: #tooSlow
// ...
self.timer cancel        // true: it will not come. false: it came already, or was cancelled before
```

`cancel` stops the timer and, if it has fired, takes the message out of the mailbox. Only the actor itself can do that, so `cancel` on such a timer in another process raises, as `PendingCall` does. `isActive` stays as it is, "the clock is still running", and works from anywhere. Other timers keep their behaviour.

Taking a message out means a look through the mailbox, so it costs more when the mailbox is long: about 0.06 ms with 10,000 messages waiting. A timer that hasn't fired needs no look.

For a watch, `ref demonitor` does the same. Today `demonitor` leaves a notice that has arrived in the mailbox. It would remove it, for every monitor. It still answers `true`. This is the one change to existing behaviour.

So no tags. A class that starts a second timer for the same purpose cancels the first.

### 4. What a watch tells

The method gets the actor, the same reference that was given to `watch:then:`, and an `ExitReason`. No references to compare. Two watched jobs can use one method (`job =:= self.first`) or a method each.

`ExitReason` is a sealed value with three messages:

| `kind` | When | Raw reason |
|---|---|---|
| `#normal` | it stopped by itself or by `stop` | `#normal` |
| `#shutdown` | its supervisor stopped it, or `stopWith: {#shutdown, x}` | `#shutdown`, `{#shutdown, x}` |
| `#crashed` | an error, or any other `stopWith:` | all else |
| `#killed` | `kill`, or a supervisor that lost patience | `#killed` |
| `#gone` | it had ended before the watch began | `#noproc` |
| `#disconnected` | its node can't be reached; it may still run | `#noconnection` |

- `kind` is a union of these six symbols, so `matchExhaustive:` can check it.
- `error` answers the `Exception` of a crash, or `nil`.
- `raw` answers the reason as Erlang gives it.

| Case | What happens |
|---|---|
| It had already ended | the message comes, with `#gone`. The real reason is lost |
| It ends right after `watch:then:` | the real reason, as for `monitor` today |
| It has a name and restarts | the watch is on the process, so it ends with it. Watch the new one |
| On another node (not tried yet) | the same. A lost connection is `#disconnected` |
| The node can't be reached at the start | the message comes, with `#disconnected`. `monitor` raises here for a name on another node; this doesn't |
| The same actor watched twice | two messages, two references |
| Many at once | one monitor each, no process. Each ends once |
| Its last messages | come before the notice, if it sent them itself |
| The watching actor stops | its watches and timers go with it. A restarted actor sets its own |
| `self watch: self …`, or something that is no actor | raises. (Erlang accepts the first and never tells) |

**To get the real reason of a short job,** start it, watch it, and then give it work:

```beamtalk
job := Job spawn
self watch: job then: #jobEnded:reason:
job run!
```

A job that starts by itself (`initialize => self continueWith: #run`) can end before the watch. If its reason matters, use `spawnMonitored` in a `Server`, as today.

### 5. Reloads

- A message names a selector and holds no code, so any number of reloads is fine. The newest method runs. (Arguments should be data. A block argument is old code, as in any cast.)
- A state migration doesn't touch timers or watches. The `Timer` in a slot stays valid.
- **If a reload has removed the method, the message is dropped and an error is logged.** The log names the class and the selector. The actor lives on. ADR 0134 asks for this: a stale timer is a message that nothing matches, not an error in a method. A plain cast to an unknown selector still crashes, so this is a difference. The reason for it: a cast is a mistake of a sender now, while a timer was right when it was set.
- An error **inside** the method crashes the actor, as everywhere.

### 6. How it works

No table and no state in the actor. The message carries its own destination:

- **Timer:** `erlang:send_after/3` to the actor itself. The message has a mark, a fresh reference, the selector, the arguments and the author. The `Timer` object holds the same reference and the actor's pid, so `cancel` finds its own message among several `#look`.
- **Watch:** `erlang:monitor/3` with the option `{tag, Term}`. The VM puts our term, with the mark, the selector and the actor, in place of `'DOWN'`. Then the same step as `monitor` today makes sure that the monitor is in place (`beamtalk_pid:monitor_established/1`, BT-7067), or a quick end could say `#gone`.
- **Both** arrive in `handle_info/2`. One shared clause there sees the mark, checks that the class still understands the selector, and calls the class's own `handle_cast/2` **directly**. Putting the message back in the queue would break the order and `cancel`.

This is why ADR 0168's objection doesn't apply here: there is no routing state to migrate.

A plain `Actor` already sends its `handle_info/2` to the runtime, and the state names the class's module. So only a `Server` needs new generated code. We expect that `module_abi` can stay as it is: a class compiled before this can't contain these sends. The PR has to prove it.

New work, not reuse: the check that the selector is understood (`continueWith:` doesn't have it), and the guard that stops another actor from running `after:send:` in this one through the mailbox.

### 7. Secrets, logs, traces

- `secretSelectors` works per selector: listing `#tooSlow:` hides its arguments, and listing `#jobEnded:reason:` hides the reason.
- A crash report shows the message, and so names the selector.
- `after:send:` counts as a cast in the dispatch statistics. It carries the session author, as a block timer does ([ADR 0157](0157-one-owner-for-live-image-edits-and-request-jobs.md)). It carries no trace: a timer that sets itself again would be one endless trace.

### 8. What stays, and what is the lower level

| Today | After |
|---|---|
| `continueWith:` | stays: a next step, before other messages. `after: 0` goes to the back of the queue |
| `!` | stays |
| `Timer after:do:`, `every:do:`, `sleep:` | stay, for scripts and work outside actors |
| `Timer send:to:after:`, `send:to:every:` | stay, documented as the lower level: raw messages, other targets |
| `monitor`, `demonitor`, `spawnMonitored…` | stay, documented as the lower level |
| `onExit:` | stays, for scripts and the REPL. In an actor, prefer `watch:then:` |
| `Server` | for raw messages: sockets, ports, pids, linked exits, Erlang libraries, and still the answers of `PendingCall` |

They work in a `Server` too, beside its `handleInfo:`, which never sees these messages. A `native:` actor has its own Erlang module and can't use them.

### 9. Tests

The methods are ordinary, so a test calls them: `watch look`. It need not wait for a timer or send a raw message. To test a watch, `job kill`.

No clock for tests in this ADR. A `TestCase` clock would have to replace `Time`, `Timer` and `after:send:` together, which is a decision of its own.

### 10. What it leaves out

- **Repeating timers.** The method sets the next one. The factory sets a message timer in 31 places, none repeating.
- **Named timers** that replace the one of the same name. `cancel` and a slot do it.
- **Extra arguments for a watch.** The method gets the actor, and a `Dictionary` can have an actor as key.
- **Watching a raw `Pid`, a port, or a name.** Use a `Server`.
- **A watch made with the process**, as `spawnMonitored` does. The factory has five of them. Two ignore the reason and can use `spawnWith:` and a watch. See §4 for the others.
- **Answers of `PendingCall` as a message to a method.** See question 2.

## Two real classes

### `PullWatch`

As at the top. The slot and the `handleInfo:` go, and two timer lines change. We did this to the real `PullWatch` and `MergeWatch`, with a throwaway base class that builds the three messages from Erlang calls. Together 23 lines went and 13 came. The factory's 32 tests that cover them (`PullTaskTest`, `MergeTaskTest`, `PullReloadTest`) passed.

### `Run`

It has one table of named timers, each with a tag, and four monitors.

```beamtalk
// Before
arm: name :: Symbol after: ms :: Integer -> Nil =>
  self disarm: name
  ref := Reference new
  timer := Timer send: {#deadline, name, ref} to: self after: ms
  self.timers := self.timers at: name put: {timer, ref}
  nil

onDeadline: name :: Symbol ref: ref :: Reference -> Nil =>
  live := (self.timers at: name ifAbsent: [nil]) match: [
    {_, armed} -> armed =:= ref;
    _ -> false
  ]
  live ifFalse: [^nil]
  self.timers := self.timers removeKey: name
  name match: [ #run -> self runTimedOut; #retry -> self launch; _ -> nil ]   // and seven more names
  nil
```

```beamtalk
// After: `selector` is what to do, such as #runTimedOut or #launch
arm: selector :: Symbol after: ms :: Integer -> Nil =>
  self disarm: selector
  self.timers := self.timers at: selector put: (self after: ms send: selector)
  nil

disarm: selector :: Symbol -> Nil =>
  (self.timers at: selector ifAbsent: [nil]) match: [nil -> nil; timer -> timer cancel]
  self.timers := self.timers removeKey: selector
  nil
```

`onDeadline:ref:` and the tags go. Its nine timers name methods: four exist (`runTimedOut`, `startTimedOut`, `checkStall`, `launch`), and five one-line arms become small methods.

The watches:

- `ownerRef` goes. `ownerEnded:reason:` cancels the run.
- `dying` stays, as a list of actors, because `Run` counts them down. `dropAttempt` empties that list today and lets late notices pass. It would have to `demonitor` them, or `orphanEnded:reason:` has to check the list. We missed this at first; a conversion is not mechanical.
- The guard stays as it is. It is made with `spawnMonitoredWith:`, and `Run` needs its real reason.

Two honest limits:

- The selector in `arm:` is a variable, so the compiler can't check it. It is checked at run time, when the timer is set.
- **`Run` stays a `Server`.** Five of the seven arms of its `handleInfo:` are raw messages from its helpers, such as `{#event, tag, event}`. They are raw on purpose: a `Run` of an earlier build ignores a message it doesn't know, while an unknown cast would end it.

This is a sketch from reading the code. We didn't build it.

### All fifteen

- **Can become plain actors (7 of the 13):** `PullWatch`, `MergeWatch`, `QuestionJob`, `MachineLook`, `FactoryStore`, `Dashboard`, `CheckGuard`.
- **Stay, only for the answers of `PendingCall` (3):** `Dispatcher`, `Missions`, `RunGuard`.
- **Stay, for those and for raw messages from others (2):** `Task`, `RunAttempt`.
- **Stays, for raw messages (1):** `Run`.
- **Have no `handleInfo:`, so could be plain actors today (2):** `ContainerKeeper`, `ServiceEntry`.

The seven are mostly the small ones. The six that stay still get simpler. This is from reading the code; only `PullWatch` and `MergeWatch` were changed and tested.

## Prior Art

- **Erlang, Elixir:** `send_after` and `monitor`; both messages come to `handle_info`. `cancel_timer` says nothing about a message already sent. *We take* the mechanism, unchanged.
- **`gen_statem`:** named time-outs; setting one again restarts it. *We take* nothing: names need a table.
- **[Gleam](https://gleam-erlang.hexdocs.pm/gleam/erlang/process.html):** `send_after(subject, delay, msg)`, typed by the subject. `select_specific_monitor` turns a `Down` into the actor's own message type. `ExitReason` is `Normal`, `Killed` or `Abnormal(…)`. *We take* the typed reason.
- **Akka typed:** ["a message from a canceled timer … will not be received by the actor, even though the message might already be enqueued"](https://doc.akka.io/api/akka-core/current/akka/actor/typed/scaladsl/TimerScheduler.html). [`watchWith`](https://doc.akka.io/libraries/akka-core/current/typed/actor-lifecycle.html) sends a message you choose, also if the actor had ended before. *We take* all three.
- **Squeak, Pharo:** Morphic alarms, [`self addAlarm: #sel after: ms`](https://lists.squeakfoundation.org/pipermail/squeak-dev/2013-August/172838.html). A selector, sent to the object itself. No watch: there is no process per object. *We take* the shape of `after:send:`.

What we don't take: Gleam checks the whole message type, which would need a declared message type per actor. Akka's `watchWith` gives no reason.

## User Impact

- **Newcomer:** an actor that waits is an `Actor`. No raw tuples. Completion shows the methods on `self`. Concern: `after:send:` beside `Timer after:do:` are two ways, so the guide has to show one of them first.
- **Smalltalk developer:** a selector, as in Morphic. A delayed message is a message. Concern: a selector is less handy than a block, and the block form is the one with the trap.
- **Erlang and Elixir developer:** `send_after` and `monitor` underneath, one message each, visible in `observer`. Concern: the notice doesn't look like `'DOWN'` in a trace.
- **Operator:** crash reports name the method. Reloads don't lose timers. Concern: a removed method that a timer names is an error in the log, and no more than that.
- **Tooling developer:** a literal selector at a known argument position, so rename and "senders of" can treat it as they do `perform:`.

## Steelman Analysis

**Do nothing, and fix the block forms' weak spots with a lint.**
*Newcomer:* "`Timer after: 500 do: [self look!]` is the first thing I would write, and it works." *Language designer:* "Checking casts is needed anyway. Then the block form is checked too, with no new method." This is the best argument against the ADR. It fails on reloads: no lint can make a block of old code run.

**Type the raw messages** (`handleInfo: msg :: #look | {…}`).
*Erlang developer:* "One mailbox, one function, everything visible, and it covers `PendingCall` and `Run`'s raw messages too, which this ADR doesn't." *Language designer:* "Closed message types are what makes Gleam safe."

**Blocks run in the actor** (`self after: 500 do: [self look]`).
*Smalltalk developer:* "That is how Smalltalk says it."

**Tension.** Operators and Erlang developers would rather see one place where messages arrive. Newcomers and Smalltalk developers would rather have methods. ADR 0168 chose the first for answers. This ADR chooses the second for timers and watches, so the two differ until question 2 is settled.

## Alternatives Considered

### Keep `Server`, add checks
A lint for symbols that no arm matches, and one for `Timer send:` in a plain `Actor`. Small, breaks nothing. But the raw reason, the references, the tags and `Server` itself remain.

### Make the block forms safe in the compiler
The compiler could see `Timer after: ms do: [self look!]` and `job onExit: [:r | self jobEnded: r!]` and send a selector instead of a block. No new names, and existing code gets better. But then the meaning depends on the shape of the block: add a line that logs, and the timer is no longer safe for reloads, without a word. `onExit:` would also need a way to cancel. It is the best alternative if new methods aren't wanted.

### Timers first, the watch later
`after:send:` is small, tried, and has 31 uses in the factory. The watch brings a class, the change to `demonitor` and more cases. ADR 0168 chose the visible message for the answer of a pending call, and this ADR chooses a method for the same kind of event. Deciding both together would settle that once. See question 2.

### Typed `handleInfo:`
```beamtalk
handleInfo: msg :: #look | {#DOWN, Reference, #process, Pid, Object} -> Nil => ...
```
The checker would compare every `Timer send: … to: self` with this type. It is more general. But the class still matches tuples and references by hand, the type can't be trusted for messages from outside, and `Actor` still can't wait. It could be added later beside this ADR.

### Blocks that run in the actor
Rejected for reloads, as ADR 0168 did: a block of a class that has changed twice can't be called.

### A `watch:` block or a tuple instead of `ExitReason`
The raw reason typed `Object` needs no new class. But then each class has to know that `#noproc` means "had ended before", and that a crash is a tuple of two.

### `then:` with no, one or two arguments
`self watch: owner then: #stop` would be neat. It makes three rules out of one. It can be added without breaking code.

## Consequences

### Positive
- An actor can wait and watch without `Server` or raw messages. 7 of the factory's 13 can change, mostly small ones.
- Mistyped selectors show in the editor.
- Cancelling is final, so no tags.
- Timers and watches survive reloads.

### Negative
- One more way to do what `Timer` and `monitor` do. The older ways stay.
- An unknown selector crashes for a cast, but is logged and dropped for a timer or a watch. That is one more rule to know.
- Renaming a method that a waiting timer names stops that timer's work. The log says so, as `_ -> nil` does not.
- Three names are taken on every `Actor`. A class that defines `after:send:`, `after:send:withArguments:` or `watch:then:` no longer compiles. We found none in this repository or the factory.
- The method of a watch must take two arguments, also if it needs neither.
- `demonitor` changes for everyone who relied on a late notice.
- The reason of an actor that ended before the watch is lost.
- `PendingCall` still needs a `Server`, so the largest classes of the factory stay a `Server`, with two styles side by side.

### Neutral
- `Object>>then:` (pipelines) and `watch:then:` are different messages with a word in common.

## Implementation

The core idea is already tried (see the appendix), so there is no separate trial phase. Two PRs of size M: first `after:send:`, `cancel` and the checker, then the watch with `ExitReason` and `demonitor`. Together they need:

1. **Runtime:** set and cancel a timer, set a watch; the clause for marked messages in the shared `handle_info` path; the guard against a call through the mailbox; `ExitReason` from a raw reason, beside `normalize_stop_reason/1`; `demonitor` with `flush`; the shape of the notice in `beamtalk_actor_redaction`.
2. **Codegen:** the generated `handle_info/2` of a `Server` calls that shared clause first.
3. **Stdlib:** three methods in `actor.bt`, `cancel` and `isActive` in `timer.bt`, `exit_reason.bt`.
4. **Checker:** the rule of §2, for these and `continueWith:`. In `semantic_analysis`, with the existing categories.
5. **Tests:** each row of §3 and §4 in `stdlib/test/`, two real reloads while waiting, two connected nodes, redaction, and EUnit for the cancel race.
6. **Docs:** language features (Timers, Server, monitors), the actor chapter of the guide, `surface-parity.md` if completion changes.

Checking casts (`self nonsense!`) is a gap of its own: BT-7289.

## Migration Path

Nothing has to change, except code that defines one of the three names or relies on a notice after `demonitor`.

To move a class: replace `Timer send: #x to: self after: ms` by `self after: ms send: #x`, `monitor` by `watch:then:`, drop the references and tags, and change `Server` to `Actor` once `handleInfo:` is empty.

**In a running system, take two releases.** A timer that was set by the old code still sends the old raw message.

1. Set the new timers, and keep `handleInfo:` with the old arms (`#look -> self look`). Change slots that hold timers in a state migration. Stay a `Server`.
2. When no old timer can be waiting any more, remove `handleInfo:` and change the superclass.

If restarting the actor is fine, one release is enough. We haven't tried step 2 on a running actor.

## Questions for the owner

1. **A reload has removed the method that a timer names. Log an error and drop it, or crash?** This draft says log and drop, as ADR 0134 does for a message that nothing matches. A plain cast crashes in that case.
2. **All of it, or timers first?** This draft proposes both. You could accept `after:send:` now, and decide the watch together with the answers of `PendingCall` (`… then: #answered:`). If those follow too, three more classes of the factory can be plain actors, and part of ADR 0168 changes.
3. **A wrong literal selector: a hint, like `self lok`, or an error?** BT-7285 says error. This draft says hint, with `dnu = "error"` for projects that want it.
4. **The names.** `after:send:` and `watch:then:`?

## References
- Related issues: BT-7285, BT-7289 (casts are not checked), BT-7290 (swallowed errors), BT-7067 (monitor race), BT-4048 (message timers), BT-3968 (`continueWith:`), BT-6762 (redaction of plain messages)
- Related ADRs: [0065](0065-complete-otp-primitives-actor-lifecycle.md) (`Server`), [0100](0100-open-world-diagnostic-policy.md) (diagnostics), [0126](0126-distribution-location-transparent-actors.md) (other nodes), [0134](0134-errors-in-no-reply-handlers-crash-the-actor.md) (errors), [0137](0137-actor-closures-see-live-state.md) (blocks in actors), [0157](0157-one-owner-for-live-image-edits-and-request-jobs.md) (author), [0168](0168-pending-calls.md) (pending calls)
- Real use: [beamtalk-factory at `59345d5`](https://github.com/jamesc/beamtalk-factory/tree/59345d5d54258ffe50df7489f4040475f8f7df08)
- OTP: [`erlang:monitor/3`](https://www.erlang.org/doc/apps/erts/erlang.html#monitor/3), [`erlang:demonitor/2`](https://www.erlang.org/doc/apps/erts/erlang.html#demonitor/2), [`Process.send_after`](https://hexdocs.pm/elixir/Process.html#send_after/4)

## Appendix: what we ran

Run on 2026-12-27 with `beamtalk 0.12.0-edge+2c17467` on OTP 28. The probes were thrown away.

| Probe | Result |
|---|---|
| `Server` with a mistyped timer symbol | no diagnostic; alive; never looks |
| `Timer send:` and `monitor` in a plain `Actor` | no diagnostic; ignored |
| `self continueWith: #lok` | no diagnostic; actor crashes |
| Unknown cast | no diagnostic; actor crashes |
| Raw reasons: `stop`, `kill`, an error in a cast, `stopWith: {#shutdown, #x}`, already ended | `#normal`, `#killed`, `{exception, stack}`, `{#shutdown, #x}`, `#noproc` |
| `demonitor` with the notice in the mailbox | answers `true`; the notice still arrives |
| `cancel` with the timer's message in the mailbox | answers `false`; the message still arrives |
| `Timer after:do:` and `onExit:` with a cast, class changed 3 times while waiting | alive; neither ever arrives |
| Prototype timer (a cast by `send_after`), class changed 3 times while waiting | arrives; plain `Actor`; no change to compiler or runtime |
| Prototype timer (a plain cast), its method removed while waiting | actor crashes. The design drops and logs instead |
| Prototype timer for `#stop` | actor stops with `#normal` |
| Prototype timer in a sync method that then raises | the timer still fires, as a cast sent before the error would |
| Erlang: `monitor` with `{tag, …}`, process alive or already dead | one message with our tag; `noproc` if dead |
| Erlang: `demonitor(Ref, [flush])` on such a message | removed |
| Erlang: 5000 processes that send 20 messages and end | no message came after the notice |
| Erlang: a timer to a process that has ended | gone |
| Erlang: `cancel` that has to search, 10,000 messages waiting | about 0.06 ms |

Not tried: two connected nodes, the compile-time check, the marked message of §6 with its direct call of `handle_cast/2`, and a running `Server` that becomes an `Actor`.
