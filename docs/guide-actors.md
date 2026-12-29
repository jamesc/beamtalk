# Actors

Part of the [language guide](beamtalk-language-features.md): definition, messages, timeouts, names and what an actor may send.

An actor is an object with a process of its own. It keeps state, and handles one message after the other.

| You want | Use |
|---|---|
| to start an actor | `Counter spawn`, `Counter spawnWith: #{#value => 5}` |
| an answer | an ordinary send: `c increment` |
| to send and not wait | a cast: `c increment!` |
| to wait longer than 5 seconds for an answer | `db withTimeout: 30000` |
| to go on, and get the answer later | [`self ask:then:`](guide-servers-and-timers.md#when-the-answer-comes-later) |
| to find an actor by name | `Counter spawnAs: #counter`, `Counter named: #counter` |
| to have it restarted after a crash | a [supervisor](guide-supervision.md#a-supervisor-and-its-children) |
| to be told when it ends | [`self watch:then:`](guide-servers-and-timers.md#when-another-actor-ends) |

**On this page:** [Defining and Using an Actor](#defining-and-using-an-actor) · [Sending Without Waiting](#sending-without-waiting) · [Timeouts and Deadlocks](#timeouts-and-deadlocks) · [When the Other Actor Is Gone](#when-the-other-actor-is-gone) · [Starting and Cleaning Up](#starting-and-cleaning-up) · [Stopping an Actor](#stopping-an-actor) · [Spawn with a Monitor](#spawn-with-a-monitor) · [Named Actors](#named-actors) · [Types of Actor Messages](#types-of-actor-messages) · [What May Be Sent](#what-may-be-sent) · [Secrets in Logs](#secrets-in-logs) · [Hibernating Idle Actors](#hibernating-idle-actors) · [Showing an Actor on the Transcript](#showing-an-actor-on-the-transcript) · [Class Methods and Shared Constants](#class-methods-and-shared-constants) · [What It Is in OTP](#what-it-is-in-otp)

## Defining and Using an Actor

```beamtalk
Actor subclass: Counter
  state: value = 0

  increment => self.value := self.value + 1
  incrementBy: delta => self.value := self.value + delta
  getValue => self.value
```

```beamtalk
c := Counter spawn
c increment                                   // => 1
c incrementBy: 4                              // => 5
(Counter spawnWith: #{#value => 10}) getValue // => 10
```

- **A send waits for the answer.** The method's value is the answer, in the REPL and in compiled code alike. An error in the method is raised at the sender, and the actor carries on.
- **A failed method changes nothing in its own actor.** If it raises, the fields have the values from before the message. What it sent to other actors stays done.
- **What a method sends is done when the method is done.** If `bus notify:` tells its subscribers with ordinary sends, all of them have handled the message when `notify:` returns. If it uses `!`, an ordinary send to a subscriber on this node afterwards waits until that one has handled it.
- **A method can answer later** with [`self deferReply`](guide-servers-and-timers.md#answering-a-caller-later).
- **A key that the class doesn't declare** makes `spawnWith:` raise `unknown_field`.
- **`other := self`** and then `other setX: 7` works on the live state like a send to `self`, however `self` got into the variable. A direct send to `self` is cheaper.

### A Spawned Actor Has No Supervisor

`spawn`, `spawnWith:`, `spawnAs:` and `spawnWith:as:` start an actor that isn't linked to its creator, also for a `native:` actor. If it crashes, the crash is logged and the actor stays gone. Nothing restarts it, and its creator carries on. To have it restarted, list it in the `childSpecs` of a [`Supervisor`](guide-supervision.md#a-supervisor-and-its-children), or start it under a `DynamicSupervisor`, and give it a [restart policy](guide-supervision.md#restart-policy): the default for actors is never to restart.

## Sending Without Waiting

```beamtalk
c increment!      // doesn't wait
c getValue        // => 6
```

A `!` after a send makes it a cast. A cast is a statement whose value is `nil`; so a method or block that ends in one answers `nil`. Using its value (in an assignment, as an argument, in parentheses, a cascade, a `^` or at the end of a pipeline) is a compile error.

- **An error in the method crashes the actor,** since no caller could get it. `terminate:` and `onExit:` observers get a Tuple of the error and its stack trace as the reason, and a supervisor applies its restart policy. Handle a failure that you expect inside the method, with `on:do:`.
- **`self foo!`** puts the message in the actor's own mailbox. `foo` runs after the current message, so the rest of the method doesn't see its effects.
- **`worker perform: name!`** is a cast of `name`.

**When the actor has no such method,** the cast has no effect. The actor carries on with its state, and the log has an error:

```text
[error] Counter has no `incremnt`, sent with !. It had no effect
```

- The compiler checks a cast like the send without `!`: name, number of arguments and types. If it doesn't know the receiver's type, it says nothing.
- A class that has or inherits `doesNotUnderstand:args:` gets the message there. An error in it crashes the actor.
- An unknown message that the method itself sends crashes the actor, like any error there. So does an unknown step of `continueWith:`.
- A `Pid` is no actor: `aPid foo!` has no effect. It is a compile-time hint, and an error in the log.
- `beamtalk test` fails a test during which such a cast was logged. See [Messages That Nobody Understands](guide-tests-and-warnings.md#messages-that-nobody-understands).

## Timeouts and Deadlocks

A send raises `timeout` when no answer has come after 5000 ms. The work may still be done. `withTimeout:` sets another limit, in milliseconds, as a `Duration` or `#infinity`:

```beamtalk
slow := c withTimeout: 30000
slow increment    // => 7
slow stop         // stops the proxy, not the counter
c getValue        // => 7
```

- The limit is from 0 to 4294967295 ms (about 49 days), or `#infinity`. Anything else raises `type_error`.
- It answers a `TimeoutProxy`, an actor that forwards your messages. Messages that every actor or object has, such as `stop` and `class`, are for the proxy itself, except `node`, `isRemote` and `then:`.
- Keep the proxy in a variable and `stop` it when you are done. Otherwise its process is left behind.
- **A cast through a proxy** doesn't hold you up, but the proxy waits for its end before it forwards the next message. If the method raises or takes too long, the proxy crashes, and the actor carries on.

**Two actors that call each other** would wait until the timeout. A cycle of ordinary sends raises `deadlock_detected` at once:

```beamtalk
Actor subclass: Friend
  state: friend = nil
  friend: other => self.friend := other
  greet => self.friend greet
```

```beamtalk
ann := Friend spawn
bob := Friend spawn
ann friend: bob
bob friend: ann
[ann greet] on: Error do: [:e | e kind]    // => #deadlock_detected
```

Avoid such cycles. Use `!` to tell another actor something without needing an answer.

**In `initialize`** it is the same: the actor that spawns waits for it. If `initialize`, or a field's default value, sends to that actor or to one that waits for it, the send raises `deadlock_detected` and the spawn fails. That also holds when a supervisor starts the actor (`startChild:`, `supervise`), and for `spawnOn:`. Use `!`, or send in a [`continueWith:` step](guide-servers-and-timers.md#a-step-before-the-next-message).

**Not noticed** is a cycle back to an actor that waits for `restartChild:`, or for a `startChild:` to a pool on another node. Such a send times out.

**A timeout** can be at most 4294967295 ms (49 days). A larger one raises a `type_error`. Use `#infinity` for no limit.

## When the Other Actor Is Gone

A send to an actor that is gone or doesn't answer raises a `ConcurrencyError`, a subclass of `RuntimeError`:

```beamtalk
gone := Counter spawn
gone stop
[gone getValue] on: ConcurrencyError do: [:_ | 0]
// => 0
```

**Don't write `on: Error do:` for this.** It also catches a misspelt message (`does_not_understand`) and every error of the receiver, and hides them.

| `e kind` | What happened |
|---|---|
| `actor_dead` | the actor has stopped or crashed |
| `no_such_process` | no process has the name that the actor was looked up by |
| `name_not_registered` | `named:` found nothing under that name |
| `node_down` | the other node can't be reached; the actor may still run |
| `timeout` | an actor, a supervisor (`stopWithin:`) or another node didn't answer in time; the work may still be done |

- **Any other `timeout` is a plain `Error`**: a program that ran too long (`OS run:timeout:`), `Parallel all:timeout:`, a class that is still loading.
- **Also not included:** `deadlock_detected`, which is a bug in the program, and `stale_handle`, a supervisor that isn't running any more.
- **Questions:** the `Result error:` that `self ask:then:` brings holds the same exception, and so does `timeoutError` of its `PendingCall`. Ask `result error isKindOf: ConcurrencyError`.
- **Other nodes:** the class is the same for a local and a remote actor, and for an error that a remote actor passes on.

## Starting and Cleaning Up

Two optional methods run at the start and at the end of an actor:

```beamtalk
Actor subclass: Notebook
  state: path = nil

  initialize =>
    self.path := File tempDirectory ++ "/notebook.txt"
    (File writeAll: self.path contents: "") unwrap

  terminate: _reason => File delete: self.path

  path => self.path
```

```beamtalk
notebook := Notebook spawn
path := notebook path
File exists: path     // => true
notebook stop
File exists: path     // => false
```

| | `initialize` | `terminate: reason` |
|---|---|---|
| Runs | before `spawn` returns the actor | at `stop` and `stopWith:`, when a supervisor stops the actor, when a linked process ends with another reason than `#normal`, and after a crash |
| An error in it | makes the spawn fail | doesn't prevent the end |
| Doesn't run | | after `kill` |

- An actor that has a `terminate:` gets time for it from its supervisor, see [`withShutdown:`](guide-supervision.md#settings-for-one-child). An actor without one ends at once.
- **`initialize` of a superclass** runs by itself, before the one of the subclass, which sees its changes. Don't write `super initialize`: the compiler warns about it.
- **A typed `state:` field without a default** must have a value of its type after all `initialize` methods have run. Otherwise the spawn fails, and the `reason` has the kind `uninitialized_state_error`; the `hint` names the field and its class.
- Slow setup belongs in a [`continueWith:` step](guide-servers-and-timers.md#a-step-before-the-next-message): `initialize` of a supervised actor has 5 seconds.

### When initialize Fails

The caller of the spawn gets an `InstantiationError`. Its `reason` is the original error: the exception, or the Erlang term such as `#badarith` if it was no Beamtalk error. Its `hint` shows that error as text.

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

- It is the same for every way to start an actor, also on another node. `spawnMonitoredAsync` can't raise: the failure comes in the `#DOWN` message.
- If a child's `initialize` keeps a supervisor from starting, the `reason` of the supervisor's own error (`supervisor_start_failed`, or `child_start_failed` from a pool) is the child's original error.

### When a Superclass Changes

After a reload or a live change of a superclass, its subclasses follow without being recompiled. Actors started afterwards run the new `initialize` methods. An actor that runs already has done its `initialize`. A `terminate:` that its superclass gains later runs at `stop`, but when a supervisor stops it only if the actor was started after the change.

The exceptions, which a workspace compiles again by itself, are a superclass that becomes [another kind of class](known-limitations.md#a-superclass-that-becomes-another-kind-of-class) and an inherited field that becomes `late`.

## Stopping an Actor

`stop` stops an actor with the reason `#normal`. `stopWith: reason` and `stopWith: reason timeout: ms` give another reason, which `terminate:` and every `onExit:` block get:

```beamtalk
Server subclass: Connection
  handleInfo: msg =>
    msg == #tcp_closed ifTrue: [self stopWith: {#shutdown, #peer_closed}]

  terminate: reason =>
    reason =:= #normal ifTrue: [^nil]
    Transcript showCr: "closed: {reason}"
```

| Reason | Meaning |
|---|---|
| `#normal`, `#shutdown`, `{#shutdown, why}` | a clean stop: no crash report, and a supervisor doesn't restart a `#transient` child |
| anything else, such as `#boom` or an exception | a crash: it is logged, and a `#transient` child is restarted |

- **From another process** the call returns when the actor has ended, and raises `timeout` after 5 seconds, or the time you give. Stopping an actor that has ended already is no error, and neither is stopping one by a [name](#what-named-answers) that nobody has.
- **From the actor itself** (`self stop`, `self stopWith:`) it takes effect after the current message, so the caller still gets its answer. If the method raises afterwards, the caller gets the error, and then the actor stops.
- **In `initialize`** it makes the spawn fail.
- **`kill`** ends the actor at once, without `terminate:`.
- **Linked processes** get the exit signal with the reason. It ends them too, unless the reason is `#normal` or they handle such signals.

## Spawn with a Monitor

`self watch: job then: #ended:reason:` is the usual way to hear of an actor's end. A `Server` that starts short-lived workers can create the actor and its monitor in one step, and gets the raw `#DOWN` message in `handleInfo:`:

```beamtalk
Actor subclass: Job
  initialize => self continueWith: #run
  run => self stopWith: #normal

Server subclass: Starter
  state: ends = #()

  start => (Job spawnMonitored) at: 1

  handleInfo: msg =>
    msg match: [
      {#DOWN, _ref, #process, _pid, reason} -> self ended: reason;
      _ -> nil
    ]

  ended: reason => self.ends := self.ends add: reason
  ends => self.ends
```

| Message | Waits for `initialize` | If `initialize` fails |
|---|---|---|
| `spawnMonitored`, `spawnMonitoredWith: args` | yes | raises `InstantiationError`, and leaves no monitor |
| `spawnMonitoredAsync`, `spawnMonitoredAsyncWith: args` | no | the `#DOWN` message has the reason |

- All four answer a Tuple `{actor, ref}`.
- An actor that ends at once still gives its real reason. With `spawn` and then `monitor` the reason would be `#noproc`.
- The monitor belongs to the process that runs the spawn: the sender, also through a variable, `perform:` or a class method that it calls.
- The actor isn't linked. Supervisor classes don't have these messages, and `native:` actors don't have the `Async` ones.
- Messages sent to the actor before its `initialize` is done wait in its mailbox.
- For `spawnMonitoredAsyncWith:`, arguments that are no Dictionary and an abstract class still raise at once.

## Named Actors

A name is a Symbol under which any process finds the actor. An actor that a supervisor restarts under its name is found again.

```beamtalk
main := (Counter spawnAs: #mainCounter) unwrap
same := (Counter named: #mainCounter) unwrap
main increment                                  // => 1
same getValue                                   // => 1
(Counter named: #nobody) error kind             // => #name_not_registered
(Counter spawnAs: #mainCounter) error kind      // => #name_registered
(PortListener named: #mainCounter) error kind   // => #wrong_class
main registeredName                             // => #mainCounter
```

| Message | Answers | |
|---|---|---|
| `Counter spawnAs: name`, `spawnWith: args as: name` | `Result(Counter, Error)` | starts the actor under the name, in one step |
| `Counter named: name` | `Result(Counter, Error)` | finds it; it must be a `Counter` or of a subclass |
| `Actor allRegistered` | `List(Actor)` | all named Beamtalk actors, without other OTP processes |
| `c registerAs: name` | `Result(Counter, Error)` | names a running actor. If you know the name before, use `spawnAs:` |
| `c unregister` | `#ok` | also when it has no name |
| `c registeredName` | the Symbol, or `nil` | |
| `c isRegistered` | a Boolean | |

| Error kind | When |
|---|---|
| `name_registered` | the name is taken |
| `reserved_name` | the name belongs to an OTP process, such as `#logger`, `#init` or `#user`, or starts with `beamtalk_`. It doesn't matter whether that process runs |
| `type_error` | the name is no Symbol, or `registerAs:` was sent to an actor that has a name already |
| `name_not_registered` | `named:` found nothing. Also if the actor was killed and its supervisor has not started it again yet |
| `wrong_class` | `named:` found an actor of another class |
| `node_down`, `timeout` | `named:scope:` with `#global`: the node of the actor can't be reached. The actor may still run there |

- **An actor that has ended** has no name any more. `registerAs:`, `unregister`, `registeredName` and `isRegistered` raise `actor_dead`.
- **Take names from a fixed set,** not from data that comes in: a Symbol is never freed.
- **In a supervisor** give a child its name with [`withName:`](guide-supervision.md#settings-for-one-child), and it has it again after every restart. Actors that need each other look each other up by name when they need them, so nobody has to pass new references around after a restart:

```beamtalk
typed Supervisor subclass: CounterRoot
  childSpecs -> List(SupervisionSpec) => #(
    Counter supervisionSpec withName: #orders withRestart: #permanent,
    Counter supervisionSpec withName: #visits withRestart: #permanent
  )
```

- **Scope:** a name is known on its own node. `spawnAs:scope:`, `named:scope:` and `withName:scope:` with `#global` make it known in the [cluster](guide-distribution.md#cluster-unique-names). Other registries (`{via, …}`) aren't supported.

### What named: Answers

`Counter named: #orders` answers a reference that holds the name and looks it up for every message. So it goes on working after a restart. If nobody has the name at that moment, a send raises `no_such_process`; only `stop`, `stopWith:` and `kill` answer `#ok`, since there is nothing to stop.

- `named:` finds an actor or supervisor that is still starting, too. A send then waits until its `initialize` is done.
- `watch:then:`, `monitor` and `onExit:` watch the process that has the name now. After a restart, watch the new one, or ask `isAlive`.
- Two references with the same name are equal. A reference by name and one from `spawn` are never equal, even for the same actor.
- After `unregister`, sends through the name raise `no_such_process`, though the actor still runs. A `stop` through the name answers `#ok` and doesn't stop it: use a direct reference.

## Types of Actor Messages

The compiler checks a message to an actor like any other send. The public methods are the actor's protocol, and nothing has to be declared for it. These are warnings and hints, and change nothing at run time.

- **An ordinary send** has the type that the method returns.
- **A cast** has the type `Nil`. So a method that declares another return type and ends in a cast gets a warning, usually rightly:

```text
bump -> Integer => c increment!
// Method 'bump' declares return type Integer, but body returns Nil
```

- **`spawnWith:`** with a literal map: a key that is no `state:` slot is a warning, with the nearest name as a suggestion. For a typed slot the value's type is checked too. A map in a variable isn't checked.
- **A `late` slot** can be given in `spawnWith:`, for example to pass a fake in a test. It then counts as assigned for the [definite assignment check](guide-types.md#fields-without-a-default). See [`late` slots](guide-types.md#late-slots).
- **`withTimeout:`** keeps the type: `(db withTimeout: 30000) query: sql` has the type that `query:` returns.
- **An unknown message** gets the same diagnostic as for a local object, with a suggestion.

(ADR [0104](ADR/0104-typed-actor-protocols.md))

## What May Be Sent

A message to another process is copied. Whether a value still works there depends on its kind:

| Value | Sent to another process |
|---|---|
| numbers, strings, Symbols, `Reference`, `Value` objects | fine: a copy |
| actors, `Pid` | fine: a reference to the same process |
| `Port`, `FileHandle`, and classes with `handleScope: #process` | **a warning**: the resource belongs to the process that opened it |
| `Subscription`, and classes with `handleScope: #node` | no warning: works in every process of this node, but [not on another node](guide-distribution.md#what-crosses-a-node-boundary) |
| `Dynamic`, untyped Erlang results, other `Object` classes | no warning: the compiler can't tell |

- A `Value` or a collection is as good as the weakest thing in it: `List(Port)` gets the warning.
- **Checked are** arguments of messages to actors, the map of `spawnWith:`, what a block sent to an actor captures (also with `Timer every:do:` and `!`), and announcements. Not checked are local blocks (`do:`, `collect:`, `ifTrue:`) and sends to `self`.
- `@expect sendability` suppresses the finding.

An `Object` class that wraps a resource declares where it works:

```beamtalk
// a handle that every process of this node can use
sealed typed Object subclass: MetricsTable
  handleScope: #node
```

- Only an `Object` class needs it. On a `Value` or an `Actor` class it has no effect, and the compiler says so.
- A `native:` `Object` class with instance methods and no `handleScope:` gets a lint.
- `native: module` comes before `handleScope:` in the class header. The other order is a compile error.

## Secrets in Logs

An actor that holds tokens or passwords keeps them out of crash reports and status output with two class methods:

```beamtalk
Actor subclass: SessionStore
  state: verifier :: String | Nil = nil

  /// Slots whose values are redacted.
  class secretState -> List(Symbol) => #(#verifier)

  /// Messages whose arguments and answers are redacted.
  class secretSelectors -> List(Symbol) => #(#create:boundTo:)

  create: verifier boundTo: _browser => self.verifier := verifier
```

| Where | What shows as `"[redacted]"` |
|-------|------------------|
| crash reports and `sys:get_status`: the state | each `secretState` slot |
| the same: last message, waiting messages, messages and steps to come, logged events | arguments and answers of `secretSelectors`, also when sent with `perform:`. The selector stays |
| `inspect`, and the views of an actor in the REPL, MCP and workspace | each `secretState` slot |
| a supervisor's reports about a child, its own crash report, and its view in the Inspector | the values for `secretState` slots in the child's start arguments (`withArgs:`, `startChild:`) |

**Redacted without a declaration,** in every actor: the answer to an `ask:then:` or a `PendingCall`. The error of a failed send (`actor_dead`, `timeout`, `node_down`), its telemetry and its trace name the selector and hold no arguments.

**The IDE's Inspector lists actors that ended with an error.** As soon as one class of the project, or of a package it uses, declares `secretState`, `secretSelectors` or `secretFields`, it shows no error text there, for any actor, since a text can quote anything. The kind of error, the method and the line stay, and the log has the text.

**How to declare them:**

- Each body is a literal list of Symbols; anything else is a compile error. A name that is no slot, or that the class doesn't understand, is a warning.
- A subclass's lists add to those of its superclass. The default is `#()`.
- Declare them in the file of the class, in its body or with `SessionStore class >> secretState => …`.
- **Plain messages** (`aServer pid send:`, `Timer send:to:after:`, `monitor`) have no selector. List `#handleInfo:` to redact them all: `{#loaded, definition}` shows as `{#loaded, "[redacted]"}`, a `Value` shows its class name in the same way, a bare Symbol is unchanged, and anything else shows only `"[redacted]"`. For `self watch:then:` list the method that it names.
- **A `native:` actor** isn't covered, and declaring the methods on one is a warning. Its Erlang module implements `format_status/1`, and exports `'__beamtalk_secrets'/0` for `inspect` and a supervisor's reports. See [Native Erlang Integration](beamtalk-native-erlang.md#key-rules).

**What stays visible:**

- **It protects logs and views, not access.** Whoever can run Erlang code on the node can read the actor's memory. `sys:get_state`, `sys:log`, `sys:log_to_file`, `sys:trace`, and the process dictionary and debug terms that `sys:get_status` returns show real values. Don't print or log those results.
- **The crash reason and its stack trace** aren't redacted in the actor's own crash report, nor in the telemetry and trace of the failed send. Don't raise an error whose message or value holds a secret. An Erlang error inside a method, such as a failed match, can carry slot values too.
- **`printString` doesn't help:** a crash log shows the raw term, not the `printString`. Declare the field in the `class secretFields` of the value, and it is redacted wherever the value is. See [Secret Fields of a Value](guide-classes-and-values.md#secret-fields).
- **A supervisor's own arguments** (`spawnWith:`) aren't covered, except under a name that a child's `secretState` lists.
- Erlang code that uses `gen_server:call` on the actor's pid itself gets an exit reason with the whole request.
- `fieldAt:` and the actor's own methods answer the real value.

Another node that gets this node's log events, such as a remote shell or an attached IDE, gets them redacted. If the runtime can't do that, it logs a warning at start and sends such events to no other node. Events for another node can be lost for a moment while the runtime starts; this node's log has them.

## Hibernating Idle Actors

A waiting actor keeps the memory that its last work used, garbage included. If a program has many waiting actors, let them hibernate:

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

A hibernating actor has had a full garbage collection. Any message wakes it, and it keeps its state. The time starts again with each message.

- **The value** is a literal number of milliseconds from 0 to 4294967295, or `#infinity` (never, the default). Anything else, `60 * 1000` too, is a compile error. Subclasses inherit it, and can turn it off with `#infinity`.
- **Use it** for many actors that are idle for long. 10,000 idle actors that had done some work took 21.0 KiB each, and 1.4 KiB each when hibernating.
- **Don't use it** for busy actors, for a few actors whose memory doesn't matter, or for one with a large live state, which every hibernation copies. The first message to a hibernating actor took about 9 µs instead of 4 µs, and one that did some work 25 µs instead of 13 µs.
- **Choose seconds, not milliseconds:** a time shorter than the usual gap between two messages costs more than it saves.
- **Every way to start an actor** uses the value, a supervisor included. A `native:` class that has a number needs a backing module with `start_link/2`, otherwise it can't start; see [Native Erlang Integration](beamtalk-native-erlang.md#key-rules).
- **A reload** that changes the value applies to actors started afterwards. Hibernating actors get new code and are migrated like any other.
- **Also a wake-up:** a `continueWith:` step, a timer, the answer to a question, a `#DOWN`, a migration, `inspect` and `sys:get_state`. An actor that waits for an answer inside a method isn't idle.

## Showing an Actor on the Transcript

`Transcript show:` and `showCr:`, string interpolation and the REPL show an actor through its `printString`, also inside a collection.

- Without an override that is `Actor(Counter, <pid>)`.
- The Transcript and the REPL show the same text for an actor that has ended, and for a `printString` that raises, answers no String or doesn't answer in time. String interpolation has no such limits: it waits like any send, and raises the error.
- All actors of one `show:` share 250 ms. When they are used up, the rest are shown by class and pid.
- `Transcript show: self` in the actor's own method runs `printString` at once, with no time limit, and can't deadlock.

## Class Methods and Shared Constants

### Passing Blocks Through Class Methods

A class has no process and no state. A class method, a constructor and a block passed to one run in the process of the caller, as [Class-Side Methods](guide-classes-and-values.md#class-side-methods) explains:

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

- A long class method holds up only its caller. There is no timeout, and two callers run the method at the same time.
- Links, monitors, timers and Erlang resources that it creates belong to the caller. An `exit` in it ends the caller.
- A `^` in the block returns from the method that the block was written in.
- The method, or the block, can send messages to its own class again.
- **`self` is the class that got the message.** `Base foo`, written in a class method that a subclass `C` inherits, runs `foo` with `Base` as `self`, not `C`.
- **`removeFromSystem`** in a class method of the class itself removes the class, but raises a `runtime_error` unless it is the last thing that the method does. In a constructor of a development build it always raises.
- After a reload or a live change, the next send runs the new method. Nothing has to be recompiled. That holds for subclasses too, and for a `new` or `new:` that a class gains.
- The lint `class-method-process-resource` warns about a class method that creates a resource tied to its process.

For state that several callers share, use an actor, `AtomicCounter`, `Ets` or `PersistentTerm`. See [A class has no state](guide-classes-and-values.md#a-class-has-no-state).

### Constants That Are Expensive to Build

`PersistentTerm` keeps a value that takes long to build and is read often, such as a lookup table:

```beamtalk
Object subclass: Squares
  class table -> List =>
    PersistentTerm at: #mypkg_squares ifAbsentPut: [((1 to: 100) collect: [:n | n * n]) asList]
```

```beamtalk
Squares table last                           // => 10000
PersistentTerm includesKey: #mypkg_squares   // => true
PersistentTerm erase: #mypkg_squares         // => true
```

| Message | Answers |
|---|---|
| `at: key ifAbsentPut: block` | the stored value. If there is none, it runs `block`, stores the result and answers it |
| `at: key ifAbsent: block` | the stored value, or the block's value. Stores nothing |
| `includesKey: key` | whether a value is stored; a stored `nil` counts |
| `erase: key` | `true` if a value was removed. **Forces a garbage collection of the whole node** |

- **For values that don't change.** There is no `at:put:`. For anything else use an actor or `Ets`.
- **The first value wins.** While one process builds, others that ask for the key wait and get its value. After 60 s of waiting they raise a `runtime_error`. A block that asks for its own key raises one too, also through another process. If the block raises, nothing is stored.
- **Don't store** a pid, port, actor, class, `Ets` table or block. A pid, an actor or a class as the value itself raises a `type_error`; one inside a larger value isn't found. Store a name instead.
- **Keys are shared by the whole node.** Two packages with the same key share one value, so begin each key with your package's name.
- **A reload clears nothing.** When the value's form changes, change the key (`#mypkg_squares_v2`). In the REPL, `erase:` makes the next read build it again.
- **Tests** with fixed keys declare `class serial -> Boolean => true`, or use keys of their own.

### When a Class Cannot Be Loaded

| Error kind | Cause | What to do |
|---|---|---|
| `abi_mismatch` | the class was compiled for another version of the runtime | `beamtalk clean --all`, `beamtalk build`, and restart the node. A hot upgrade across such a release isn't supported |
| `restart_required` | a new version of a class of the standard library changes a method that compiled code runs without a send | restart the node or the workspace from the new build |

- After a refused load, the running version of the class and its actors go on. A send to a class that was never loaded names the refusal.
- `restart_required` never concerns your own classes. The methods are the loops of `Integer`, `List` and `Dictionary`, folds such as `inject:into:` whose block assigns a captured variable, arithmetic, comparisons, `++`, conditionals such as `ifTrue:` and `ifNil:`, the messages of a `Block`, and the reads `first`, `rest`, `isEmpty`, `size` of a `List` and `at:`, `size` of a `Tuple`. A change of comments only does load.

## What It Is in OTP

| Beamtalk | BEAM |
|----------|------|
| an ordinary send | `gen_server:call/3`, 5000 ms |
| `c increment!` | `gen_server:cast/2` |
| `withTimeout:` | a proxy process that uses `gen_server:call/3` with your timeout |
| `stop`, `stopWith:` | `gen_server:stop/3` |
| an overridden `terminate:` | `process_flag(trap_exit, true)` |
| `hibernateAfter` | the option `hibernate_after` |
| `spawnAs: #foo`, `spawnWith:as:` | `gen_server:start_link({local, foo}, …)`, then `unlink` |
| `registerAs:`, `unregister` | `erlang:register/2`, `erlang:unregister/1` |
| `named: #foo` | `erlang:whereis(foo)` and a check of the class; each send is `gen_server:call(foo, …)` |
| `Actor allRegistered` | `erlang:registered/0`, Beamtalk actors only |
| `PersistentTerm` | `persistent_term`, under the key `{beamtalk_persistent_term, Key}` |

Named actors show up under their names in `observer`, `recon` and `erlang:registered/0`.
