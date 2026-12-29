<!-- btfixture: fixtures/counter.bt -->
<!-- btfixture: fixtures/bank_account.bt -->
<!-- btfixture: fixtures/id_generator.bt -->

## Actors

An actor is a concurrent object — it runs as an independent BEAM process with
its own mailbox. Actors can hold mutable state and communicate by sending
messages. This maps directly to Erlang's gen_server model.

Use `Actor subclass:` when you need:

- Mutable state shared across calls
- Concurrent access from multiple parts of your program
- Background tasks or services

Use `Value subclass:` (chapter 10) for plain data with no mutable state.

## Defining an actor

```beamtalk
Actor subclass: Counter
  state: value = 0

  // Mutate state with self.slot :=
  increment =>
    self.value := self.value + 1

  // Return the current value (^ for early return; last expression is implicit return)
  getValue =>
    self.value

  // Arguments work just like value class methods:
  incrementBy: n =>
    self.value := self.value + n

  reset =>
    self.value := 0
```

## Creating and using actors

`spawn` creates a new actor process. Unlike `new` (value classes), actors
run as independent BEAM processes.

```beamtalk
TestCase subclass: Ch11Actors

  testBasicCounterLifecycle =>
    c := Counter spawn
    self assert: c getValue equals: 0
    c increment
    self assert: c getValue equals: 1
    c increment
    c increment
    self assert: c getValue equals: 3

  testIncrementBy =>
    c := Counter spawn
    c incrementBy: 10
    self assert: c getValue equals: 10
    c incrementBy: 5
    self assert: c getValue equals: 15

  testReset =>
    c := Counter spawn
    c increment
    c increment
    c increment
    self assert: c getValue equals: 3
    c reset
    self assert: c getValue equals: 0

  testSpawnWithInitialState =>
    // spawnWith: lets you set initial slot values:
    c := Counter spawnWith: #{#value => 100}
    self assert: c getValue equals: 100
    c increment
    self assert: c getValue equals: 101
```

## Call vs cast: synchronous and asynchronous sends

By default, sending a message to an actor is **synchronous** — the sender
blocks until the actor processes the message and returns a result. This is
a `call` (maps to `gen_server:call`).

For fire-and-forget messages, append `!` to the send. This is a **cast** —
the sender continues immediately without waiting. The cast always returns
`nil` to the caller. (Maps to `gen_server:cast`.)

```beamtalk
TestCase subclass: Ch11CastSend

  testCastSendIncrements =>
    c := Counter spawn
    c increment!
    // Sync barrier: getValue forces cast to be processed first
    self assert: c getValue equals: 1

  testMultipleCastSends =>
    c := Counter spawn
    c increment!
    c increment!
    c increment!
    self assert: c getValue equals: 3

  testSyncCallReturnsValue =>
    c := Counter spawn
    c increment
    self assert: c getValue equals: 1
```

The compiler checks the name and the arguments of a cast, as for any other send.
If an actor still gets a cast that it has no method for, that is an error in the
log, and the actor carries on. An error *inside* the method ends the actor.

**When to use cast (`!`):**

- Logging, metrics, or notifications where you don't need the result
- Breaking potential deadlock cycles (see below)
- Improving throughput when ordering is handled by a later sync barrier

**When to use call (default):**

- You need the return value
- You need to know the operation succeeded before continuing

## Actor lifecycle

### The `initialize` method

If your actor needs setup beyond default state values, define `initialize`.
It runs automatically after `spawn` / `spawnWith:`, in the REPL and in
compiled code (including BUnit tests) alike.

```beamtalk
Actor subclass: StackActor
  state: items = nil

  initialize =>
    self.items := #[]

  push: item =>
    self.items := self.items add: item

  size => self.items size
```

Usage in the REPL:

```text
s := StackActor spawn    // initialize runs automatically
s size                   // => 0
s push: "a"
s size                   // => 1
```

BUnit tests rely on the same automatic call (see the Stack example in
chapter 13, whose `setUp` only spawns).

### Stopping actors

<!-- btskip: illustrative BUnit test class: it uses classes the page does not define -->
```beamtalk
  testIsAlive =>
    c := Counter spawn
    self assert: c isAlive
    c stop
    self deny: c isAlive

  testStopIsIdempotent =>
    c := Counter spawn
    self assert: (c stop) equals: #ok
    self assert: (c stop) equals: #ok    // second stop is a no-op

  testSendingToStoppedActorRaisesError =>
    c := Counter spawn
    c stop
    self should: [c increment] raise: #actor_dead
```

Lifecycle methods:

| Method     | Effect                                    |
|------------|-------------------------------------------|
| `spawn`    | Create actor process with default state   |
| `spawnWith:` | Create with initial slot values         |
| `initialize` | Called after spawn (override for setup) |
| `isAlive`  | Check if actor process is running         |
| `stop`     | Graceful shutdown (idempotent)            |

### When an actor crashes

An actor you `spawn` has no supervisor, and isn't linked to the code that
created it. If it crashes, the crash is logged and the actor stays gone:
nothing restarts it, and its creator carries on.

```beamtalk
c := Counter spawn
c increment          // => _
c kill               // => _
c isAlive            // => false
c getValue           // => ERROR: actor_dead
```

- **To have it restarted**, make it a child of a supervisor: list the class in a
  supervisor's `childSpecs` and start the tree with `supervise` (see
  [OTP Supervisors](17-otp-supervisors.md)).
- **To carry on without it**, catch `ConcurrencyError` around the send, not `Error`
  (see [Error Handling](12-error-handling.md#when-the-other-actor-may-be-gone)).
- **To be told when it stops**, write `self watch: c then: #ended:reason:` in an
  actor (see below). A `Server` can also use `c monitor` or
  `Counter spawnMonitored`: the `DOWN` message reaches its `handleInfo:`.

## Deadlock prevention

A **deadlock** occurs when two actors call each other synchronously at the
same time — each waits for the other's reply, and neither can proceed.
Beamtalk detects such a cycle of synchronous calls at once and raises
`#deadlock_detected`. A call that is simply not answered raises `#timeout`
after the default 5000ms.

**Prevention strategies:**

1. **Use cast (`!`) for one direction** in cyclic relationships:

```text
// A calls B synchronously, B notifies A asynchronously:
actorA doWork          // sync call to B inside
actorB notify: event!  // cast back — no deadlock
```

2. **Self-sends are always safe** — they bypass gen_server entirely.
   An actor calling its own methods within a method body dispatches directly,
   not through the mailbox.

3. **Avoid circular sync call patterns.** If A calls B and B calls A,
   restructure so one direction uses cast.

## A richer example: a bank account

```beamtalk
Actor subclass: BankAccount
  state: balance = 0
  state: owner = ""

  deposit: amount =>
    amount > 0
      ifFalse: [^self error: "Amount must be positive"]
    self.balance := self.balance + amount

  withdraw: amount =>
    amount > self.balance
      ifTrue: [^self error: "Insufficient funds"]
    self.balance := self.balance - amount

  getBalance => self.balance

  getOwner => self.owner

TestCase subclass: Ch11BankAccount

  testDepositAndWithdraw =>
    account := BankAccount spawnWith: #{#owner => "Alice"}
    account deposit: 100
    account deposit: 50
    self assert: account getBalance equals: 150
    account withdraw: 30
    self assert: account getBalance equals: 120

  testOwner =>
    account := BankAccount spawnWith: #{#owner => "Bob"}
    self assert: account getOwner equals: "Bob"

  testWithdrawInsufficientFunds =>
    account := BankAccount spawn
    account deposit: 50
    self should: [account withdraw: 100] raise: #user_error

  testDepositNegativeAmount =>
    account := BankAccount spawn
    self should: [account deposit: -10] raise: #user_error
```

## Multiple actors working together

```beamtalk
Actor subclass: IdGenerator
  state: next = 1

  nextId =>
    id := self.next
    self.next := self.next + 1
    id

TestCase subclass: Ch11MultipleActors

  testIdGeneratorProducesUniqueIds =>
    gen := IdGenerator spawn
    id1 := gen nextId
    id2 := gen nextId
    id3 := gen nextId
    self assert: id1 equals: 1
    self assert: id2 equals: 2
    self assert: id3 equals: 3

  testMultipleIndependentActors =>
    // Each spawn creates an independent process with its own state:
    c1 := Counter spawn
    c2 := Counter spawn
    c1 increment
    c1 increment
    c2 increment
    self assert: c1 getValue equals: 2
    self assert: c2 getValue equals: 1
```

## Shared state: one counter, one registry

A class holds no state of its own, so state that the whole program shares
lives in an actor or a stdlib helper. For a shared counter, use
`AtomicCounter`: create it once by name, then look it up from any process.

```beamtalk
Actor subclass: Ch11Registry
  state: entries = #{}

  // A singleton is a named actor; `current` asks the runtime each time.
  class current -> Ch11Registry => (self named: #ch11_registry) unwrap

  register: key as: value => self.entries := self.entries at: key put: value
  lookup: key => self.entries at: key ifAbsent: [nil]

TestCase subclass: Ch11SharedState

  testSharedCounter =>
    AtomicCounter new: #ch11_orders_created
    [
      (AtomicCounter named: #ch11_orders_created) increment
      counter := AtomicCounter named: #ch11_orders_created
      self assert: counter increment equals: 2
    ] ensure: [(AtomicCounter named: #ch11_orders_created) delete]

  testNamedActorSingleton =>
    registry := (Ch11Registry spawnAs: #ch11_registry) unwrap
    [
      Ch11Registry current register: #a as: 1
      self assert: (Ch11Registry current lookup: #a) equals: 1
    ] ensure: [registry stop]
```

Use an actor when the state is more than a number or needs behaviour, `Ets`
for a cache, and a class method for a constant. See
[Class-Side Methods](../beamtalk-language-features.md#class-side-methods-adr-0048).

## Messages to itself, later

An actor can send a message to itself after a delay: write `(self after: ms)` in
front of an ordinary message to `self`.

```beamtalk
Actor subclass: Kettle
  state: whistled = false
  state: timer :: Timer | Nil = nil

  heat: ms => self.timer := (self after: ms) whistle

  whistle => self.whistled := true

  whistled => self.whistled

  takeOff => self.timer cancel

TestCase subclass: Ch11LaterSend

  testWhistles =>
    kettle := Kettle spawn
    kettle heat: 20
    self waitUntil: [kettle whistled]
    self assert: kettle whistled

  testTakenOffInTime =>
    kettle := Kettle spawn
    kettle heat: 60000
    self assert: kettle takeOff
    self deny: kettle whistled
```

The answer is a `Timer`. After `cancel` the message doesn't come any more.

For work that repeats, let the method set the next one: the last line of `look`
is `(self after: 1000) look`. See
[Messages to Itself, Later](../beamtalk-language-features.md#messages-to-itself-later).

## When another actor ends

An actor can watch another one. When that one ends, for whatever reason, the
method you name gets a message with the actor and an `ExitReason`.

```beamtalk
Actor subclass: Oven
  explode => self error: "too hot"

Actor subclass: Cook
  state: notes = #()

  use: oven => self watch: oven then: #ended:reason:

  ended: _oven reason: reason =>
    self.notes := self.notes add: reason kind

  notes => self.notes

TestCase subclass: Ch11Watch

  testHearsOfTheEnd =>
    cook := Cook spawn
    oven := Oven spawn
    cook use: oven
    oven stop
    self waitUntil: [cook notes isNotEmpty]
    self assert: cook notes equals: #(#normal)

  testHearsOfACrash =>
    cook := Cook spawn
    oven := Oven spawn
    cook use: oven
    oven explode!
    self waitUntil: [cook notes isNotEmpty]
    self assert: cook notes equals: #(#crashed)
```

`reason kind` tells how it ended: `#normal`, `#shutdown`, `#crashed`, `#killed`,
`#gone` (it had ended before) or `#disconnected` (its node can't be reached).
After a crash `reason error` is the exception. See
[When Another Actor Ends](../beamtalk-language-features.md#when-another-actor-ends).

## When the answer comes later

`agent run: prompt` waits for the answer, and meanwhile the actor serves nobody
else. For an answer that takes long, ask for it. The actor goes on, and the method
you name gets the answer as a `Result`.

```beamtalk
Actor subclass: Baker
  bake: what =>
    what =:= "bread" ifFalse: [self error: "can't bake {what}"]
    "fresh {what}"

Actor subclass: Waiter
  state: notes = #()

  order: what from: baker => (self ask: baker then: #served:) bake: what

  served: answer =>
    answer
      ifOk: [:dish | self.notes := self.notes add: dish]
      ifError: [:e | self.notes := self.notes add: e message]

  notes => self.notes

TestCase subclass: Ch11Ask

  testGetsTheAnswer =>
    waiter := Waiter spawn
    waiter order: "bread" from: Baker spawn
    self waitUntil: [waiter notes isNotEmpty]
    self assert: waiter notes equals: #("fresh bread")

  testGetsTheError =>
    waiter := Waiter spawn
    waiter order: "stones" from: Baker spawn
    self waitUntil: [waiter notes isNotEmpty]
    self assert: waiter notes equals: #("can't bake stones")
```

There is no time limit unless you set one: keep what `ask:then:` answers, send
yourself a message with `self after:`, and `cancel` there. See
[When the Answer Comes Later](../beamtalk-language-features.md#when-the-answer-comes-later).

## Actor vs Server

Most actors use `Actor subclass:`. If you need to receive raw Erlang messages
(from sockets, ports and Erlang libraries), use `Server subclass:`
instead. Server is an abstract subclass of Actor — migration is a one-word
change. See the [Server documentation](../beamtalk-language-features.md#server--otp-interop-adr-0065)
for details.

## Key differences from Value classes

| Aspect         | Value class           | Actor                         |
|----------------|-----------------------|-------------------------------|
| Create         | `ClassName new`       | `ClassName spawn`             |
| Initial state  | `new: #{slot => v}`   | `spawnWith: #{slot => v}`     |
| Mutation       | Not allowed           | `self.slot := expr`           |
| Identity       | Equality by value     | Each spawn is a unique process|
| BEAM model     | Erlang map            | gen_server process            |
| Concurrent?    | Copy-safe (no state)  | Yes, message-passing safe     |
| Message style  | Always synchronous    | Sync (default) or cast (`!`) |

## Exercises

**1. Counter lifecycle.** Spawn a Counter, increment it 5 times, verify the value
is 5, then stop it and confirm it is no longer alive.

<details>
<summary>Hint</summary>

```text
c := Counter spawn
5 timesRepeat: [c increment]
c getValue        // => 5
c stop
c isAlive         // => false
```
</details>

**2. Independent actors.** Spawn two Counters and increment them different
numbers of times. Verify they have completely separate state.

<details>
<summary>Hint</summary>

```text
c1 := Counter spawn
c2 := Counter spawn
c1 incrementBy: 10
c2 incrementBy: 3
c1 getValue    // => 10
c2 getValue    // => 3
```

Each `spawn` creates an independent BEAM process with its own state.
</details>

**3. Error handling with actors.** Create a BankAccount, deposit 50, then try
to withdraw 100. Catch the error and return a meaningful message.

<details>
<summary>Hint</summary>

```text
acct := BankAccount spawn
acct deposit: 50
result := [acct withdraw: 100] on: Error do: [:e | "Insufficient funds"]
// result => "Insufficient funds"
```
</details>
