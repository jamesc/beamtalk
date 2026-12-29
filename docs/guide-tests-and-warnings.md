<!-- btfixture: learning/fixtures/counter.bt -->
<!-- btfixture: learning/fixtures/stack.bt -->

# Tests and Warnings

Part of the [language guide](beamtalk-language-features.md): `TestCase`, property tests and `@expect`.

| You want | Use |
|---|---|
| to test a class | a `TestCase` subclass in `test/`, run by `beamtalk test` |
| an object that every test needs | `setUp`, `tearDown` |
| something expensive, made once per class | `setUpOnce`, `tearDownOnce` |
| to wait for something that happens later | `self waitUntil: [ ... ]` |
| a rule that holds for all values | `self forAll:check:` |
| to test an actor or a value through many steps | [a list of commands](#lists-of-commands) and a model |
| the same tests for several classes | [an abstract test class](#shared-tests) |
| to silence one warning | [`@expect`](#silencing-a-warning-with-expect) |

**On this page:** [Writing Tests](#writing-tests) · [Property Tests](#property-tests) · [Silencing a Warning](#silencing-a-warning-with-expect) · [Annotations in the Standard Library](#annotations-in-the-standard-library)

## Writing Tests

```beamtalk
TestCase subclass: CounterTest
  field: counter = nil
  field: stack = nil

  setUp =>
    self.counter := Counter spawn
    self.stack := Stack spawn

  tearDown =>
    self.counter stop
    self.stack stop

  testIncrement =>
    self.counter increment
    self assert: self.counter getValue equals: 1

  testStartsEmpty => self assert: self.stack isEmpty

  testUnknownMessage =>
    self should: [self.counter fly] raise: #does_not_understand
```

- Every method whose name starts with `test` is a test. For each one, `setUp` runs, then the test, then `tearDown`.
- **Assert with** `assert:`, `deny:`, `assert:equals:`, `should:raise:`, `assertOk:`, `assertError:equals:` and `fail:`. `skip:` ends a test and counts it as skipped. See [Assertion Methods](beamtalk-tooling.md#assertion-methods).
- **A test that runs longer than 30 seconds** is stopped and fails. For one that needs more: `class testTimeouts -> Dictionary => #{#testReindex => 60000}`, in milliseconds.
- **`// =>` asserts nothing in a test method,** and the compiler warns about it. It is checked only in `.btscript` files and documentation examples.
- **Declare variables with `field:`,** not `state:`: a `TestCase` is a value. Each test gets a fresh copy with what `setUp` has set, so tests can't disturb each other through it. Actors in the fields work as usual.
- An error in `tearDown` or `tearDownOnce` doesn't change the result. It is logged as a warning (`beamtalk test --show-logs`).

### End setUp with a Field or self

What `setUp` answers is the object that the test gets. An assignment to a field as the last statement answers the updated object. After any other last statement, **all fields are back at their defaults in the tests**, without an error. In that case end with `self`:

```beamtalk
TestCase subclass: LoggedSetUpTest
  field: counter = nil

  setUp =>
    self.counter := Counter spawn
    Logger debug: "set up"
    self                        // without this line, self.counter is nil in the test

  testCounter => self assert: self.counter getValue equals: 0
```

- `beamtalk build` and `beamtalk lint` warn about a `setUp` that sets a field and doesn't end in one of the right forms.
- The setters `with<Field>:` work too, as the last statement: `setUp => self withCounter: 1 |> withDb: 2`, or `(self withCounter: 1) withDb: 2`.
- Don't use a cascade for that: `self withCounter: 1; withDb: 2` sets only `db`, because each message of a [cascade](guide-messages.md#pipelines) goes to the original object. The warning is `cascade-drops-update`. If you turn that off under `[diagnostics]`, nothing warns you here.

### Set Up Once per Class

```beamtalk
TestCase subclass: SharedCounterTest
  setUpOnce => Counter spawn
  tearDownOnce => self suiteFixture stop

  testStartsAtZero => self assert: self suiteFixture getValue equals: 0
  testIsCounter => self assert: self suiteFixture class equals: Counter
```

- The order is `setUpOnce`, then `setUp`, test and `tearDown` for each test, then `tearDownOnce`.
- `setUpOnce` answers any value, and `self suiteFixture` reads it in the tests and in `tearDownOnce`. In `setUp` it is still `nil`.
- `tearDownOnce` runs even if tests fail. If `setUpOnce` raises, all tests of the class fail.

### Waiting for a Condition

```beamtalk
TestCase subclass: WaitingTest

  testTimerFires =>
    fired := AtomicCounter new: #waitingTestFired
    Timer after: 10 do: [fired increment]
    self waitUntil: [fired value =:= 1]
    fired delete
```

- The block runs every few milliseconds until it answers `true`, for up to 20 seconds. `waitUntil: [ ... ] timeout: limit` takes a limit in milliseconds or a `Duration`.
- At the limit the test fails and says how long it waited. An error in the block fails the test at once.
- If there is a reply or an exit to wait for, wait for that instead: call the actor, or monitor it.

### Messages That Nobody Understands

A cast (`worker foo!`) that an actor has no method for is only logged, and the actor carries on. So that you notice, `beamtalk test` fails the test during which that happens. A test that does it on purpose names the selector first:

```beamtalk
TestCase subclass: OldWorkerTest

  testIgnoresNews =>
    worker := Counter spawn
    self allowUnknownCast: #news:
    @expect dnu                 // the compiler sees it too
    worker news: 1!
    self assert: worker getValue equals: 0
```

- **Send the actor an ordinary message after the cast,** as here: its answer shows that the cast has arrived. A cast that arrives after the test has ended isn't noticed.
- The message counts for the test that started the actor, also when tests run in parallel. For an actor that `setUpOnce` started it is only logged, and fails no test.
- `allowUnknownCast:` doesn't check that the cast was sent.
- Only `beamtalk test` fails such a test. In the REPL and over MCP the error is only in the log.

### Shared Tests

To run the same tests for several classes, write them once in an `abstract` test class with a method that the subclasses fill in:

```beamtalk
abstract TestCase subclass: StackContractTest
  subject => self subclassResponsibility

  testPushPop =>
    s := self subject
    s push: 1
    self assert: s pop equals: 1

StackContractTest subclass: ActorStackTest
  subject => Stack spawn
```

```beamtalk
ActorStackTest runAll
// => "1 tests, 1 passed (_"
```

- In a package, each class has a file of its own. The base may be in any file under `test/`, in `src/` or in a dependency. Its name must be unique among the package's test files.
- A class runs its own `test*` methods and all inherited ones, with the inherited `setUp`, `tearDown`, `setUpOnce` and `tearDownOnce`.
- `beamtalk test` doesn't run an `abstract` class itself. A base with tests that isn't `abstract` runs them too, and so does each subclass.
- A class without any test, own or inherited, isn't run.
- You can run one file: `beamtalk test test/actor_stack_test.bt` compiles the base it needs.

### Tests in Parallel

`beamtalk test` runs test classes at the same time, each in a process of its own. A class that touches global state (registered names, shared ETS tables, `persistent_term`) must say so. Such classes run alone, after all others:

```beamtalk
TestCase subclass: TracingTest

  class serial -> Boolean => true

  setUp => Tracing clear. Tracing disable
  testEnable => self assert: Tracing enable equals: nil
```

- `--jobs N` limits how many classes run at once. `--jobs 1` runs one after another; the default, `--jobs 0`, uses one per scheduler.
- In the REPL, `TestRunner runAll` runs one class after another and `TestRunner runAll: 4` up to four at once.
- [Parallel Test Runner](beamtalk-tooling.md#parallel-test-runner) has all options, and how failures and logs are shown.

## Property Tests

A property test states a rule, and the runner looks for a value that breaks it. `forAll:check:` runs the block on 100 generated values and reports the smallest failing value that it finds.

```beamtalk
TestCase subclass: ListLawsTest

  class propertyCases -> Dictionary => #{#testConcatLength => 200}

  testReverseTwice =>
    self forAll: (Arbitrary listOf: Arbitrary integer) check: [:xs | xs reversed reversed =:= xs]

  testConcatLength =>
    lists := Arbitrary listOf: Arbitrary integer
    self forAll: lists and: lists check: [:a :b |
      self assert: (a ++ b) size equals: a size + b size]

  testEvenSquaresAreEven =>
    self forAll: Arbitrary integer check: [:n |
      self assume: n isEven
      (n * n) isEven]
```

- **A case fails** if the block raises (a failed `assert:` too) or answers `false`. Any other answer passes.
- `self assume: condition` discards a case instead of failing it. A property that discards more than 10 cases for each accepted one fails and says why; `filter:` counts too.
- `forAll:and:check:` takes two Arbitraries. For more, use `Arbitrary tuple:`.
- `class propertyCases` sets the number of cases per test. `class propertyCaseLimits` sets the time limit of one case, 1000 ms unless set: a case that hangs fails there.

### Generated Values

An `Arbitrary` makes the values. Try one with `sample:seed:`; the same seed always gives the same values:

```beamtalk
(Arbitrary integerFrom: 1 to: 6) sample: 5 seed: 42
// => #(5, 2, 3, 5, 4)
((Arbitrary listOf: Arbitrary byte maxSize: 3) sample: 2 seed: 1) allSatisfy: [:l | l class =:= List]
// => true
((Arbitrary integerFrom: 1 to: 3) map: [:n | n * 10]) sample: 4 seed: 7
// => _
```

- `map:`, `bind:` and `filter:` change an `Arbitrary`. `oneOf:`, `elements:`, `frequency:`, `listOf:`, `tuple:`, `dictionaryOf:to:` and `recursive:base:` on the class combine others, and `constant:` is a fixed value.
- A failing value shrinks towards the simplest one: `0`, `false`, `""`, the empty list, the first alternative. So put the simplest alternative first.
- Keep generators for your library's own types in its `test/` folder.

### Reading a Failure

This is the wrong rule `xs reversed =:= xs`:

```text
FAIL ListLawsTest testReverseOnce: property falsified at case 1 of 100 (base seed 0); shrunk in 15 steps to:
    #(0, 1)
  failure: the block answered false
  replay: beamtalk test --property-replay "ListLawsTest>>testReverseOnce#1=p1.AQAAAQABAAA"
```

- The replay command runs exactly that case. In the REPL: `ListLawsTest run: #testReverseOnce replay: "..."`.
- Before you merge the fix, write the shrunk value as an ordinary test, as a literal and not as the token.
- The base seed is 0, so each run tries the same cases. `beamtalk test --property-seed random --property-cases 10000` looks further. See [Parallel Test Runner](beamtalk-tooling.md#parallel-test-runner) for the options and [Testing Strategy](development/testing-strategy.md#4c-bunit-property-tests-adr-0163) for seeds in CI.

### State and Cleaning Up

**`setUp` runs once per test, not once per case.** Make what a case changes inside the block, or reset it there first. Clean up what a case leaves behind with `forAll:check:ensure:`:

```beamtalk
TestCase subclass: FileRoundTripTest

  testWriteThenRead =>
    path := File tempDirectory ++ "/bunit-prop-doc.txt"
    self forAll: Arbitrary string
      check: [:text |
        (File writeAll: path contents: text) unwrap
        self assert: (File readAll: path) unwrap equals: text]
      ensure: [:text | File delete: path]
```

The third block gets the generated value and runs after every case, also while shrinking, in the test's process. Each case runs in a process of its own, which is killed at its end. What happens to the things that a case has started:

| Started by the case | At the end of the case |
|---|---|
| linked processes and ports | end with it |
| an actor or supervisor with a name (`spawnAs:`, `registerAs:`, a `Supervisor`) | is stopped, after the `ensure:` block, so that the next case can take the name |
| an actor without a name (`spawn`) | goes on running: stop it yourself |
| a name for a process that the case didn't start, a file | stays: undo it in `ensure:` |

```beamtalk
TestCase subclass: NamedActorPropertyTest

  testEachCaseCanTakeTheName =>
    self forAll: Arbitrary integer check: [:n |
      (Counter spawnAs: #prop_counter) isOk
    ]

(NamedActorPropertyTest run: #testEachCaseCanTakeTheName)
// => _
```

- "Started by the case" includes what its processes start, also through `Parallel`, `fork`, a class method or the handler of an announcement that the case triggers.
- What starts after the case has ended isn't stopped, so wait for asynchronous work. What a longer-lived actor starts for the case isn't stopped either, nor an actor on another node.
- A singleton that the case is the first to use is stopped too: keep no reference to it outside the case.

### Lists of Commands

To test something with state, generate a list of commands. Run each command on the real object and on a simple model, and compare the answers:

```beamtalk
TestCase subclass: QueueModelTest

  /// The model's step: the new model and the reply the command should get.
  next: model after: command =>
    {kind, arg} := command
    kind =:= #enqueue
      ifTrue: [{model add: arg, nil}]
      ifFalse: [{model rest, model first}]

  /// The commands allowed in `model`: `#dequeue` only when it is not empty.
  commandIn: model =>
    enqueue := (Arbitrary integerFrom: 0 to: 9) map: [:x | {#enqueue, x}]
    model isEmpty
      ifTrue: [enqueue]
      ifFalse: [Arbitrary oneOf: {enqueue, Arbitrary constant: {#dequeue, nil}}]

  /// `n` commands, each drawn in the model state the earlier ones leave.
  commands: n in: model =>
    n =:= 0
      ifTrue: [Arbitrary constant: #()]
      ifFalse: [
        (self commandIn: model) bind: [:command |
          (self commands: n - 1 in: ((self next: model after: command) at: 1))
            map: [:more | more addFirst: command]]]

  /// The system's step: the reply and the new queue.
  run: command on: q =>
    {kind, arg} := command
    kind =:= #enqueue ifTrue: [^{nil, q enqueue: arg}]
    q dequeue

  program => (Arbitrary integerFrom: 0 to: 20) bind: [:n | self commands: n in: #()]

  testQueueMatchesModel =>
    self forAll: self program check: [:commands |
      q := Queue new
      model := #()
      1 to: commands size do: [:i |
        command := commands at: i
        {model, expected} := self next: model after: command
        {got, q} := self run: command on: q
        self assert: {i, command, got} equals: {i, command, expected}]
      self assert: q asList equals: model]
```

- **The generator and the check share `next:after:`,** so the model is written once. The generator needs it to allow only commands that fit the state. A shrunk list is valid too.
- If every command is always allowed, `Arbitrary listOf: aCommand` is enough.
- **Compare `{i, command, reply}`,** so that a failure names its step:

```text
FAIL QueueModelTest testQueueMatchesModel: property falsified at case 2 of 100 (base seed 0); shrunk in 17 steps to:
    #({#enqueue, 0}, {#enqueue, 1}, {#dequeue, nil})
  failure: Expected {3, {#dequeue, nil}, 1}, got {3, {#dequeue, nil}, 0}
```

- The generator can be sampled like any other:

```beamtalk
((QueueModelTest new commands: 3 in: #()) sample: 1 seed: 5) first size
// => 3
```

- **For an actor,** spawn it inside the check block and stop it there: `[ ...the steps... ] ensure: [stack stop]`. `forAll:check:ensure:` can't do it, since its block gets the commands and not the actor.

See [ADR 0163](ADR/0163-property-based-testing-in-bunit.md) for the design of property tests.

## Silencing a Warning with @expect

`@expect` and a category silence the warnings of that category on the next statement or declaration:

```beamtalk
typed Object subclass: Report
  class total: x :: Integer -> Object =>
    @expect dnu
    x twice

  class load -> Object =>
    @expect unresolved_ffi, type
    (Erlang some_module) load

  @expect type_annotation
  class size => 3
```

- Several categories are separated by commas. Above a statement you can also write several directives, one per line. Above a method or field inside a class that is a compile error: use commas there.
- **Errors can't be silenced,** not even with `all`: the compiler says `@expect cannot suppress an error`. To test what happens at run time behind such an error, send the message with `perform:`, as in `Counter perform: #new`.
- **A directive that silences nothing gets a warning** (`stale @expect`). One with several categories is stale only if none of them applies. In a method that a protocol provides, `@expect` is never reported.
- An unknown category is a compile error that lists the valid ones.
- `@expect` applies before the package's `[diagnostics]` table. So it also silences a category that the table raises to `"error"`.
- `beamtalk build`, `test`, `lint` and the editor treat it alike, except for the findings that are [lint only](#categories).

### Where It Can Stand

| Above | It covers |
|---|---|
| a statement in a method, in a block or at the top level of a file | that statement |
| a method, also `Counter >> make => ...` outside the class | the method |
| a `uses:` line, a `state:` or `field:` | that declaration |
| a class or a protocol | the header and what is reported about the class as a whole. Each member needs its own |
| a `type` alias | the whole alias |
| a method that a protocol provides | what is reported in the protocol's file, by `beamtalk build` and `beamtalk lint` |

- Above a declaration, `@expect` starts a line of its own and is indented no deeper than the declaration. Otherwise it belongs to the body above it.
- At column 0 it ends the class above it and belongs to the definition that follows. At the top of a file it covers whatever comes next.
- Below a class, but not below a protocol, it can also cover a statement at column 0.
- On a method's header line it covers the first statement: `a => @expect type. n foo`.
- A `(` at column 0 below a header, a `uses:` line, a `type` alias, a field or a protocol signature starts a statement. So write type parameters on the line of the name.
- A method whose body is `self delegate` still delegates with an `@expect` above it.

### Categories

| Category | Silences |
|----------|-----------|
| `type` | type warnings, and messages that the receiver doesn't understand |
| `dnu` | only messages that the receiver doesn't understand |
| `unused` | unused variables and parameters |
| `type_annotation` | a missing or redundant annotation in a `typed` class |
| `visibility` | the use of an `internal` class or method of another package ([Visibility](guide-names-and-visibility.md#visibility)) |
| `unresolved_class` | a class that the compiler can't find, in an expression or a type. For a class that exists at run time |
| `unresolved_ffi` | an Erlang module that the compiler can't find. For a module that exists at run time |
| `arity_mismatch` | an Erlang call with a wrong number of arguments |
| `ffi_nested_string` | a String inside a collection passed to an Erlang function, which doesn't get it as a plain binary ([Strings at the FFI Boundary](beamtalk-native-erlang.md#strings-at-the-ffi-boundary)) |
| `binary_string_compare` | a `Binary` compared to a `String`, or used as a key or element where Strings are expected. That is always false, or finds nothing |
| `sendability` | a block sent to another process or node that holds something bound to this process, or code that the other node may not have in the same version (`remote_code_mismatch` at run time) |
| `class_method_process_resource` | a class method that calls an Erlang function which makes something bound to the caller's process (an ETS table, port, link, monitor or timer) or acts on that process (`self()`, process dictionary, `process_flag`). In a constructor (`new`, `new:`, `startLink`, `startLink:`) also through a helper of the same package |
| `match_arm_block` | a `match:` arm that is only a block, which is answered and never run. There is no warning if every arm is a block |
| `cascade_drops_update` | a message in a cascade whose updated copy is lost: `p withX: 5; withY: 10` |
| `discarded_update` | a statement whose updated copy is lost: `p withX: 5` alone |
| `dead_assignment` | an assignment as a `match:` arm, which has no effect after the `match:`. Also an assignment in a block that is never run (lint only) |
| `actor_state_abroad` | a block that uses its actor's state outside the actor's process (lint only) |
| `lint` | style findings such as unnecessary parentheses, a redundant `^` at the end or a possible cascade, and unreachable code, shadowed variables and doc comments that belong to nothing (lint only) |
| `all` | everything. Better name the category |
| `inheritance`, `actor_new` | nothing: these are errors, which can't be silenced. The names are accepted |

- **Lint only** means that only `beamtalk lint` reports the finding. Other commands and the editor ignore the directive and don't call it stale. For a `lint` finding, it is nearly always better to follow the advice.
- **`type` or `dnu`:** where a method answers `Object`, the compiler doesn't know the class of the result. Use `type` there. It says that the type system is at its limit; `dnu` says that you send a message the receiver may not know on purpose.

## Annotations in the Standard Library

In the source of the standard library, some methods have `@primitive` or `@intrinsic` as their body: the runtime or the compiler provides them. `@unchecked(param)` and `no_user_code` are for the authors of the standard library too. In your own code `@primitive` and `@intrinsic` are compile errors, and `@unchecked` has no effect. To write a method in Erlang, use [`native:`](beamtalk-native-erlang.md#native-stateless-objects--native-for-object).
