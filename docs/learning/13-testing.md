<!-- btfixture: fixtures/counter.bt -->
<!-- btfixture: fixtures/stack.bt -->

## Testing with BUnit

Beamtalk's test framework is BUnit — a Smalltalk-style xUnit framework.
Tests live in `TestCase subclass:` definitions.

Test runner: `beamtalk test` (BUnit tests) or `beamtalk test-script` (btscript inline assertions)

## Basic structure

Any method starting with `test` is run as a test.
Use `self assert:` and friends to verify behaviour.

The `// =>` form you see on other pages is **not** checked inside a `TestCase`
method: there it is an ordinary comment, and the compiler warns about it.
`// =>` asserts only in `.btscript` expression tests and documentation examples.

```beamtalk
TestCase subclass: Ch13BasicTests

  testAddition =>
    self assert: (3 + 4) equals: 7

  testString =>
    self assert: "hello" size equals: 5

  testBoolean =>
    self assert: true
    self deny: false
```

## Assertion methods

Full set of BUnit assertions:

```beamtalk
TestCase subclass: Ch13Assertions

  testAssertEquals =>
    // assert:equals: — most common assertion
    self assert: 1 + 1 equals: 2
    self assert: "hello" uppercase equals: "HELLO"

  testAssert =>
    // assert: — passes if the Boolean is true (there is no truthiness)
    self assert: true
    self assert: (3 > 2)
    self assert: "hello" isNotEmpty

  testDeny =>
    // deny: — passes if the Boolean is false
    self deny: false
    self deny: (3 > 5)
    self deny: "" isNotEmpty

  testAssertNil =>
    self assert: nil equals: nil
    self assert: (nil ifNil: [nil]) equals: nil

  testDenyNil =>
    self assert: (42 isNil not)
    self assert: ("hello" isNil not)

  testShould =>
    // should:raise: — verifies an exception is raised
    self should: [1 / 0] raise: #badarith

  testShouldNotRaise =>
    result := 1 + 1
    self assert: result equals: 2

  testAssertKindOf =>
    self assert: (42 isKindOf: Integer)
    self assert: ("hello" isKindOf: String)
    self assert: (true isKindOf: Boolean)
```

### Assertion quick reference

| Assertion | Checks |
|-----------|--------|
| `self assert: expr equals: expected` | Equality |
| `self assert: boolExpr` | Is `true` |
| `self deny: boolExpr` | Is `false` |
| `self should: [block] raise: #symbol` | Exception raised |
| `self assertOk: result` | Result is ok |
| `self assertError: result equals: reason` | Result is error with reason |
| `self allowUnknownCast: #selector` | Nothing: a cast of it that no actor understands doesn't fail the test |
| `self assert: (obj isKindOf: Class)` | Type check (boolean expression) |
| `self waitUntil: [block]` | Block answers `true` within 20 seconds |
| `self waitUntil: [block] timeout: ms` | Block answers `true` within the limit |

## Waiting for something

A test sometimes has to wait for work that another process does in its own time.
`waitUntil:` runs its block again and again until it answers `true`. The test
fails when the limit is reached, and an error in the block fails it at once.

Where there is a reply or an exit to wait for, wait for that instead: a normal
send to an actor already returns when the work is done.

```beamtalk
TestCase subclass: Ch13Waiting

  testTimerFires =>
    counter := Counter spawn
    Timer after: 10 do: [counter increment]
    self waitUntil: [counter getValue =:= 1]
    self assert: counter getValue equals: 1
```

## setUp and tearDown

`setUp` runs before each test method.
`tearDown` runs after each test method.
TestCase is a `Value subclass:` — fields are declared with `field:` and setUp returns a new self via `with<Field>:` methods.

```beamtalk
TestCase subclass: Ch13SetupExample
  field: counter = nil

  setUp =>
    self withCounter: (Counter spawn)

  tearDown =>
    self.counter isAlive ifTrue: [self.counter stop]

  testCounterStartsAtZero =>
    self assert: self.counter getValue equals: 0

  testCounterIncrements =>
    self.counter increment
    self assert: self.counter getValue equals: 1

  testCounterIsIndependentPerTest =>
    // Each test gets a fresh counter from setUp
    self assert: self.counter getValue equals: 0
    self.counter increment
    self.counter increment
    self assert: self.counter getValue equals: 2
```

### Key rules for setUp/tearDown

1. **Declare fields** with `field: varName = default` in the class
   header. Each field gets an auto-generated `with<Field>:` setter.

2. **setUp returns a new self** via `with<Field>:` — the return value
   becomes `self` in each test method. Don't use `self.field :=`
   (that's a compile error on Value types).

3. **tearDown** is for cleanup: stop actors, close files, release resources.
   It runs even if the test fails.

4. **Each test gets a fresh fixture** — setUp runs independently before
   every test method, so tests don't affect each other.

## Organising tests

One `TestCase` per class under test is common. Methods are named
`test<What><Scenario>` for clarity.

Example: testing a full stack class:

```beamtalk
Actor subclass: Stack
  state: items = nil

  initialize =>
    self.items := #()

  push: item =>
    self.items := self.items add: item

  pop =>
    self.items isEmpty ifTrue: [self error: "Stack underflow"]
    top := self.items last
    self.items := self.items take: self.items size - 1
    top

  peek =>
    self.items isEmpty ifTrue: [self error: "Stack underflow"]
    self.items last

  isEmpty => self.items isEmpty

  size => self.items size

TestCase subclass: StackTest
  field: stack = nil

  setUp =>
    self withStack: (Stack spawn)

  testNewStackIsEmpty =>
    self assert: self.stack isEmpty

  testPushIncreasesSize =>
    self.stack push: 1
    self assert: self.stack size equals: 1
    self.stack push: 2
    self assert: self.stack size equals: 2

  testPopReturnsLastPushed =>
    self.stack push: "a"
    self.stack push: "b"
    self.stack push: "c"
    self assert: self.stack pop equals: "c"
    self assert: self.stack pop equals: "b"
    self assert: self.stack pop equals: "a"

  testPeekDoesNotRemove =>
    self.stack push: 42
    self assert: self.stack peek equals: 42
    self assert: self.stack size equals: 1

  testPopFromEmptyRaises =>
    self should: [self.stack pop] raise: #user_error

  testPeekFromEmptyRaises =>
    self should: [self.stack peek] raise: #user_error
```

### Test naming conventions

Good test names describe the scenario and expected outcome:

```text
testDepositPositiveAmount        — happy path
testWithdrawInsufficientFunds    — error case
testStopIsIdempotent             — edge case
testMultipleIndependentActors    — interaction
```

### The `@expect` directive

When a test intentionally triggers an error that would normally produce
a compiler warning (like sending an unknown message), use `@expect` to
suppress it:

```text
@expect dnu                    // Suppress does_not_understand warning
result := [42 noSuchMethod] on: RuntimeError do: [:e | #caught]
```

## Doc tests (inline assertions in `///` comments)

Methods can include doc tests in their `///` doc comments.
`beamtalk test-docs --doc-comments` extracts and runs them.

The format is a ` ```beamtalk ` block with `// =>` assertions, each written
in the REPL's display form (a String shows with its quotes):

```text
Value subclass: Greeter
  /// Greet someone by name.
  ///
  /// ```beamtalk
  /// g := Greeter new
  /// g greet: "Alice"   // => "Hello, Alice!"
  /// ```
  greet: name => "Hello, {name}!"
```

This keeps examples right next to the code they document and ensures
they stay correct as the code evolves.

## Suite-level setup: setUpOnce / tearDownOnce

For expensive fixtures shared across all tests in a class (database connections,
ETS tables, supervisor trees), override `setUpOnce` and `tearDownOnce`. These
run once per class, not once per test.

`setUpOnce` returns a fixture value accessible in each test via `self suiteFixture`:

<!-- btskip: illustrative; Database is not a real class -->
```beamtalk
TestCase subclass: DatabaseTest
  field: conn = nil

  setUpOnce => Database connect: "test_db"
  tearDownOnce => self suiteFixture close

  setUp => self withConn: self suiteFixture

  testQuery =>
    result := self.conn query: "SELECT 1"
    self assert: result equals: 1
```

**Lifecycle order:** `setUpOnce → (setUp → test → tearDown)* → tearDownOnce`

## Summary

Define a test class:

<!-- btskip: syntax sketch with `...` placeholders -->
```beamtalk
TestCase subclass: MyTest
  field: fixture = nil
  setUp => self withFixture: (...)  // runs before each test, returns new self
  tearDown => ...                   // runs after each test
  testSomething => ...              // any method starting with test
```

Key assertions:

```
self assert: expr equals: expected
self assert: boolExpr
self deny: boolExpr
self should: [block] raise: #symbol
self assertOk: result
self assertError: result equals: reason
self assert: (obj isKindOf: Class)
self waitUntil: [block]
```

Run tests:

```bash
beamtalk test                     # all BUnit tests
beamtalk test test/my_test.bt     # one file
```

## Exercises

**1. Your first test.** Write a `TestCase subclass: StringTest` with a test that
verifies `"hello" reverse` equals `"olleh"` and `"hello" size` equals `5`.

<details>
<summary>Hint</summary>

```text
TestCase subclass: StringTest
  testReverse =>
    self assert: "hello" reverse equals: "olleh"
  testSize =>
    self assert: "hello" size equals: 5
```
</details>

**2. Exception testing.** Write a test using `should:raise:` that verifies
dividing by zero raises a `#badarith` error.

<details>
<summary>Hint</summary>

```text
TestCase subclass: ArithTest
  testDivisionByZero =>
    self should: [1 / 0] raise: #badarith
```
</details>

**3. setUp pattern.** Write a TestCase with a `field: items` variable. In
`setUp`, return `self withItems: #[1, 2, 3]`. Write two tests: one checking the size
is 3, another checking `includes: 2`. Why must `field:` be declared?

<details>
<summary>Hint</summary>

```text
TestCase subclass: ArraySetupTest
  field: items = nil
  setUp =>
    self withItems: #[1, 2, 3]
  testSize =>
    self assert: self.items size equals: 3
  testIncludes =>
    self assert: (self.items includes: 2)
```

`field:` must be declared because it generates the `withItems:` setter method
and makes `self.items` accessible in test methods. TestCase is a Value — use
`withField:` to set fixture state, not `self.field :=`.
</details>

Next: Chapter 14 — Pattern Matching
