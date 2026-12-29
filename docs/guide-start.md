<!-- btfixture: learning/fixtures/basket.bt -->

# Start Here: a Program, an Actor and Its Tests

Part of the [language guide](beamtalk-language-features.md): what most tasks need first, in one piece.

## A Program

`beamtalk new totals` makes a package. This goes into `src/totals.bt`; the file has the name of the class.

```beamtalk
/// Adds up a file of lines such as "pear 3".
typed Object subclass: Totals

  class main: args :: List(String) -> Nil =>
    args match: [
      #(path) -> self show: path;
      _ -> Console printLine: "usage: beamtalk run Totals main: FILE"
    ]

  class show: path :: String -> Nil =>
    text := (File readAll: path) valueOrDo: [:e |
      Console errorLine: e message
      ^Program exit: 1
    ]
    (self of: text) keysAndValuesDo: [:name :sum | Console printLine: "{name}: {sum}"]

  /// The sum for each name. A count that is no number counts as 0.
  class of: text :: String -> Dictionary(String, Integer) =>
    sums := #{}
    text lines do: [:line |
      words := line words
      words size =:= 2 ifTrue: [
        number := (Integer parse: words last radix: 10) valueOr: 0
        sums := sums at: words first put: (sums at: words first ifAbsent: [0]) + number
      ]
    ]
    sums
```

```bash
beamtalk run Totals main: fruit.txt      # after `--` for arguments that begin with a dash
```

- **`main:` gets a list of texts,** also for one argument. A program without arguments can have `class run =>` instead: `beamtalk run Totals run`.
- **`File readAll:` answers a `Result`.** `valueOrDo:` gives the text, or runs the block with the error. `^` in the block leaves the whole method.
- **Text to number:** `asInteger` raises for text that is no number, `Integer parse:radix:` answers a `Result`.
- **Lists and dictionaries don't change.** `at:put:` answers a new one, so assign it.

```beamtalk
Totals of: "pear 3\nfig x\npear 4"     // => #{"fig" => 0, "pear" => 7}
"a b  c" words                         // => #("a", "b", "c")
"a,b" split: ","                       // => #("a", "b")
"42" asInteger                         // => 42
"4x" asInteger                         // => ERROR: Cannot read "4x" as an Integer
(Integer parse: "4x" radix: 10) isError    // => true
```

## An Actor

An actor is a process with state of its own. It handles one message at a time.

```beamtalk
typed Actor subclass: Basket
  state: items :: List(String) = #()

  add: item :: String -> Integer =>
    self.items := self.items add: item
    item isEmpty ifTrue: [self error: "an item needs a name"]
    self.items size

  add: item :: String in: ms :: Integer -> Timer => (self after: ms) add: item

  items -> List(String) => self.items
```

```beamtalk
basket := Basket spawn
basket add: "pear"        // => 1
```

**A name** lets others find an actor without a reference to it. Both messages answer a `Result`:

```beamtalk
(Basket spawnAs: #lunch) unwrap add: "fig"      // => 1
(Basket named: #lunch) unwrap items             // => #("fig")
```

**Later:** `(self after: 500) add: "fig"` in a method sends the message to the actor itself after 500 ms. The actor handles others meanwhile. See [Messages to Itself, Later](guide-servers-and-timers.md#messages-to-itself-later).

### What an Error Does

It depends on how the message was sent:

| | The caller | The actor | Its state |
|---|---|---|---|
| `basket add: ""` | gets the error | goes on | as before the message |
| `basket add: ""!` | goes on, and learns nothing | **crashes** | gone |
| `(self after: 500) add: ""` | there is none | **crashes** | gone |

```beamtalk
basket add: ""            // => ERROR: an item needs a name
basket items              // => #("pear")
```

- **The state is as before the message,** although `add:` had assigned `items` before it raised. What the method had sent to other actors stays done.
- **After a crash the error is in the log,** and a message to the actor raises `actor_dead`. Nothing starts it again, unless it is a child of a [supervisor](guide-supervision.md) and is to be restarted, for example by `class supervisionPolicy -> RestartStrategy => #permanent` (always) or `#transient` (after a crash only) in its class. Then it starts with the state that `initialize` gives it.
- **An error that you expect** is handled in the method: `[...] on: Error do: [:e | ...]`.

## Its Tests

In `test/basket_test.bt`, run with `beamtalk test`:

```beamtalk
TestCase subclass: BasketTest
  field: basket :: Basket | Nil = nil

  setUp =>
    self.basket := Basket spawn
    self

  tearDown => self.basket stop

  testAnErrorChangesNothing =>
    self.basket add: "pear"
    self should: [self.basket add: ""] raise: #user_error
    self assert: self.basket items equals: #("pear")

  testLater =>
    self.basket add: "fig" in: 20
    self waitUntil: [self.basket items size =:= 1]
```

- `setUp` and `tearDown` run for each test. End `setUp` with `self`.
- `should:raise:` takes the kind of the error as a symbol. `self error: "..."` has the kind `#user_error`; `e kind` tells it for others.
- Wait with `waitUntil:`, not with a pause.

## Changing What a Running Actor Holds

New code reaches running actors by a reload. A new slot gets its default. For a slot that is renamed or has another type, write `shapeVersion: 2` and `class migrateFromV1:`. See [Shape Versions](guide-live-code.md#shape-versioning-adr-0123).
