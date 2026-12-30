# Blocks and Control Flow

Part of the [language guide](beamtalk-language-features.md): closures, conditionals, loops, and variables changed inside a block.

| You want | Use |
|---|---|
| a piece of code as a value | a block: `[:x \| x + 1]`, run with `value`, `value:`, … |
| to leave the method early | `^x`, also from inside a block |
| a condition or a loop | [`ifTrue:`, `whileTrue:`, `to:do:`, `do:`, …](#conditionals-and-loops) |
| to change a variable from inside a block | [write the block directly as the argument of a loop, a conditional or a collection message](#changing-variables-in-a-block) |
| the same with a method of your own | let the block answer the new value, and assign that |
| to change an actor's field from a block | [`self.x := …` in any block that runs in the actor](#blocks-in-an-actor) |

## Blocks

```beamtalk
greet := ["hello"]                 // no arguments
greet value                        // => "hello"
[:x :y | x + y] value: 3 value: 4  // => 7
[:x | temp := x * 2. temp + 1] value: 5   // => 11  // temp is local to the block
```

- A variable that is first assigned inside a block is local to it. Nested blocks see the locals of the blocks around them.
- A block may read every variable around it. It keeps the value from when the block was made: `y := 1. b := [y]. y := -1. b value` answers 1.
- Assigning a variable from outside the block is allowed [in some places only](#changing-variables-in-a-block).

**Passing something else as a block.** A parameter typed `Block` in the standard library takes a real block only. An object that merely answers `value:` raises `type_error`. Wrap it (`[thunk value]`, `[:x | memo value: x]`) or send it `asBlock`:

```beamtalk
#(1, 2, 3) collect: #squared asBlock   // => #(1, 4, 9)
```

- `aSymbol asBlock` sends the selector to the argument. It raises `type_error` if the selector isn't unary.
- `anObject asBlock` sends `value:` to the object. It raises `type_error` at once if the object doesn't understand that.
- `aBlock asBlock` answers the block. The other blocks always take one argument, so wrap a callable with none or two by hand.

## Returning Early

`^` leaves the *method*, also from inside a block. As the last expression of a method it isn't needed.

```beamtalk
Value subclass: Finder
  firstPositive: items =>
    items do: [:x | x > 0 ifTrue: [^x]]
    nil   // answered only if there is no positive element

  validate: x =>
    x isNil ifTrue: [^"missing"]
    x isEmpty ifTrue: [^"empty"]
    "ok"

Finder new firstPositive: #(-1, 3, 4)   // => 3
Finder new validate: ""                 // => "empty"
```

- **The type of every `^`** is checked against the declared return type of the method, also in a block that the method stores or returns: `[:x | ^x]` answers the method, not the block's caller.
- **A block that isn't run where it is written keeps the old values.** So a `^` in it that reads a local which the method assigns later, or in the loop that makes the block, is a compile error, even if the block in fact runs before the assignment. In the REPL that holds for every workspace variable. Pass the value in, `[:v | ^v] value: t`, or write the block where it runs.
- **After the method has ended,** a `^` in a block that it stored or answered raises a `RuntimeError` when the block runs: "The method that this `^` returns from has ended, or runs in another process." End such a block with the value, without `^`.
- **Deep recursion:** in an instance method of a value, or in a class method, a send that is the last thing the method does runs in constant stack, a million levels deep too: `n == 0 ifTrue: [0] ifFalse: [self again: n - 1]`.
  - `^self again: n - 1` does so as well in a guard with one block, such as `n == 0 ifFalse: [^self again: n - 1]`. Every other `^` in a block of the method must stand in such a guard too.
  - The conditions must be known to be a `Boolean`: an `==` or `=:=` comparison, a comparison of typed numbers, or a send to a method with a declared `-> Boolean`. A guard that only answers a literal, a variable or a field may have any condition.
  - Such a tail call leaves the method out of later stack traces.
  - In an actor every send to `self` takes stack. Use a loop there.

### Passing On an Error Result

`x isError ifTrue: [^x]` fits every return type `Result(U, E)`, whatever `x` holds when it is ok:

```beamtalk
typed Value subclass: Sizes
  sizeOf: path :: String -> Result(Integer, Error) =>
    content := File readAll: path          // Result(String, Error)
    content isError ifTrue: [^content]
    Result ok: content unwrap size

(Sizes new sizeOf: "missing.txt") isError   // => true
```

- It works in the true block of `isError ifTrue:` (`ifTrue:ifFalse:` too), the false block of `isOk ifFalse:` and `ok ifFalse:`, and the error block of `ifError:` and `ifOk:ifError:`. A `^x` anywhere else is checked with the full type of `x`.
- `x` must be a local that isn't assigned again before the `^`, nor by a block that may run again, such as the loop around it. Copy a field first: `res := self.res`.
- Only `^x` is treated so. In the block, `x` keeps its type: `x error` answers `E`.

## Conditionals and Loops

These are messages to Booleans, blocks, numbers and collections:

| Message | Example |
|---|---|
| `ifTrue:`, `ifFalse:`, `ifTrue:ifFalse:`, `ifFalse:ifTrue:` | `flag ifTrue: ["on"] ifFalse: ["off"]` |
| `ifNil:`, `ifNotNil:`, `ifNil:ifNotNil:`, `ifNotNil:ifNil:` | `name ifNil: ["nobody"]` |
| `and:`, `or:` | `n > 0 and: [n < 10]` |
| `whileTrue:`, `whileFalse:` | `[n < 10] whileTrue: [n := n + 1]` |
| `whileTrue`, `whileFalse` | `[n := n + 1. n < 10] whileTrue`, runs the block at least once |
| `repeat` | `[self step] repeat`, until a `^` or an error |
| `timesRepeat:` | `5 timesRepeat: [sum := sum + n]` |
| `to:do:`, `to:by:do:` | `1 to: 10 do: [:n \| total := total + n]` |
| `do:`, `collect:`, `select:`, `reject:`, `inject:into:`, … | `items inject: 0 into: [:acc :x \| acc + x]` |
| `on:do:`, `ensure:` ([errors](learning/12-error-handling.md)) | `[1 / 0] on: Error do: [:e \| e message]` |

```beamtalk
sum := 0
1 to: 10 do: [:n | sum := sum + n]
sum                                   // => 55
1 to: 2 by: 0.5 do: [:x | sum := sum + x]
sum                                   // => 59.5
count := 0
[count := count + 1. count < 10] whileTrue
count                                 // => 10
```

- **Answers:** the loops, `do:`, `eachWithIndex:`, `do:separatedBy:`, `keysAndValuesDo:` and `doWithKey:` answer `nil`. A conditional whose block doesn't run answers its receiver: `false ifTrue: [1]` is `false`, `5 ifNil: [1]` is `5`.
- **`to:by:do:`** takes any number as the step, `to:by:` (which makes an [Interval](guide-collections.md#intervals)) only an Integer, and raises `TypeError` otherwise. The start must be an Integer in both `to:do:` and `to:by:do:`: `1.5 to: 3 do: […]` raises `does_not_understand`. The block parameter is an `Integer` if the step is known to be one, else a `Number`.
- **A condition must answer `true` or `false`.** A loop, and a method of `List`, `Array`, `String` or `Stream` that tests its block's answer (`select:`, `detect:`, `sort:`, …), raises `type_error` for anything else, and so does `Arbitrary filter:`. A conditional sends its message to the value, so `5 ifTrue: […]` is a `does_not_understand`, as it is in some other collections, such as `Set select:`.
- **Write a loop condition in place.** A block in a variable works as a condition, as in `more := [queue hasNext]. more whileTrue: […]`. But it keeps the values its locals had, so `c := [x < 3]. c whileTrue: [x := x + 1]` never ends. The compiler warns about it.
- **`repeat`**, `[true] whileTrue: […]` and `[false] whileFalse: […]` have the type `Never`, so a method that is declared `-> Integer` may end in `[… ifTrue: [^n]] repeat`.

```beamtalk
#(1, 2) select: [:x | x + 1]
// => ERROR: The condition of 'select:' must answer true or false, got 2 (Integer)
```

## Changing Variables in a Block

A block may assign a variable from outside only where it is written **directly in** one of these messages:

| Kind | Messages |
|---|---|
| Conditionals | `ifTrue:`, `ifFalse:`, `ifNil:`, `ifNotNil:` and their two-block forms, `and:`, `or:` |
| Loops | `whileTrue:`, `whileFalse:`, `whileTrue`, `whileFalse`, `repeat`, `timesRepeat:`, `to:do:`, `to:by:do:` |
| Collections | `do:`, `collect:`, `select:`, `reject:`, `detect:`, `detect:ifNone:`, `inject:into:`, `count:`, `anySatisfy:`, `allSatisfy:`, `flatMap:`, `takeWhile:`, `dropWhile:`, `groupBy:`, `partition:`, `eachWithIndex:`, `do:separatedBy:`, `doWithKey:`, `keysAndValuesDo:` |
| Errors | `on:do:`, `ensure:`, `Result tryDo:` |
| Dictionary lookups | `at:ifAbsent:`, `at:ifPresent:`, `at:ifPresent:ifAbsent:` |
| A block run on the spot | `[…] value`, `[:x \| …] value: 1`, up to three arguments |

In every other place it is a compile error, so no change is ever lost silently. Let the block answer the new value, and assign it where you call it:

```beamtalk
Object subclass: Twice
  class twice: aBlock =>
    aBlock value
    aBlock value

t := 0
Twice twice: [t := t + 1]        // => ERROR: `t` is assigned in a block passed to `twice:`

t := Twice twice: [t + 1]        // => 1  // the block answers the value
2 timesRepeat: [t := t + 1]
t                                // => 3  // a message from the table
```

The same rule holds in all methods, in scripts and in the REPL. Reading a variable is allowed in every block, and so is `^`. A [match: arm](guide-pattern-matching.md#match) may assign variables as a conditional may, but not in its guard.

| Compile error | Write instead |
|---|---|
| `f := [t := t + 1]`, or the block in a field, a collection literal, or as the method's answer | a block that answers the value, `f := [t + 1]`, then `t := f value`; or keep the state in an actor's field |
| `self forEach: [:o \| t := t + o]`, or any method that isn't in the table | `t := …` with the method's answer |
| `items sort: [:a :b \| n := n + 1. a < b]`: a comparator never may, since the order of the calls isn't defined | compute `n` outside the sort |
| `self do: […]` or `super do: […]` in an actor (and the other collection messages): this is the actor's own method | `self.items do: […]` |
| `Erlang lists foreach: [:e \| t := t + e] with: xs` | `t := xs inject: t into: [:acc :e \| acc + e]` |
| `b ensure: [t := 9]`, `[t := 9] on: Error do: b`: both blocks must be written in place | `[b value] ensure: [t := 9]` |
| `[t := t + 1. t < 9] whileTrue: b` | `[t := t + 1. t < 9] whileTrue: [b value]` |
| `d at: #a ifAbsentPut: [t := 1]`, `removeKey:ifAbsent:` | `at:ifAbsent:`, then `at:put:` |

- **Two blocks:** in `ifTrue:ifFalse:`, `ifNil:ifNotNil:`, their reversed forms and `do:separatedBy:` only the block that assigns must be written in place: `c ifTrue: [t := 1] ifFalse: b` is fine. A block that assigns and takes the wrong number of arguments is a compile error; only `[t := 1] value: 1` raises when it runs.
- **Dictionary lookups:** the receiver must be a `Dictionary`. A known other class, such as `Ets`, is a compile error. If the type isn't known, another receiver raises `stateful_block_dispatch`, or `does_not_understand` if it has no such method. In the REPL and in a stored block such a lookup is always a compile error.
- **Searches stop early.** `anySatisfy:`, `allSatisfy:`, `detect:` and `detect:ifNone:` end at the first element that decides, so a count in the block covers the elements up to there.

### In the Middle of an Expression

A loop or conditional that changes a variable still answers its value, so it can be an operand, an argument, an element of a literal, or the value of an assignment, a field or `^`:

```beamtalk
t := 0
n := (#(1, 2, 3) collect: [:x | t := t + x]) size + t
n                                // => 9  // 3 + 6

t := 0
#[t, (t := 7), t]                // => #[0, 7, 7]
```

- **Left to right:** what is read before the change has the old value, what comes after it the new one. That holds for an assignment in parentheses too, as in `x := (t := t + 1) + 1`.
- **Blocks come last.** A block among the arguments is made after all of them, and sees what a later argument assigned:

  ```beamtalk
  y := 1. h := [:p :q | p value]. h value: [y] value: (y := -1)    // => -1
  y := 1. b := [y]. y := -1. b value                               // => 1
  ```

- **Not everywhere:** as a part of a cascade, the receiver of a conditional, inside `"{…}"` or as the subject of a `match:`, such a loop or conditional is a compile error. So it is as a *value* in some nested places, for example in the block of a collection message in an actor method, in a conditional's block in a class method, or in the block of `and:`, `or:` or a dictionary lookup. As a statement it works in nested blocks too.
- **What always works:** make it a statement of the method body, `v := xs collect: […]`, and use `v` in the expression.
- `^t := e` answers `e`. The assignment has no effect, and `beamtalk lint` reports it as `dead_returned_assignment`.

### When an Error Ends the Block

What a block of `on:do:` or `Result tryDo:` has assigned is undone if it raises. Assignments made before it, in the handler or in an `ensure:` cleanup are kept. This differs from Pharo.

```beamtalk
t := 0
(Result tryDo: [t := t + 1. 1 / 0]) isError   // => true
t                                             // => 0
```

An actor's fields follow the same rule, with a stored block too.

An `ensure:` cleanup may not read a local that its protected block assigns, if anything after the assignment can leave the block early: a `^`, any message send (arithmetic included), a `match:` or destructuring, or the next turn of a loop. A message to a parameter without a type counts as a `^`, since the parameter may be a block with one. It would see the old value, so it is a compile error, even when an `on:do:` inside would catch the error. An actor's fields aren't affected.

```beamtalk
Value subclass: Job
  work => 42
  bad: log =>
    count := 0
    [count := count + 1. self work] ensure: [log record: count]
// => ERROR: may raise an error after writing it, and its cleanup reads `count`

Value subclass: Job
  work => 42
  run: log =>
    count := 1                                // assign it outside
    [self work] ensure: [log record: count]

  result: log =>
    result := nil
    [result := self work] ensure: [log record: result]   // or as the last thing in the block
```

### Collections of Your Own

The collection messages work with a block that assigns variables for every class that has a `do:`, also an actor's, called from outside. Such a call runs over the receiver's `do:`. So a class that defines one of the other collection messages from the table itself (`inject:into:`, `collect:`, …), or gets it from a trait of your package, raises `stateful_block_dispatch` for all of them but `do:`, instead of leaving out its method. To make it work, send `do:`, or use the trait `Enumerable` (`uses: Enumerable`, which needs a method `elements`) and define none of the messages yourself. A message that the receiver doesn't have raises `does_not_understand`.

### Types of Variables That a Loop Changes

A local has, in a loop and after it, every type that a turn of the loop can give it. You need no annotation:

```beamtalk
typed Value subclass: Dedup
  check: items :: List(String) -> Result(Integer, String) =>
    refused := nil
    items do: [:each |
      (refused notNil and: [each =:= "x"]) ifTrue: [^Result error: refused] // a String here
      refused := each]                             // String | Nil at the top
    Result ok: items size
```

- `refused :: String | Nil := nil` says the same.
- This holds for every block that may run more than once, also one passed to a method that the compiler doesn't know. The blocks of conditionals, `on:do:`, `ensure:`, `ifOk:ifError:`, `then:`, lookups, `Result tryDo:` and `[…] value` run at most once.
- In a long chain (`p := a. a := b. b := c. c := each`) the types may become `Dynamic`.

## Fields in a Block

A value object's fields never change: `self.x := …` in a `Value subclass:` is a compile error, in a block or not. Use [`self withX:`](guide-classes-and-values.md#changed-copies-with). An actor's fields can be assigned in every block.

Among the values, only a `TestCase` may assign its fields, for example in `setUp`. If the change happens in a block, use a local and assign the field after it:

```beamtalk
TestCase subclass: SumTest
  field: sum = 0

  setUp =>
    total := 0
    #(1, nil, 2) do: [:x | x ifNotNil: [:v | total := total + v]]
    self.sum := total

  testSum => self assert: self.sum equals: 3
```

- **A field write is allowed** directly in the block of `ifTrue:`, `ifFalse:` (also with two blocks), a loop, `do:`, `collect:`, `inject:into:`, `on:do:`, `ensure:` and `[…] value`. A `do:`, `collect:` or `inject:into:` with the write may also be a statement in the block of an `ifTrue:` or `ifFalse:`.
- **It is a compile error** in `ifNil:`, `and:`, `select:` and the other collection messages, `Result tryDo:`, a `match:` arm, a stored or passed block, and in a conditional or loop inside the block of a `do:` or a loop.
- **`beamtalk check` reports it too,** with the fix from the example: collect in a local, then assign the field.
- **Don't move the write into a helper method.** `self addToSum: 1` changes a copy, and the caller's field keeps its value, without an error.

### Blocks in an Actor

A block in an instance method of an actor reads and writes the fields as they are **when it runs**, wherever it was made: in a loop, stored in a field for a later message, or passed to one of the actor's methods.

```beamtalk
Actor subclass: Tally
  state: n = 0
  state: onTick = nil

  twice: aBlock =>
    aBlock value
    aBlock value

  addTwice =>
    self twice: [self.n := self.n + 1]
    self.n

  addAll: items =>
    total := 0
    items do: [:item |
      total := total + item        // a local
      self.n := self.n + 1]        // and a field
    total

  arm => self.onTick := [self.n := self.n + 10]
  tick =>
    self.onTick value
    self.n

tally := Tally spawn
tally addTwice               // => 2
tally addAll: #(5, 6)        // => 11
tally arm
tally tick                   // => 14
tally tick                   // => 24
tally stop                   // => _
```

- **In another process** (another actor, a task, a timer) the block reads the fields as they were when it was made. A write raises `actor_state_unreachable`. A send to `self` from there is an ordinary message to the actor.
- `on:do:` puts the fields back to what they were when it handles an error. An `ensure:` cleanup sees every write that was made. A `^` keeps the writes made before it.
- Locals of the method still follow [the rule above](#changing-variables-in-a-block): `self twice: [t := t + 1]` is a compile error.
- A loop that only writes fields or sends to `self` can stand anywhere in an expression.

## Returning in the REPL

A `^` ends the input with its value, as it ends a method. Variables assigned before it keep their values, also those that an `ensure:` cleanup assigns on the way out. The rest of the input doesn't run.

```beamtalk
w := 0
#(1, 2, 3) do: [:x | w := w + x. x == 2 ifTrue: [^w]]   // => 3
w                                                        // => 3
3 timesRepeat: [^8]. w := 99                             // => 8
w                                                        // => 3
```

Two forms are compile errors:

- a `^` inside the value of an assignment, `r := true ifTrue: [^3]`, wherever it stands in the input. Drop the `^` and assign the value; in a loop, use `detect:ifNone:` or `inject:into:`.
- a loop with a `^` in a block that is stored or passed on, `b := [#(1, 2) do: [:x | ^x]]`. Outside a loop, the `^` in a stored block (`b := [:x | ^x]`) answers the block's value.
