# Blocks and Control Flow

Part of the [language guide](beamtalk-language-features.md): closures, conditionals, loops, and variables changed inside a block.

**On this page:** [Blocks (Closures)](#blocks-closures) · [Control Flow and Mutations](#control-flow-and-mutations)

## Blocks (Closures)

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// Block with no arguments
[self doSomething]

// Block with arguments
[:x :y | x + y]

// Block with local variables
[:x | temp := x * 2. temp + 1]
```

**Passing a non-block callable (`asBlock`).** A `Block`-typed stdlib parameter accepts a real block only (ADR 0160); an object that merely answers `value:` is rejected with `type_error`. Wrap it, `[thunk value]` or `[:x | memo value: x]`, or convert it with `asBlock` (BT-6200): `#(1, 2, 3) collect: #squared asBlock`, `#(5, 5, 6) collect: memo asBlock`. `Symbol>>asBlock` answers `[:x | x perform: self]` and raises `type_error` for a non-unary selector; `Object>>asBlock` answers `[:x | self value: x]` and raises `type_error` at conversion time if the receiver does not understand `value:`; `Block>>asBlock` answers the block. `asBlock` is always one-argument; wrap a zero- or two-argument callable by hand.

**Scoping:** a variable first assigned inside a block is local to that block —
`temp` above is invisible outside it — and nested blocks see their enclosing
blocks' locals. Assigning a variable declared *outside* the block (a captured
local) is a separate rule: it compiles only where the block is written directly
as the argument of a control-flow construct or a compiler-known collection
message (see [Control Flow and Mutations](#control-flow-and-mutations) and
[ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md)).

**Non-local returns:** `^` inside a block returns from the *enclosing method*, not just from the block. This is the standard Smalltalk non-local return semantics and enables clean early-exit patterns:

```beamtalk
Value subclass: Finder
  firstPositive: items =>
    items do: [:x | x > 0 ifTrue: [^x]]
    nil   // returned only if no positive element found

Value subclass: Validator
  validate: x =>
    x isNil ifTrue: [^"missing"]
    x isEmpty ifTrue: [^"empty"]
    "ok"
```

`^` at the top level of a method body is an early return (the method exits immediately). `^` inside a block argument causes the *method* to exit with that value.

The type checker checks every `^` — a top-level early return, one inside a block, one in a match arm — against the method's declared return type (BT-5283). That includes a `^` in a block the method returns or stores: `^` always answers the home method, so `-> Block` with `[:x | ^x]` where `x` is an `Integer` warns that the body returns `Integer`.

Propagating a `Result`'s error is not a mismatch (BT-5290). Where a `Result(T, E)` variable `x` can only be the error variant, the checker treats `^x` as `Result(Never, E)`, which fits any declared `Result(U, E')` whose `E'` accepts `E`. So `x isError ifTrue: [^x]` type-checks in a `-> Result(U, E)` method for any `T` and `U`. The narrowing covers:

- the true block of `x isError ifTrue:` (and `ifTrue:ifFalse:`), and the false block of `x isOk ifFalse:` / `x ok ifFalse:`, including `^x` nested anywhere inside that block;
- the error block of `x ifError: [:e | ...]` and of `x ifOk: [...] ifError: [:e | ...]`.

It ends at any reassignment of `x`, including one inside a nested block, and it does not hold anywhere in a block (such as a `do:` body) that rebinds `x`, or in any block of a send whose other block (receiver or argument) rebinds it (`do:separatedBy:`, `[...] whileTrue: [...]`, an `on:do:` handler that retries), since a later run could return the rebound value. The arms of a two-armed conditional (`ifTrue:ifFalse:`) are exclusive, so a write in one does not affect the other. Known gap: a block stored earlier and run inside the guarded block (`b := [x := ...]` before the guard, then `b value. ^x` inside it) is not seen, so that `^x` is still treated as the error variant. It does not reach the rest of the method after the guard. A `^x` anywhere else (no guard, `isOk ifTrue:`, the `ifOk:` block) is checked with the full `Result(T, E)` type, so a mismatched success type is still reported. `x` must be a local: `self.res isError ifTrue: [^self.res]` is not narrowed, because a send in the block could reassign the field. Copy it to a local first (`res := self.res`). The narrowing only changes how `^x` is checked: inside the block `x` keeps its `Result(T, E)` type, so `x error` answers `E` and `x valueOr: d` answers `T` as before. A mismatched error type is reported with the declared success type, e.g. `body returns Result(Tuple, String)` for a `-> Result(Tuple, Integer)` method.

A local a loop writes keeps every type the loop can give it, at the loop head as well as after it (BT-5298). A block that may run more than once (a `do:` or `collect:` body, both blocks of `[...] whileTrue: [...]`, a block passed to any method that may call it repeatedly) starts each later run with the values an earlier run left in the method's locals, so the checker infers its body with each outer local it writes typed as the join of its type before the block and every type the body leaves it with. In

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
refused := nil
items do: [:each |
  (refused notNil and: [each =:= "x"]) ifTrue: [^Result error: refused]
  refused := each]
```

`refused` is `String | Nil` at the early return, and `notNil` narrows it to `String`, so the method type-checks as `-> Result(Integer, String)`. Two repeatable blocks of one send run interleaved, so each also sees the other's writes: a `whileTrue:` condition sees its body's, a `do:separatedBy:` separator sees the body's. If a chain of dependent locals (`p := a. a := b. b := c. c := each`) is too long for the checker to follow in three passes, the locals still changing enter the block as `Dynamic`, never narrower than a later run could see. A block that runs at most once per send keeps its plain entry types: the arms of `ifTrue:`, `ifFalse:`, `ifNil:`, `ifNotNil:` and their two-armed forms, `and:`, `or:`, `ifOk:`, `ifError:`, `ifOk:ifError:`, `then:`, an `on:do:` or `ensure:` block and its handler or cleanup, the blocks of the lookups (`at:ifAbsent:`, `at:ifAbsentPut:`, `at:ifPresent:`, `at:ifPresent:ifAbsent:`, `removeKey:ifAbsent:`), `Result tryDo:`, and a block literal receiving `value`, `value:` and the rest of that family. A cascade on a block literal (`[...] value; value`) runs it once per message, so it is repeatable. Annotating the local (`refused :: String | Nil := nil`) is still allowed and states the same type.

Guard clauses like `Validator>>validate:` above compile to plain branches, with no non-local-return frame. A method whose only block `^`s are early returns from inlined conditionals at its top level (`ifTrue:`, `ifFalse:`, `ifNil:`, `ifNotNil:` and their two-branch forms) compiles them as if written `x isNil ifTrue: ["missing"] ifFalse: [...]`. A receiver that turns out not to be a Boolean is still sent `ifTrue:` with a block that returns from the method. For an `ifTrue:`/`ifFalse:` guard whose receiver might not be a Boolean, this holds when the block is just `^` and a literal, a variable or a field of `self`. Other guard blocks compile this way only when the receiver is a Boolean by construction: `true`, `false`, an `==`/`=:=`/`/=`/`=/=` comparison, or a `<`/`>`/`<=`/`>=` comparison whose left operand is a number, string or character literal or a parameter typed `:: Integer`, `Float`, `Number`, `Character` or `String` that the method never rebinds (codegen compiles that comparison to the bare Erlang comparison, which never sends). A one-branch guard may also have any other condition the type checker types `Boolean`, such as `(self isDone: n) ifTrue: [^self finish: n]` with `isDone: n -> Boolean`, or `m >= 0` on a local inferred `Integer`. The type must rest on declared return types: a method without `-> Type` may be overridden to answer anything, so annotate the methods a condition uses. The returned send is then a tail call, so a method that ends in `^self again: m` recurses in constant stack. As after any tail call, the method is then missing from a stack trace taken in the one it called. Any other block `^`, including one inside a real closure (`do:`, `detect:`, a stored block), needs the non-local-return throw/catch, and the method then compiles every `^` that way.

## Control Flow and Mutations

Beamtalk supports Smalltalk-style control flow via messages to booleans and blocks, with full mutation support via a universal state-threading protocol ([ADR 0041](ADR/0041-universal-state-threading-block-protocol.md)).

### How It Works

The compiler uses a two-tier optimization for block mutations:

- **Tier 1 (stdlib control flow):** `whileTrue:`, `do:`, `collect:`, `timesRepeat:`, etc. — inlined tail-recursive loops with versioned state variables. Zero overhead.
- **Tier 2 (user-defined methods):** All other methods accepting blocks — universal `{Result, StateAcc}` protocol. Pure blocks have no overhead; stateful blocks pay ~65ns per invocation.

**Local variable mutations** work in the blocks of control-flow messages (the table below, conditionals, `on:do:`/`ensure:`, `Result tryDo:`), written directly as the message's argument, in every method kind and in the REPL, including when the construct is an operand of a larger expression. A block that assigns a captured local and escapes (stored, returned, or passed to any other method, the actor's own methods included) is a compile error ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md), which amends ADR 0041's "local mutations work in all blocks"; see [What Works and What Doesn't](#what-works-and-what-doesnt)). The Tier 2 protocol remains inside the stdlib's own collection messages for dynamic receivers. **Field mutations** (`self.x :=`) in an actor instance method work in every block, stored or not ([Actor Blocks See Live State](#actor-blocks-see-live-state)). In value-type methods they require control-flow context and are a compile error in stored closures.

### Control Flow Constructs

These message sends are Tier 1 optimized — the compiler generates inlined tail-recursive loops with zero overhead:

| Construct | Example | Mutations Allowed |
|-----------|---------|-------------------|
| `ifTrue:` / `ifFalse:` / `ifTrue:ifFalse:` / `ifFalse:ifTrue:` | `flag ifFalse: [n := 0] ifTrue: [n := 1]` | ✅ |
| `whileTrue:` / `whileFalse:` | `[count < 10] whileTrue: [count := count + 1]` | ✅ |
| `whileTrue` / `whileFalse` (unary: the receiver block is condition and body, so it runs at least once) | `[self.count := self.count + 1. self.count < 10] whileTrue` | ✅ (below) |
| `timesRepeat:` | `5 timesRepeat: [sum := sum + n]` | ✅ |
| `to:do:` | `1 to: 10 do: [:n \| total := total + n]` | ✅ |
| `to:by:do:` (any `Number` step; the block parameter is a `Number`, or an `Integer` for a statically-`Integer` step) | `1 to: 2 by: 0.5 do: [:x \| total := total + x]` | ✅ |
| `do:`, `collect:`, `select:`, `reject:` | `items do: [:x \| sum := sum + x]` | ✅ |
| `inject:into:` | `items inject: 0 into: [:acc :x \| acc + x]` | ✅ |

`to:by:do:` accepts a Float step, while `to:by:` (the [Interval](guide-collections.md#interval--arithmetic-sequences) constructor) accepts only an Integer step and raises `TypeError` otherwise ([BT-5217](https://linear.app/beamtalk/issue/BT-5217)). So `1 to: 2 by: 0.5 do: [...]` loops over 1, 1.5 and 2.0, but `(1 to: 2 by: 0.5) do: [...]` raises. The start of `to:do:` and `to:by:do:` must be an Integer: only `Integer` defines them, so `1.5 to: 3 do: [...]` raises `does_not_understand` ([BT-5235](https://linear.app/beamtalk/issue/BT-5235)).

The unary `[...] whileTrue` / `[...] whileFalse` is the keyword loop with an empty body (`[...] whileTrue: []`), so its receiver follows the rule for a `whileTrue:` condition ([BT-4313](https://linear.app/beamtalk/issue/BT-4313)). A local written in a `whileTrue:`/`whileFalse:` condition threads in every method kind and at the REPL, the unary forms included, whatever the condition or body does ([BT-4602](https://linear.app/beamtalk/issue/BT-4602)): `count := 0. [count := count + 1. count < 10] whileTrue` leaves `count` at 10. The condition runs once more than the body. The one exception is a keyword loop whose body is not a block literal (`[count := count + 1. count < 10] whileTrue: aBlock`): the loop runs its condition as a closure, so a local written in it is a compile error ([BT-4062](https://linear.app/beamtalk/issue/BT-4062)); wrap the block value in a literal (`whileTrue: [aBlock value]`).

A loop condition may also be held in a variable (`more := [queue hasNext]. more whileTrue: [...]`). The receiver of `whileTrue:` / `whileFalse:` is evaluated once and the block it answers runs on every turn; so is an argument that is not a block literal. A stored block keeps the values its locals had when it was created, so it never sees a local that the loop body assigns: in `c := [x < 3]. c whileTrue: [x := x + 1]` the condition is always `true`. The compiler warns about this shape; write such a condition inline, `[x < 3] whileTrue: [x := x + 1]` ([BT-6751](https://linear.app/beamtalk/issue/BT-6751)).

A condition must answer `true` or `false`. A loop, or a method of `List`, `Array`, `String` or `Stream` that tests its block's answer (`select:`, `detect:`, `sort:` and the like), and `Arbitrary filter:`, raises a `type_error` that names the message and the value for any other answer ([BT-7072](https://linear.app/beamtalk/issue/BT-7072)). A conditional sends its message to the value instead, so `5 ifTrue: [...]` is a `does_not_understand`, and so is the condition of a collection method written with one, such as `Set select:`. A block that assigns a captured variable runs in a loop at the call site, so there every collection raises the `type_error`.

```beamtalk
#(1, 2) select: [:x | x + 1]
// => ERROR: The condition of 'select:' must answer true or false, got 2 (Integer)
```

A `repeat` sent to a block literal is the loop `[true] whileTrue: [...]` ([BT-4589](https://linear.app/beamtalk/issue/BT-4589)), so its receiver is a loop body: the locals and REPL bindings it writes are carried from one iteration to the next, and are visible after a `^` ends the loop. An error that ends it follows the protected-region rule like any other loop.

The type checker types `repeat`, `[true] whileTrue: [...]` and `[false] whileFalse: [...]` as `Never` ([BT-6660](https://linear.app/beamtalk/issue/BT-6660)): such a loop never answers, and is left only by a `^` or an exception. A method declared `-> Integer` may therefore end in `[... ifTrue: [^n]] repeat`.

`ifFalse:ifTrue:` is the two-branch conditional with the arms in the other order ([BT-4991](https://linear.app/beamtalk/issue/BT-4991)): `c ifFalse: [a] ifTrue: [b]` answers what `c ifTrue: [b] ifFalse: [a]` answers. With at least one literal block argument, and none that takes parameters, the compiler treats it as that `ifTrue:ifFalse:` (creating a block runs nothing, so the arguments are still evaluated in the order written), so inlining, narrowing, local threading and `^` inside a block behave exactly as they do for `ifTrue:ifFalse:` (a `^` in one arm still uses the non-local-return throw/catch, as it does there). This holds for an untyped receiver too: the inline `case` sends the message only for a value that is not a Boolean. It does not apply to a `self`, `super` or class-reference receiver, or to the first message of a cascade; those, and a send whose two arguments are both not literal blocks, are ordinary sends, which `Boolean` answers. A receiver that is not a Boolean is sent `ifFalse:ifTrue:` as written, and the type checker resolves it under that selector, so a `Boolean | C` receiver loses the Boolean narrowing inside the arms.

### Local Variable Mutations

```beamtalk
// Simple counter
count := 0
[count < 10] whileTrue: [count := count + 1]
// count is now 10

// Multiple variables
sum := 0
product := 1
i := 1
[i <= 5] whileTrue: [
    sum := sum + i
    product := product * i
    i := i + 1
]
// sum = 15, product = 120, i = 6

// Collection iteration
numbers := #(1, 2, 3, 4, 5)
total := 0
numbers do: [:n | total := total + n]
// total = 15

// With index
result := 0
1 to: 10 do: [:n | result := result + n]
// result = 55 (sum of 1..10)
```

**The rule** ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md)): a block may assign a variable it captured only where the compiler lowers the block in place, that is, as the block literal written directly as the argument (or, for `value` and the loops, the receiver) of a control construct or a compiler-known collection message. A block that **escapes**, by being stored in a variable, returned, placed in a collection literal, or passed to any other method (a user-defined method, a class or actor, a stdlib method outside the known list), may read captured variables but not assign them. The compiler reports the assignment, names how the block escapes, and lists the messages that do thread assignments. The idiom is to have the block answer the new value and assign it where the block is called:

<!-- btskip: does not run as written: 't' is assigned in a block passed to 'twice:', which is not a construc -->
```beamtalk
// ❌ ERROR: `t` is assigned in a block passed to `twice:`, which is not a
//    construct the compiler threads it through
t := 0
Twice twice: [t := t + 1]

// ✅ The block answers the value; the caller assigns it
t := Twice twice: [t + 1]

// ✅ A construct the compiler threads
2 timesRepeat: [t := t + 1]
```

This departs from Pharo, where `Twice twice: [t := t + 1]` answers 2: it relies on a heap shared between a block and its home method, which the BEAM does not have (see `docs/beamtalk-principles.md` §4). Reads of captured variables, and `^` from any block, are unaffected. The same diagnostic is reported by `beamtalk build`, the REPL, the LSP and MCP.

**Your own collection classes.** The collection messages above (`do:`, `inject:into:`, `collect:`, `select:`, `detect:ifNone:`, `anySatisfy:`, …) thread a writing block literal for any receiver that implements `do:`, including your own class or actor: the compiler runs the block in place as a fold over the receiver's `do:`, whether that `do:` forwards to an inner `List` or walks by hand, and whether the other messages are the stdlib's or absent (ADR 0133, BT-3903). The exception is an actor's `self do:` (or `super do:`, or any of these messages) from inside its own method: that is a message to the actor's own method, so the block escapes and writing a captured local in it is a compile error (BT-3918). Every message but `do:` is checked first, at run time, against the receiver's class, and the write threads only when the class defines no collection message of its own: the sent message must resolve to the stdlib's own method, or to a provision of a stdlib trait such as `Enumerable` (judged by where the method comes from, not by the class that `uses:` it), **and** none of the collection messages above except `do:` may be a method outside the stdlib. The stdlib's `collect:`, `select:`, `count:`, `eachWithIndex:` and `do:separatedBy:` run through `self inject:into:` (and `reject:` through `select:`), so a class with its own `inject:into:` would have that override run by the plain send but skipped by the in-place fold. Any such override in the class or a package-local trait makes a writing send of any of these messages raise `stateful_block_dispatch` rather than silently running the fold over `do:` in its place; a receiver that does not respond to the message raises `does_not_understand`, as the plain send does (BT-3916). To thread a write through such a class, `uses: Enumerable` (the stdlib's provisions thread), define only `do:`, or compute the value without assigning from the block. A block passed to a message of your own (`orders sumOf: [:o | total := ...]`) is not covered; return the value from the block instead.

### Field Mutations

Mutations to actor state (`self.field`) work the same way:

```beamtalk
Actor subclass: Counter
  state: value = 0
  state: count = 0

  // Field mutation in control flow
  increment =>
    [self.value < 10] whileTrue: [
      self.value := self.value + 1
    ]
    self.value

  // Multiple fields
  incrementBoth =>
    [self.value < 10] whileTrue: [
      self.value := self.value + 1
      self.count := self.count + 1
    ]
```

### Mixed Mutations

Local variables and fields can be mutated together:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
processItems =>
    total := 0
    self.processed := 0
    
    self.items do: [:item |
        total := total + item
        self.processed := self.processed + 1
    ]
    
    ^total
```

### What Works and What Doesn't

**A `sort:` comparator may not assign a captured local** (BT-6034). `lists:sort/2` chooses the order and the number of comparisons, so a write made inside the comparator would depend on an unspecified call order, and the comparator must answer a plain boolean, so there is no channel to hand the write back. The compiler reports the assignment in every scope (actor, class, value type, script, REPL). Reads of captured variables are fine. Compute the value outside the sort, or fold with `inject:into:` or a loop:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// ❌ ERROR: `n` is assigned in a block used as the comparator of `sort:`
n := 0
items sort: [:a :b | n := n + 1. a < b]

// ✅ the number of elements is known without counting comparisons
n := items size
items sort: [:a :b | a < b]
```

**A block that assigns a captured local may not escape** ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md), which made ADR 0131 §6's error the permanent rule). A block literal that assigns a local of the enclosing method (a *Tier 2 block value*, ADR 0041) may only be written where the compiler lowers it in place: as the block of a control-flow message (`whileTrue:`, `do:`, `inject:into:`, the conditionals, `on:do:`/`ensure:` with both blocks written in place, `Result tryDo:`, `[...] value`, and the handlers of a `Dictionary`'s `at:ifAbsent:`, `at:ifPresent:` and `at:ifPresent:ifAbsent:` in a method body, a conditional or `on:do:` block, or a loop or fold body). A block that escapes is a compile error in every context (class, value-type and actor methods, and the REPL), reported at the assignment and naming the shape:

| Shape | Message |
|---|---|
| `f := [t := t + 1]` | `` `t` is assigned in a block stored in `f` `` |
| `^[t := t + 1]` | `` `t` is assigned in a block returned from `run` `` |
| `self forEach: [:o \| t := t + o]` | `` `t` is assigned in a block passed to `forEach:`, which is not a construct the compiler threads it through `` |
| `self do: [:x \| t := t + x]` (in an actor) | `` `t` is assigned in a block passed to `self do:`, which runs the actor's own `do:` method rather than the collection loop the compiler threads it through `` |
| `Erlang lists foreach: [:e \| t := t + e] with: xs` | `` `t` is assigned in a block passed to Erlang `lists` `foreach:with:`, which calls it as a plain fun `` |
| `#([t := t + 1])` | `` `t` is assigned in a block placed in a collection literal `` |
| `xs collect: [:x \| [t := t + x]]` | `` `t` is assigned in a block answered by the block of a collection operation `` |
| `b ensure: [t := 9]` (`b` a block value) | `` `t` is assigned in a block of an `ensure:` whose blocks are not all written in place, which the compiler runs as a closure and does not thread it through `` |

A message with two blocks (`ifTrue:ifFalse:`, `ifFalse:ifTrue:`, `ifNil:ifNotNil:`, `ifNotNil:ifNil:`, `do:separatedBy:`) needs only the block that assigns the local written in place. The other one may be any expression that answers a block: `c ifTrue: [t := 1] ifFalse: b` and `c ifTrue: [t := 1] ifFalse: (self handlerFor: x)` keep the write. The expression is evaluated once, after the receiver and before a block runs, as in any other send, and what is not a block, or takes another number of arguments, raises the usual error (BT-7062). A literal block that assigns a local and takes the wrong number of arguments (`c ifTrue: [:p | t := 1] ifFalse: b`) is a compile error, in a message with one block too (`c ifTrue: [:p | t := 1]`, `c and: [:p | t := 1. true]`; BT-7068).

An `on:do:` or `ensure:` threads a write only when its protected block and its handler or cleanup are both block literals: with a block value in either position (`b ensure: [t := 9]`, `[t := 9] ensure: c`) the compiler runs the literal block as a closure, so the write is the same error (BT-4430). Wrap the block value in a literal (`[b value] ensure: [t := 9]`); a `^` in such a block still returns from the method. This is the language rule, not a gap ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md), amendment BT-4430): `on:do:` and `ensure:` are in place only when both operands are block literals. An actor field write in such a block is fine (`b ensure: [self.n := 9]`): it writes the actor's live state. A stored block is an error however it is used later, a `value` send included; so is a self-send to a `sealed` method of an actor's own class, which ADR 0131 §6 (BT-3755) exempted and ADR 0133 retires, and so is a collection message (`do:`, `inject:into:`, ...) an actor sends to `self` or `super` inside its own method, which is a message to its own method rather than the inlined collection loop (BT-3918). A block literal that assigns a captured local and is passed as an Erlang FFI argument (`Erlang lists foreach: [:e \| t := t + e] with: xs`) is the same compile error (BT-3917): Erlang calls it as a plain fun and the write would be dropped. Return the value from the block and use the call's result instead (ADR 0041 §Erlang Interop Boundary); a block that only reads captured variables is fine. The same holds for value-type object state: a block that assigns `self.field` in a value-type method and escapes is the same compile error, reported at the assignment as `self.field` (BT-3922; a `Value` subclass reports `Cannot assign to slot` instead, since value types are immutable). An actor field write in an escaping block is legal: the block writes the live state at home (ADR 0137). Reading captured variables and `^` inside an escaping block are unaffected, and so are writes to the block's own parameters and locals.

**An actor block that reads a field may escape** (ADR 0137; this retires the BT-3952 restriction of ADR 0133's amendment). In an actor instance method a block reads the actor's fields as they are when it runs, not when it was made; see [Actor Blocks See Live State](#actor-blocks-see-live-state). The local-threading rows listed in `validators/local_threading/` remain until BT-3913 lowers them.

These lookup handlers are lowered inline, behind a runtime check that the receiver is a `Dictionary`: a handler that writes an outer local sent to anything else (an `Ets`, a value-type instance with its own `at:ifAbsent:`, a user class) raises `stateful_block_dispatch`, or `does_not_understand` if it has no such method, instead of dropping the write. A receiver statically known not to be a `Dictionary` (`self`/`super` outside one, or an inferred type that is a known other class such as `Ets`) keeps the compile error. In a closure that is not inlined (a stored block, a block passed to another method) the enclosing block escapes, and in the REPL the handler is still a compile error.

```text
error: `count` is assigned in a block passed to `new:`, which is not a construct the compiler threads it through
  = the block
  = a block that is stored, returned, or passed to a method the compiler does not lower in place
    may read captured variables but not assign them (ADR 0133). The messages that thread
    assignments, with the block written directly as the argument, are the control constructs
    (ifTrue:, ..., value:value:value:) and the collection messages (do:, ..., at:ifPresent:ifAbsent:)
  help: return the new value from the block and assign it where it is called:
        `count := ... new: [... count + 1]`
```

The note's list is generated from `crates/beamtalk-core/src/state_threading_selectors.rs`, the one list codegen reads.

<!-- btskip: does not run as written: 'count' is assigned in a block passed to 'ap:', which is not a constru -->
```beamtalk
// ❌ ERROR: `ap:` is not a construct the compiler threads the block through
count := 0
CvA ap: [count := count + 1]

// ✅ Return the value instead
count := CvA ap: [count + 1]

// ✅ Or use a control-flow message that threads locals
10 timesRepeat: [count := count + 1]
```

A block that escapes the method without being sent — returned via `^`, implicit last expression, stored in a field, or placed in a collection literal — is the same error. A method whose last statement is a local assignment answers the assigned value (class, value-type and actor methods alike), so a block stored there is returned too; it is reported as stored:

```text
error: `count` is assigned in a block returned from `makeCounter`
  help: once the block has left this scope, no later call of it can hand `count` back:
        keep the state in a field (`self.count := self.count + 1`) or return the new value
        from the block and assign it where the block is called
```

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// ❌ ERROR: escaping stateful block
makeCounter =>
    count := 0
    ^[count := count + 1]      // returned — compile error

// ❌ ERROR: stored in a field
storeBlock =>
    count := 0
    self.block := [count := count + 1]

// ❌ ERROR: placed in a collection literal
listOfBlocks =>
    count := 0
    #([count := count + 1])
```

**What works where** ([ADR 0131](ADR/0131-outer-local-rebinds-as-threaded-value-preludes.md)). A construct whose blocks write a local of the enclosing method (a *local-threading producer*) answers its value and keeps those writes. The writes are returned alongside the value and rebound in the enclosing frame, so the construct can sit wherever an expression can, not only as a statement. The constructs are the loops and collection messages in the table above (`do:`, `collect:`, `flatMap:`, `takeWhile:`, `dropWhile:`, `partition:`, `inject:into:`, `eachWithIndex:`, `do:separatedBy:`, `keysAndValuesDo:`, `doWithKey:`, `anySatisfy:`, `allSatisfy:`, `detect:`, `detect:ifNone:`), the conditionals (`ifTrue:`, `ifNil:`, `and:`/`or:`, ...), `on:do:`/`ensure:`, `Result tryDo:`, a block literal sent `value`, and `Dictionary at:ifAbsent:`, `at:ifPresent:` and `at:ifPresent:ifAbsent:`. The positions that work are:

- a statement, the right-hand side of an assignment, a `^` value, the value of a field write (`self.f := ...`) and the operands of a send or binary operator, in class methods, value-type methods and actor methods, and as an operand in the REPL
- a statement or value inside the arm of a conditional, the protected body or handler of `on:do:`/`ensure:`, or the body of a loop or fold, for the combinations listed below as accepted by the compiler

```beamtalk
// An operand-position construct: `+` sees the collect: result, and `t` keeps the writes
t := 0
n := (#(1, 2, 3) collect: [:x | t := t + x]) size + t
// n = 3 + 6 = 9, t = 6

// A sibling that reads the local before a later sibling rebinds it reads the old value
t := 0
r := t + ([t := t + 1. 1] on: Error do: [:e | 0])
// r = 0 + 1 = 1, t = 1
```

Specific forms:

- **Method-body operand positions**: `r := xs collect: [:x | count := count + x]`, `#[xs do: [...], t]`, `^xs do: [...]`
- **Nested loop and fold bodies**: `items do: [:x | result := xs collect: [:y | t := t + y]]`; a conditional whose arm writes an outer local, inside a loop or fold body
- **`do:`** answers `nil` and keeps its writes; **`eachWithIndex:`** and **`do:separatedBy:`** likewise answer `nil` and keep the writes of their blocks; a **`detect:ifNone:`** whose `ifNone:` handler writes an outer local keeps them
- **`keysAndValuesDo:` / `doWithKey:`** (on a `Dictionary`) answer `nil` and keep their writes. **`anySatisfy:` / `allSatisfy:`** answer their boolean and keep their writes, and stop at the first decisive element like the non-writing form: the block runs up to and including that element, so `n := n + 1` counts only the elements up to the match and the later elements are never visited (`#(1, nil) anySatisfy: [:x | n := n + 1. x > 0]` answers `true` after one visit). **`detect:` / `detect:ifNone:`** (class and value-type methods) answer the first match, or the `ifNone:` result, and keep the writes of the search block and of the handler; the search block stops at the first match the same way

In a value-type method, a `do:`, `collect:` or `inject:into:` that writes a field (`self.m := ...`) may sit inside the arm of a conditional (`c ifTrue: [xs do: [:e | self.m := self.m + e]]`): the arm is a frame whose fold hands its updated `self` to the statements after the conditional (BT-3844, BT-3854). In the block of any other list operation (`select:`, `flatMap:`, `eachWithIndex:`, `do:separatedBy:`, …) a field write is a compile error, whether or not the block also assigns a local (BT-7162).
- **Conditionals**: `c ifTrue: [t := t + 1] ifFalse: [0]` and the rest of the family, at method-root sites in all three method kinds and at operand sites in the REPL
- **Evaluated block literals**: `[t := t + 1] value`, and with arguments `[:y | t := y] value: 5` or `[:a :b | t := a + b] value: 2 value: 3`, wherever a conditional is a producer, in all three method kinds: the block is an arm that always runs. The arguments are evaluated first, in order, and the writes are visible to the operands and statements after the send: `{[:y | t := y] value: 5, t}` is `{5, 5}` ([BT-4263](https://linear.app/beamtalk/issue/BT-4263)). A block literal sent a `value` selector of another arity is applied and raises the usual wrong-number-of-arguments error
- **REPL arms**: in the REPL, the arms of a conditional, the blocks of an `on:do:`/`ensure:`, the block of a `Result tryDo:` and an evaluated block (`[...] value`, `[:k | ...] value: x`) are producer frames too: a loop, fold, conditional, exception construct or `[...] value`/`value:` send at a statement, an assignment's value or an operand of an arm statement keeps its writes (`[x ifTrue: [(xs inject: 0 into: [:a :e | t := t + e. a + e]) + 1]] on: Error do: [:e | 0]`); an evaluated block counts only when the send's arity matches the block's, and a mismatched `[t := t + 1] value: 1` in an arm raises the usual wrong-number-of-arguments error
- **`on:do:` and `ensure:`**: `[t := t + 1] ensure: [u := u + 1]` in any producer position; the protected body, handler and cleanup are arms of the producer
- **`Result tryDo:`**: `r := Result tryDo: [t := t + 1. 1 / 0]`, the Tier 2 twin of the one-argument `tryDo:`; the receiver must be the literal `Result` class reference. A `tryDo:` sent to any other receiver keeps its dynamic send, and a writing block passed to it is the "block writes outer local" error
- **`Dictionary at:ifAbsent:`, `at:ifPresent:`, `at:ifPresent:ifAbsent:`**: `d at: #k ifAbsent: [t := t + 1. 0]`, `d at: #k ifPresent: [:v | t := t + v. v]` and `d at: #k ifPresent: [:v | t := t + v. v] ifAbsent: [u := u + 1. 0]` in statement, assignment, operand, `^`, conditional-arm, `on:do:` body and handler positions, and in loop and fold bodies (`keys do: [:k | d at: k ifAbsent: [misses := misses + 1. 0]]`; in an actor method the value of an assignment or an operand directly in a fold body is still a compile error, as for a conditional). The handler is lowered inline behind a runtime check that the receiver is a `Dictionary`; any other receiver (an `Ets`, a user class) raises `stateful_block_dispatch`, or `does_not_understand` if it has no such method, instead of dropping the write, and a receiver statically known not to be a `Dictionary` is a compile error. A lookup in a closure that is not inlined or in the REPL is still a compile error. `at:ifAbsentPut:` and `removeKey:ifAbsent:` handlers are not producers (the §6 error): an immutable `Dictionary` does not define them, so write `at:ifAbsent:` and then `at:put:`

**The protected-region rule.** A local written inside the block of an `on:do:` or `Result tryDo:` that then raises is *discarded*: after the handler runs, the local has the value it had on entering the block. Writes made before entering the block are kept, and writes made by the handler itself (and by an `ensure:` cleanup) are kept. This holds in every method kind and in the REPL. An actor's fields follow the same rule: `self.x := ...` in a block of `on:do:` or `Result tryDo:` that then raises is undone, with a kept block (`Result tryDo: blk`) too, and whether or not the block also writes a local.

```beamtalk
t := 0
(Result tryDo: [t := t + 1. 1 / 0]) isError   // => true
t                                             // => 0  // the write inside the raising block is discarded
```

This is a deliberate departure from Pharo, where temporaries are shared cells and a write made before the raise survives. On BEAM the protected region's locals are a value that is returned only when the block completes. A block that does not raise keeps all its writes.

**`match:` arms.** A `match:` arm is an expression, not a block, but it is the same frame a conditional's block is ([BT-3947](https://linear.app/beamtalk/issue/BT-3947), closing [BT-3875](https://linear.app/beamtalk/issue/BT-3875)): a `match:` whose arm assigns an outer local (`x match: [#a -> (t := t + 1); _ -> 0]`) is a local-threading producer wherever a conditional would be (a statement, an assignment's value, an operand, a loop body, a conditional or `match:` arm), in class, value-type and actor methods and in the REPL, and the write comes back. It stays a compile error where it is not a producer: a write in a guard (`x when: [(t := 1) > 0] -> ...`), or a `match:` that is the subject of another `match:`; bind the value there (`t := x match: [#a -> t + 1; _ -> t]`).

**Position errors.** A construct that writes an outer local is accepted as a statement wherever it sits. At any other position it is accepted only where a producer lowers it — a method-root operand site, a frame site, or a REPL site — and is otherwise rejected rather than allowed to drop the write:

```text
error: `detect:ifNone:` writes outer local `t`, but as a statement inside a conditional arm in an actor method
       the write is not threaded back (BT-3913)
```

The rewrite is the same as for the §6 error: bind the construct's value to a local, or hoist it out of the nesting. What stays an error: a construct as a cascade part, a conditional's receiver, an interpolation or a `match:` subject (there is no statement boundary for the write to come back through); a statement inside a `whileTrue:`/`whileFalse:` condition block whose loop body is not a block literal; a `detect:ifNone:` with a stored search block; a `^` whose value is a loop or fold inside a plain closure in an actor method (`^xs do: [...]` inside a `detect:ifNone:` handler or sort block; class and value-type methods accept this shape); a value-bearing site in an actor fold body (the producer does not lower one, BT-3797); and a `match:` arm write where the `match:` is not a producer (a guard write, or a `match:` at no producer site). These are permanent restrictions, not gaps: the 733-shape oracle reports zero silent drops. A loop or fold that writes a local of its own conditional arm (`c ifTrue: [m := 0. s := xs inject: 0 into: [:a :e | m := m + e. a + e]. ...]`) is accepted as a statement or as the whole value of an assignment in that arm, when the conditional is at the method root of an actor or value-type method and is an `ifTrue:` / `ifFalse:` / `ifNil:` / `ifNotNil:` conditional in any of their keyword combinations (BT-4367). Limits of the lowering remain, none a designed restriction: in a class method the same shape is rejected (the class-method arm does not lower it, and compiles to wrong answers if let through); the loop at an operand or array-literal site of an arm is rejected (`r := 1 + (xs inject: ...)`, `#[(xs collect: ...)]`); the arms of `and:` / `or:` and the handlers of a dictionary lookup (`at:ifAbsent:`, `at:ifPresent:ifAbsent:`) are rejected; and a conditional nested in a loop or a fold keeps its own rules. A conditional (`ifTrue:` … `ifNil:ifNotNil:`, `and:`, `or:`), `on:do:`, `ensure:` or `match:` nested in such an arm that writes one of the arm's locals threads the write back as a statement, as an assignment's value or as the arm's value, in actor and value-type methods (BT-4460, which also lets a loop inside it write the arm's locals); in a class method it does as a statement or the arm's value. Hoist the writing loop to a statement and capture the pure fold value to get a rewrite that works everywhere.

**Assignments used as values.** A local assignment whose value is used by the expression around it, rather than standing as its own statement, rebinds the local like any other assignment ([BT-3910](https://linear.app/beamtalk/issue/BT-3910), ADR 0131 §1). That covers an operand (`x := (t := t + 1) + 1`), a collection-literal or interpolated element (`#[t, (t := 7), t]`), the value of another assignment or of `^` (`x := t := 7`, `^t := 7`), and a message receiver, including a conditional's or a cascade's (`(t := t + 1) > 0 ifTrue: [...]`), in methods, in loop and fold bodies and in the REPL alike. The value of the assignment is the assigned value, and a sibling that is read before it sees the old value:

```beamtalk
#[t, (t := 7), t]    // with t = 0: #[0, 7, 7]
```

A block literal among the siblings is made after all of them, with the locals as they are then. So a block sees what a later argument of the same message (or a later element of the same collection) assigns, although a block made in an earlier statement keeps the value from when it was made (BT-7162):

```beamtalk
y := 1. h := [:p :q | p value]. h value: [y] value: (y := -1)    // => -1
y := 1. b := [y]. y := -1. b value    // => 1
```

`^t := e` returns `e` after rebinding `t`. Nothing runs after the return that could read `t`, so the write is dead and `beamtalk lint` warns (`dead_returned_assignment`) and suggests `^e`.

**An `ensure:` cleanup cannot read a local its protected block wrote if the block can exit early.** When the protected block leaves by a `^` (`[^t := t + 1] ensure: [t printString]`, and equally `[t := t + 1. ^t] ensure: [t printString]`, a `^` in a block nested in it, or evaluating a block value that may hold one) or by an error raised after the write, the cleanup runs over the locals the protected block was entered with and would read the old `t`. A cleanup that reads a local the protected block writes is therefore a compile error whenever something after the write may exit that way: a `^`, any message send (an arithmetic operator included), a destructuring assignment or `match:`, or the next iteration of a loop or fold body. This is a deliberate restriction ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md), Consequences), not a gap to be closed: lowering it would need a new runtime mechanism. The check over-approximates: anything after the write that may raise counts, even inside an `on:do:` (in the protected block) that catches it, so `[[t := 9. 1 / 0] on: Error do: [:e | 0]] ensure: [log record: t]` is rejected although the cleanup would see 9. A write that is the last thing the protected block does is seen. Assign the local after the `ensure:` (or compute its value outside the protected block), keep the `^` out of the protected block, or do not read the local in the cleanup:

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// ❌ ERROR: if `self work` raises, the cleanup would see the old `count`
[count := count + 1. self work] ensure: [log record: count]

// ✅ Assign outside the protected block
count := count + 1
[self work] ensure: [log record: count]

// ✅ The write is the last thing the protected block does
result := nil
[result := self work] ensure: [log record: result]
```

An actor's fields are not affected: an `ensure:` cleanup reads them live.

**A `^` in a stored closure answers what the closure captured.** A block that is not run where it is written (stored in a local, passed to a method, ...) captures the values of the locals it reads when it is created. A `^` in such a block that reads a local the method assigns after the block is created, or inside the body of a loop or fold that creates it, may answer the old value, so it is rejected conservatively as a compile error ([BT-4003](https://linear.app/beamtalk/issue/BT-4003)); at the REPL, so is one that reads any workspace binding (a later input may assign it). The rule treats every such block as escaping (as ADR 0133 does for a block passed to a user method), so it also rejects a block that is in fact run before the assignment and would answer right: `t := 0. self withFallback: [^t]. t := 5` is an error even if `withFallback:` runs the block at once. Pass the current value in as an argument (`[:v | ^v] value: t`) or write the block where it is run.

**A stored loop condition does not see the loop's writes.** For the same reason, `below := [x < 3]. below whileTrue: [x := x + 1]` never ends: `below` keeps the `x` it captured. Write the condition where it is run, `[x < 3] whileTrue: [x := x + 1]`. A stored or passed condition block fits a loop whose end does not depend on a local the body assigns, such as `[queue hasNext]` on an actor.

**A `^` at the REPL ends the input.** A REPL input is a method body: a `^` that runs in place, at the root of the input, in a conditional arm, in an evaluated or protected block (`value`, `on:do:`, `ensure:`), or in the body of a loop or collection operation (`#(1, 2) do: [:x | ^x]`, `[n < 3] whileTrue: [^10]`), ends the input with its value, as it ends a method ([BT-4288](https://linear.app/beamtalk/issue/BT-4288), [BT-4312](https://linear.app/beamtalk/issue/BT-4312)). The bindings written before the `^` keep their values, and the rest of the input does not run:

```beamtalk
w := 0
#(1, 2, 3) do: [:x | w := w + x. x == 2 ifTrue: [^w]]   // => 3
w                                                        // => 3
3 timesRepeat: [^8]. w := 99                             // => 8  // w is still 3
k := 1. ^7. k := 2                                       // => 7  // k is 1
true ifTrue: [^3]. 5                                     // => 3
```

An `ensure:` cleanup that such a `^` runs on its way out keeps its writes, as in a method: `w := 0`, then `[^5] ensure: [w := 9]` answers 5 and leaves `w` at 9. The same holds for an actor's fields: a field an `ensure:` cleanup writes while a method's `^` unwinds is kept.

Such a `^` inside the value of a top-level assignment (`r := true ifTrue: [^3]`, `r := #(1, 2) do: [:x | ^x]`) is a compile error: a method never assigns `r`, but the workspace would bind it to the input's value. Drop the `^` and assign the value (in a loop, answer it with `detect:ifNone:` or `inject:into:`), or leave the assignment out and let the `^` answer the input. The rule is deliberately conservative: it rejects such a `^` in every statement of the input, including a statement that is not the last of a multi-statement input (`r := true ifTrue: [^3]. r`), where the throw would already end the input before `r` is assigned and so give method semantics. It does not depend on where the statement sits in the input. A loop with a `^` in its body held in a block that is not run where it is written (`b := [#(1, 2) do: [:x | ^x]]`, or such a block passed to a method) is a compile error too: the block may run in a later input, after the one that created it has ended, so nothing could catch the `^`. A `^` in a stored closure outside any loop (`b := [:x | ^x]`) answers its value where it stands, as the closure's value.

### Actor Blocks See Live State

In an actor instance method (ADR 0137) a block that reads or writes `self.field`, or sends to `self`, sees and changes the actor's current state, wherever the block is made and wherever it runs: a loop body, an `on:do:` or `ensure:` body, a block with a `^`, a block stored in a field and run by a later message, or a block passed to one of the actor's own methods.

```beamtalk
Actor subclass: Counter
  state: n = 0
  state: onTick = nil

  twice: aBlock =>
    aBlock value
    aBlock value

  addTwice =>
    self twice: [self.n := self.n + 1]
    self.n                      // 2

  arm => self.onTick := [self.n := self.n + 10]
  tick =>
    self.onTick value
    self.n                      // 10, then 20
```

A block *at home* (running in the actor's own process, inside one of its messages) reads and writes the live fields. A block that has been carried *away* to another process (handed to another actor, or run by a task) reads the fields as they were when the block was created; a **write** from there raises `actor_state_unreachable`, and a send to `self` from there is an ordinary message to the actor. `on:do:` restores the actor's fields to their values on entry to the protected block when it handles an error; `ensure:` cleanups see every write the protected block made before it ended; a `^` stores its writes before it leaves. Blocks that **assign a captured local** are still governed by ADR 0133's rule above.

One older rejection remains: the local-threading rows listed at the end of the [Capturing Variables](#what-works-and-what-doesnt) discussion. In an actor method, a loop or collection operation whose block sends to `self` or writes a field works as an operand anywhere: inside the body of another one (`#(1, 2) do: [:x | x + (self.items inject: 0 into: [:b :y | b + self bump])]` sends `bump` four times and answers each sum, [BT-4287](https://linear.app/beamtalk/issue/BT-4287)), and as the receiver of a conditional (`((xs inject: 0 into: [...]) > 3) ifTrue: [...]`, `and:`, `or:`, `ifNil:`), a dictionary lookup's key, a cascade message's argument, or an argument of a `super` send, `error:`, `fieldAt:put:`, a block invocation (`[:z | z] value: ...`), a cast or a self-send that also takes a block literal ([BT-4310](https://linear.app/beamtalk/issue/BT-4310); these were compile errors before). Field writes in stored closures of value-type methods stay a compile error. Those messages say so when they fire.

### Why This Design?

| Property | ✅ Benefit |
|----------|-----------|
| **Universal** | Local variable mutations work in every control-flow block — no whitelist; a block with no way back is a compile error, not a lost write |
| **Smalltalk-like** | Natural iteration patterns work; a user-defined HOM takes a block that answers a value (ADR 0133) |
| **Safe** | In value-type methods, field mutations in stored closures are caught at compile time; in actors they see live state (ADR 0137) |
| **Good DX** | Clear errors with fix suggestions |
| **BEAM-idiomatic** | Compiles to tail recursion + state threading |
| **Performant** | Stdlib hot paths are zero overhead (Tier 1); user HOMs ~65ns (Tier 2) |

### Error Messages

In a value-type method, a field assignment inside a stored closure is a compile error that suggests moving the mutation into a method of its own:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
addToSum: item => self.sum := self.sum + item
```

The same assignment in an actor instance method compiles and writes the live field.
