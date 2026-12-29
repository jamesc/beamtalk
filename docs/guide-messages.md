<!-- btfixture: learning/fixtures/point.bt -->

# Messages and Operators

Part of the [language guide](beamtalk-language-features.md): sending messages, cascades, pipelines, precedence and operators.

**On this page:** [Message Sends](#message-sends) · [Cascades](#cascades) · [Pipelines (`|>`) (ADR 0145)](#pipelines--adr-0145) · [Message Precedence (high to low)](#message-precedence-high-to-low) · [Splitting a Message Send Across Lines](#splitting-a-message-send-across-lines) · [Binary Operators](#binary-operators)

## Message Sends

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Unary message
counter increment

// Binary message (standard math precedence: 2 + 3 * 4 = 14)
2 + 3 * 4

// Keyword message
dict at: #name put: "hello"

// Cascade - multiple messages to same receiver
Transcript show: "Hello"; cr; show: "World"

// Pipeline - each message to the previous result
(Point x: 1 y: 2) withX: 5 |> withY: 10
```

## Cascades

A cascade sends every message to the **same receiver** and answers the last
message's result:

```beamtalk
Transcript show: "Hello"; cr; show: "World"
// ≡  Transcript show: "Hello".  Transcript cr.  Transcript show: "World"
```

The cascade's receiver is the receiver of its first message, and `;` fans out
to it whatever it is: an actor, a value, a class, an Erlang term or a
`Dynamic` value. That is the right meaning for anything whose messages act on
the receiver in place, such as an actor, a `ClassBuilder`, an `Ets` table or
`Transcript`.

Each cascade part after a `;` is exactly one message. A further message on the
same line, as in `x foo; size reversed`, is a parse error rather than a send to
`size`'s result: write `(x size) reversed`, or put the next statement on a new
line ([BT-4508](https://linear.app/beamtalk/issue/BT-4508)).

**A cascade on a value drops every update but the last.** A value's "update"
messages (`with*:` setters, `Dictionary at:put:`, `Integer max:`) answer a new
value and leave the receiver alone. A cascade sends the next message to the
original receiver, not to that new value, so the earlier results are thrown
away:

```beamtalk
p := Point x: 1 y: 2
p withX: 5; withY: 10      // => Point(1, 10)  // the withX: result was dropped
p withX: 5 |> withY: 10    // => Point(5, 10)  // the pipeline sends withY: to the copy
```

To chain messages on the previous result, use a [pipeline](#pipelines--adr-0145)
(`|>`), the nested form `(p withX: 5) withY: 10`, or temp locals.

The compiler warns about this shape with **`cascade-drops-update`**
([ADR 0145](ADR/0145-cascade-pipeline-semantics.md) § 3), at each dropped
message:

```text
warning: the result of `withX:` is discarded
  note: `Point` is a value: `withX:` answers a new value and leaves the receiver
        unchanged, and a cascade sends `withY:` to the receiver, not to that result
  help: to send `withY:` to the result, use a pipeline: `p withX: … |> withY: …`
```

It fires only when all of these hold:

- the cascade's receiver is statically typed as a value class (a
  `Value subclass:` or a built-in value such as `Integer`, `String`, `List`
  or `Dictionary`);
- a message before the last one resolves to a method defined on a value
  class, not on `Object`;
- that method's declared return type is `Self` or its defining class (type
  arguments ignored), so it answers an updated copy.

`Dynamic` and union-typed receivers, actors, `Object` instances, messages that
answer some other type (`printString`, `size`) and methods inherited from
`Object` (`yourself`, `show:`) stay silent. REPL bindings carry no static
type, so a cascade on a REPL variable does not warn; the same cascade inside a
method with a typed parameter does. When the next message is binary, the help
suggests the nested form instead, because a pipeline stage cannot start with a
binary message.

A cascade that fans out on a value on purpose (for a side effect of each
message) can keep its meaning: silence one with `@expect cascade_drops_update`
on the statement, or a whole package with `cascade-drops-update = "off"` under
`[diagnostics]` in `beamtalk.toml`:

<!-- btskip: shows `@expect` directives, which need an enclosing method -->
```beamtalk
@expect cascade_drops_update
0 max: 1; max: 2
```

The same bug without a cascade is a statement whose copy nobody uses. A
non-final statement that is a plain send on a value receiver answering an
updated copy (`p withX: 5.` on its own line) leaves `p` unchanged, so the
**`discarded-update`** warning flags it with the same predicate
(BT-4522): ``the result of `withX:` is discarded``, with the help "assign the
result (`p := p withX: …`) or chain with `|>`" (a receiver that cannot be
reassigned, such as `self`, gets "use the result (assign it, return it, or pass it on)"). The last statement of a
body or block is its value and is never flagged, nor is a send whose result is
used (assigned, passed, returned, or the receiver of another send). A
pipeline statement is flagged once, at its last stage. A cascade statement
keeps `cascade-drops-update`, so no span is reported twice. Binary sends
are flagged too, except pure ones such as `n + 1.` on plain operands, which
keep the `effect_free` lint. An operator, `min:` or `max:` sent to a number stays silent when it
may run a user class's method: the receiver is a `Number`, or nothing says that the argument is
a built-in number (`n + u.`). `Dynamic` and union receivers, actors and
non-value classes stay silent. A method whose body answers its own receiver
on every path (BT-4739) is not an update either: a value cannot mutate itself
(`TestCase` can assign its own slots, so a body with `self.x := …` always
counts as an update), so `store: v`, `send: data` or `checkHeaders: h` that ends in `self` (or
`^ self`) works through a side effect or only to raise, and a call to it is
never flagged unless a subclass override supplies the same selector with a body that does not answer its receiver: the call may then reach an update, so it warns (BT-4788). Every `^` in such a body must return `self` or raise
(`^ self error: "…"`). A method that ends in a new value (`self withX: 1`),
has a `^` that answers something else, or is a bare `@primitive` still counts
as an update. To discard a result on purpose, assign it to an
underscore-prefixed local (`_ := p withX: 3.`); an assigned result is never
flagged. Silence one with `@expect discarded_update`,
or a package with `discarded-update = "off"` under `[diagnostics]`.

## Pipelines (`|>`) (ADR 0145)

The pipeline operator `|>` sends each message to the **previous result**.
`recv m1 |> m2 |> m3` is exactly `((recv m1) m2) m3`, and is defined by that
rewrite: there is no new runtime behaviour, the compiler sees the nested
sends, and it works the same on values, actors and `Dynamic` receivers. It is
the chaining counterpart of the cascade's fan-out
([ADR 0145](ADR/0145-cascade-pipeline-semantics.md)):

```beamtalk
p := Point x: 1 y: 2
p withX: 5 |> withY: 10            // => Point(5, 10)  // same as (p withX: 5) withY: 10

// Collection pipelines
#(1, 2, 3, 4) select: [:x | x isEven]
  |> collect: [:x | x * 10]
  |> inject: 0 into: [:sum :x | sum + x]   // => 60

// Mixed unary and keyword stages
#{#b => 2, #a => 1} |> keys sort |> at: 1   // => #a
```

A deep chain of functional updates no longer needs nested parentheses:

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// Before
self store: ((((st withWebsock: websock)
  withWebsockState: websock)
  withWebsocketOptions: opts)
  withRespState: #upgraded)

// After
self store: (st withWebsock: websock
  |> withWebsockState: websock
  |> withWebsocketOptions: opts
  |> withRespState: #upgraded)
```

### Stages

The part before the first `|>` is an ordinary expression (`recv m1`, or just
`recv`: `st |> withX: 1` is `st withX: 1`). Each stage after a `|>` runs up to
the next `|>` or the end of the expression, and is parsed as an ordinary
keyword expression whose receiver is the previous stage's value:

```text
stage := unary-message+ binary-tail? keyword-message? | keyword-message
```

So a stage is a whole message chain, not one message. Each one means exactly
what the same text means with the previous value written in front of it:

| Stage | Means |
|---|---|
| `x \|> keys sort` | `(x keys) sort` |
| `x \|> sort at: 1` | `(x sort) at: 1` |
| `x \|> size + 1` | `(x size) + 1` |
| `x \|> inject: 0 into: [...]` | `x inject: 0 into: [...]` |

This differs from a cascade part, which is a single message. `|>` binds looser
than keyword messages, like `;`. A stage the previous result does not
understand raises `does_not_understand`, exactly as the nested form would, and
the type checker reports it at that stage. Reflected source
(`(MyClass >> #sel) source`) and `beamtalk fmt` keep the `|>` as written.

### Where `|>` is allowed

A pipeline may appear anywhere a full keyword expression parses: a statement,
the right-hand side of an assignment, a `^` value, inside parentheses (and so
in a block body), in string interpolation
(`"total: {orders select: [...] |> size}"`), in a `match:` arm body, in a map
value, and in a list, array or tuple literal element.

The one place that needs parentheses is a **keyword argument**, which is parsed
at binary level for every keyword message:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
d at: #k put: (p withX: 1 |> withY: 2)   // the pipeline is the argument
d at: #k put: p |> withY: 2               // sends withY: to the result of at:put:
```

Map keys also need parentheses, as they do for any keyword message.

### Errors

| Code | Error |
|---|---|
| `p withX: 5 \|> withY: 10; withZ: 3` | cannot mix cascade `;` and pipeline `\|>` in one expression; parenthesise the part you mean |
| `p withX: 5 \|>` (end of input) | expected a message after `\|>` |
| `p withX: 5 \|> 10` | expected a message after `\|>`, with the hint "`\|>` sends a message to the previous result; it does not apply a function" |
| `d at: #k \|> + 1` | a pipeline stage cannot start with a binary message; write `(…) + …` |
| `p withX: 5 \|> withY: 10!` | Cast (!) has no return value and cannot be used in an expression, with the hint "bind the pipeline's result to a local, then cast to it on the next line" |
| `x := 1. \|> negated` (a `\|>` where a statement starts, or a leading-`\|>` line typed on its own at the REPL) | a statement cannot start with `\|>` |

- **`;` and `|>` do not mix** without parentheses, because both readings are
  plausible. Write `(a m1 |> m2) m3; m4`, or bind the pipeline to a local.
- **A stage cannot start with a binary message** (`+`, `->`, `>>`). Unary
  binds tighter than binary, so `|> size + 1` already chains; for a binary
  send to a keyword stage's result, parenthesise the left side:
  `(d at: #k) + 1`.
- **A pipeline cannot end in `!`**, just as a cascade cannot.
- **`|>` is not a selector.** It cannot be defined as a method. `| >` with a
  space is a `|` followed by a binary `>`.

### Layout and the REPL

In a source file a line that **starts** with `|>` continues the expression
above, by the same rule that lets a line starting with a keyword part continue
(see [Splitting a Message Send Across Lines](#splitting-a-message-send-across-lines)):
`|>` can never begin a statement, so the continuation is unambiguous.

In the REPL the line above is already complete, and runs, when you press
Enter. So at the REPL, either end each line with `|>` (a line that ends in
`|>` is incomplete, and the REPL waits for the next line), or wrap the whole
pipeline in parentheses:

```text
> #(3, 1, 2) |>
..>   sort |>
..>   at: 1
// => 1
> (#(3, 1, 2)
..>   |> sort
..>   |> at: 1)
// => 1
```

A leading-`|>` line typed on its own at the REPL is the error "a statement
cannot start with `|>`", with a hint that says to do one of these instead.

### For Elixir and Gleam users

The value on the left flows into the step on the right, as in Elixir and
Gleam. The one difference is where it lands: in Elixir and Gleam it becomes
the first argument of a function; in Beamtalk it becomes the **receiver of a
message**. A Smalltalk receiver sits where an Elixir first argument sits, so
the shapes line up one for one (each row is a separate stage, not one chain):

| Elixir | Gleam | Beamtalk |
|---|---|---|
| `orders \|> Enum.filter(&paid?/1)` | `orders \|> list.filter(is_paid)` | `orders select: [:o \| o isPaid]` |
| `\|> Enum.map(& &1.amount)` | `\|> list.map(fn(o) { o.amount })` | `\|> collect: [:o \| o amount]` |
| `\|> Enum.sum()` | `\|> int.sum` | `\|> sum` |
| `\|> Map.put(:a, 1)` | `\|> dict.insert("a", 1)` | `\|> at: #a put: 1` |

The function name (`Enum.map`) becomes a selector on the value (`collect:`),
and the module disappears because the value's class decides which method runs.
Idiomatic Beamtalk does not pipe the head: `orders select: …` already sends to
`orders`, and Elixir needs `orders |> Enum.filter(…)` only because
`Enum.filter` is a function. There is no capture syntax (Elixir's `&`, Gleam's
`_`) for putting the value anywhere but the receiver; when it must be an
argument, use `then:`, a temp local or the nested form.

### `then:` — the value as an argument

`Object >> then: aBlock` answers `aBlock value: self`, named after Elixir's
`Kernel.then/2`. It puts the piped value somewhere other than the receiver of
the next message:

```beamtalk
3 then: [:x | x * x]                                     // => 9
#(1, 2, 3) collect: [:x | x * 2] |> then: [:xs | xs size * 10]   // => 30
#(2, 4, 6) |> then: [:xs | xs inject: 0 into: [:a :b | a + b]] |> printString   // => "12"
```

It is an ordinary message, so it also works without `|>`. Put `|>` in front of
a `then:` that follows a keyword message: `xs inject: 0 into: [...] then: [...]`
is one `inject:into:then:` send. Unlike `ifNotNil:`, `then:` is not inlined by
the compiler, and it is not `sealed`. That has these consequences:

- **Types.** Its `aBlock` parameter is deliberately untyped, so a class with
  its own `then:` (a promise, a parser combinator's `then: next :: Parser`)
  overrides it without an override-compatibility warning. The type checker
  does not read that signature for a literal block: it types the block's
  parameter as the receiver's type and answers the block's result type, so a
  pipeline after `then:` keeps its types and completion.
- **A class's own `then:` wins.** A promise type that defines `then:` keeps
  its meaning.
- **Captured locals.** A block passed to `then:` that assigns a captured local
  is an escaping block ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md)), a
  compile error: "`t` is assigned in a block passed to `then:`, which is not a
  construct the compiler threads it through". Bind the result to a temp local
  instead (`total := 3 then: [:x | x + 1]`). Reading a captured local is fine.
- **Actors.** On an actor receiver `then:` is a synchronous call and the block
  runs in the **actor's** process, not the caller's. A block that sends back to
  the calling actor fails with `deadlock_detected` or a call timeout. A send to
  the block's argument (the actor itself) is a self-send in the actor's own
  process and answers. To run the block in the caller, as Elixir's `then`
  always does, bind the value to a temp local and use it directly.
- **Classes.** A class method runs in the caller, a constructor included
  ([ADR 0142](ADR/0142-class-process-owns-only-class-state.md),
  [ADR 0167](ADR/0167-remove-the-per-class-process.md)), and so does a block
  passed to it.
- **Proxies.** `TimeoutProxy` forwards `then:` to its target, so the target's
  own `then:` runs if it has one, and a block that sends back to the proxy
  from the target's process can deadlock or time out. A proxy that forwards
  through `doesNotUnderstand:args:` alone (such as the `TransparentProxy` example)
  answers `then:` itself, with the proxy as the block's argument, unless it
  forwards `then:` explicitly.

## Message Precedence (high to low)
1. Unary messages: `3 factorial`
2. Binary messages: `3 + 4` (with standard math precedence within binary)
3. Keyword messages: `dict at: #name`

Parentheses around a send's receiver or argument only group: when they are
redundant they mean nothing, so `(self) foo`, `(MyClass) + 1` and
`xs do: ([:x | t := t + x])` compile and run exactly like `self foo`,
`MyClass + 1` and `xs do: [:x | t := t + x]`: the compiled behaviour is the
same with or without them. Reflected method source
(`(MyClass >> #sel) source`) is the text as written and keeps them — a method
written `summed: a => (a * 2) + 1` reflects as exactly that — so the IDE method
editor shows what is on disk. Source files are never rewritten to drop them:
`beamtalk fmt`, and a workspace flush of a method edited in the REPL or IDE,
keep the parentheses as written.

The exception is `super`, which is not a value: it only names where a send's
method lookup starts, so it is valid only as the direct receiver of a message
(`super printString`, `super at: 1 put: x`, `(super printString) size`). Every
other use is a compile error inside a method body, instance or class side:
`(super) printString`, `x := super`, `^ super`, `super` as an argument or a
collection element, `super.count` (fields are read through `self`), and a
cascade on `super` (`super a; b`; send each message to `super` separately). To
use the receiver itself as a value, write `self`
([BT-4251](https://linear.app/beamtalk/issue/BT-4251),
[BT-4258](https://linear.app/beamtalk/issue/BT-4258)). A cast to `super`
(`super foo!`) is a compile error too: `super` runs the parent class's method
in the current process, synchronously, so there is no mailbox to post to. Send
it without `!`, or cast to `self` (`self foo!`)
([BT-4318](https://linear.app/beamtalk/issue/BT-4318)).

## Splitting a Message Send Across Lines

A newline acts as a statement separator (see "Core Syntax" above), so whether
a message send can be split across lines — receiver on one line, message on
the next — depends on whether the following line could validly begin a *new*
statement on its own:

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
// Keyword messages split fine: a bare keyword part (`inject:`) can never
// start a statement on its own, so it unambiguously continues the receiver
// above, no matter how it's indented.
result := #(1, 2, 3)
  inject: 0
  into: [:a :b | a + b]

// A unary selector chained after something else on the same line also
// splits fine, because only the *continuation* keyword moves to its own line:
result := "abc" asList
  collect: [:ch | ch uppercase]
```

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// A unary selector alone on its own line, immediately after its intended
// receiver, does NOT continue it — it parses as a new statement instead:
result := "abc"
  asList        // parsed as its own statement, not `"abc" asList`
```

This is intentional, not a bug: a bare identifier like `asList` is itself a
valid statement (e.g. a variable reference), so the parser cannot safely
rejoin it with the line above without risking silently swallowing a genuinely
separate statement that happens to start with a unary-looking name. Keyword
parts don't have this ambiguity — `bar:` alone can never be a complete
statement — which is why only keyword-message continuation is safe to infer
automatically.

**Keep a unary selector on the same line as its receiver.** If the identifier
that follows fails to resolve, the diagnostic hints at this — join the two
lines instead of chasing a phantom spelling mistake.

## Binary Operators

Binary operators follow standard math precedence (highest to lowest):

### Exponentiation (highest precedence)
- `**` - Power: `2 ** 10` → `1024` (right-associative)

### Multiplicative
- `*` - Multiplication: `3 * 4` → `12`
- `/` - Division: `10 / 2` → `5.0` (`/` always answers a Float)
- `%` - Modulo/Remainder of two Integers: `17 % 5` → `2`

### Additive
- `+` - Addition: `3 + 4` → `7`
- `-` - Subtraction: `10 - 3` → `7`
- `++` - Concatenation of two Strings or two Lists: `"Hello" ++ " World"` → `"Hello World"`; a class can define its own (see [Overloading `++`](#overloading-))

#### The type of a number operation

A declared return type cannot depend on the argument, so the type checker has one rule for a message between two numbers. `+ - *` compute their result from both operands, and `min:` / `max:` answer one of them:

| Operands | `+ - *` | `min:` `max:` |
|---|---|---|
| `Integer` and `Integer` | `Integer` | `Integer` |
| `Integer` and `Float` | `Float` | `Integer \| Float` |
| `Float` and `Float` | `Float` | `Float` |
| `Number` and `Float` | `Float` | `Number` |
| `Number` and `Integer` or `Number` | `Number` | `Number` |

So a method declared `-> Integer` may answer `3 max: 5` but not `3 + 2.5`, nor `3 + n` with `n :: Number`. `/` always answers a `Float` for an `Integer` or `Float` receiver. A `Character` counts as an `Integer`, and a union operand gives the union over its members.

- A `Dynamic` argument says nothing, so the send has its declared type: `3 + x` is an `Integer`, `3 max: x` a `Number`.
- An argument that is not a number makes `+ - * /` answer the declared type of its reflected method, described next. `min:` and `max:` keep their declared `Number`.
- A class that overrides one of these methods keeps the type it declares, when the receiver's static type is that class. A receiver known only as a `Number` is taken to be an `Integer` or a `Float`, so `n + 2.5` is a `Float` even if `n` holds a user subclass of `Number` at run time.

Every other number method has the type it declares. `**` and `raisedTo:` on an `Integer` stay `Number`, because `2 ** -1` is the `Float` `0.5`.

#### Number-on-the-left coercion (`plusFromNumber:` etc.)

`+ - * /` are receiver-dispatched messages, so a value type can overload them as the receiver — `aVector + 5` works because `Vector` defines `+`. That says nothing about `5 + aVector`: a numeric literal (or other statically-numeric receiver) on the **left**, with a non-numeric value type on the right. For that shape, Beamtalk dispatches to a **reflected method** on the right operand instead of crashing, named by a `<verb>FromNumber:` convention:

| Operator | Reflected method |
|---|---|
| `+` | `plusFromNumber:` |
| `-` | `minusFromNumber:` |
| `*` | `timesFromNumber:` |
| `/` | `divFromNumber:` |
| `<` | `lessThanFromNumber:` |
| `<=` | `lessOrEqualFromNumber:` |
| `>` | `greaterThanFromNumber:` |
| `>=` | `greaterOrEqualFromNumber:` |

The four comparison selectors follow the same convention with their own guidance (see [Comparison](#comparison) below). A value type opts in per operator by declaring the method it wants to support, alongside its ordinary receiver-dispatch operators:

```beamtalk
Value subclass: Vector
  field: components :: List = #()

  + other :: Number -> Vector => Vector components: (self.components collect: [:c | c + other])
  - other :: Number -> Vector => Vector components: (self.components collect: [:c | c - other])

  plusFromNumber:  n :: Number -> Vector => Vector components: (self.components collect: [:c | n + c])
  timesFromNumber: n :: Number -> Vector => Vector components: (self.components collect: [:c | n * c])
  minusFromNumber: n :: Number -> Vector => Vector components: (self.components collect: [:c | n - c])
```

```beamtalk
aVector := Vector components: #(1, 2, 3)
aVector + 5   // => Vector(components: #(6, 7, 8))  // receiver-dispatch `+`, unchanged
5 + aVector   // => Vector(components: #(6, 7, 8))  // dispatches to `aVector plusFromNumber: 5`
```

**Operand order matters — easy to get backwards for a non-commutative operator.** The reflected method's *receiver* (`self`) is the value that was on the **right** of the original expression; its *parameter* is the value that was on the **left**. `5 - aVector` sends `aVector minusFromNumber: 5`, computing `n - self` (`5` minus each component) — not `self - n`. `aVector - 5` (ordinary receiver-dispatch `-`, unchanged) computes the opposite: each component minus `5`. These are genuinely different computations, not the same subtraction read backwards:

```beamtalk
aVector := Vector components: #(1, 2, 3)
aVector - 5   // => Vector(components: #(-4, -3, -2))  // each component minus 5 (self - n)
5 - aVector   // => Vector(components: #(4, 3, 2))  // 5 minus each component (n - self)
```

**When an operator doesn't apply, implement it anyway — to reject with intent.** Not every reflected operator makes sense for every type: `5 / aVector` ("a number divided by a vector") rarely has an obvious meaning the way `5 * aVector` (scale) does, and a point-like type (e.g. `Temperature`) may sensibly support `+` but not `*`. Omitting the method leaves `does_not_understand` to fire on a selector — `divFromNumber:` — that the caller never typed, which is harder to connect back to their own `5 / aVector` than an ordinary DNU is. Implementing the method anyway, with a body that rejects explicitly, is better:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
divFromNumber: n :: Number -> Vector =>
  self error: "Cannot divide a number by a Vector — did you mean (aVector / n)?"
```

A type author who commits to number-on-the-left arithmetic at all typically implements all four reflected methods — some as real arithmetic, the rest as deliberate rejections — not a variable subset.

**Missing hook: `does_not_understand`, with a hint.** A type that implements no reflected method at all still fails safely — `5 + aThing` raises an ordinary `does_not_understand` rather than crashing with a raw BEAM `badarith`. Because `plusFromNumber:` is a selector *synthesized* by this mechanism rather than one the caller ever typed, the error carries an added hint naming the original operator:

```beamtalk
5 + "not a vector"
// => ERROR: String does not understand 'plusFromNumber:'
// => ERROR: '+' cannot combine a number with String — the right operand must be a number, or a value whose class implements 'plusFromNumber:'
```

This is receiver-dispatch's mirror image, not a new arithmetic mechanism: no `generality`/coercion tower, no `perform:`-based reflective retry — each reflected method is an ordinary, fully-typed method, so static typing (covariant-return refinement) and compile-time DNU checking work on it exactly as they do on `+`/`-`/`*`/`/` themselves. A type that never implements number-on-the-left arithmetic pays no cost for it: a statically-typed call site (`total + delta`, both operands' types known at compile time) compiles to the identical bare arithmetic instruction whether or not this mechanism exists. The comparison operators (`< > <= >=`) take the same convention, with their hooks above; see [Comparison](#comparison). See [ADR 0116](ADR/0116-number-on-the-left-arithmetic-coercion.md) for the full double-dispatch design, the rejected alternatives (a Smalltalk-style `generality` tower, `perform:`-based retry), and the zero-cost measurement for the statically-typed case.

#### Overloading `++`

`++` is a message to its receiver, like `+ - * /`. `String` and `List` define it (sealed, and compiled in place), and a class of your own can define it too, on the instance or the class side. The receiver decides at run time, so it does not matter whether its type is known. In a chain, the answer of each step is the receiver of the next:

```beamtalk
Value subclass: Route
  field: stops :: List = #()

  ++ stop -> Route => Route stops: (self.stops add: stop)
```

```beamtalk
aRoute := Route stops: #("Oslo")
aRoute ++ "Bergen" ++ "Voss"   // => Route(stops: #("Oslo", "Bergen", "Voss"))
"a" ++ "b" ++ "c"              // => "abc"
```

A receiver whose class has no `++` raises `does_not_understand`, with a hint on how to make text of it. That includes `nil`, a number, a `Symbol` and a raw `Binary`:

```beamtalk
nothing := nil
nothing ++ "x"   // => ERROR: UndefinedObject does not understand '++'
```

A `String` or `List` on the left takes only its own kind on the right: `"a" ++ aRoute` raises a `type_error`, and there is no reflected method for it.

#### Defining a selector the compiler compiles in place

The compiler compiles some messages in place for the built-in classes: `+ - * /`, `%`, `**`, `++`, the comparisons, `>>`, `ifTrue:`, `whileTrue:`, `repeat`, `value`, `do:`, `inject:into:` and the other collection messages. That is only a faster way to run the built-in method. It applies where the receiver's type is known or has been tested; any other receiver is sent the message, so a class may define these selectors like any other. The same holds for `->`, which no built-in class defines:

```beamtalk
Value subclass: Angle
  field: degrees :: Integer = 0

  % other :: Integer -> Angle => Angle degrees: self.degrees % other
  -> other -> List => #(self.degrees, other)
```

```beamtalk
anAngle := Angle degrees: 370
anAngle % 360         // => Angle(degrees: 10)
anAngle -> "north"    // => #(370, "north")
2.5 % 2               // => ERROR: Float does not understand '%'
```

The exceptions are the equality operators (a compile error to define, [see below](#equality-operators-cannot-be-overridden)), the `nil` tests (`isNil`, `notNil`, `ifNil:`, `ifNotNil:` and their two-armed forms), `class`, `perform:withArguments:timeout:`, and `self error:`: these are compiled in place for every receiver, and a class's own method is not called.

Two limits apply to a block literal passed to such a selector. It must take as many parameters as the built-in method gives it, whatever the receiver is: `r select: [1]` and `r inject: 0 into: [:x | x]` are compile errors. And a block that assigns a captured variable, passed to a collection message other than `do:`, raises `stateful_block_dispatch` if the receiver's class defines its own `inject:into:` or another of these messages.

### Comparison
- `<` - Less than: `3 < 5` → `true`
- `>` - Greater than: `5 > 3` → `true`
- `<=` - Less than or equal: `3 <= 3` → `true`
- `>=` - Greater than or equal: `5 >= 3` → `true`

Comparisons are messages sent to the **receiver**, which decides. `Integer`, `Float`, `Character`, `String` and `Symbol` define them (numbers numerically, characters by codepoint, strings and symbols by codepoint, lexicographically); a value type can define its own (`aMoney < bMoney` reaches `Money>><`). A receiver whose class defines no ordering raises `does_not_understand` — including the non-object primitives `nil`, `true`/`false`, lists and tuples, and a raw `Binary` (a bare BEAM binary; a `String` is the tagged string term at run time, so it reaches `String>><`, BT-5261):

```beamtalk
#apple < #banana   // => true
x := nil
x < 5              // => ERROR: UndefinedObject does not understand '<'
```

This holds however the receiver is typed: an untyped local or parameter, an `:: Integer | Nil` field that holds `nil`, or an `:: Integer` parameter or field that was handed a wrong value. A declared type is not enforced at run time (a `Dynamic` argument, an FFI result or a cast can violate it), and the BEAM's `<` is a total order that never raises, so trusting a declaration would answer `nil > 10` with `true`. Only a receiver whose kind the compiler *proves* (a literal, `self` in `Integer`/`Float`/`Character`/`String`) compiles to the bare comparison instruction. Every other receiver is checked at run time with one inline type test: a `:: Integer`-style or `:: String` parameter or field is tested for its declared kind, anything else for a number or character. A receiver that fails the test is sent the operator as a message, so it raises `does_not_understand` (or reaches its own overload). There is no "total order over every value" to fall back on.

`==`, `=:=`, `/=` and `=/=` are unaffected: Erlang equality never term-orders, so a wrong-kind value answers `false` (`true` for the inequalities), not a wrong ordering.

**A number on the left orders only against a number** (ADR 0116 addendum, BT-5176). When the receiver of `<`, `<=`, `>` or `>=` is a number (an `Integer`, a `Float`, or a `Character`, which is a codepoint) and the argument is not, the argument is sent a reflected hook, with the number as its parameter, the way `5 + aVector` sends `plusFromNumber:`:

| Expression | Sent to the right operand | The hook answers |
|---|---|---|
| `n < x`  | `x lessThanFromNumber: n`       | `n < x`  |
| `n <= x` | `x lessOrEqualFromNumber: n`    | `n <= x` |
| `n > x`  | `x greaterThanFromNumber: n`    | `n > x`  |
| `n >= x` | `x greaterOrEqualFromNumber: n` | `n >= x` |

This covers every send: an inlined `5 < x`, `perform:`, and the methods built on the four operators (`max:`, `min:`, `between:and:`). An argument whose class has no hook raises `does_not_understand` for the hook, with a hint naming the operator typed, instead of answering by the BEAM's term order (`3 <= nil` used to be `true`, `3 max: nil` used to be `nil`):

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
3 <= nil
// => ERROR: UndefinedObject does not understand 'lessOrEqualFromNumber:'
// => ERROR: '<=' cannot order a number against UndefinedObject — the right operand must be a number, or a value whose class implements 'lessOrEqualFromNumber:'

aMoney := (Money new) withCents: 500   // Money as defined below
499 < aMoney     // => true    (aMoney lessThanFromNumber: 499)
3 == nil         // => false  // equality stays total
nil < 3          // => ERROR: UndefinedObject does not understand '<'
```

`nil < 3` and `3 < nil` now fail the same way, so one `on: RuntimeError do:` handler covers both (and `3 + nil`).

Collection `max` / `min` follow the same rule: all numbers, all Strings or all Symbols compare natively, and any other mix is folded pairwise with the dispatched `>` / `<`, so `#(3, nil) max` raises as `3 max: nil` does. A value type that should compare with numbers implements the hooks:

```beamtalk
Value subclass: Money
  field: cents :: Integer = 0

  < other :: Money -> Boolean => self.cents < other cents   // aMoney < bMoney

  lessThanFromNumber:       n :: Number -> Boolean => n <  self.cents
  lessOrEqualFromNumber:    n :: Number -> Boolean => n <= self.cents
  greaterThanFromNumber:    n :: Number -> Boolean => n >  self.cents
  greaterOrEqualFromNumber: n :: Number -> Boolean => n >= self.cents
```

- **Write the body against the type's own state, never by flipping the operator on `self`.** `lessThanFromNumber: n => self > n` looks equivalent and is a trap: when the class takes `>` from `uses: Comparable`, that `>` starts with `self < n` and then sends `n < self`, which sends `lessThanFromNumber:` again. It never terminates if the class's `<` accepts a number; if `<` takes only its own kind, `self < n` fails first with a `does_not_understand` from `n cents`.
- **Implement all four or none.** `max:` needs `greaterThanFromNumber:`, `min:` needs `lessThanFromNumber:`, and `between:and:` needs the two inclusive ones. A type for which ordering against a number has no meaning implements none, and the hinted `does_not_understand` is the right error. (Unlike the arithmetic hooks, which are independent, the four orderings stand or fall together.)
- **`n` arrives unconverted**: an `Integer` or a `Float` (a `Character` on the left arrives as its codepoint). The BEAM has no NaN or infinite float, so the number side never brings an unordered value; a type that has one answers `false` from each hook.

Only an argument the compiler *proves* is a number (a number or character literal, `self` in `Integer`/`Float`/`Character`) skips the test; a declared argument (`n :: Integer`) is tested, since a declaration is not enforced at run time.

**A `String` or `Symbol` on the left orders only against its own kind** (BT-5213). Any other argument raises a `type_error` (`TypeError`) naming both classes. There is no hook to implement, unlike the number side, and a `Symbol` does not order against a `String` (or the reverse), although both have text:

<!-- btskip: does not run as written: Symbol>><: cannot order a Symbol against String -->
```beamtalk
"apple" < "banana"   // => true
#apple < #banana     // => true
"a" < 5
// => ERROR: String>><: cannot order a String against Integer
// => ERROR: '<' cannot order a String against Integer — the argument must be a String
#a <= nil
// => ERROR: Symbol>><=: cannot order a Symbol against UndefinedObject
// => ERROR: '<=' cannot order a Symbol against UndefinedObject — the argument must be a Symbol
#a < "a"             // => ERROR: TypeError (convert first: #a asString < "a")
```

This covers every send, inlined or dynamic (`perform:`). A `Character` argument is named `Integer` in the error, since a `Character` is a codepoint integer at run time. Only a `String` argument the compiler proves (a `String` literal, `self` in `String`) skips the test. Default `sort` (List and Array) follows the same rule as `max`/`min`: a list of only numbers, only Strings or only Symbols sorts natively, and anything else is sorted by sending `<`, so a user type's `<` is honoured and `#(3, nil) sort` raises (BT-5732). A list of Lists, Tuples or Booleans raises too, since they have no `<`: sort those with `sort:` and a block (`pairs sort: [:a :b | a first <= b first]`). `sort:` with a block orders by the block alone. `Dictionary` and `Set` promise no order at all: sort their keys or elements first. The compiler warns when it can see a mismatch (the argument's static type is known and is not the receiver's kind, e.g. `5 < nil`, `#a < 5`); an untyped or generic argument stays silent. The warning is stricter than the run-time rule for `Character`: `$a < 1` is warned about, but at run time it orders the codepoint numerically.

#### Arithmetic and comparison on fields: annotate numeric state

Arithmetic and comparison operators are messages, so `self.count + 1` must
dispatch to the object's `+` when `count` holds a `Point` or `Money`. The
compiler emits the bare Erlang arithmetic instruction only when it *knows* the
operand is a primitive; otherwise it adds a runtime type test that sends the
message to objects. For a field, "knows" means the declared type: a field
annotated `:: Integer`, `:: Float` or `:: Number` takes the bare fast path for
arithmetic. A comparison is bare only on a receiver the compiler *proves* (a
literal, `self` in a builtin class); on a field declared `:: Integer`,
`:: Float`, `:: Number`, `:: Character` or `:: String` it gets one inline test
for the declared kind, because a declaration is not enforced at run time
(BT-4823; see Comparison above). A union with `Nil` (`:: Integer | Nil`) stays
bare for arithmetic only; its comparisons get the general runtime test so a
`nil` raises instead of term-ordering. An **untyped** field always gets the runtime test,
whatever its default, because writers outside the class can store any object in
it (BT-3925):

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Actor subclass: Counter
  state: count = 0                       // untyped: guarded
  increment => self.count := self.count + 1

c := Counter spawnWith: #{#count => aPoint}
c increment                              // sends Point>>+, no badarith

Actor subclass: FastCounter
  state: count :: Integer = 0            // annotated: bare arithmetic
  increment => self.count := self.count + 1
```

The test is cheap (the BT-3925 counter benchmark measured no slowdown, see
`docs/development/benchmarks.md`), but annotating numeric state with
`:: Integer` is the documented way to get the bare instruction.

### Equality (lowest of the arithmetic/comparison operators; `>>` and `->` bind looser still)
- `=:=` - Strict equality (Erlang `=:=`): `5 =:= 5` → `true`
- `==` - Loose equality (Erlang `==`): `5 == 5.0` → `true`
- `/=` - Loose inequality (Erlang `/=`): `5 /= 6` → `true`
- `=/=` - Strict inequality (Erlang `=/=`): `5 =/= 6` → `true`

Note: bare `=` is **not** a valid Beamtalk operator — it has no entry in the parser's precedence table, so `x = y` fails to parse. Use `=:=` for strict equality or `==` for loose (numeric-coercing) equality.

#### Equality operators cannot be overridden

Unlike the arithmetic (`+ - * / % **`), concatenation (`++`) and ordering (`< > <= >=`) operators, which are dispatched as messages so a value type can overload them, all four equality operators are lowered directly to the corresponding Erlang BIF at codegen time (ADR 0002). There is no method lookup, so a class-level `=:=` / `=/=` / `==` / `/=` method could never be called. **Declaring one is a compile error** (BT-2997). A *dynamic* send — `x perform: #'==' withArguments: #(y)`, `x respondsTo: #'=='` — works on every receiver (integers, pids, references, value objects, actors): it reaches `ProtoObject`'s declarations, whose bodies are the same BIFs (BT-3919).

<!-- btskip: does not run as written: '=:=' cannot be overridden — this method can never be called. Per ADR  -->
```beamtalk
Value subclass: Money
  field: cents :: Integer = 0
  =:= other :: Money -> Boolean => self.cents =:= other cents
  // error: `=:=` cannot be overridden — this method can never be called
```

Use **`equals:`** instead. It is declared on `Object`, defaults to `=:=`, and is an ordinary message send, so overriding it works:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Fractions stored unnormalised: 1/2 and 2/4 are different terms…
half := Fraction numer: 1 denom: 2
twoQuarters := Fraction numer: 2 denom: 4

half =:= twoQuarters      // => false  (structural — compares representation)
half equals: twoQuarters  // => true   (dispatches to Fraction>>equals:)
```

This is a deliberate limit, not a gap to be closed. The keyed containers decide identity inside the VM, below anything the language can dispatch — `Dictionary` by Erlang map keys, `Set` by a comparison with `=:=` in the runtime — as do `lists:member/2`, `ets`, and receive-pattern matching. An override the compiler honoured would still be invisible to all of them, so `a =:= b` could report `true` while a `Set` holding both still reported size 2. A class that needs content-based membership must normalise its representation rather than redefine the operator.

Both containers use `=:=` for identity, so they agree with each other and with `List>>includes:` — `Set new add: 1 |> add: 1.0` holds two elements, matching a `Dictionary` keyed on `1` and `1.0`. What they cannot do is consult a user-defined `equals:`.

#### `hash` cannot be defined

For the same reason, **declaring `hash` is a compile error**, on either side of a class, in a `>>` method or extension, in a protocol, and in a `ClassBuilder` (which refuses it at `register`). `x hash` is compiled to Erlang's `phash2` of the value, and `Set`, `Dictionary` and `List>>unique` never ask an object for one. `Object>>hash` is `sealed`, and `x perform: #hash` answers the same as `x hash`. A class that wants a key of its own gives the method another name, such as `cacheKey`, or stores its data in one normal form. A class compiled before this rule still loads. A value class compiled that way still runs its own `hash` for `perform: #hash` until it is recompiled.

Several selectors are compiled inline, so a direct send never asks an actor: `yourself`, `class`, `hash`, `isNil`, `notNil`, `ifNil:`, `respondsTo:`, `=:=`, `=/=`, `==` and `/=`. Sent to an actor through `perform:`, they are answered the same way, from the reference you hold. This works for a stopped or unreachable actor too.

So a class can't define one of them either, nor `ifNotNil:`, `ifNil:ifNotNil:` or `ifNotNil:ifNil:`: the method would only be reached by `perform:`. It is a compile error in the same places as `hash`, and so is a field of a value class that would get such a getter (`field: class`) or constructor (`field: ifNil`). A protocol may still *require* one. A proxy is no exception: `aProxy class` answers the proxy's own class. Give the method its own name, such as `targetClass`.

No other instance method name is taken by the compiler. A method or field may be called `new`, `module_info` or `class_total`: it is an ordinary message to an instance, and has nothing to do with `new` sent to the class. To make instances your own way, define a class method with a name of its own, such as `class withDefaults => self new: #{…}`.

<!-- btskip: does not run as written: `hash` cannot be defined -->
```beamtalk
Value subclass: Money
  field: cents :: Integer = 0
  hash -> Integer => self.cents
  // error: `hash` cannot be defined
```

#### What honours `equals:`

| | Compares with |
|---|---|
| `includes:` on `Collection`, `List`, `Array`, `Dictionary` (searches values); `List>>indexOf:`; `TestCase>>assert:equals:` | `equals:` |
| `Set` elements, `Dictionary` *keys*, `List>>unique`, `List>>withoutDuplicatesBy:` keys | `=:=` |

The line is searching versus keying: a linear search can afford to ask each element, while membership in a keyed container — or deduplication — needs an order or a hash that a user-defined `equals:` cannot supply. This is the same constraint Java's `equals`/`hashCode` contract expresses.

An `equals:` override must agree with `=:=` wherever `=:=` holds: it may only make *more* values equal, never fewer. The searches rely on that to try raw equality first and dispatch only on a miss, and so does an `equals:` send to a primitive receiver (`Integer`, `Binary`, `String`, `Symbol`, …): a raw hit answers `true` without dispatch, and a raw miss answers `false` without dispatch unless the receiver's class chain overrides `equals:`.

Where the two notions of equality are genuinely different questions, prefer a domain-specific name to overriding `equals:` — `DateTime` keeps `equals:` structural and offers `sameInstant:` for instant-based comparison.

### Short-circuit boolean operators (`and:`/`or:`)

`and` and `or` are **not** binary operators. They are keyword messages that take blocks for short-circuit evaluation:
<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Short-circuit AND - second block only evaluated if first is true
result := condition and: [self expensiveCheck]

// Short-circuit OR - second block only evaluated if first is false  
result := condition or: [self fallbackValue]
```
