<!-- btfixture: learning/fixtures/point.bt -->

# Messages and Operators

Part of the [language guide](beamtalk-language-features.md): sending messages, cascades, pipelines, precedence and operators.

| You want | Write |
|---|---|
| to send a message | `list size`, `3 + 4`, `dict at: #name put: "Ada"` |
| to send the next message to the **result** | `p withX: 5 \|> withY: 10` |
| to send several messages to the **same** object | `Transcript show: "a"; cr` |
| the value as an argument, in the middle of a pipeline | `\|> then: [:x \| Report on: x]` |
| to send to an actor and not wait | `counter increment!`, see [Actors](guide-actors.md#sending-without-waiting) |
| to compare | `=:=` strict, `==` with `5 == 5.0` true, `equals:` where a class decides |
| `+`, `<` or `++` for your own class | [define it as a method](#operators-for-your-own-class) |

**On this page:** [Message Sends](#message-sends) · [Cascades](#cascades) · [Pipelines](#pipelines) · [Operators](#operators) · [Comparison](#comparison) · [Equality](#equality) · [Operators for Your Own Class](#operators-for-your-own-class) · [Names That a Class Can't Define](#names-that-a-class-cant-define)

## Message Sends

```beamtalk
#(1, 2, 3) size                         // => 3  // unary
2 + 3 * 4                               // => 14  // binary
#{#name => "Ada"} at: #name             // => "Ada"  // keyword
#(3, 1, 2) sort first + 1 max: 5        // => 5  // (((...) sort first) + 1) max: 5
```

### Precedence

From high to low:

1. Unary messages: `3 factorial`
2. Binary messages: `3 + 4`, among them by [the usual rules of arithmetic](#operators)
3. Keyword messages: `dict at: #name`
4. `;` and `|>`

### Parentheses and super

- **Parentheses only group.** Where they aren't needed they change nothing: `(self) foo` is `self foo`. `beamtalk fmt`, a workspace flush and reflected source (`(MyClass >> #sel) source`) keep them as written.
- **`super` is no value.** It says where the lookup starts, so it can only be the receiver of a message: `super printString`, `(super printString) size`. `(super) printString`, `x := super`, `^ super`, `super` as an argument or element, `super.count`, a cascade on `super` and a cast `super foo!` are compile errors. For the object itself write `self`.

### Splitting Across Lines

A new line ends a statement, unless the next line can only be a continuation. A line that starts with a keyword (`inject:`), or with `|>`, continues the line above:

```beamtalk
Object subclass: Lines
  class total =>
    result := #(1, 2, 3)
      inject: 0
      into: [:a :b | a + b]
    result

  class letters =>
    "abc" asList
      collect: [:ch | ch uppercase]

Lines total         // => 6
```

**Keep a unary message on the line of its receiver.** A name alone on a line is a statement of its own, whatever its indentation, so this doesn't send `asList`:

```text
result := "abc"
  asList        // a statement of its own: a variable `asList`
```

If the name is unknown, the error hints at it. Join the two lines.

At the REPL a line that is complete runs at once. [Layout and the REPL](#layout-and-the-repl) says how to go on.

## Cascades

A cascade sends every message to the **same receiver** and answers the result of the last one:

```beamtalk
Transcript show: "Hello"; cr; show: "World"
// the same as:  Transcript show: "Hello".  Transcript cr.  Transcript show: "World"
```

- It is for objects that change or act in place: an actor, a `ClassBuilder`, an `Ets` table, `Transcript`. The receiver may be anything, also a class or a `Dynamic` value.
- Each part after a `;` is one message. `x foo; size reversed` is a parse error: write `(x size) reversed`, or start a new statement.

### Lost Updates

**A cascade on a value drops every update but the last.** `with*:`, `Dictionary at:put:` or `Integer max:` answer a new value and leave the receiver as it is, and the next message goes to the receiver:

```beamtalk
p := Point x: 1 y: 2
p withX: 5; withY: 10      // => Point(1, 10)  // the result of withX: is lost
p withX: 5 |> withY: 10    // => Point(5, 10)  // a pipeline keeps it
```

Two warnings find lost updates:

| Warning | For |
|---|---|
| `cascade-drops-update` | a message in a cascade, before the last one |
| `discarded-update` | a statement whose result nobody uses, such as `p withX: 5` on its own line. In a pipeline, the last stage |

Both say "the result of `withX:` is discarded" and suggest the fix: a pipeline, the nested form, or `p := p withX: …`.

- **When they warn:** the static type of the receiver is a value class, and the method is declared to answer `Self` or the class that defines it. Type arguments don't matter.
- **When they are silent:** for `Dynamic` and union types, actors, `Object` instances, methods that answer another type (`size`, `printString`) or come from `Object` (`yourself`, `show:`), and for REPL variables, which have no static type.
- The last statement of a method or block is its value, and is never reported.
- `discarded-update` is also silent for
  - a method that answers its own receiver on every path, as a check does that raises or ends in `self`, unless a subclass overrides it with one that answers something else;
  - an operator, `min:` or `max:` on a number, if it may run the method of a user's class: the receiver is a `Number`, or the argument isn't known to be a built-in number;
  - `n + 1` on plain operands, which the lint `effect_free` reports instead.
- **To drop a result on purpose,** write `_ := p withX: 3`. For a cascade that is meant, use `@expect cascade_drops_update` (`@expect discarded_update` for the other):

```beamtalk
Object subclass: Fan
  class last =>
    @expect cascade_drops_update
    0 max: 1; max: 2

Fan last     // => 2
```

For a whole package, set `cascade-drops-update = "off"` or `discarded-update = "off"` under `[diagnostics]` in `beamtalk.toml`.

## Pipelines

`|>` sends each message to the **previous result**: `a m1 |> m2 |> m3` is exactly `((a m1) m2) m3`, for any receiver.

```beamtalk
p := Point x: 1 y: 2
p withX: 5 |> withY: 10            // => Point(5, 10)

#(1, 2, 3, 4) select: [:x | x isEven]
  |> collect: [:x | x * 10]
  |> inject: 0 into: [:sum :x | sum + x]   // => 60

#{#b => 2, #a => 1} |> keys sort |> at: 1   // => #a
```

### Stages

Each stage, up to the next `|>` or the end, means what the same text means with the previous value in front of it. So it may be several messages, unlike a cascade part:

| Stage | Means |
|---|---|
| `x \|> keys sort` | `(x keys) sort` |
| `x \|> sort at: 1` | `(x sort) at: 1` |
| `x \|> size + 1` | `(x size) + 1` |
| `x \|> inject: 0 into: [...]` | `x inject: 0 into: [...]` |

A message that the previous result doesn't understand raises `does_not_understand`, and the type checker reports it at that stage. `beamtalk fmt` and reflected source keep the `|>`.

### Where a Pipeline Is Allowed

Wherever a keyword message can stand: a statement, an assigned value, a `^` value, in parentheses and blocks, in an interpolation (`"total: {orders |> size}"`), in a `match:` arm, and as a map value or an element of a list, array or tuple. As a **keyword argument** or a **map key** it needs parentheses:

```beamtalk
d := #{#k => 1}
d at: #k put: (p withX: 3 |> withY: 4)   // => #{#k => Point(3, 4)}
d at: #k put: p |> size                  // => 1  // size goes to the result of at:put:
```

### Errors

| Code | What to write |
|---|---|
| `p withX: 5 \|> withY: 10; withZ: 3` | `;` and `\|>` don't mix: `(p withX: 5 \|> withY: 10) withZ: 3; …`, or keep the pipeline in a local |
| `d at: #k \|> + 1` | a stage can't start with a binary message (`+`, `->`, `>>`): `(d at: #k) + 1`. `\|> size + 1` is fine |
| `p withX: 5 \|> 10` | a stage is a message, not a function or a value |
| `p withX: 5 \|> withY: 10!` | a pipeline can't end in a cast: keep the result in a local and cast to that |
| `x := 1. \|> negated` | a statement can't start with `\|>` |

`|>` can't be defined as a method. `| >` with a space is a `|` and the operator `>`.

### Layout and the REPL

In a file, a line that starts with `|>` continues the expression above. The REPL runs the line above as soon as you press Enter, so there end each line with `|>`, or put the whole pipeline in parentheses:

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

### For Elixir and Gleam Users

The value on the left becomes the **receiver** of the message, where Elixir and Gleam make it the first argument of a function. The class of the value decides which method runs, so there is no module name (each row is one stage):

| Elixir | Gleam | Beamtalk |
|---|---|---|
| `orders \|> Enum.filter(&paid?/1)` | `orders \|> list.filter(is_paid)` | `orders select: [:o \| o isPaid]` |
| `\|> Enum.map(& &1.amount)` | `\|> list.map(fn(o) { o.amount })` | `\|> collect: [:o \| o amount]` |
| `\|> Enum.sum()` | `\|> int.sum` | `\|> sum` |
| `\|> Map.put(:a, 1)` | `\|> dict.insert("a", 1)` | `\|> at: #a put: 1` |

The first message needs no `|>`. There is no `&` or `_` to put the value elsewhere: use `then:`, a local, or the nested form.

### then:

`then: aBlock` answers `aBlock value: self`, so the value can be an argument:

```beamtalk
3 then: [:x | x * x]                                     // => 9
#(1, 2, 3) collect: [:x | x * 2] |> then: [:xs | xs size * 10]   // => 30
#(2, 4, 6) |> then: [:xs | xs inject: 0 into: [:a :b | a + b]] |> printString   // => "12"
```

- After a keyword message it needs the `|>`: `xs inject: 0 into: [...] then: [...]` is one message `inject:into:then:`.
- The type checker knows the type of the block's parameter and result, so types and completion go on after it.
- A class may define its own `then:`, as a promise does. That one wins.
- The block can read a captured local, but assigning one is a compile error. Assign the result: `total := 3 then: [:x | x + 1]`.
- **On an actor** it is a synchronous call, and the block runs in the **actor's** process. A block that sends to the calling actor fails with `deadlock_detected` or a timeout; a send to the block's argument, the actor itself, works. To run code in the caller, put the actor in a local.
- **On a class** the block runs in the caller.
- **On a proxy:** `TimeoutProxy` forwards `then:` to its target, so a block that sends to the proxy can deadlock or time out. A proxy that forwards only through `doesNotUnderstand:args:` answers `then:` itself, with the proxy as the argument.

## Operators

From the highest precedence to the lowest. Operators on one line group from the left, except `**`, which groups from the right:

| Operator | Meaning | Example |
|---|---|---|
| `**` | power | `2 ** 10` is `1024` |
| `*` `/` `%` | times, divided by, remainder of two Integers | `10 / 2` is `5.0`: `/` always answers a Float. `17 % 5` is `2` |
| `+` `-` `++` | plus, minus, joining of two Strings or two Lists | `"ab" ++ "c"` is `"abc"` |
| `<` `>` `<=` `>=` | [order](#comparison) | `3 < 5` is `true` |
| `=:=` `=/=` | [strictly equal, not equal](#equality) | `5 =:= 5.0` is `false` |
| `==` `/=` | equal, not equal, comparing numbers by value | `5 == 5.0` is `true` |
| `>>` | the method of a class | `Counter >> #increment` |
| `->` | none built in, free for [your own class](#operators-for-your-own-class) | |

The four equality operators have the same precedence. `=` alone is no operator: `x = y` is a parse error.

### and: and or:

`and:` and `or:` are keyword messages with a block, which runs only if it is needed:

```beamtalk
x := 5
(x > 3) and: [x < 10]     // => true
(x > 3) or: [1 / 0]       // => true  // the block doesn't run
```

### The Type of a Number Operation

What the type checker says about a message between two numbers:

| Operands | `+ - *` | `min:` `max:` |
|---|---|---|
| `Integer` and `Integer` | `Integer` | `Integer` |
| `Integer` and `Float` | `Float` | `Integer \| Float` |
| `Float` and `Float` | `Float` | `Float` |
| `Number` and `Float` | `Float` | `Number` |
| `Number` and `Integer` or `Number` | `Number` | `Number` |

So a method declared `-> Integer` may answer `3 max: 5`, but not `3 + 2.5`, nor `3 + n` with `n :: Number`.

- `/` on an `Integer` or `Float` is a `Float`. `**` and `raisedTo:` on an `Integer` are a `Number`, because `2 ** -1` is `0.5`. Other methods have the type they declare.
- A `Character` counts as an `Integer`. A union gives the union over its members.
- With a `Dynamic` argument, `3 + x` is an `Integer` and `3 max: x` a `Number`.
- With an argument that is no number, `+ - * /` have the declared type of its [`FromNumber:` method](#a-number-on-the-left), and `min:`, `max:` stay `Number`.
- If the static type of the receiver is a class that overrides the method, its declared type counts. A receiver known only as `Number` is taken for an `Integer` or `Float`, also if it holds an instance of your own subclass at run time.

### Numbers in Fields

Annotate a field that holds numbers: `state: count :: Integer = 0`. Arithmetic on it is then compiled directly.

- **The annotation is a promise, not a check.** If the field holds something else, `self.count + 1` raises "an operand of '+' is …, not a number", even for an object that has its own `+`. That holds for `:: Float`, `:: Number` and `:: Integer | Nil` too.
- A field without an annotation may hold any object: `self.count + 1` then sends `+` to it, whatever its default value is. The test for that costs little.
- Comparisons are always checked, annotated or not.

## Comparison

`<`, `>`, `<=` and `>=` are messages, and the receiver decides. Numbers order by size, characters by codepoint, strings and symbols by codepoint from left to right.

```beamtalk
3 < 5                // => true
"apple" < "banana"   // => true
#apple < #banana     // => true
nil < 5              // => ERROR: nil has no `<`
3 <= nil             // => ERROR: nil has no `lessOrEqualFromNumber:`
3 == nil             // => false  // equality works between all objects
"a" < 5              // => ERROR: cannot order a String against Integer
```

| Receiver | May be compared with | Otherwise |
|---|---|---|
| a number or character | a number or character, or an object with [the `FromNumber:` methods](#a-number-on-the-left) | `does_not_understand`, with a hint that names the operator |
| a String | a String | `type_error` |
| a Symbol | a Symbol, not a String: `#a asString < "a"` | `type_error` |
| `nil`, a Boolean, a list, a tuple, a raw `Binary`, any class without `<` | nothing | `does_not_understand` |

- There is no order over all values, unlike in Erlang. A wrong value raises whatever type was declared for it, and with `perform:`, `max:`, `min:` and `between:and:` too. One `on: RuntimeError do:` catches `nil < 3`, `3 < nil` and `3 + nil`.
- **`max`, `min` and `sort`** of a collection follow the same rules: `#(3, nil) max` and `#(3, nil) sort` raise, and a class's own `<` and `>` are used. Lists, tuples and Booleans have no `<`, so give a block: `pairs sort: [:a :b | a first <= b first]`. With a block only the block counts.
- `Dictionary` and `Set` have no order at all. Sort their keys or elements first.
- The compiler warns if it sees a mismatch (`5 < nil`, `#a < 5`), and is silent about untyped arguments. It also warns about `$a < 1`, which works at run time.
- Errors name a `Character` as `Integer`, since it is a codepoint.

## Equality

| | Compares | |
|---|---|---|
| `=:=`, `=/=` | strictly: same kind, same content | `5 =:= 5.0` is `false` |
| `==`, `/=` | the same, but numbers by value | `5 == 5.0` is `true` |
| `equals:` | as the class says; by default like `=:=` | your own rule |

### equals:

If equal things can have different fields, override `equals:`

```beamtalk
Value subclass: Fraction
  field: numer :: Integer = 0
  field: denom :: Integer = 1

  equals: other :: Object -> Boolean =>
    (other isKindOf: Fraction) and: [self.numer * other denom =:= (self.denom * other numer)]

half := Fraction numer: 1 denom: 2
twoQuarters := Fraction numer: 2 denom: 4
half =:= twoQuarters                         // => false
half equals: twoQuarters                     // => true
#(half) includes: twoQuarters                // => true
#(half, twoQuarters) asSet size              // => 2
```

| Uses `equals:` | Uses `=:=` |
|---|---|
| `includes:` on `Collection`, `List`, `Array`, `Dictionary` (searches the values) | the elements of a `Set` |
| `List>>indexOf:` | the keys of a `Dictionary` |
| `TestCase>>assert:equals:` | `List>>unique`, the keys of `List>>withoutDuplicatesBy:` |

- **It may only make more values equal, never fewer.** The searches try `=:=` first, and so does `equals:` on an Integer, String, Symbol or other built-in receiver.
- For content-based membership in a `Set` or `Dictionary`, store the data in one normal form.
- If it is another question than equality, use another name. `DateTime` keeps `equals:` and has `sameInstant:`.
- `1` and `1.0` are two elements of a `Set`, and two keys of a `Dictionary`.

### Equality Operators Cannot Be Overridden

A method named `=:=`, `=/=`, `==` or `/=` is a compile error: these are compiled directly and never look for a method. The same reason, that sets and dictionaries compare inside the VM, holds for [`hash`](#names-that-a-class-cant-define). `perform: #'=='` and `respondsTo: #'=='` work on every receiver.

## Operators for Your Own Class

All other operators are ordinary messages. Define them as methods, on the instance or the class side:

```beamtalk
Value subclass: Route
  field: stops :: List = #()

  ++ stop -> Route => Route stops: (self.stops add: stop)

Value subclass: Angle
  field: degrees :: Integer = 0

  % other :: Integer -> Angle => Angle degrees: self.degrees % other
  -> other -> List => #(self.degrees, other)

aRoute := Route stops: #("Oslo")
aRoute ++ "Bergen" ++ "Voss"   // => Route(stops: #("Oslo", "Bergen", "Voss"))
(Angle degrees: 370) % 360     // => Angle(degrees: 10)
(Angle degrees: 370) -> "north"    // => #(370, "north")
2.5 % 2                        // => ERROR: Float has no `%`
nil ++ "x"                     // => ERROR: nil has no `++`
```

- The receiver decides at run time, whether its type is known or not. In a chain, each answer is the receiver of the next message.
- `"a" ++ aRoute` raises a `type_error`: a String or List on the left takes only its own kind. For other objects (`nil`, a number, a Symbol, a raw `Binary`) the error hints at how to make text of it.
- **The same goes for other built-in messages:** `ifTrue:`, `whileTrue:`, `repeat`, `value`, `do:`, `inject:into:`, `select:` and so on may be methods of your class. A block literal must still take as many parameters as the built-in method gives it, or it is a compile error (`r select: [1]`). A block that assigns a captured variable raises `stateful_block_dispatch` if it is passed to such a message, other than `do:`, and the receiver's class defines its own.

### A Number on the Left

`aVector + 5` runs the `+` of the vector. For `5 + aVector`, the number sends a message to the operand on the **right**:

| Expression | Is sent as | | Expression | Is sent as |
|---|---|---|---|---|
| `n + x` | `x plusFromNumber: n` | | `n < x` | `x lessThanFromNumber: n` |
| `n - x` | `x minusFromNumber: n` | | `n <= x` | `x lessOrEqualFromNumber: n` |
| `n * x` | `x timesFromNumber: n` | | `n > x` | `x greaterThanFromNumber: n` |
| `n / x` | `x divFromNumber: n` | | `n >= x` | `x greaterOrEqualFromNumber: n` |

```beamtalk
Value subclass: Vector
  field: components :: List(Number) = #()

  + other :: Number -> Vector => Vector components: (self.components collect: [:c | c + other])
  - other :: Number -> Vector => Vector components: (self.components collect: [:c | c - other])

  plusFromNumber: n :: Number -> Vector =>
    Vector components: (self.components collect: [:c | n + c])
  timesFromNumber: n :: Number -> Vector =>
    Vector components: (self.components collect: [:c | n * c])
  minusFromNumber: n :: Number -> Vector =>
    Vector components: (self.components collect: [:c | n - c])
  divFromNumber: _n :: Number -> Vector =>
    self error: "Cannot divide a number by a Vector"

aVector := Vector components: #(1, 2, 3)
aVector + 5   // => Vector(components: #(6, 7, 8))
5 + aVector   // => Vector(components: #(6, 7, 8))
aVector - 5   // => Vector(components: #(-4, -3, -2))
5 - aVector   // => Vector(components: #(4, 3, 2))
5 / aVector   // => ERROR: Cannot divide a number by a Vector
5 + "text"    // => ERROR: String has no `plusFromNumber:`
```

- **Mind the order.** `self` is the right operand and `n` the left one: `minusFromNumber: n` computes `n - self`.
- **Reject on purpose what makes no sense,** with a method that raises a clear error, as `divFromNumber:` does. Without the method, the caller gets `does_not_understand` for a message they never wrote, with a hint that names the operator.
- `n` is an `Integer` or a `Float`; a `Character` comes as its codepoint.

**To order against numbers,** define the four comparison methods:

```beamtalk
Value subclass: Money
  field: cents :: Integer = 0

  < other :: Money -> Boolean => self.cents < other cents

  lessThanFromNumber:       n :: Number -> Boolean => n <  self.cents
  lessOrEqualFromNumber:    n :: Number -> Boolean => n <= self.cents
  greaterThanFromNumber:    n :: Number -> Boolean => n >  self.cents
  greaterOrEqualFromNumber: n :: Number -> Boolean => n >= self.cents

499 < (Money cents: 500)                  // => true
(Money cents: 1) < (Money cents: 2)       // => true
```

- **All four or none.** `max:` needs `greaterThanFromNumber:`, `min:` needs `lessThanFromNumber:`, and `between:and:` the two inclusive ones. If an order against numbers has no meaning, define none.
- **Compare with the fields of the object, never with `self`.** `lessThanFromNumber: n => self > n` can call itself forever, for example if `>` comes from `uses: Comparable`.
- A class with a value that has no order, like a "not a number", answers `false` from each.

## Names That a Class Can't Define

The compiler answers some messages itself, without asking the object. A method with such a name is a compile error, on the instance and the class side, in a `>>` method, a protocol and a `ClassBuilder` (at `register`):

- `hash`, `class`, `yourself`, `respondsTo:`;
- `isNil`, `notNil`, `ifNil:`, `ifNotNil:`, `ifNil:ifNotNil:`, `ifNotNil:ifNil:`;
- `=:=`, `=/=`, `==`, `/=`;
- `error:`, on the instance side only: `x error: "a"` and `self error: "a"` always raise. A class may define a [class-side `error:`](guide-classes-and-values.md#error-on-a-class), and a Value may have a field `error`.

What follows from that:

- **A field of a Value** can't have a name that would make such a method: `field: class` (its getter), `field: ifNil` (its constructor).
- A protocol may *require* such a method, but not provide it.
- **Use another name:** `fail:` for an `error:` of your own, `cacheKey` for a key of your own, `targetClass` for the class behind a proxy. `aProxy class` is the class of the proxy.
- **Sent to an actor,** `yourself`, `class`, `hash`, `isNil`, `notNil`, `ifNil:`, `respondsTo:` and the equality operators are answered from the reference you hold, also with `perform:`. So they work for an actor that has stopped or can't be reached.
- A class compiled before `hash` was forbidden still loads, and answers `perform: #hash` with its own method until it is compiled again.

You may define `perform:withArguments:timeout:`, but an ordinary send doesn't run your method. Only `perform:` reaches it.

Every other name is free, also `new`, `module_info` or `class_total`: as an instance method, `new` has nothing to do with `new` of the class.
