# Beamtalk Syntax Rationale

**Status:** Complete — Syntax design decisions finalized. Updated 2026-07-16 to reflect ADR 0041 (universal block mutations), ADR 0036 (metaclass tower), ADR 0059 (supervision), REPL inline class support, ADR 0108 (named type alias `type Name = ...` declarations), and ADR 0164 (alias parameters and recursive aliases).

> **tl;dr** — Beamtalk is Smalltalk-**like**, not Smalltalk-**compatible**. We use Smalltalk's message-passing syntax with modern pragmatic improvements: `//` comments, standard math precedence, optional statement terminators, field access, and string interpolation. This makes Beamtalk familiar to Smalltalkers while removing friction for modern developers.

This document explains the syntax choices for Beamtalk: why we keep certain Smalltalk conventions and why we diverge from others. For the formal architectural decision record with steelman analysis and consequences, see [ADR 0039](ADR/0039-syntax-pragmatism-vs-smalltalk.md).

See [beamtalk-language-features.md](beamtalk-language-features.md) for the complete syntax specification.

---

## Design Goal

**Keep the soul of Smalltalk, remove the friction.**

Smalltalk's message-passing syntax is its core innovation — code reads like English, with named parameters built into the language. We preserve this. But some historical choices create unnecessary friction for developers in 2026. We fix those.

**Result:** Beamtalk is Smalltalk-**inspired**, not Smalltalk-**compatible**. If you need full Smalltalk-80 semantics, use Pharo or Squeak. If you want Smalltalk's elegance on BEAM with modern ergonomics, use Beamtalk.

---

## What We Keep (And Why)

### Keyword Messages

```
array at: 1 put: "hello"
agent query: question context: history
```

**Why keep:** This IS the feature. Keyword messages are:
- Self-documenting: parameter names are part of the syntax
- Readable: flows like natural language
- Unique: no other mainstream language has this

Throwing this away gives you "another Ruby" with no differentiation.

### Blocks (Closures)

```
[:x :y | x + y]
[self doSomething]
[:item | item > 0]
```

**Why keep:** Concise, elegant, instantly recognizable. The `[:args | body]` syntax is beloved by Smalltalkers and compact enough to use inline.

### Cascades

```
Transcript show: "Hello"; cr; show: "World"
builder add: item1; add: item2; add: item3; build
```

**Why keep:** Powerful for builder patterns and fluent APIs. Send multiple messages to the same receiver without repeating it. Worth learning.

`;` keeps its Smalltalk meaning for every receiver, values included: it always fans out to the cascade's receiver ([ADR 0145](ADR/0145-cascade-pipeline-semantics.md)). Chaining on the previous result gets its own operator, `|>` (see [Pipelines](#pipelines-add-) below), and a cascade that drops a value's update draws the `cascade-drops-update` warning.

### Assignment with `:=`

```
count := 0
result := self compute
```

**Why keep:** Clearly distinguishes assignment from equality (`=`). Avoids the `=` vs `==` confusion from C-family languages.

### Unary, Binary, Keyword Message Categories

```
object message           // unary
3 + 4                    // binary
array at: 1              // keyword
```

**Why keep:** Clean mental model. Message complexity is visible in the syntax.

---

## What We Change (And Why)

### Comments: `"..."` → `//`

**Before (Smalltalk):**
```smalltalk
"This is a comment"
count := 0.  "inline comment"
```

**After (Beamtalk):**
```
// This is a comment
count := 0  // inline comment

// A longer explanation is a run of
// `//` lines. There are no block comments.
```

**Why change:**
- `"comment"` is unique to Smalltalk; every other language uses `//` or `#`
- Strings also use quotes, creating visual confusion
- `//` is universal and muscle memory for most developers

### Math Precedence: Left-to-Right → Standard (PEMDAS)

**Before (Smalltalk):**
```smalltalk
2 + 3 * 4.   "=> 20 (evaluated left-to-right)"
```

**After (Beamtalk):**
```
2 + 3 * 4    // => 14 (standard math precedence)
(2 + 3) * 4  // => 20 (explicit grouping)
```

**Why change:**
- Left-to-right precedence is a bug factory
- Every developer expects `*` to bind tighter than `+`
- Requiring parentheses for basic math is hostile

**Implementation:** Binary operators have precedence levels:
1. `**` (highest - exponentiation, right-associative)
2. `*`, `/`, `%` (multiplicative)
3. `+`, `-`, `++` (additive and concatenation)
4. `<`, `>`, `<=`, `>=` (comparison)
5. `=:=`, `==`, `/=`, `=/=` (equality - strict and loose)

**Note:** `&&`, `||`, `and`, `or` are **not** binary operators - they are keyword messages that take blocks for short-circuit evaluation:
```
result := condition and: [self expensiveCheck]  // block only evaluated if condition is true
```

### Statement Terminator: Required `.` → Optional (Newlines Work)

**Before (Smalltalk):**
```smalltalk
count := 0.
count := count + 1.
self doSomething.
```

**After (Beamtalk):**
```
count := 0
count := count + 1
self doSomething

// Periods still work as explicit separators (useful inside blocks)
[count := 0. count := count + 1]
```

**Why change:**
- Period-as-terminator feels archaic
- Newlines naturally end statements in most modern languages
- Less visual noise
- Periods remain available as explicit separators where newlines are impractical (e.g., single-line blocks)

**Note:** Semicolons (`;`) are **not** statement separators — they are cascade operators (see [Cascades](#cascades) above).

### Return: `^value` → `^value` (Keep, But Implicit at End)

```
// Implicit return of last expression (preferred)
getValue => self.value

// Explicit return ONLY for early returns
max: other =>
  self > other ifTrue: [^self]   // early return - use ^
  other                           // last expression - implicit return

// Blocks also use implicit return
[:x | x * 2]  // returns x * 2
```

**Why:** `^` is distinctive and clear. But requiring it for every expression is noisy. Last expression in a method or block is implicitly returned.

**Style Rule:** Use `^` ONLY for early returns (returning before the final expression). Never use `^` on the last line of a method or block.

### Field Access: Add Dot Notation

**Smalltalk has no field access syntax** — all access is via messages. We add direct field access:

```
// Direct field access within actor
self.value          // read field
self.value := 10    // write field
self.value := self.value + 1  // explicit assignment

// Equivalent to message send (still works)
self getValue       // unary message
```

**Why:** Direct field access is clearer for state manipulation. `self.value` is less noisy than `self getValue` for simple reads.

**Compilation:** `self.value` compiles to a direct `maps:get/2` on the actor's state map (held in the actor's state cell, [ADR 0156](ADR/0156-single-home-for-actor-state-in-compiled-methods.md)) — it's not a message send.

### String Interpolation: Add It

**Smalltalk has no string interpolation.** We add it:

```
name := "Alice"
greeting := "Hello, {name}!"  // => "Hello, Alice!"
```

**Why:** String interpolation is table stakes in 2026. Using `{expr}` inside double-quoted strings is clean and unambiguous. All strings use double quotes (ADR 0023). Single quotes are reserved for `#'quoted symbols'` only.

### Equality Semantics: Identity → Structural (Hybrid)

**Smalltalk's equality:**
- `==` tests identity (pointer equality)
- `=` tests value equality (overrideable)

**Beamtalk's equality ([ADR 0002](ADR/0002-use-erlang-comparison-operators.md)):**
- `==` tests structural equality (value-based with type coercion)
- `=:=` tests strict equality (no type coercion)
- `/=` tests loose inequality (negation of `==`)
- `=/=` tests strict inequality (negation of `=:=`)

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Primitives with type coercion
1.0 == 1           // => true  // coercion allowed
1.0 =:= 1          // => false  // strict, no coercion

// Value types (compare map contents)
// Point is a user-defined `Value subclass: Point` with `field: x` and `field: y`
p1 := Point new: #{#x => 3, #y => 4}
p2 := Point new: #{#x => 3, #y => 4}
p1 == p2           // => true  // same field values

// Actors (compare pids - effectively identity)
c1 := Counter spawn
c2 := Counter spawn
c1 == c2           // => false (different processes)
```

**Why we differ from Smalltalk:**

1. **Erlang semantics are already correct** — `==` does the right thing for all types:
   - Primitives: value equality with sensible coercion
   - Maps (value types): structural equality
   - Pids (actors): identity comparison
   
2. **Value types need value semantics** — Two `Point` objects with the same coordinates should be equal. Smalltalk's identity-based `==` would make them unequal unless they're the same object reference.

3. **Actors automatically get identity** — Process pids are compared by identity in Erlang, which is the correct behavior for actors.

4. **Simplifies the mental model** — "Structural equality" is more intuitive than "identity for most things, but value equality for immutables."

**BEAM mapping:**
- `==` → Erlang's `==` (value equality with coercion)
- `=:=` → Erlang's `=:=` (strict equality, no coercion)
- `/=` → Erlang's `/=` (loose inequality, negation of `==`)
- `=/=` → Erlang's `=/=` (strict inequality, negation of `=:=`)

**Decision rationale:** This hybrid approach emerged from the value types design — we discovered that Erlang's `==` already provides the correct semantics for both value types and actors without any special handling.

### Control Flow Mutations: Make Them Work

**BEAM constraint:** Smalltalk-80 blocks capture variables by reference (shared mutable cells), so `whileTrue:` with mutations works naturally in Pharo and Squeak. But BEAM enforces single-assignment variables — there are no heap-allocated mutable cells. Without compiler support, mutations inside blocks would not propagate to the outer scope.

**Beamtalk solution:** The compiler detects literal blocks in control-flow positions and generates tail-recursive loops that thread outer local variables through each iteration, restoring the Smalltalk mutation semantics that developers expect:

```
// ✅ Works!
count := 0.
[count < 10] whileTrue: [count := count + 1].
// count is now 10

// ✅ Field mutations work too (in an actor method)
[self.value < 10] whileTrue: [
    self.value := self.value + 1
].
```

Outer locals are threaded through the loop. Actor fields are not threaded: compiled methods read and write them in place in the actor's state cell ([ADR 0156](ADR/0156-single-home-for-actor-state-in-compiled-methods.md)).

**Why change:**

1. **Smalltalk idioms require it** — `whileTrue:`, `timesRepeat:`, `do:` are central to Smalltalk style
2. **BEAM enables it** — We compile to tail-recursive loops with state threading
3. **Better than alternatives:**
   - **C-style loops** (`for`, `while`) lose message-passing elegance
   - **Immutable-only** makes simple counters painful
   - **Mutable-everywhere** loses reasoning guarantees

**How it works ([ADR 0041](ADR/0041-universal-state-threading-block-protocol.md), narrowed by [ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md)):**

Assignments to an outer local work in a block written directly as the argument of a control-flow or collection message (`whileTrue:`, `timesRepeat:`, `to:do:`, `ifTrue:`, `do:`, `collect:`, `inject:into:`, `on:do:`, `ensure:`, ...). The compiler lowers these in place as tail-recursive loops with versioned variables.

A block that assigns an outer local and is stored, returned or passed to any other method is a compile error (ADR 0133). Return the value from the block instead. Field writes (`self.x :=`) in an actor method work in every block.

```
// ✅ Control flow the compiler lowers in place
[count < 10] whileTrue: [count := count + 1]

// ❌ Compile error: count is assigned in a block passed to a method the compiler does not lower in place
self myCustomLoop: [:x | count := count + x]
```

See [beamtalk-language-features.md](beamtalk-language-features.md#control-flow-and-mutations) for full specification.

### Class Definition: Message Send → Syntax

**Before (Smalltalk):**
```smalltalk
Object subclass: #Counter
    instanceVariableNames: 'value'
    classVariableNames: ''
    package: 'MyApp'
```

In Smalltalk, `Object subclass: #Counter` is a **real message send** to the `Object` class object. The class is created dynamically at runtime. Classes are first-class objects with a full metaclass protocol.

**After (Beamtalk):**
```
Actor subclass: Counter
  state: value = 0
  increment => self.value := self.value + 1
```

In Beamtalk, `Actor subclass: Counter` is **parsed as syntax**, not a message send. The parser recognizes this pattern and produces a `ClassDefinition` AST node. The class is compiled to a BEAM module.

**Why syntax, not a message send:**
- Compile-time class definitions enable static analysis, better error messages, and IDE support
- The `subclass:` syntax is familiar to Smalltalk developers
- The compiler generates BEAM modules from class definitions — the parser needs to know the full class structure upfront

**But the dynamic semantics work too:**

Despite being parsed as syntax, the compiler and runtime support dynamic class creation and modification:

- **REPL inline classes** — typing `Actor subclass: Counter ...` at the REPL compiles and hot-loads the class immediately. Redefining it replaces the live class; existing actors pick up new code on next dispatch.
- **Hot code reload** — `Counter reload` recompiles from source and hot-swaps the module.
- **Live patching** — `Counter >> increment => ...` replaces individual methods without redefining the whole class.
- **Full metaclass tower** — `Counter class` returns a metaclass object (ADR 0036). Classes are first-class objects with `methods`, `superclass`, `allMethods`, and `respondsTo:`.

The design is: **syntax for ergonomics, dynamic semantics for liveness.** The parser treats `subclass:` as syntax to enable static analysis and fast compilation, but the runtime supports the dynamic class creation and modification that Smalltalk developers expect.

### Type Alias Declaration: Dedicated Form vs. Keyword Message

**The question:** how should `type RestartStrategy = #temporary | #transient | #permanent` (ADR 0108, naming a reusable type annotation) be spelled? Two forms were seriously considered:

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
// Chosen — dedicated declaration form
type RestartStrategy = #temporary | #transient | #permanent

// Rejected — keyword-message style, following `Protocol define:`
Type define: RestartStrategy as: #temporary | #transient | #permanent
```

The keyword-message form has a real uniformity argument behind it: `subclass:` and `Protocol define:` are both keyword-message-shaped declarations (or, per the section above, *parsed as* keyword messages), so spelling a third declaration kind the same way is "discoverable by analogy" — learn one declaration shape, recognize all three.

**Why a dedicated form was chosen instead — the analogy doesn't hold.** `subclass:`/`Protocol define:` describe *runtime-reflective objects*: a class is something you later send `new` or `methods` to; a protocol is something you send `requiredMethods` to. Both `Object` and `Protocol` are real receivers with a real metaclass tower behind them (ADR 0036). A type alias has none of this — it is **pure compile-time erasure** (see [Named Type Aliases](beamtalk-language-features.md#named-type-aliases-type-declarations-adr-0108)): `RestartStrategy` never becomes a BEAM module, is never a message receiver, and has no runtime representation to reflect on. Dressing its declaration as a send to a pseudo-class `Type` — which, unlike `Protocol`, is not a real registry surface — would be a **false affordance**: it invites `Type respondsTo: #define:`-style reasoning about an object that doesn't exist. Honesty of form outweighs the uniformity argument here, the same trade this document's [Class Definition](#class-definition-message-send--syntax) section already makes for `subclass:` itself (parsed syntax that merely *looks* like a send, chosen over inventing yet another shape).

A dedicated `type` form also wins on the feature's own terms: the whole point of naming a union is to make repeating it *cheap* — `Type define: X as: ...` is three keywords longer for zero expressive gain, working against the ergonomics the feature exists to deliver. And every language a newcomer might arrive from spells an alias this way — Erlang `-type restart() :: ... .`, Gleam `type X = ...`, TypeScript `type X = ...`, Elixir `@type` — so `type Name = ...` is guessable cold, with no Beamtalk-specific lookup required.

**Parsing cost is bounded.** `type` becomes a contextual keyword only in top-level declaration position (`type` + uppercase identifier + `=`, a three-token lookahead) — it stays a legal identifier everywhere else (`type := 5`, `foo type`, `type printString`), so no reserved word is added and no existing code can break. See ADR 0108's Decision section and Rejected B for the full steelman on both sides.

### Type Alias Parameters and Recursion (ADR 0164)

**The question:** how should an alias take type parameters, and how should an alias that refers to itself be marked?

```beamtalk
type Maybe(T) = T | Nil
// => "Maybe"
type Nested = Integer | String | List(Nested)
// => "Nested"
```

- **Parameters in parentheses, like a generic class.** `type Maybe(T) = …` is written the way `Value subclass: Collection(E)` declares its parameters, and a use, `Maybe(Integer)`, looks like `List(Integer)`. A reader who knows generic classes already reads both. Angle brackets or a `forall` would add a second spelling of the same idea. The contextual-keyword lookahead grows by one token (`type` + uppercase identifier + `=` or `(`), so `type` still never reserves a word.
- **No marker for recursion.** Whether an alias is recursive is a fact about its reference graph, which the checker computes. A marker such as `rec type` could only agree with the graph or disagree with it, and an error for a missing one would tell the author nothing new.
- **`|` does not guard a cycle.** `type Loop = Loop | Integer` would mean just `Integer`, which is almost always a mistake. A cycle must pass through a type constructor (`List(…)`, `Block(…)`, a shape field), the same rule Erlang's `-type json() :: … | [json()]` follows.

### Shape Types: `?#k => T` and Trailing `...` (ADR 0147)

**The question:** how should a dictionary with known symbol keys, each with its own value type, be written as a type?

```beamtalk
// Chosen — looks like the map literal it describes
type WebSocketOptions = #{#enabled => Boolean, ?#maxFrameSize => Integer, ...}
```

- **`#k => T` required, `?#k => T` optional.** The type looks like the value, so `=>` keeps its literal meaning: "this key is present". The `?` marks the *key* as possibly absent, which is what optional means for a map. It also reads beside `T | Nil` without being confused with it: `?#k => T` may be absent, `#k => T | Nil` is present and may hold `nil`.
- **Trailing `...` opens the shape.** `...` is already a token (rest patterns), and a trailing position reads as "and more keys". A shape is closed without it, so a misspelt option key is a warning instead of silently accepted.

**Rejected:**

- **`Boolean?` for optional keys.** `#k => Boolean?` reads as "nullable Boolean" to anyone from Kotlin, Swift or TypeScript. That is a present-but-nil value, a different thing from a missing key.
- **Erlang's `:=` / `=>` spelling.** In a Beamtalk literal `=>` already means "this key is present". Using `=>` for *optional* would invert it. Erlang's spelling is used only on the FFI wire (`k := T` becomes `#k => T`, `k => T` becomes `?#k => T`).
- **Elixir's `if_set(T)` on the value.** The meaning is adopted, but written on the key it reads better beside `T | Nil`.
- **Open by default** (TypeScript, early `TypedDict`). It gives up the typo check that motivates shapes. Pass-through maps say `...`, which also documents that they are pass-through.
- **A nominal `shape` declaration.** `type` aliases (ADR 0108) already name structural types, and FFI shapes are anonymous.

### Tuple Literals: `{a, b}`, not Pharo's `{a. b}`

**Pharo/Squeak:** `{a. b}` is a *dynamic Array*: the elements are statements separated by periods, and the result is an `Array`.

**Beamtalk:** `{a, b}` builds a raw Erlang `Tuple` ([ADR 0136](ADR/0136-tuple-literal-expressions.md)), with comma-separated elements.

**Why:**
- `.` is Beamtalk's statement separator, and every other collection literal (`#(…)`, `#[…]`, `#{…}`) separates elements with `,`.
- Beamtalk already has an Array literal, `#[…]`, so braces don't need to build Arrays. They build the BEAM tuple, which is what FFI option lists like `{#active, false}` need.
- The tuple *pattern* was already `{a, b}`, so the expression and the pattern now look the same, exactly as in Erlang and Elixir.

`{a. b}` is a syntax error whose hint suggests `{a, b}`.

### Pipelines: Add `|>`

**Smalltalk:** no operator chains messages on the previous result. A chain of keyword messages needs parentheses or temp locals, and the `;` cascade sends every message to the same receiver.

**Beamtalk:** `recv m1 |> m2 |> m3` sends each stage to the previous stage's result. It is exactly `((recv m1) m2) m3` ([ADR 0145](ADR/0145-cascade-pipeline-semantics.md)):

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// Smalltalk
self store: ((((st withWebsock: websock)
  withWebsockState: websock)
  withWebsocketOptions: opts)
  withRespState: #upgraded)

// Beamtalk
self store: (st withWebsock: websock
  |> withWebsockState: websock
  |> withWebsocketOptions: opts
  |> withRespState: #upgraded)
```

**Why:**
- **Values made the friction real.** A value's `with*:` setters answer a new instance, so a chain of functional updates is the common case on BEAM, not the rare one. The readable-looking cascade `st withA: 1; withB: 2` compiles, runs and keeps only the last update, and nested parentheses make readers count to see a straight left-to-right chain.
- **Changing `;` was rejected.** Making `;` chain on values but fan out on actors would make its meaning depend on static types, which a gradually typed language may not have, and three class kinds (ADR 0067) do not split cleanly into "values" and "things mutated in place". `;` keeps its Smalltalk meaning everywhere, and the `cascade-drops-update` warning catches the trap where types are known.
- **The token is the one BEAM developers know.** Elixir and Gleam read `|>` as "the value on the left flows into the step on the right". The one difference: there it becomes a function's first argument, here the receiver of a message. Cuis Smalltalk made the same split (keep `;`, add a chaining token), spelled `::`, which Beamtalk already uses for type annotations.
- **It adds no semantics.** The parser builds the nested sends directly, so analysis, codegen and the runtime see nothing new, and `fmt` and reflected source keep `|>` as written.

---

## Complete Syntax Summary

| Feature | Syntax | Example |
|---------|--------|---------|
| Comment (line) | `//` | `// this is a comment` |
| Assignment | `:=` | `x := 5` |
| Field access | `self.field` | `self.value` |
| Return (early) | `^` | `^self` (only for early returns) |
| Unary message | `receiver message` | `counter increment` |
| Binary message | `a op b` | `3 + 4` |
| Keyword message | `receiver key: arg` | `array at: 1` |
| Cascade | `;` | `obj foo; bar; baz` |
| Pipeline | `\|>` | `p withX: 5 \|> withY: 10` |
| Block (no args) | `[body]` | `[self doIt]` |
| Block (with args) | `[:args \| body]` | `[:x :y \| x + y]` |
| Radix integer | `<radix>r<digits>` | `16rFF`, `2r1010` |
| Exponent float | `<n>e<exp>` | `2.5e10`, `1e-3` |
| String | `"..."` | `"hello"`, `"Hello, {name}!"` |
| Symbol | `#name` | `#ok`, `#error` |
| Tuple | `{a, b, c}` | `{1, "two", 3}` |
| List | `#(a, b, c)` | `#(1, 2, 3)` |
| List cons | `#(head \| tail)` | `#(0 \| #(1, 2))` |
| Package-qualified superclass | `pkg@Class subclass: Name` | `json@Parser subclass: Lenient` |
| Package-qualified type | `name :: pkg@Class` | `parse: p :: json@Parser -> Nil` |
| Statement separator | newline or `.` | implicit |

---

## Message Precedence

**High to low:**

1. **Unary:** `3 factorial` → `(3 factorial)`
2. **Binary:** `3 + 4 * 2` → `3 + (4 * 2)` (with math precedence)
3. **Keyword:** `array at: 1 + 2` → `array at: (1 + 2)`

Within binary operators, standard math precedence applies.

Use parentheses to override: `(2 + 3) * 4`

---

## Comparison with Smalltalk

| Aspect | Smalltalk-80 | Beamtalk |
|--------|--------------|----------|
| Comments | `"comment"` | `// comment` |
| Math precedence | Left-to-right | Standard PEMDAS |
| Statement terminator | Required `.` | Optional (newline) |
| String interpolation | None | `"Hello, {name}!"` |
| Class definition | `Object subclass: #Counter` (message send) | `Object subclass: Counter` (syntax) |
| Chaining on the previous result | Parentheses or temp locals | `\|>` pipeline: `p withX: 5 \|> withY: 10` |
| Keyword messages | ✅ Same | ✅ Same |
| Blocks | ✅ Same | ✅ Same |
| Cascades | ✅ Same | ✅ Same |
| Assignment | ✅ Same (`:=`) | ✅ Same |
| Return | ✅ Same (`^`) | ✅ Same |

---

## Examples in New Syntax

### Actor Definition

```
Actor subclass: Counter
  state: value = 0

  increment => self.value := self.value + 1
  decrement => self.value := self.value - 1
  getValue => self.value                    // implicit return - no ^
  incrementBy: delta => self.value := self.value + delta
```

### Sync and Async Message Passing

```
// Synchronous (default) — blocks until reply
result := agent analyze: data

// Asynchronous (fire-and-forget) — returns nil immediately
agent logEvent: data!       // ! sends via gen_server:cast
```

Synchronous sends (`.`) use `gen_server:call`; async sends (`!`) use `gen_server:cast`. See [beamtalk-language-features.md](beamtalk-language-features.md#actor-message-passing) for full messaging semantics.

### Pattern Matching

```
// match: expression (implemented)
status match: [#ok -> "success"; #error -> "failure"; _ -> "unknown"]
42 match: [n -> n + 1]  // => 43
```

Destructuring assignment is also supported: `{x, y} := expr` for tuples, `#[a, ...rest] := expr` for arrays. See [beamtalk-language-features.md](beamtalk-language-features.md#pattern-matching) for the full pattern matching specification.

### Supervision Trees

Beamtalk provides declarative OTP supervision via `Supervisor subclass:` and `DynamicSupervisor subclass:` (ADR 0059). See [beamtalk-language-features.md](beamtalk-language-features.md#supervision-trees-adr-0059) for the full specification.

```
Supervisor subclass: WebApp
  childSpecs => #(Database, HttpServer, WorkerPool)
```

---

## Rejected Alternatives

### Ruby-style `object.method(args)`

Considered, but it abandons keyword messages entirely. You get `array.put(1, "hello")` instead of `array at: 1 put: "hello"`. The named parameters are the point.

### Python-style Significant Whitespace

Rejected. Indentation-sensitivity is polarizing and complicates the parser for minimal benefit.

### Elixir-style `def function(args), do: body`

Rejected. Functional style fights the "actors are objects" mental model we want.

### Lisp-style S-expressions

Rejected. LFE already exists for BEAM. We're explicitly targeting the Smalltalk aesthetic.

### Erlang-style Multi-Clause Method Heads

Rejected. Erlang's multiple function heads do two jobs, and Beamtalk covers both
without them:

- **Message dispatch** — Erlang needs N `handle_call` clauses because OTP funnels
  every message through one function. Smalltalk selector dispatch *is* that
  mechanism: each message is its own method, individually browsable,
  documentable, and hot-reloadable.
- **Data-shape dispatch** — discriminating on argument structure is `match:`
  inside the body (see `Server >> handleInfo:` in the stdlib for the canonical
  `handle_info` translation), with `when:` guards and exhaustiveness checking
  (BT-1299, extended to singleton unions by ADR 0102).

Adding heads would fragment the method as Beamtalk's unit of everything
(method-level edit/save per ADR 0082, per-method hot reload, browser model),
smuggle Erlang's ordered-clause semantics into an unordered method dictionary,
and create a third failure mode between `function_clause` and DNU — for zero
runtime benefit (BEAM lowers heads and in-body `case` to the same
pattern-matching trees). Gleam reached the same conclusion on the same VM.

*Door left ajar:* if `msg match:` boilerplate ever becomes a demonstrated pain
point, the acceptable design is pattern-parameter **sugar that desugars to one
method with a `match:` body** — typing, guards, and exhaustiveness then inherit
for free. To be earned with evidence, not built speculatively.

---

## References

- [Smalltalk-80 Blue Book](http://stephane.ducasse.free.fr/FreeBooks/BlueBook/Bluebook.pdf) — Original syntax
- [Newspeak Language](https://newspeaklanguage.org/) — Modern Smalltalk evolution
- [Ruby](https://ruby-lang.org) — Smalltalk aesthetics in production
