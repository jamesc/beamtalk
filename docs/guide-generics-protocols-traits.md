# Generics, Protocols and Traits

Part of the [language guide](beamtalk-language-features.md): type parameters, structural protocols, shared behaviour.

**On this page:** [Parametric Types — Generics (ADR 0068)](#parametric-types--generics-adr-0068) · [Structural Protocols (ADR 0068)](#structural-protocols-adr-0068) · [Traits (ADR 0127)](#traits-adr-0127)

## Parametric Types — Generics (ADR 0068)

Beamtalk supports **declaration-site parametric types** (generics) with compile-time substitution. Type parameters use **parenthesis syntax** — `Result(T, E)` — keeping `<` reserved exclusively as a binary message (comparison operator). All generic type information is erased at runtime (zero cost).

### Declaring a Generic Class

Classes declare type parameters in parentheses after the class name. The list must name at least one parameter, and each starts with an uppercase letter: `Object subclass: Foo()` is a parse error (``empty type parameter list; write `Foo` ``), as is `Box(t)`. Protocols follow the same rule (`Protocol define: Greeter()`).

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
sealed Value subclass: Result(T, E)
  field: okValue :: T = nil
  field: errReason :: E = nil

  unwrap -> T =>
    self.isOk ifTrue: [
      self.okValue
    ] ifFalse: [(Erlang beamtalk_result) unwrapError: self.errReason]

  map: block :: Block(T, R) -> Result(R, E) =>
    self.isOk ifTrue: [Result ok: (block value: self.okValue)] ifFalse: [self]

  andThen: block :: Block(T, Result(R, E)) -> Result(R, E) =>
    self.isOk ifTrue: [block value: self.okValue] ifFalse: [self]
```

Type parameters are bare uppercase identifiers (by convention single letters: `T`, `E`, `K`, `V`, `R`). They appear in:
- Field type annotations: `field: okValue :: T`
- Method parameter types: `block :: Block(T, R)`
- Method return types: `-> T`, `-> Result(R, E)`
- Nested generic types: `Block(T, Result(R, E))`

### Using Generic Types

When using a generic class as a type annotation, concrete types replace the parameters:

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
// Annotating a variable
result :: Result(String, Error) := File readAll: "config.json"
result unwrap    // Type checker knows: -> String

// Annotating a method parameter
processResult: r :: Result(Integer, Error) -> Integer =>
  r unwrap + 1   // r unwrap is Integer, Integer has '+'

// Annotating state
Actor subclass: Cache(K, V)
  state: store :: Dictionary(K, V) = Dictionary new
```

### Type Inference Through Generics

The type checker performs **positional substitution**: when it encounters `Result(String, Error)`, it maps `T -> String`, `E -> Error`, and substitutes through all method signatures:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
r :: Result(Integer, Error) := computeSomething
r unwrap          // Return type T -> Integer
r map: [:v | v asString]   // Block param T -> Integer, return Result(String, Error)
r error           // Return type E -> Error
```

When concrete type parameters are unknown, they fall back to `Dynamic`:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
r := someMethod        // someMethod returns bare Result (no type params)
r unwrap               // -> Dynamic (T is unknown)
r unwrap + 1           // No warning — Dynamic bypasses checking
```

### Constructor Type Inference

For named constructors (`ok:`, `error:`, `new`), the compiler infers type parameters from the argument types:

```beamtalk
r := Result ok: 42                  // Inferred: Result(Integer, Dynamic)
r unwrap                            // -> Integer

r2 := Result error: #file_not_found // Inferred: Result(Dynamic, Symbol)
r2 error                            // -> Symbol
```

### Generic Inheritance

When a generic class extends another, the type parameter mapping must be explicit:

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
// Array passes its E to Collection's E
Collection(E) subclass: Array(E)

// IntArray fixes E to Integer
Collection(Integer) subclass: IntArray

// SortedArray passes E through
Array(E) subclass: SortedArray(E)
```

A superclass written without type arguments leaves its parameters `Dynamic` in what the subclass inherits. The same name links nothing: `Collection subclass: Bag(E)` inherits `Dynamic` elements, `Collection(E) subclass: Bag(E)` elements of type `E`. The compiler gives a hint for a generic class written the first way.

### Block Type Parameters

`Block(...)` is special-cased — the last type parameter is always the return type:

- `Block(R)` — zero-argument block returning `R`
- `Block(A, R)` — one-argument block with arg type `A`, returning `R`
- `Block(A, B, R)` — two-argument block, returning `R`

### Design Constraints

- **Type erasure**: All type information is compile-time only. Zero runtime cost.
- **Warnings, not errors**: Type mismatches produce warnings, never block compilation.
- **Covariant type arguments**: a generic's type arguments are compared slot by slot, covariantly: a `List(Integer)` is accepted where a `List(Number)` is expected. A `Block`'s result (its last slot) is covariant too.
- **Lenient `Block` parameters**: a `Block`'s parameter slots accept both directions. A `Block(Object, Boolean)` is accepted where a `Block(Integer, Boolean)` is expected (the sound, contravariant direction), and so is a `Block(Integer, Boolean)` where a `Block(Object, Boolean)` is expected. The second direction is kept on purpose. Several stdlib slots are declared loose because what they pass really is that wide: `to:by:do:` takes `Block(Number, Object)` because a `Float` step yields `Float`s, and `Tuple do:`, `BindingsView do:` and `Actor onExit:` really pass `Object`. A caller that knows better writes `[:i :: Integer | ...]`, and rejecting that would force a cast. TypeScript makes the same trade-off for method parameters. A parameter slot that holds a shape (`{#name: String}`) is the exception: it is checked contravariantly only (ADR 0147).
- **`on:do:` handlers follow the exception class**: in `receiver on: X do: handler`, when `X` is statically a class (a class reference such as `TypeError`, or an expression whose type is a known class's metaclass), the handler's parameter type is `X`'s instance type, so an untyped handler parameter is inferred as `X` (`[:e | e message]` gives `e :: TypeError`). Otherwise (a variable of unknown type, a kind symbol) the parameter type is `Exception`, which every caught value is, and an untyped parameter stays `Dynamic`. A handler parameter declared as `X`, a superclass of `X` (`Error`, `Exception`, `Object`) or a subclass of `X` is accepted. One declared with an unrelated class (`on: TypeError do: [:e :: RuntimeError | ...]`, or `[:e :: Integer | ...]`) warns, naming both classes: that handler never receives what it declares. The same check applies to a handler that is not a block literal but is typed `Block(P, R)`. Beamtalk has no exception sets, so `on: A, B do:` is not a static class and its handler parameter type is `Exception`. The rule applies to `Block>>on:do:` only, with a receiver that is a `Block` or a nilable one (`Block(R) | Nil`): when the receiver is statically something other than a `Block` (another class, or a union with another class), such as a user class whose own `on:do:` is an event or subscription API, its handler is typed from that method's declared signature and not checked against an exception class. A receiver of unknown type still gets the inference but not the warning. The handler's argument is always an `Exception`, because the runtime wraps every caught error, including a raw Erlang `error:`, `exit:` or `throw:`, before calling it (see [Erlang FFI](guide-erlang.md#erlang-ffi) below).
- **Parenthesis syntax**: `Result(T, E)` not `Result<T, E>` — keeps `<` as a pure binary message.

### Dialyzer Spec Generation

`List(E)` and `Block(...)` annotations expand to `[E]` and `fun((A) -> R)` in the generated Dialyzer specs; `Dictionary` and `Set` become `map()`, `Tuple` becomes `tuple()`, and any other generic class (`Result(T, E)`, `Array(E)`) maps to `any()`:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
processResult: r :: Result(Integer, Error) -> Integer => r unwrap + 1
```

Generates:
```erlang
-spec 'processResult:'(any()) -> integer().
```

Unresolved type parameters map to `any()` in Dialyzer specs.

**Named type alias emission.** When a module declares `type` aliases (ADR 0108), codegen emits matching named Erlang `-type` attributes into the compiled module. Method annotations referencing an alias name emit `user_type` references in their `-spec` attributes instead of `any()`:

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
type RestartStrategy = #temporary | #transient | #permanent

Actor subclass: Worker
  run: s :: RestartStrategy => // ...
```

Generates:

```erlang
-type restart_strategy() :: 'temporary' | 'transient' | 'permanent'.
-spec run(restart_strategy()) -> any().
```

The `-type` name is the alias name in `snake_case`, the same convention as module names, except that a name Erlang already defines as a built-in type gets a `bt__` prefix (`Timeout` → `bt__timeout()`), since `erl_lint` refuses to redefine one. (The bare `(restart_strategy())` form omits the parameter name — both it and the named form `(S :: restart_strategy())` are valid Erlang specs; codegen emits the bare form, matching typical `erlc` output.) Only aliases that some spec in the module refers to are emitted.

**Parametric and recursive aliases** (ADR 0164 §6). A parametric alias becomes a parametric `-type`, and a reference passes its arguments. A parameter the Erlang body does not use is written `_V`, because `Dictionary(K, V)` maps to `map()` and loses `V`. A recursive alias becomes a recursive `-type`:

```beamtalk
type Table(V) = Dictionary(String, V)
// => "Table"
type Nested = Integer | String | List(Nested)
// => "Nested"

Object subclass: Shapes
  count: t :: Table(Integer) -> Integer => t size
  flat: n :: Nested -> Nested => n
```

Generates:

```erlang
-type table(_V) :: map().
-type nested() :: integer() | binary() | [nested()].
-spec 'count:'(table(integer())) -> integer().
-spec 'flat:'(nested()) -> nested().
```

Cross-package alias references (an annotation referencing an alias exported by a dependency) are not yet resolved in codegen — they still fall through to `any()`.

### REPL Type Display

The REPL displays generic type information when available:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> :help Result unwrap
== Result >> unwrap ==
[sealed]
  unwrap -> T
...
```

`:help` shows the signature as declared, with the class's type parameters (`T`) unsubstituted.

## Structural Protocols (ADR 0068)

Protocols define named message sets. A class conforms to a protocol if it responds to all required messages — no `implements:` declaration needed. This is Smalltalk's duck-typing philosophy made explicit.

### Defining a Protocol

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Protocol define: Displayable
  /// Return a human-readable string representation.
  asString -> String
  /// Return a developer-oriented representation (for debugging/REPL).
  printString -> String

Protocol define: Collection(E)
  /// The number of elements in this collection.
  size -> Integer

  /// Iterate over each element.
  do: block :: Block(E, Object)

  /// Transform each element, returning a new collection of the same kind.
  collect: block :: Block(E, Object) -> Self

  /// Return elements matching the predicate.
  select: block :: Block(E, Boolean) -> Self
```

Protocol bodies use **class-body style** — method signatures without `=>` implementations. Doc comments are supported on each required method.

**Stdlib protocol names are reserved.** A package cannot declare a protocol named `Printable`, `Comparable`, `Enumerable`, `JsonRepresentable` or `JsonMappable`: the build, `check`, `test`, REPL `Workspace load:` / `:sync` and the editor all report "`Printable` is a stdlib protocol; rename your protocol". Use the stdlib protocol itself (`x :: Printable`), or pick another name.

A protocol body may also carry **provided** methods — a signature with `=>` and a body, flattened into every class that names the protocol in a `uses:` line. That is a **trait**, covered in full in [§ Traits](#traits-adr-0127) below. The stdlib's own `Comparable` (`stdlib/src/comparable.bt`) is one: it requires only `<`, and provides `>`, `<=`, `>=`, `between:and:`, `min:`, `max:`.

### Using Protocols as Types

Protocol names are used in type annotations the same way as class names — the compiler resolves the name and determines whether to perform nominal (class) or structural (protocol) checking:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// Structural/protocol type — Printable guarantees asString
display: thing :: Printable =>
  Transcript show: thing asString

// Generic protocol type
printAll: items :: Collection(Object) =>
  items do: [:each | Transcript show: each asString]
```

A protocol-typed value is still an object. A send to it resolves against the protocol's own selectors (required and provided) first, then against the methods every object answers (`printString`, `respondsTo:`, `class`, …). Either way the declared return type flows through and the arguments are checked against the declared parameter types: with `size -> Integer` required by `Sized`, `s size` on an `s :: Sized` infers `Integer`; `c between: a and: b` on a `Comparable` infers `Boolean` (`Self` is the protocol, and a generic protocol's type parameters come from the receiver's type arguments, so `xs elements` on an `Enumerable(Integer)` is a `List(Integer)`); `thing printString` infers `String`. Any other selector is a does-not-understand (`Printable does not understand 'frobnicate'`).

### Automatic Conformance

Conformance is structural and automatic — no `implements:` declaration needed:

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
// String has asString -> conforms to Printable
// Integer has asString -> conforms to Printable
display: "hello"           // String conforms to Printable
display: 42                // Integer conforms to Printable
```

Classes that override `doesNotUnderstand:args:` conform to every protocol (they can respond to any message).

The checker tests conformance wherever a protocol, or a union with one such as `Printable | Nil`, is the declared type of a place a value goes to: a method argument (on either side of the class, including sends to `self` and `super`), an argument of a typed Erlang call, a method's return value (also one declared `-> P1 & P2`), a slot and its default, a typed local, and a value under a key of a map shape. An override's parameter and return types are compared with the parent's in the same way. The warning names the missing methods. It is the same for a protocol of the same file, of another file of the package, of a dependency and of the standard library. A value whose class the checker cannot know completely (a `Dynamic` value, a class with an unknown parent) is not reported.

### Protocol Composition

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// Require multiple protocols
sort: items :: Collection(Object) & Comparable => ...
```

> **Removed (BT-5354):** protocol `extending:` (`Protocol define: Sortable extending: Comparable`) no longer exists — ADR 0068 amended. Using it is a compile error that points to intersection types. Write `Sortable & Comparable` (as in the `Collection(Object) & Comparable` example above) where a value must satisfy both protocols.

### Class Method Requirements (BT-1611)

Protocols can require class-side methods using the `class` prefix, the same syntax as class definitions:

```beamtalk
Protocol define: Serializable
  asString -> String
  class fromString: aString :: String -> Self
```

A class conforms to `Serializable` only if it has both the instance method `asString` and the class method `fromString:`. This is useful for factory methods, singleton patterns, and other class-level contracts.

**Classes as strategies: `P class` (ADR 0144).** To hold a *class* that implements a protocol's class-side contract — a class passed around as a strategy — type it `P class`. It denotes the class object of any class conforming to `P`:

```text
C class <: P class      iff      C conformsTo: P
```

```beamtalk
Protocol define: Transport
  class send: socket :: Object data: data :: Object -> Result(Nil, Object)
  class close: socket :: Object -> Result(Nil, Object)

Value subclass: Socket
  field: socket :: Object
  field: transport :: Transport class = TCPTransport   // any conforming class

  send: data :: Object -> Result(Nil, Object) =>
    result := self.transport send: self.socket data: data  // checked, typed
    result isOk ifTrue: [self countSent: data]               // `isOk` on Result
    result
```

- Assigning or passing a class that does not conform warns, naming the missing selectors: `Integer class does not conform to Transport class` / `missing: class send:data:, class close:`. Classes the checker cannot see completely (a `doesNotUnderstand:args:` override, a cross-file superclass) conform, as for `:: P`.
- A send to a `P class` value resolves against `P`'s `class` requirements, using their declared parameter and return types, then against the class-object protocol (`Class` → `Behaviour` → `Object`). Anything else is reported as not understood.
- `P class` flows into `:: Class`, `:: Behaviour` and `:: Object`; the reverse is a narrowing and warns. `P class | Nil` narrows after `isNil` checks, `P class & Q class` requires both, and `P class` flows into `Q class` when every selector in `Q`'s type (required and provided on the instance side, required on the class side) is also in `P`'s.
- Like every metatype, `P class` is name-only: `Collection class` is valid, `Collection(E) class` is not. The type is erased at run time; class-side sends through it stay dynamic sends.

### Type Parameters Take No Bound

A type parameter (`Logger(T)`) accepts any type argument. A protocol bound on the parameter (`Logger(T :: Printable)`) was removed (BT-5347) and is a parse error: *bounded type parameters were removed (BT-5347); annotate the parameter or method argument with the protocol instead*. Put the protocol on the value that needs it:

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
Actor subclass: Logger(T)
  log: item :: Printable =>
    Transcript show: item asString
```

Giving type arguments to a class or protocol that has no type parameters (`Integer(String)`) still warns, and so does giving a generic one the wrong number: `Result(Integer)` warns ``` `Result` takes 2 type arguments but was given 1 ```. The bare name (`Result`) does not warn; `Tuple` and `Block` take any number. Annotations, superclass arguments and `uses:` are all checked.

### Runtime Protocol Queries

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Integer conformsTo: #Printable
=> true

> Integer conformsTo: #NonExistentProtocol
=> false

> Integer protocols
=> #(#Comparable, #Printable)

> Protocol requiredMethods: #Printable
=> #(#asString, #printString)

> Protocol conformingClasses: #Printable
=> #(Array, Bag, Binary, Block, Boolean, Character, ...)
```

`conformsTo:` returns `false` for unknown or non-protocol names — a class cannot conform to something that is not a registered protocol.

### Diagnostic Philosophy

Protocol conformance issues are **warnings, never errors**:

| Situation | Severity |
|---|---|
| Protocol conformance unverifiable | Warning |
| Missing method for protocol | Warning |
| Namespace collision (class + protocol same name) | Error (structural) |

## Traits (ADR 0127)

A **trait** is a `Protocol define:` body that carries at least one **provided**
method — a signature with `=>` and a body, alongside the protocol's ordinary
required signatures (no `=>`). There is no separate `Trait define:` keyword;
a trait is just a protocol with provisions, and it is used exactly like any
other protocol.

<!-- btskip: does not run as written: 'Comparable' is a stdlib protocol; rename your protocol -->
```beamtalk
// stdlib/src/comparable.bt
Protocol define: Comparable
  /// Required — the using class must implement this.
  < other :: Self -> Boolean

  // Provided — derived from `<`, flattened into every user.
  > other :: Self -> Boolean => (self < other) not and: [other < self]
  <= other :: Self -> Boolean => (self < other) or: [(other < self) not]
  >= other :: Self -> Boolean => (self < other) not
  between: min :: Self and: max :: Self -> Boolean =>
    atLeastMin := self >= min
    atMostMax := self <= max
    atLeastMin and: [atMostMax]
  min: other :: Self -> Self => (self < other) ifTrue: [self] ifFalse: [other]
  max: other :: Self -> Self => (self < other) ifTrue: [other] ifFalse: [self]
```

A class receives a trait's provisions by naming it in a `uses:` line at the
top of its body, immediately after the header and before any `state:`/
`field:` declaration or method:

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
sealed typed Value subclass: DateTime native: beamtalk_datetime
  uses: Comparable

  < other :: DateTime -> Boolean => self delegate
  // Gained from Comparable: `>`, `<=`, `>=`, `between:and:`, `min:`, `max:`.
```

`Self` in a trait's signature is substituted with the using class at
flattening time, so `Comparable>>max: other :: Self -> Self` becomes
`DateTime>>max: other :: DateTime -> DateTime` on `DateTime` — exactly the
signature a hand-written method would declare.

### Composing more than one trait, and `excluding:`/`overriding:`

The full grammar of a `uses:` line:

```
uses: [package@]ProtocolName[(TypeArgs)] [excluding: #(#sel, …)] [overriding: #(#sel, …)]
```

A bare `uses: ProtocolName` resolves by first-definition-wins: the current file, then the rest of the package, then its dependencies, and last the stdlib's own traits (`Comparable`, `Enumerable`) — so any package can `uses: Enumerable(E)` without declaring a dependency, and a package's own same-named protocol takes precedence. A qualified `uses: pkg@ProtocolName` resolves only against that package's protocols, so two dependencies that each export a same-named protocol can be composed without ambiguity.

One trait per `uses:` line — several traits are several lines:

```beamtalk
typed Actor subclass: WorkerPool
  uses: Enumerable(Worker)
  state: workers :: List(Worker) = #()

  elements -> List(Worker) => self.workers
```

`excluding:` drops one or more of a trait's provisions (Pharo's `-`), keeping
the class's own or inherited version instead:

<!-- btskip: fragment: the class's required `elements` and the rest of its body are elided -->
```beamtalk
typed Object subclass: Ets(K, V) native: beamtalk_ets
  // This class answers `size` / `isEmpty` / `isNotEmpty` from the table
  // itself, not from a `values` snapshot — `Enumerable`'s provisions are
  // dropped before they can conflict.
  uses: Enumerable(V) excluding: #(#size, #isEmpty, #isNotEmpty)
```

`overriding:` acknowledges that a trait's provision replaces a method the
class would otherwise **inherit** from its superclass — required because a
trait provision never silently overrides an inherited method:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Record subclass: AuditRecord
  uses: Describable overriding: #(#printString)
```

Leaving out `overriding:` there is a **compile error** naming both sides and
both fixes:

```
error: Describable provides `printString`, which AuditRecord would otherwise
       inherit from Record.
  hint: to use Describable's version, write
          uses: Describable overriding: #(#printString)
        to keep Record's version, write
          uses: Describable excluding: #(#printString)
```

`printString` and `displayString` inherited from `Object`/`Value` are
exempt (they're cosmetic defaults every class is expected to replace); every
other inherited selector — including `equals:` — needs `overriding:`. A trait
cannot provide `hash`, `isNil` or another selector that the compiler answers
itself, which [no class may define](guide-messages.md#hash-cannot-be-defined).

Two traits providing the same selector to one class is a compile error
unless the class defines that selector itself or one `uses:` line excludes
it:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Value subclass: Report
  uses: Labelled
  uses: Describable
  // error: `printString` is provided by both Labelled and Describable in Report.
  //   Define `printString` in Report, or exclude one:
  //     uses: Describable excluding: #(#printString)
```

### Precedence

Flattening applies, highest precedence first: **class body → trait provision
→ inherited**. A class's own method always wins over a trait's provision,
and a trait's provision — once acknowledged where needed (`overriding:`
above) — wins over what the class would otherwise inherit. This is exactly
what a hand-written method in the class body would mean; after flattening,
there is nothing trait-shaped left for the type checker, dispatch, `super`,
or hot reload to know about.

### Requirements

Every required selector of a used trait must resolve on the class — from the
class body, another used trait's provisions, or the superclass chain —
or it's a compile error naming the missing selector:

<!-- btskip: does not run as written: Version uses Comparable but does not implement required '<' -->
```beamtalk
Value subclass: Version
  uses: Comparable
  field: major = 0
// error: Version uses Comparable but does not implement required `<`
//   hint: Comparable requires `< other :: Self -> Boolean`
```

`uses:` on a protocol with **no** provisions is a hint, not an error or
warning — it only checks the protocol's requirements at the class
definition ("assert conformance here"); conformance itself stays structural
(ADR 0068).

### Which mechanism to use

Beamtalk has two ways to share behaviour, and each answers a different
question:

| Mechanism | Answers | Example |
|---|---|---|
| **Superclass** (`X subclass: Y`) | "What *is* this?" — shares representation, state, and a place in the class hierarchy | `Integer`/`Float` are `Number`s |
| **Protocol with provisions** (`uses:`) | "What *capability* does this have?" — derived from a few required methods, usable across unrelated classes and class kinds | `DateTime`, `Duration`, `Uuid`, `String` all `uses: Comparable` despite sharing no common ancestor below `Object` |

A superclass spends the class's *one* superclass slot and claims a kinship
("`DateTime` is-a `Magnitude`") that may not be true — `DateTime`, a
`Duration`, and a `Uuid` share only that they can be ordered, not what they
*are*. A protocol with provisions gives capabilities their own home and
works across the class-kind wall (an `Actor` can use a trait a `Value` also
uses, `Enumerable` above being one). A method added to a class you do not own
is not a fourth mechanism: cross-file extension methods were removed
([ADR 0152](ADR/0152-remove-cross-file-extension-methods.md)), so write the
operation on a class of your own that takes the value (`Shout of: aString`).

### Traits across the class kinds

An **Actor** wanting enumeration over what it holds needs its trait's
provisions to work by **snapshot**, not an internal iterator — a block
passed through a self-send to an actor loses `^` and captured-local writes
(BT-3580). `Enumerable(E)` (`stdlib/src/enumerable.bt`) is written this way:
its one requirement is `elements -> List(E)`, and every provision
(`size`, `isEmpty`, `isNotEmpty`, `do:`, `inject:into:`, `select:`,
`collect:`, `reject:`, `detect:`, `detect:ifNone:`, `anySatisfy:`,
`allSatisfy:`, `noneSatisfy:`, `includes:`, `count:`, `flatMap:`) forwards to the
matching `List` primitive over that snapshot — no block ever crosses a
self-send, so every provision runs in the *caller's* process regardless of
whether the receiver is a `Value` or an `Actor`.

`Collection` does not `uses: Enumerable` itself (its own `select:`/
`collect:` already answer `Self` via the species pattern, richer than
`Enumerable`'s plain `List(E)`), but gains `elements -> List(E) => self
asList` so every `List`, `Set`, `Array`, … **conforms** to `Enumerable`
structurally, with no `uses:` needed.

**Subclassing `Collection` or using `Enumerable`.** A `Collection` subclass
must define `size`, `do:`, `printString` and the class-side builder
`class withAll:`, which takes a `List` of elements and answers an instance of
the class. `collect:`, `select:`, `reject:` and `parallelCollect:` answer the
receiver's own class by sending `self species withAll:`, so a class that
cannot be built from a list of elements must override all of them (as
`Interval` and `Dictionary` do). There is no default builder: the compiler
warns about a concrete `Collection` subclass with no `class withAll:`, and if
one reaches run time anyway, `collect:` raises `subclassResponsibility`
(BT-6635). `flatMap:` answers a `List` for every receiver, since its results
need not fit the receiver's class: `(1 to: 2) flatMap: [:i | #(i, i)]` is
`#(1, 1, 2, 2)` (BT-7388). A class that only wants iteration, with derived results as a plain
`List`, should `uses: Enumerable` and define `elements` instead.

```beamtalk
Collection subclass: Basket
  field: items :: List = #()
  class withAll: list :: List -> Basket => self new: #{#items => list}
  size -> Integer => self.items size
  do: block :: Block -> Nil => self.items do: block
  printString -> String => "Basket"

((Basket withAll: #(1, 2, 3)) collect: [:x | x * 2]) class  // => Basket
```

Provisions are **instance-side only** in v1 (`class sel … =>` in a protocol
is rejected). An `Object subclass:` (no instances) that composes a trait is
not an error, but gets nothing useful from it: the provisions flatten onto a
class that will never be instantiated. Class-side provisions are a post-v1
item, tracked in BT-3595.

### Reflection

```beamtalk
DateTime usedProtocols                        // => #(#Comparable)
DateTime usesProtocol: #Comparable             // => true
DateTime usesProtocol: #Printable              // => false
Protocol providedMethods: #Comparable          // => #(#>, #<=, #>=, #between:and:, #min:, #max:)
Protocol usersOf: #Comparable                  // => #(DateTime, Duration, String, Uuid)
(DateTime >> #between:and:) origin             // => #Comparable
(DateTime >> #<) origin                        // => nil  // class's own method
```

`usedProtocols` is distinct from `protocols` (ADR 0068's structural
conformance query, § Runtime Protocol Queries above): a class can
structurally conform to a protocol it never `uses:`, and `usedProtocols`
answers only what it actually composes via `uses:`. `allUsedProtocols`
walks the superclass chain too. `CompiledMethod >> origin` names the
protocol a method was flattened from, or `nil` for a method the class wrote
itself.

Editing a loaded protocol file's provisions and reloading it
(`ProtocolName reload`) atomically recompiles and
hot-swaps every loaded, source-backed user together — all-or-nothing: if any
user's recompile fails against the edited protocol, nothing installs and the
error names the failing user (ADR 0127 §11). `:sync` brings the workspace to what
is on disk instead: it loads the changed protocol, then every class that uses it.
A class that no longer compiles keeps its old methods, is reported as an error and
is tried again at the next sync.

At the REPL, `Describable >> summary => …` adds or replaces a provision in the
protocol's own source, and `Describable removeSelector: #summary` removes one.
Both run through the same all-or-nothing re-expansion of every user, are
recorded in the ChangeLog against the protocol (so `Workspace flush` writes the
protocol file), and are refused for stdlib protocols. This is a live-image
edit only: put a provision in a `.bt` file by writing it inside the
`Protocol define:` body.

### Two-Protocol String Model (Debug / Display)

Beamtalk follows a **two-string-protocol** model (ADR 0094), mirroring Rust's `Debug` / `Display` split:

- **`printString` = Debug.** The self-describing, structural representation used by the REPL, logs, and any *other* `printString` that nests this object. It is the **REPL default** — evaluating an expression shows its `printString`. It is *derived* by default, so you rarely override it.
- **`displayString` = Display.** The human-facing representation. It is the hook the **language** pulls during **string interpolation** — every `{...}` segment renders its value via `displayString`. It **defaults to `printString`**; you *override* it when a value has a natural human form (e.g. `Money` → `$10.50`).
- **`inspect`** is the **navigable-inspector verb** (ADR 0095): `anObject inspect` opens an `Inspector` cursor (`Inspector on: self`), *not* a string. The cursor drills into fields (`at:`/`fields`/`path`), `refresh`es a snapshot, renders a `printString` text tree, and serialises to the MCP/browser wire form (`asDictionaries`/`asDictionary`). For the **structural Debug string** — formerly the `inspect` result — use `printString`. (Repurposed in ADR 0095 Phase 3, [BT-2504](https://linear.app/beamtalk/issue/BT-2504); the redesign ADR 0094 deferred.)

`String` demonstrates the Debug/Display split directly: `"hi" printString` → `"\"hi\""` (quoted, Debug) while `"hi" displayString` → `hi` (plain, Display).

#### Default `printString` forms by class kind

The `a`/`an` article prefix (the old `a Point` / ungrammatical `a Integer` default) is **removed entirely**. The default `printString` now takes one of four visually distinct forms, one per kind of thing:

| Class kind | Default `printString` | Example |
|------------|-----------------------|---------|
| **Value** (immutable data) | `ClassName(field: value, ...)` — class-headed, **labelled** fields, in sorted field order | `Point(x: 3, y: 4)`; no fields → `Point()` |
| **Actor** (live process) | `Actor(ClassName, pid)` — kind-headed, **positional** | `Actor(Counter, 0.123.0)` |
| **Supervisor** (supervising process) | `Supervisor(ClassName, pid)` / `DynamicSupervisor(ClassName, pid)` | `Supervisor(WebApp, 0.200.0)` |
| **Object** (plain reference) | bare `ClassName`, or a class-defined form | `FileHandle`, or e.g. `#Pid<0.123.0>` for raw primitives |

An Actor class may override `printString`, and the REPL, MCP `evaluate` and a release's `bin/<name> rpc` then show the override's text (e.g. `printString => "Ticker#{self.n}"` displays as `Ticker#1`). To display an actor, the REPL sends it `printString` with a short timeout; if the actor is dead, does not answer in time, or its `printString` raises an error or answers something that is neither a String nor a Binary, the display falls back to `Actor(ClassName, pid)`, read from the reference itself.

Value forms carry `field:` **labels** while process forms are **positional**; the process heads (`Actor` / `Supervisor` / `DynamicSupervisor`) are **reserved kind words** no user Value class may shadow, so the two shapes are unambiguous. Raw platform primitives (`Pid`, `Port`, `Reference`, `Tuple`) keep their Erlang-native `#Pid<…>` / `#Port<…>` rendering — they *are* Erlang terms.

Nested `Value` fields expand recursively (so `Line(from: Point(x: 0, y: 0), to: Point(x: 3, y: 4))` shows in full), each rendered via its own `printString` (Debug form — strings stay quoted), bounded by depth (default 5), width, and total-length caps; truncated positions render as `...`. The length cap also bounds the work of printing, except in a `Dictionary`: its keys decide its order, so every key is rendered before the cap is applied, and dictionaries nested as keys can still be slow to print. A nested value whose class overrides `printString` shows the override's text at any depth, so an override can hide a field; one that raises, does not answer in time or prints its own holder shows as `ClassName(...)`, never as its fields. The override runs in a process of its own.

**An override hides a field from printed text only.** The Inspector lists every field of a value, and a crash log writes the raw value, not its `printString`. To hide a field in all of them, name it in `class secretFields` (see [Secret Fields of a Value](guide-classes-and-values.md#secret-fields-of-a-value-bt-6812)).

### Printable Protocol and Display Methods

The `Printable` protocol is the standard contract for objects that can represent themselves as strings. It requires two methods:

- **`asString`** — a human-readable representation (for end-user display)
- **`printString`** — a developer-oriented (Debug) representation (for debugging, logging, and REPL display)

Most stdlib classes conform automatically because `Object` provides a default `printString` (the bare class name, or the structural `ClassName(field: value, ...)` form for `Value` subclasses) and most subclasses implement `asString`. Custom classes only need to implement these two methods to conform:

```beamtalk
Value subclass: Point
  field: x = 0
  field: y = 0

  // Human-readable
  asString -> String => "({self.x}, {self.y})"

  // Developer-readable (REPL display)
  printString -> String => "Point({self.x}, {self.y})"
```

`displayString` is **not** part of `Printable` (deferred per ADR 0094 §5), and `inspect` is not part of any protocol — so the two-protocol changes leave protocol conformance unaffected.

The related display methods on `Object` are:

| Method | Behaviour |
|--------|-----------|
| `asString` | Human-readable string conversion (override per class) |
| `printString` | **Debug** representation — self-describing, structural; the REPL default and what nested rendering uses |
| `displayString` | **Display** representation — the string-interpolation `{...}` hook; defaults to `printString`, override for a natural human form |
| `inspect` | Opens an `Inspector` cursor on the receiver (`Inspector on: self`) — a navigable, drillable view (ADR 0095). For the structural Debug string, use `printString`. |
| `show: value` | Write `value` to `Transcript` (returns `self`) |
| `showCr: value` | Write `value` to `Transcript` followed by newline (returns `self`) |

`show:` and `showCr:` are convenience methods on `Object` that delegate to the `Transcript` class-side facade (ADR 0129). Inside an interactive workspace the output goes to the REPL's transcript; everywhere else (`beamtalk run`, `beamtalk test`, releases) it is one plain `Logger` notice per call in the `[beamtalk, user, transcript]` domain, so they are always safe to call and return `self`. It is the program's output, not a log message: the node's log level (`Logger logLevel:`, `logger_level` in `sys.config`) does not drop it. Programs should prefer `Logger` or `Console`; `Transcript recent` and `Transcript clear` are workspace-only and raise `no_workspace` elsewhere:

```beamtalk
// Cascaded output
Transcript show: "Hello"; cr; show: "World"

// show:/showCr: on any object — nil-safe
42 show: "value: "
42 showCr: "hello world"
```

`Transcript show:` accepts any `Printable` value, so custom classes that conform to `Printable` work directly with `Transcript show:` without manual `asString` conversion.

### Navigable Inspector (ADR 0095)

`printString` renders an object to *one* string. The **Inspector** lets you *navigate into* it — drill through fields, render across surfaces (REPL text tree, MCP/browser wire form), and re-snapshot live actor state. `anObject inspect` is the shorthand for `Inspector on: anObject`; it returns a cursor, **not** a string.

```beamtalk
i := (Point x: 3 y: 4) inspect      // an Inspector cursor (#value kind)
i fields                            // the drillable InspectorField records (x, y)
i at: #x                            // Result(Inspector) — a child cursor on the value 3
(i at: #x) unwrap subject           // => 3
i printString                       // an indented text tree (Inspector(Point) + fields)
```

**One polymorphic class, four `kind`s.** A single `Inspector` carries a `kind` tag rather than a subclass per kind — classification lives in the runtime shim:

| `kind` | Subject | Fields are… |
|--------|---------|-------------|
| `#value` | an immutable `Value` (or scalar) | its slots, in ADR 0094 sort order (`#slot`) |
| `#actor` | a live actor | a lazy, timeout-guarded `sys:get_state` snapshot of its state |
| `#collection` | `List`/`Array`/`Set`/`Dictionary`/`Bag` | a **window** (page size 50) of `#element` / `#association` fields |
| `#foreign` | a non-Beamtalk OTP process | best-effort `process_info` + a guarded state snapshot (`#processInfo`) |

A wedged, dead, or non-`sys` actor degrades to a single `#status: #unavailable` field — it never crashes.

**Navigation is immutable.** Every navigation message returns a *new* cursor, so a UI can hold several at once:

| Message | Returns |
|---------|---------|
| `fields` | `List(InspectorField)` — the current window of drillable fields |
| `at: key` | `Result(Inspector)` — a child cursor on that field's value (`#no_such_field` on a miss) |
| `parent` / `root` | the parent cursor / the top of the drill path (`nil` parent at the root) |
| `path` | the breadcrumb of drilled keys from the root |
| `refresh` | a fresh cursor on a newly-captured snapshot (the original is unchanged) |
| `size` | the cheap full element count (for `#collection`), else the field count |
| `page: n` | `Result(Inspector, Error)` — a cursor on the `n`-th window (1-based) of a large collection; an error (`#not_a_collection`) on a non-collection |
| `printString` / `printStringExpanded: depth` | the indented text tree (depth 1 = immediate fields) |
| `asDictionaries` / `asDictionary` | the typed cross-surface wire form (one dict per field / the cursor envelope) |

Each `InspectorField` is an immutable `Value` record with `name` (the navigation key), `label`, `value`, `kind`, and `drillable` (`isLeaf` is its negation).

**`evaluate:` is values-only.** On a `#value` cursor, `i evaluate: "self x + self y"` compiles and runs the expression with `self` bound to the inspected value, returning a `Result` — failures are `Result error:`, never a raise. The one exception is a `^` (non-local return) from a block captured elsewhere and run by the expression: it is control flow, not a failure, so `evaluate:` re-raises it to its home method (BT-3735). If the home method has already returned (a stale `^`), nothing catches it and the enclosing eval/dispatch boundary reports it as a structured error. On an `#actor` cursor it returns `Result error:` with kind `#actor_eval_unsupported` (actor evaluate-in-context is a deferred §7 follow-up). Live updates are **poll-only**: re-issue `refresh`.

```beamtalk
i := (Point x: 3 y: 4) inspect
(i evaluate: "self x * 10") unwrap        // => 30
(i evaluate: "self nonesuch") isError     // => true  // a Result error:, not a crash
```

**Deferred §7 seams** (not in v1): actor evaluate-in-context (live routing), per-class `inspectorFields` custom views, `sealedFromInspection`, and push live updates (poll-only for now).
