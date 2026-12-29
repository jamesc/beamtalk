# Types

Part of the [language guide](beamtalk-language-features.md): annotations, typed classes, `late` slots and what the checker reports.

## Gradual Typing (ADR 0025)

Beamtalk supports **optional type annotations** and **typed classes**. Type checks are compile-time warnings (not hard errors), so interactive workflows remain fast.

### Typed Class Syntax

```beamtalk
typed Actor subclass: TypedAccount
  state: balance :: Integer = 0
  state: owner :: String = ""

  deposit: amount :: Integer -> Integer =>
    self.balance := self.balance + amount
    self.balance

  balance -> Integer => self.balance
```

### `late` Slots (ADR 0124)

**A nilable slot is not automatically a `late` candidate.** The question
`late` answers is narrow: is this slot acquired exactly once, by an
explicit lifecycle call, and correct for as long as it stays assigned —
never whether its type merely *permits* `nil`. Most nilable slots in real
Beamtalk code use `nil` to mean something else, and converting them to
`late` would be wrong. Exdura's timer manager resolves its dependencies by
name on **every** read, deliberately, so that a supervisor restart of
either dependency is picked up automatically instead of leaving a stale
reference behind:

```beamtalk
typed Actor subclass: TimerManager
  // (ADR 0079) instead of passing live refs, since neither exists yet
  // when the child spec is built. `engine`/`eventStore` resolve fresh by
  // name in that case, so a `rest_for_one` restart of either is picked up
  // automatically instead of leaving a nil/stale field.
  state: engine :: WorkflowEngine | Nil = nil
  state: eventStore :: EventStore | Nil = nil
```

An ordinary method (`currentEngine`/`currentEventStore`, on the sibling
`ExduraClient`) does the by-name lookup on every call. If `engine` were
converted to `late state: engine :: WorkflowEngine` and assigned once from
a resolved reference, a later restart of `WorkflowEngine` would leave the
stale pid behind, unnoticed — exactly the failure this slot exists to
avoid, and exactly what `late` cannot express: a `late` slot is
absent-or-assigned, never "assigned, but now to the wrong thing." So the
distinguishing question is never *"can this hold `nil`?"* — it is **"would
a stale, already-assigned value here be wrong?"** If yes, the slot stays
nilable and keeps resolving fresh in an ordinary method, the way
`currentEngine` does — that method stays a method, not a slot kind; `late`
has no "recompute on every read" mode and does not try to. Convert only a
slot in the other shape: acquired exactly once by an
explicit lifecycle call (open a subprocess, start a listener, attach a
resource) and correct for the rest of that resource's life — Symphony's
`CodexClient proc` below.

`late` is a declaration-level modifier on `state:` for a slot
in that second shape — legitimately unassigned after `initialize`, acquired
later by an explicit lifecycle call — instead of being declared nilable and
nil-checked at every read:

```beamtalk
typed Actor subclass: CodexClient
  late state: proc :: Subprocess   // not `proc :: Subprocess | Nil = nil`
  state: workspacePath :: String

  launch -> Nil =>
    self.proc := Subprocess open: "/bin/bash" args: #() dir: self.workspacePath
```

The modifier precedes the declaration keyword, matching the class-header
modifier position (`sealed typed Actor subclass: …`). It requires a type
annotation, and that type must not admit `Nil` and must have no default
value — a `late` slot has exactly two states, absent and assigned, and its
declared type is always non-nilable. **Five compile-time Errors govern
where `late` may appear:**

1. `late field:` on a `Value` — a Value is fully constructed and never
   reassigned (below).
2. `late state:` with no type annotation — the point of
   `late` is a non-nilable *declared* type, and an untyped slot already
   defaults to `nil` with no check.
3. `late state:` on a type that admits `nil` — a syntactic
   `T | Nil`, but also `Object` and `ProtoObject` (`nil` is an instance of
   both), `Dynamic` (which accepts every value unchecked), and any alias
   or protocol that admits `nil`. A slot whose type already admits `nil`
   is never in the state `late` describes.
4. `late state:` with a default value — a slot with a
   default is never unset.
5. `late state:` on a `native:` Actor, or `late state:`/`field:` on
   `Object` — already errors before `late` is even considered (ADR 0056
   forbids `state:` on a `native:` Actor; ADR 0067 gives `Object` no
   instance data at all), and `late` does not change that.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
late state: x            // error (2): requires a type annotation
late state: x :: T | Nil // error (3): drop `late` or narrow the type to exclude nil
late state: x :: Object  // error (3): `nil` is an `Object`, so the type admits nil
late state: x :: T = v   // error (4): a slot with a default is never unset
```

`late` is rejected on a Value's `field:` (error 1) — a Value is fully
constructed by `new`/`new:`/its keyword constructor and never reassigned,
so "assigned later" has no meaning; make the field optional
(`| Nil = nil`) or hold the resource in an Actor instead. Outside
declaration position `late` stays an ordinary identifier (`late := 1`) or
method name.

**Slot kinds and `fieldKinds`/`allFieldKinds`.** Every declared slot has a
*kind* — `#eager` (the default, no modifier) or `#late` — reflectable via
`Behaviour>>fieldKinds` (this class's own slots only) and `allFieldKinds`
(this class's plus every inherited slot, the flattened chain, mirroring
`fieldNames`/`allFieldNames`):

```beamtalk
CodexClient fieldKinds
// => #{#proc => #late, #workspacePath => #eager}
```

This draws the identical instance-vs-declared line `fieldNames`/
`allFieldNames` already draw (ADR 0035): **`Cls fieldKinds`/
`Cls allFieldKinds` answer the declared schema** — a `late` slot is always
listed there, assigned or not — while **an instance's `fieldNames` answers
the keys actually present in its state map**, so an unassigned `late` slot
is *not* listed there. That is why `c fieldNames` silently omitting `#proc`
and `c hasField: #proc` answering `false` read as the same fact seen from
two angles, not a contradiction: one reports declared shape, the other
reports assignment.

A `late` slot is excluded from the post-`initialize` definite-assignment
check. Reading it before assignment raises `UninitializedStateError` —
and "before assignment" means exactly that its key is absent from the
state map. Presence — not value — is assignment: if an open-world writer
(`spawnWith:` with a non-literal map, `fieldAt:put:`, `perform:`) has
planted a `nil` there without going through ordinary `self.slot :=`
assignment, the key is present and the read answers `nil`, exactly as
`hasField:` reports it assigned (BT-4061). `late` does not make a
non-nilable declared type sound against those writers; it makes the direct
read and `hasField:` agree on what "assigned" means. `self.slot` (or
`fieldAt: #slot`) is the raising direct read; `hasField: #slot` is the
non-raising presence test to ask first — `Object`'s `hasField:`/
`clearField:` (ADR 0035's `field`-prefixed reflection family) make a
`late` slot usable, not just declarable: `hasField:` answers whether it is
currently assigned, and `clearField:` returns it to unassigned so it can be
acquired again (`maps:remove`, not a sentinel value):

```beamtalk
typed Actor subclass: CodexClient
  late state: proc :: Subprocess
  state: workspacePath :: String

  launch -> Nil =>
    self.proc := Subprocess open: "/bin/bash" args: #() dir: self.workspacePath

  stopProcess -> Nil =>
    (self hasField: #proc)
      ifTrue: [self clearField: #proc]
    nil
```

`hasField:` and `clearField:` are declared on `Object`, so they answer for
every receiver, not only `late`-slot actors: `hasField:` on a `Value`
answers whether the named field is declared, and on a primitive (`Integer`,
`String`, …) always answers `false` — never raises. `clearField:` on a
`Value` is the same "Cannot modify slot on value type" error `fieldAt:put:`
already raises, since a `Value` is fully constructed and never reassigned.
A class has no slots (ADR 0153), so none of these reflection sends reach a
class: `SomeClass fieldAt: #x`, `fieldAt:put:`, `hasField:` and `clearField:`
raise `does_not_understand`, as does `self fieldAt: #x` inside a class method.
Read a class's constant with its class method (`SomeClass x`). A class that
defines a class method of one of those names answers it on every route.

**Supplying a `late` slot via `spawnWith:` counts as assigned** — this is
legitimate dependency injection (substituting a value for a slot normally
acquired by a lifecycle call), not a violation of "absent until assigned":
see the `spawnWith:`-injection clause beside the `spawnWith:` key-checking
rule in [Actor Message Passing](guide-actors.md#actor-message-passing) below.
**Converting a slot between eager and `late` (or back) is a shape
change and bumps `shapeVersion:`** — see
[Chain and reconcile semantics](guide-live-code.md#chain-and-reconcile-semantics) for the
reconcile-table row and the reload-time tooling finding that flags a flip
landing without a version bump.

**Unguarded late-slot reads in lifecycle hooks.** A direct `self.slot` read
of a `late` slot inside `terminate:` or `handleInfo:` (or one level of
self-send from either) that isn't guarded by `(self hasField: #slot)
ifTrue: [...]` produces a compile-time warning (`unguarded-late-read`
diagnostic category). In `terminate:` a raised error is swallowed
(`terminate/2`'s dispatch is `try`-wrapped), so an `UninitializedStateError`
from an unguarded read there never surfaces and the cleanup is silently
skipped. In `handleInfo:` the error crashes the server (ADR 0134), so an
unguarded read turns an ordinary message into a crash and restart. The
fix is the `hasField:` guard shown above, not a suppression — like
`definite-assignment`, there is no site-level `@expect` category for this
diagnostic. Per-project severity is configurable via the `[diagnostics]`
table (`unguarded-late-read` key — see the
[Package Management guide](beamtalk-packages.md#diagnostics-section)).

### Definite Assignment (ADR 0124)

The compiler checks, at a class's construction site, that every declared,
typed, non-nilable, no-default, non-`late` slot is guaranteed a real value —
the same predicate ADR 0078's runtime backstop already used for Actors, now
also checked statically, and now for Values too.

**The predicate.** A `state:`/`field:` slot *requires definite assignment*
when it carries a type annotation, has no default value, its declared type
does not admit `Nil` (resolving [aliases](guide-unions-and-shapes.md#named-type-aliases-type-declarations-adr-0108)
and intersection/negation operators), and it is not declared `late`:

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
state: count :: Integer            // requires assignment
state: label :: String | Nil       // no — Nil is a valid value
state: count :: Integer = 0        // no — has a default
state: count                       // no — untyped, defaults to nil
late state: proc :: Subprocess     // no — declared assigned later (see above)
```

**Where it reports: the construction site, not the declaration.** A
declaration alone is not enough evidence — the slot might be supplied at
every real call site — so the diagnostic fires on `Cls spawn` / `Cls new`,
or a literal-map `Cls spawnWith: #{...}` / `Cls new: #{...}` that omits the
slot; only a *literal* map is inspected, the same boundary the `spawnWith:`
key-checking rule above uses:

<!-- btskip: does not run as written: Cannot call 'spawn' on Connection -->
```beamtalk
typed Actor subclass: Connection
  state: socket :: Socket
  state: retries :: Integer = 0

Connection spawn
//         ^ warning: `Connection` declares `socket :: Socket` with no
//           default, and no `initialize` in its chain assigns it.
//           `Connection spawn` supplies no `socket`, so it may raise
//           `UninitializedStateError`
```

**The four fixes**, named in the diagnostic's hint: supply the slot at the
construction site, give it a default value, widen its type to admit `Nil`,
or declare it `late` (Actors only, since `late field:` is rejected on a
Value — see above).

**The Actor/Value asymmetry.** For an `Actor subclass:`, this diagnostic is
an early warning in front of ADR 0078's existing runtime check — a spawn it
flags was already going to raise `UninitializedStateError`, just later, at
spawn time instead of at compile time. **For a `Value subclass:`, it is the
*only* check there is** — Values have no `initialize` and no
post-construction runtime validation, so `StoredSnapshot new` on a
typed-no-default field silently yields an instance holding `nil` behind a
declared non-nilable type, with nothing to catch it at runtime. That makes
the default `Warning` severity a real gap, not merely an advisory one, for a
Value-heavy codebase — see escalation below.

**The deserialization limit.** A Value built by deserialization has no
construction site at all:

```beamtalk
typed Value subclass: StoredSnapshot
  field: state :: ReplaySnapshot   // typed, no default

  class fromBinary: content :: Binary -> StoredSnapshot =>
    result :: StoredSnapshot := Binary deserialize: content
    result
```

`Binary deserialize:` is not `new`/`new:`, so the check never inspects this
site — the local type annotation on `result` is an assertion at a
type-erasure boundary, not something the checker can verify, and nothing is
reported here (consistent with the open-world silence of
[ADR 0100](ADR/0100-open-world-diagnostic-policy.md) where knowledge is
absent). A class in this position should default the field or widen it to
`| Nil`.

**Severity and `@expect`.** The diagnostic is `Warning` when the checker's
knowledge is complete — the ancestor chain is fully known, no ancestor is
`native:`, and (for Actors) no `fieldAt:put:`/`perform:` write anywhere in
the class is invisible to the must-analysis — and `Hint` otherwise. There is
**no dedicated `@expect` category** for this diagnostic, by design: `late`
is the language construct that opts a slot out, not an annotation that
silences a warning about it. A test that deliberately constructs an
instance with the slot left unassigned suppresses the diagnostic with
`@expect all`.

**Escalating to `Error`.** Per-project severity is
[ADR 0100](ADR/0100-open-world-diagnostic-policy.md) Rule 3's `[diagnostics]`
table (`definite-assignment = "error"` in `beamtalk.toml` — see the
[Package Management guide](beamtalk-packages.md#diagnostics-section)).
Because a Value's `Warning` has no runtime backstop, a Value-heavy codebase
has more reason to make that escalation than an Actor-heavy one — provided
the bare-`new`-override check is in place: a class that defines its own
`class new`/`new:` already exempts that construction site, the same as any
other override of the auto-generated constructor.

### Annotation Forms

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// Unary return annotation
getBalance -> Integer => self.balance

// Keyword parameter annotation
deposit: amount :: Integer => self.balance := self.balance + amount

// Binary parameter + return annotation
+ other :: Number -> Number => other

// Multiple keyword parameters with annotations
sum: left :: Integer with: right :: Integer -> Integer => left + right

// Union type annotations parse (full checking is phased in)
maybeName: flag :: Boolean -> Integer | String =>
  ^flag ifTrue: [1] ifFalse: ["none"]

// Self return type — resolves to the static receiver class at call sites
// (only valid in return position, not parameters)
select: block :: Block(E, Boolean) -> Self =>
  self species withAll: (self inject: #() into: [:acc :each |
    (block value: each) ifTrue: [acc addFirst: each] ifFalse: [acc]
  ]) reversed

// At call sites, Self resolves to the static receiver type:
// (aList select: [:each | each > 0])  — inferred return type: List(Integer)
// (aSet select: [:each | each > 0])   — inferred return type: Set(Integer)

// Self(R) — the receiver's class with new type arguments (see below)
collect: block :: Block(E, R) -> Self(R) =>
  self species withAll: (self inject: #() into: [:acc :each |
    acc addFirst: (block value: each)
  ]) reversed

// Self also substitutes inside nested generic return types
class named: name :: Symbol -> Result(Self, Error) => ...
// (Counter named: #c) — inferred return type: Result(Counter, Error)

// On parameterised receivers, Self preserves type arguments:
// (Box(Integer) new) someMethod — where someMethod -> Result(Self, Error)
//   inferred return type: Result(Box(Integer), Error)

// Self class — the receiver's metatype, i.e. the class object (ADR 0083).
class -> Self class => @intrinsic "class"
// (Counter new) class — inferred type: the metatype-of-Counter (rendered
// `Counter class`). Sends are routed class-side: `(Counter new) class new`
// infers a Counter instance, and `(Counter new) class instanceCount`
// type-checks against Counter's class-side methods.

// <ClassName> class — a named class metatype annotation.
// Valid in any type position (fields, parameters, return types, locals).
// Resolves to the metatype-of-<ClassName> (a tracked type, ADR 0083), so
// class-side methods on that class resolve without false DNU warnings, and a
// class value flows with type through variables, collections, and FFI returns.
// The metatype is name-only — the class object is unparameterized (ADR 0068),
// so there is no `List(E) class`, only `List class`. Type-erased at runtime.
field: actorClass :: Actor class | nil = nil
// After `actorClass isNil ifTrue: [^nil]`, actorClass is narrowed to
// `Actor class` — class-side methods like `isSupervisor` type-check.

// Class literal inference: a bare class literal (`Counter`) infers as the
// metatype `Counter class`, so class values stored in variables, collections,
// or returned from FFI calls route class-side sends correctly without annotation.
klass := Counter            // inferred Counter class (the metatype)
klass new                   // inferred Counter (an instance)
klass instanceCount         // resolves class-side method

// Metatype subtyping: `C class <: Class <: Behaviour <: Object`, so a class
// value satisfies `:: Class` / `:: Behaviour` parameters and `List(Behaviour)`
// FFI returns. `new` on a *concrete* class metatype infers an
// instance of that class; on an *abstract* class (e.g. `Collection`,
// `Behaviour`) it stays Dynamic — instantiating an abstract class is an error.

// <Protocol> class — a protocol metatype annotation (ADR 0144). For a
// protocol `P`, `P class` is the class object of *any* class conforming to
// `P`: `C class <: P class` iff `C conformsTo: P` (the same structural check,
// open-world rules included). Sends resolve against `P`'s `class`
// requirements (typed from their declared signatures), then the class-object
// protocol every class answers (`name`, `printString`, `respondsTo:`, …).
// `new` infers `P` unless `P` declares `class new`. A value that
// *is* a protocol object is typed `:: Protocol`. See Class Method Requirements.
field: transport :: Transport class = TCPTransport
// `self.transport send: s data: d` is checked against `Transport`'s
// `class send:data:` requirement and typed `Result(Nil, Object)`.

// Block parameter annotations — accepted by the parser and preserved by
// `beamtalk fmt`. A union (or `&`/`\` chain) needs grouping parens so its
// `|` doesn't swallow the block's own `|` parameter separator.
#(1, 2, 3) collect: [:x :: Integer | x + 1]
self run: [:x :: (Integer | String) | x]
```

**`Self(T)` — the receiver's class with new type arguments.** A method on a generic class may declare `-> Self(T1, …, Tn)`: the receiver's own class, with the *declaring* class's type parameters replaced, in order, by `T1…Tn`. `Collection(E)` declares `collect:` and both `parallelCollect:` forms `Block(E, R) -> Self(R)`, so mapping changes the element type and keeps the class: a `List(Integer)` collected to strings is a `List(String)`, a `Set(Integer)` a `Set(String)`, and a `Dictionary(K, V)` (which extends `Collection(V)`) a `Dictionary(K, R)` — a receiver parameter the declaring class's parameter does not land in keeps its argument. A receiver class that fixes the parameter (`Interval` extends `Collection(Integer)`) has nowhere to put `R`, so the result is the declaring class re-parameterised, `Collection(R)`; `Interval` overrides `collect:` to say `List(R)`. A class with no type parameters that inherits the declaring class unparameterised (`Tuple`, `String`) answers its own class, as plain `Self` does. An untyped block gives `Dynamic` for `R`. Inside the declaring method the body is checked against the declaring class re-parameterised (`Collection(R)`), and an override's return type must fit `Self(…)` as it resolves for the overriding class (`List>>collect: -> List(R)`, `Interval>>collect: -> List(R)`, `String>>collect: -> String`). `Self(…)` is only allowed as the whole return type of an instance method on a generic class, with one argument per type parameter: in a parameter, field, local, protocol, class-side method or nested type (`Self(R) | Nil`) it is an error, as are `Self(…)` on a class with no type parameters and the wrong number of arguments.

A `-> Self class` method must answer the receiver's own class or a subclass of it: `species -> Self class => List` on a class that is not a `List` is an error, because a subclass's receiver would get the wrong class back. Declare the class it answers instead (`species -> List class => List`).

### Current Semantics

- Type mismatch diagnostics are warnings, never compile-stopping errors. The exceptions are a `-> Self class` method that answers a class outside its own hierarchy (see above), a destructuring pattern that is certain to fail (the wrong number of elements, or a literal of the wrong kind), and [match exhaustiveness](guide-pattern-matching.md#match-expression): a `matchExhaustive:` that is not proven exhaustive, and a `match:` with constructor arms (`Result ok:`) that leaves out a variant.
- Invalid annotation forms (e.g., `Self` in parameter position) are errors.
- `typed` classes require parameter/return annotations on non-primitive methods.
- Data annotations (`field: x :: Integer = 0` on Value, `state: x :: Integer = 0` on Actor) are checked for defaults and assignments. When a type annotation is present, the default value is optional (`field: x :: Integer` / `state: x :: Integer`) — the type annotation is the contract, and `nil` is used internally.
- Local variable annotations (`name :: Type := expr`) declare the binding's type at type-erasure boundaries. See [Local Variable Type Annotations](#local-variable-type-annotations) below.
- Complex annotations (e.g., unions/generics) are parsed and accepted; deeper checking is phased in.
- Block parameter annotations (`[:x :: Integer | ...]`) type the parameter and win over any inferred type (BT-4102); an annotation unrelated to the expected parameter type warns. A union, `&` or `\` type goes in parentheses, `[:x :: (Integer | String) | ...]`, because the first `|` ends the block's parameters; without them it is a compile error that shows how to write it (BT-7098). Without an annotation, parameter types are inferred from the enclosing message signature, from a method's declared `-> Block(P, R)` return type (block literal as the tail expression or a top-level `^`), or from an annotated local (`f :: Block(P, R) := [:x | ...]`). Block literals inside `#{...}`/`#(...)` literals get no push-down; annotate their parameters. A method-local or class-level type variable in a method or block parameter annotation (`foo: x :: E`, `[:y :: E | ...]`) resolves through the enclosing method's substitution, which inside the method body is the identity: `E` is a rigid placeholder, the same type a `-> E` return annotation names, so it flows between parameters, block parameters and the return type without warnings. It is never `Dynamic`, never the callee's binding for a same-named variable, and is treated as compatible with any type in mismatch checks (BT-4210).
- Override and protocol-conformance return types are checked: a subclass method whose return type is incompatible with the parent's declared return type now warns, and a `uses:` provision whose return type is incompatible with the protocol's declaration now warns (BT-4175). Parameter types were already checked. An override's parameter may be wider than the parent's and its return type narrower, never the other way round. A class and a protocol compare by conformance: a parent's `Circle` parameter may become `Drawable` when `Circle` conforms, and a parent's `-> Drawable` may become `-> Circle`.
- `Self` in return position resolves to the static receiver class. Using `Self` as a parameter type is an error (unsound with subclassing).

### Names a Variable Cannot Have

`nil`, `true`, `false`, `self` and `super` have a fixed meaning. As the name of a local variable, a method or block parameter, or a variable in a pattern, they are a compile error (BT-7322); only `nil` may stand in a `match:` arm, where it tests for `nil`. A variable named `nil`, `true`, `false` or `super` could never be read back. One named `self` could, but only in part: `self name` would go to the variable, while `self.name` would still read a field of the method's receiver.

```beamtalk
nil := 5
// => ERROR: `nil` cannot be the name of a local variable
[:true | true] value: 5
// => ERROR: `true` cannot be the name of a block parameter
```

A block parameter may be `self`: a method given to a [`ClassBuilder`](guide-classes-and-values.md#programmatic-class-creation-classbuilder-adr-0038--adr-0084) as a block takes its receiver that way (`[:self | self name]`). In any other block, use another name, because of that same split. A field may have any of the five names, because it is always read through its receiver (`self.nil`).

### Local Variable Type Annotations

Local variables can carry a type annotation using `name :: Type := expr`. The declared type overrides the inferred type of the right-hand side, which is useful at type-erasure boundaries (FFI returns, deserialization, untyped APIs). The annotation is erased at codegen — there is no runtime effect.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
x :: Integer := 42
dict :: Dictionary := Binary deserialize: content
name :: String | nil := dictionary at: "name"
r :: Result(Integer, Error) := computeSomething
```

Supported type forms: simple (`Integer`), parametric (`Result(T, E)`), and union (`String | nil`).

**Type checking:** The compiler warns when the RHS type is unrelated to the declared type (e.g., `x :: Integer := "hello"`). Narrowing assertions — where the declared type is more specific than the inferred type, or the right-hand side is `Dynamic` or `Object` — are accepted (BT-2015), but nothing checks them at runtime: `n :: Integer := opts at: #max` is an **unchecked cast**, and if the claim is wrong the failure shows up later and somewhere else. They are visible in two places (BT-4719):

- `beamtalk type-coverage` reports them as their own category: a narrowing-cast count per class and in total, and each one listed under `--detail`. They are not subtracted from the coverage percentage.
- An annotation written through a [type alias](guide-unions-and-shapes.md#named-type-aliases-type-declarations-adr-0108) is judged by what the alias stands for: `n :: Count := …` with `type Count = Integer` is counted and linted like `n :: Integer := …`.
- An opt-in `narrowing-cast` lint flags each one. It is **off by default**, so no package gains a warning until it opts in: set `narrowing-cast = "lint"` (or `"hint"`, `"warn"`, `"error"`) under `[diagnostics]` in `beamtalk.toml`. No `@expect` category suppresses it; `@expect all` does.

Redundant annotations (`ex :: Exchange := self exchange`, the "Redundant type annotation" lint) and widening annotations (`status :: Integer | Nil := nil`) are not narrowing casts and behave as before. `Dynamic` and `Never` RHS types are always accepted. Checked casts are a separate design question (BT-4772).

### Dynamic Type Visibility (ADR 0077)

When the compiler cannot determine an expression's type, it infers `Dynamic`. Beamtalk makes Dynamic visible so you can see exactly where the compiler lacks type information and why.

#### Dynamic with Reasons

Each `Dynamic` type carries a reason explaining why the type could not be determined:

| Reason | Description | What to fix |
|--------|-------------|-------------|
| unannotated parameter | Parameter has no type annotation | Add `:: Type` to the parameter |
| unannotated return | Method has no return type and body could not be inferred | Add `-> Type` return annotation |
| dynamic receiver | Receiver is Dynamic, so message send result is Dynamic | Fix the receiver's type first |
| ambiguous control flow | Control flow produces incompatible types | Add type annotations to branches |
| untyped FFI | Erlang FFI call with no spec or all-Dynamic spec | Add `-spec` to the Erlang module |
| unresolved selector | The receiver's class is known but no visible method answers the selector, and the checker cannot enumerate the class's whole method surface (a `doesNotUnderstand:args:` override, or an ancestor it cannot see). When it can prove the method is absent it reports does-not-understand instead, and the result is not warned on again | Check the selector spelling; use `@expect type` if the class answers it dynamically |
| *(none)* | Fallback — no specific reason available | Shown as plain `Dynamic` |

#### LSP Hover

When hovering over an expression in the editor, the LSP shows the inferred type including Dynamic with its reason:

```text
Identifier: `handler` — Type: Dynamic (unannotated return)
Identifier: `result` — Type: Dynamic (dynamic receiver)
Identifier: `data` — Type: Dynamic (unannotated parameter)
Identifier: `count` — Type: Integer
```

When the reason is Unknown, the hover shows just `Type: Dynamic`. Previously, Dynamic expressions showed no type information at all — the type line was omitted entirely.

### Unknown Type Names

A name in a type annotation must be a class, protocol, type alias or type parameter. One that is none of these is reported as `unknown type`, with a suggestion when a known name is close, in every class, typed or not (BT-6523). Without the warning, a typo would make the annotation an unknown type, which the checker accepts anywhere, so the method would silently be untyped. Every position is checked: `type` alias bodies, superclass and `uses:` type arguments, state, parameters, returns, block parameters, typed locals and the parts of a composite type (`List(Strng)`, `Strng | Nil`, `Block(Strng, Integer)`).

```beamtalk
Value subclass: Tag
  label: s :: Strng -> String => s   // warning: unknown type `Strng`
                                     //          (did you mean `String`?)
```

A class defined in another file of the package or in a dependency is known. In a package (a directory with a `beamtalk.toml`), a name that none of them declares is reported even when the package has only one class; a file compiled without its project is not checked for unknown names when it sees no other class. The warning belongs to the `unresolved_class` category, so `@expect unresolved_class` suppresses it for a class that exists only at runtime. A superclass that none of them declares is reported in the same category (``Unknown superclass `Vlaue`, so `Kid` is compiled as an actor``).

### Typed Class Diagnostics

`typed` classes opt into thorough type checking. In addition to requiring parameter and return annotations on methods, `typed` classes produce warnings for:

#### Missing State Field Annotations

State fields without type annotations produce a warning:

```beamtalk
typed Actor subclass: BankAccount
  state: balance = 0          // warning: Missing type annotation for state field
                               //          `balance` in typed class `BankAccount`
  state: owner :: String = ""  // OK — annotated
```

#### Dynamic Inference Warnings

When an expression in a `typed` class infers as Dynamic (for a root-cause reason like `unannotated parameter` or `unannotated return`), the compiler warns. Propagated reasons like `dynamic receiver` are not warned on separately since the root cause already has its own warning.

```beamtalk
typed Actor subclass: BankAccount
  process: handler =>
    handler doWork    // warning: expression inferred as Dynamic in typed class
                      //          `BankAccount` (unannotated parameter)
```

### Suppressing Type Warnings with `@expect type`

When Dynamic dispatch is intentional (e.g., a method that deliberately accepts any object), suppress the warning with `@expect type` on the preceding line:

```beamtalk
typed Actor subclass: BankAccount
  process: handler =>
    @expect type
    handler doWork    // no warning — suppressed
```

`@expect type` suppresses all type-related warnings on the next expression, including type mismatches, does-not-understand hints, and Dynamic inference warnings. `@expect all` also works as a broader suppression.

A directive that matches nothing is reported as stale. The exception is a file checked without the types of Erlang functions, as `lint`, `check` and `build` check a `.bt` file outside any package: there a `type`, `dnu` or `all` directive (and the other categories that rest on inferred types) is never called stale, because the finding it suppresses may need those types. Likewise a directive that lists several categories is stale only when every one of them was checked: `build` does not judge `@expect dead_assignment, dnu` around a block, since only `lint` looks for that dead assignment.

A directive is not an expression. Write it on a line of its own, before the expression it applies to: `@expect type nil` on one line, or `x := @expect type`, is a compile error. So is a method whose whole body is a directive, and, at the prompt, a directive with no expression or definition below it (the error: `@expect` needs an expression or a definition below it).
