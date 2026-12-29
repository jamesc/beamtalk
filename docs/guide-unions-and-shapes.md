# Unions, Aliases and Shapes

Part of the [language guide](beamtalk-language-features.md): union types, narrowing, named aliases and shape types.

## Union Types and Narrowing (ADR 0068)

### Union Types

Union types express that a value may be one of several types:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// All members must respond to the message
x :: Integer | String := getValue
x asString             // Both Integer and String have asString
x size                 // Warning: Integer does not respond to 'size'
x + 1                  // Warning: String does not respond to '+'
```

The nullable pattern (`String | nil`) is the most common union — Beamtalk's Option/Maybe type:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
name :: String | nil := dictionary at: "name"
name size              // Warning: Nil does not respond to 'size'
```

Similarly, `false` in type position resolves to `False` — used for Erlang FFI patterns:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
entry :: Tuple | false := ErlangLists keyfind: key
```

**Singleton members.** Singleton symbol types (`#foo`, a subtype of `Symbol`) may appear in any type position — including unions — to express a closed set of atom values:

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// a parameter that is an Integer or the sentinel #infinity
withTimeout: ms :: Integer | #infinity => ...

// a closed enum of singletons
restart: policy :: #temporary | #transient | #permanent => ...
```

A singleton receiver resolves methods against `Symbol`'s protocol — `#infinity asString` infers `String`, and an unknown selector produces a DNU hint naming the singleton (e.g. `#infinity does not understand 'frobnicate'`). Equality comparisons (`=:=`, `==`, `/=`, `=/=`) are excluded from this redirect so statically-decidable comparison hints still fire.

Discriminate a singleton union with `=:=` (identity) and the branches narrow — see [Control Flow Narrowing](#control-flow-narrowing).

### Difference and Intersection Types (`\` / `&`)

Beyond `|` (union), type annotations support two more set-theoretic operators ([ADR 0102](ADR/0102-set-theoretic-type-operators.md)):

- **`\` (difference)** — "T without U". Written `Base \ Excluded`, it expresses a co-finite set: every value of `Base` except the named ones. Today this is only meaningful for symbol singletons subtracted from `Symbol` (or from a smaller `\`-chain) — nominal-class difference (e.g. `Object \ Number`) is not yet defined.
- **`&` (intersection)** — the general form of the class/protocol composition ADR 0068 already specified (`Collection(Object) & Comparable`). Class ∩ class reduces via the hierarchy (the narrower class, or `Never` for unrelated sealed classes); class ∩ protocol is the interesting, irreducible case.

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// "any Symbol except #north" — a co-finite atom set
tag :: Symbol \ #north := #south

// chained difference — left-associative, same as subtracting a union:
// equivalent to "any Symbol except {#north, #south}"
heading :: Symbol \ #north \ #south := #east

// union binds looser than difference: `Integer | Symbol \ #foo` is
// `Integer | (Symbol \ #foo)`, not `(Integer | Symbol) \ #foo`
withSentinel: ms :: Integer | Symbol \ #infinity => ...

// intersection: class ∩ protocol (ADR 0068's operator, now general)
describe: value :: Integer & Printable -> String => value asString

// chained intersection — left-associative, same tier as `\`
requires: value :: A & B & C => ...
```

**Precedence** (lowest-binding to highest), all only inside a type annotation — `&` and `\` have this meaning only inside a type annotation; neither is an operator in value position:

| Operator | Meaning | Binding |
|---|---|---|
| `\|` | union | lowest |
| `&` | intersection | middle |
| `\` | difference | middle (left-assoc, same tier as `&`) |
| _(atomic type)_ | class name / singleton / generic | highest |

So `Integer | Symbol \ #foo` parses as `Integer | (Symbol \ #foo)` — `\` binds tighter than `|`. Within one operator, chains are left-associative: `Symbol \ #a \ #b` parses as `(Symbol \ #a) \ #b`, and `A & B & C` parses as `(A & B) & C`.

**Grouping parentheses.** `(...)` is a grouping operator inside a type annotation, just as in value expressions (in addition to its generic-argument use, `Result(T, E)`). A group wraps any annotation — unions, `&`/`\` chains, generics — and groups nest. Grouping is purely syntactic: the parenthesised annotation is the same annotation, so `(Integer)` means `Integer`, and `(A | B) | C` is the same flat three-member union as `A | B | C`.

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// subtract a whole union in one step — equivalent to the chain
// `Symbol \ #a \ #b`, which the algebra normalises to the same result
tag :: Symbol \ (#a | #b) := #c

// a grouped difference as a union member (parens redundant here — `\`
// already binds tighter than `|` — but allowed)
withSentinel: ms :: Integer | (Symbol \ #infinity) => ...
```

Grouping is also how you mix `&` and `\` in one annotation: **mixing them in the same chain without parentheses is a deliberate parse error**, not a left-associative fallback — `A & B \ #c` is rejected with "Cannot mix `&` and `\` in a type annotation without parentheses; parenthesise to disambiguate", because `(A & B) \ #c` and `A & (B \ #c)` differ and neither reading is obviously the intended one. Parenthesise the reading you mean:

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// intersect first, then subtract
narrow -> (A & B) \ #c => ...

// subtract first, then intersect
narrow -> A & (B \ #c) => ...
```

A doubled backslash `\\` in type position — the natural typo for `\` — gets a targeted diagnostic (``Unexpected `\\` in type annotation; did you mean `\` (type difference)?``) instead of a confusing generic parse error.

Difference types show up in [Control Flow Narrowing](#control-flow-narrowing) too: the false branch of a singleton equality test (`x =:= #foo`) narrows `x` to `Symbol \ #foo`, and hover displays that co-finite type directly.

#### When to write `&` or `\`

Most code never needs either operator: the checker infers them for you (see the last part of this section). Write one by hand in two cases.

**`&` — a parameter that must satisfy a class *and* a protocol.** `Collection(Object) & Comparable` ([ADR 0068](ADR/0068-parametric-types-and-protocols.md) § Protocol Composition) accepts a value only if it is a collection *and* conforms to `Comparable`:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
countOrdered: items :: Collection(Object) & Comparable -> Integer => items size
```

At a call site the checker tests both halves. `self countOrdered: "abc"` compiles (a `String` is a `Collection` and is `Comparable`). `self countOrdered: 42` is rejected with an `Argument 1 of 'countOrdered:' … expects Collection(Object) & Comparable, got Integer` diagnostic, and `self countOrdered: #(1, 2)` is rejected because `List does not conform to protocol Comparable`. The wording of these messages may change. Both halves count: with a parameter `n :: Integer & Comparable`, `"seven"` and `3.5` are rejected (each is `Comparable` but not an `Integer`), and an argument whose class does not conform to the protocol is rejected even when it passes the class half. Inside the method, `items` is typed as the intersection and answers what any of its members answers: `items size` (from `Collection`) and `items < other` (from `Comparable`) are accepted, and `items frobnicate` draws a `does not understand` warning. The rule also covers a `&` or `\` combined with a union, through aliases at any depth: with `(Symbol \ #north) | Nil`, `#north` is rejected while `#south` and `nil` are accepted, and with `(Integer | String) & Comparable`, `3` and `"s"` are accepted while `3.5` is rejected. An alias to a protocol counts as that protocol on either side of `&` (`Animal & Noisy` with `type Noisy = Barker` requires `Barker`). Use a plain protocol type when only one half matters; `&` earns its keep when a class constraint and a protocol constraint both do. Two unrelated sealed classes intersect to `Never`, so `Integer & String` is never useful.

**`\` — documenting a symbol set with members ruled out.** Only symbol singletons can be subtracted, and only from `Symbol` (or from an earlier `\`-chain). `Object \ Number` is not defined; see the limit above.

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
describeHeading: heading :: Symbol \ #north -> String => heading asString
```

At a call site, `self describeHeading: #south` compiles, while `self describeHeading: #north` is rejected with `Argument 1 of 'describeHeading:' … expects Symbol \ #north, got #north`. A plain `Symbol` is rejected the same way, because it might be `#north`; a value a guard has already narrowed (see the next example) is accepted. An untyped (`Dynamic`) argument is accepted, as for any other parameter type, and is flagged by the "Dynamic in typed class" lint inside a `typed` class. The same rule applies when a value flows into an annotated local: a plain `Symbol` draws a `Type mismatch` warning until a guard has narrowed it. For a closed set of tags, prefer a [`type` alias](#named-type-aliases-type-declarations-adr-0108) of a union; reach for `\` when the set is *open* and you want to exclude a few reserved members (`type PublicTag = Symbol \ (#reserved | #internal)`).

**What the checker infers.** The same operators appear in inferred types and diagnostics, so you can read them without having written them:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
stopOrGo: signal :: Symbol -> String =>
  signal =:= #stop ifTrue: [^"stopped"]
  rest :: Symbol \ #stop := signal   // narrowed by the guard, so this is accepted
  rest asString

incrementIfInteger: x :: Object -> Integer =>
  (x isKindOf: Integer) ifFalse: [^0]
  x + 1                              // x is Integer for the rest of the method
```

- After `signal =:= #stop ifTrue: [^...]` (or `==`), `signal` is `Symbol \ #stop` for the rest of the method. Annotating a local with a *narrower* type than the checker knows, such as `kept :: #stop := signal` after the guard, reports `Type mismatch: declared as #stop, got Symbol \ #stop`.
- After `(x isKindOf: Foo) ifTrue: [^...]`, the checker tracks the rest of the method as `T \ Foo`. It appears in diagnostics (for example ``comparison can never be true: `Object \ Integer` is never a `Integer` ``) but it is a display of the narrowing, not a type you can usefully annotate by hand.
- A `match:` over a closed singleton union reports what its arms left out, again as a residual: with arms for `#north`, `#south` and `#east` only, a scrutinee typed `#north | #south | #east | #west` gets the advisory warning ``non-exhaustive match: `#west` is not handled (residual type: `#west`)``. Add the missing arm or a `_ ->` wildcard.

The examples above are compiled with the rest of the stdlib tests, in `stdlib/test/set_theoretic_docs_examples_test.bt`. The residual warning is a warning, so it is pinned separately in `test-package-compiler/cases/set_theoretic_operators/main.bt`. See [ADR 0102](ADR/0102-set-theoretic-type-operators.md) for the operators and [ADR 0068](ADR/0068-parametric-types-and-protocols.md) for protocols.

### Named Type Aliases (`type` Declarations) (ADR 0108)

A `type` declaration names an existing type annotation for reuse across signatures:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
/// How a supervised child restarts after exit.
type RestartStrategy = #temporary | #transient | #permanent

type OptionalString = String | Nil
type JsonKey = String | Symbol
type Timeout = Integer | #infinity
type PublicTag = Symbol \ (#reserved | #internal)
type PrintableInt = Integer & Printable

// A union too long for one line may lead with its own `|`, which is how
// `beamtalk fmt` writes it: `type Kind =` alone, then `| member` lines.
type Kind =
  | #does_not_understand | #arity_mismatch | #immutable_value | #runtime_error
  | #index_out_of_bounds | #empty_collection | #empty_queue | #not_found
```

**Transparent, not nominal.** `RestartStrategy` and `#temporary | #transient | #permanent` are the same type — a reference to the alias expands to its right-hand-side annotation everywhere type annotations are resolved: parameter types, return types, typed locals, both sides of `|`/`\`/`&`, [narrowing](#control-flow-narrowing), and `match:`/`matchExhaustive:` exhaustiveness. Two aliases with the same expansion are interchangeable, and there is no runtime tag distinguishing them — a `RestartStrategy` value *is* the atom `temporary`, exactly the value a hand-written union annotation would carry. A `type` declaration is erased entirely at compile time: no BEAM module, no runtime object, no live process.

**A file may declare only aliases.** A source file with `type` declarations and no class or protocol is valid. `beamtalk build`, `check`, `test`, the REPL package load (`:sync`, `Workspace load:`) and MCP `load_project` all accept it, and the other files of the package resolve its aliases. Stdlib keeps each alias beside the one class it belongs to, but nothing requires that.

```beamtalk
type Direction = #north | #south | #east | #west

Object subclass: Compass
  heading: h :: Direction =>
    h matchExhaustive: [
      #north -> 0;
      #south -> 180;
      #east  -> 90;
      #west  -> 270
    ]

  defaultHeading -> Direction => #north
```

**`type` is a contextual keyword.** It is recognized only at top-level declaration position via a three-token lookahead (`type` + uppercase identifier + `=`). It remains a legal identifier everywhere else — `type := 5`, `foo type`, `type printString` are all unaffected.

**Exhaustiveness is inherited, not new.** Because an alias reference expands to its structural annotation before any checker runs, the [advisory `match:` warning and asserted `matchExhaustive:` error](guide-pattern-matching.md#match-expression) apply exactly as they would to the spelled-out union — no new exhaustiveness machinery. Adding a member to the alias declaration makes every `matchExhaustive:` over it non-exhaustive in one edit:

<!-- btskip: does not run as written: cannot verify 'matchExhaustive:' is exhaustive — scrutinee type 'Dynam -->
```beamtalk
heading match: [
  #north -> 0;
  #south -> 180;
  #east  -> 90
]
// ⚠ Warning: non-exhaustive match: `#west` is not handled (residual type: `#west`)

heading matchExhaustive: [
  #north -> 0;
  #south -> 180;
  #east  -> 90
]
// ⛔ Error: non-exhaustive matchExhaustive: `#west` is not handled (residual type: `#west`)
```

A value outside the named union is flagged the same way an inline union would be:

```beamtalk
p :: RestartStrategy := #premanent
// ⚠ Warning: Type mismatch: declared as RestartStrategy
//    (#temporary | #transient | #permanent), got #premanent
```

**Exported by default, like classes and protocols.** A `type` declaration is visible to any package that depends on the declaring one, unless marked `internal`:

```beamtalk
internal type ParserState = Integer | String
```

An `internal` alias is package-private, following the same model as [class- and method-level `internal`](guide-names-and-visibility.md#visibility-and-access-control-adr-0071) (ADR 0071): usable within the declaring package, a compile error to reference from outside it. Because aliases are transparent, referencing an internal alias from a *public* signature is also a compile error even within the same package (the same "leaked visibility" rule 0071 already applies to internal classes) — and so is reaching one through the expansion of a public alias, since a public alias has no "internal signature" escape hatch of its own:

```beamtalk
internal type Priv = Integer
type Pub = Priv | String
// ⛔ Error: Internal type alias 'Priv' appears in the expansion of
//    public type alias 'Pub'
```

**Constraints:**

- Single-letter names are rejected at parse time — reserved for [ADR 0068's implicit method-local type parameters](guide-generics-protocols-traits.md#parametric-types--generics-adr-0068): `type T = Integer | Nil` is a declaration error.
- Alias names share the class/protocol namespace: declaring an alias with the same name as an existing class or protocol (or vice versa) is a compile error.
- Two aliases whose names differ only in capitals and underscores (`MyType` and `My_type`) cannot be used in one class, also when they come from different files: both would become the Erlang type `my_type()`. This is a compile error; rename one of them. At the REPL, declaring one while the other is loaded is an error too.
- The RHS accepts any type annotation: unions (`|`), singletons (`#foo`), generics (`List(Integer)`), difference (`\`), intersection (`&`), and combinations of these.
- Aliases may reference other aliases. An alias whose references lead back to itself, directly or through other aliases (in other files too), is *recursive*, and is checked at declaration time (ADR 0164 §3): every cycle must pass through a type constructor such as `List(…)`, `Block(…)` or a map-shape field (`type Loop = Loop | Integer` → ``type alias cycle: `Loop` → `Loop` is not guarded by a type constructor``; `|`, `&`, `\` and other aliases do not guard); a recursive reference passes the referring alias's own parameters, written bare (`Tree(T)`, not `Tree(List(T))` or a bare `Tree`); nothing recursive may appear on the right of `\` or as a direct operand of `&` or `\`; and a recursive body cannot use `Self`.
- A parametric alias declares its parameters like a class does: `type Option(T) = T | Nil`, `type Table(V) = Dictionary(String, V)` (ADR 0164). A parameter starts with an uppercase letter (`type Box(t) = …` is an error: ``type parameter `t` of `Box` must start with an uppercase letter``), and a list must name at least one (`type Foo() = …` is an error; write `type Foo = …`). The declaration is checked: a duplicate parameter, a parameter with the name of a class, protocol or alias, and a parameter given type arguments (`type Apply(F, T) = F(T)`) are errors, and a parameter the right-hand side never uses is a warning. A reference substitutes its arguments into the body: `Option(Integer)` means `Integer | Nil`. A bare `Option`, or a missing argument, makes the parameter `Dynamic`, so a bare `Option` means `Dynamic | Nil`; an extra argument is ignored. A missing or an extra argument is a warning (``type alias `Option` takes 1 type argument but was given 2``); a bare `Option` is not.
- A recursive alias without parameters is supported (ADR 0164 §4): `type Nested = Integer | String | List(Nested)`. A reference to one is resolved lazily, and the checker unfolds it one level at a time where it needs to look inside, so `#(1, #("two"))` is a `Nested` and `#(#sym)` is not. A value of a recursive alias behaves as its one-level unfolding everywhere else too: a send to it is checked against every member (`n size` warns that `Integer` does not understand `size`), `isNil`, `isKindOf:`, `match:` and `matchExhaustive:` narrow it (an `l :: List` arm binds `l` as `List(Nested)`, and `l first` answers `Nested`), and it is checked when passed as an argument, returned, stored in a slot or passed where a protocol is expected. Diagnostics name the alias with its one level (`Nested (Integer | String | List(Nested))`), and so does hover. When every arm of a `match:` or `matchExhaustive:` is a `nil`, `x :: C`, `_` or variable pattern, an `x :: C` arm covers a member `C(…)` whatever its type arguments; an arm that destructures (`#(h | t)`, `Result ok: v`) leaves a generic member to the `List` and `Result` checks instead. The Dialyzer `-type` of a recursive alias is recursive too (`-type nested() :: integer() | binary() | [nested()]`). Two recursive aliases with the same structure are interchangeable even when declared independently. A recursive alias *with* parameters (`type Tree(T) = T | List(Tree(T))`) is not supported yet, and is rejected with ``type alias cycle: `Tree` → `Tree`: recursive type aliases with parameters are not supported yet``. An `internal` recursive alias cannot appear in any signature the package exports (an internal class's or an internal method's included): an exported signature spells out internal aliases, and a recursive one has no finite spelling. Make the alias public instead.

```beamtalk
type Nested = Integer | String | List(Nested)
// => "Nested"
n :: Nested := #(1, #("two"))
// => #(1, #("two"))
```

- Doc comments (`///`) above a `type` declaration are preserved and shown by `Beamtalk help: <Alias>` and LSP hover.

**Erlang interop.** Codegen emits a named Erlang `-type` attribute for each alias declared in a module, and method `-spec` attributes reference it via `user_type` instead of expanding to `any()`. Erlang/Elixir consumers of a compiled Beamtalk module see idiomatic Dialyzer types (e.g. `-type restart_strategy() :: 'temporary' | 'transient' | 'permanent'.`), parametric and recursive ones included. The Erlang name is the alias's name in snake_case, so `MyType` and `My_type` are one Erlang type: declaring both in one file, using both in one class, or loading both in a workspace is an error that names the two aliases. See [Dialyzer Spec Generation](guide-generics-protocols-traits.md#dialyzer-spec-generation) for details.

**REPL echo.** Declaring an alias at the REPL echoes its name as a String. An alias has no runtime value, so there is nothing else to show:

```beamtalk
type Direction = #north | #south | #east | #west
// => "Direction"
```

**Redefining an alias.** Declaring an alias again at the REPL replaces it, after the same declaration checks a new alias gets: a redefinition that would make an unguarded cycle (`type Nested = Nested | Integer`) is rejected and the old definition stays. A loaded class that uses the alias, directly or through another alias, is checked again against the new definition, and any new warning shows up with the workspace's other findings. That includes a change of parameter count: after `type Opt(T) = T | Nil` becomes `type Opt(T, E) = T | E | Nil`, a method annotated `Opt(Integer)` warns that `Opt` takes 2 type arguments but was given 1. A reference the checker resolved against the old definition is never mixed with the new one: it reads as `Dynamic` ("type alias redefined") until the code that holds it is compiled again.

**Tooling.** The LSP offers completions, go-to-definition, find-references, and hover for alias names in `.bt` files, a recursive alias's references to itself included. Inside a parametric alias's declaration it does the same for the parameters: go-to-definition on the `V` in `Dictionary(String, V)` reaches the `V` of `type Table(V)`, and completion offers `V`. Hover, completion and `:help` show an alias's head with its parameters (`type Table(V) = Dictionary(String, V)`). In the REPL, `type` declarations are accepted as input and persist for the rest of the session; declaring `type Direction = ...` at the prompt echoes the declared name as a String (`"Direction"`) — an alias is erased at compile time and has no runtime value, so the REPL echoes its name (a class definition, by contrast, echoes the class itself); `:help <Alias>` and `Beamtalk help: <Alias>` render the declaration, its expansion, and any doc comment. Stdlib-declared type aliases (e.g. `RestartStrategy`, `Timeout`) are available automatically in a fresh REPL session — `::` typed locals referencing them resolve without a prior declaration, and `Beamtalk help: RestartStrategy` ends with `Declared in: stdlib`. In a project's workspace, the prompt, the IDE's run box and MCP `evaluate` also know the aliases of the project and those its dependencies export (not their `internal` ones); a changed alias counts once its file is loaded. A session-declared `type` with the same name shadows the stdlib alias. The System Browser and the VS Code Workspace Explorer sidebar list declared aliases in a "Type Aliases" section alongside Classes and Protocols; the sidebar shows a parametric alias as `Table(V)` and marks a recursive one. `browse-type-aliases` rows carry `params` and `recursive` for the same purpose. See [`docs/development/surface-parity.md`](development/surface-parity.md) for the full cross-surface matrix.

### Shape Types (ADR 0147)

A **shape** is a structural type for a dictionary whose symbol keys each have
their own value type. It is written like the map literal it describes and is
usable anywhere a type is: annotations, `type` aliases, generic arguments and
unions.

<!-- btskip: does not run as written: 'Point' is already defined as a class — type aliases share the class/p -->
```beamtalk
type Point = #{#x => Integer, #y => Integer}

p :: Point := #{#x => 1, #y => 2}
p at: #x                          // Integer
p at: #z ifAbsent: [0]            // ⚠ `#z` is not a key of Point
q :: Point := #{#x => 1}          // ⚠ missing required key `#y`
```

**Required and optional keys.** `#k => T` is a required key. `?#k => T` is an
optional key: it may be missing. Optional is a property of the key, not the
value: `?#k => T` means the key may be absent, while `#k => T | Nil` means it
is present and may hold `nil`.

```beamtalk
type WebSocketOptions = #{
  ?#maxFrameSize => Integer,
  ?#compress => Boolean,
  ?#deflateOptions => Dictionary(Symbol, Object)
}
```

**Closed and open.** A shape is closed by default: a key it does not name is a
warning. A trailing `...` makes it open, so other keys may be present
(`#{#kind => Symbol, ...}`). Use an open shape for maps that flow through
layers that add their own keys.

**Subtyping with `Dictionary`.** Shapes are covariant in their value types,
because dictionaries are immutable.

- A shape is assignable to another shape when every required key of the target
  is required in the source with an assignable type, and every source key the
  target does not name is allowed only if the target is open.
- A **closed** shape is assignable to `Dictionary(Symbol, V)` when every field
  type is assignable to `V`. So `Dictionary(Symbol, Object)` accepts every
  closed shape. A generic helper over symbol-keyed maps should be annotated
  `Dictionary(Symbol, Object)`, not with a particular shape alias.
- An **open** shape is assignable to `Dictionary(K, V)` only when `K` and `V`
  accept `Object` (or are `Dynamic`), because its unnamed entries are
  `Object`-keyed and `Object`-valued. It does **not** widen to
  `Dictionary(Symbol, Object)`; use bare `Dictionary` for a parameter that
  must take open shapes.
- Bare `Dictionary` (and a `Dictionary` with a `Dynamic` argument) is
  assignable to any shape, silently, so `Dictionary new` keeps working where a
  shape is expected. A fully typed `Dictionary(Symbol, Object)` is not; assert
  it with an annotated local, which is an unchecked narrowing cast.

**Literal inference.** A map literal whose keys are all symbol literals infers
a closed shape, nested literals inferring nested shapes. `opts := #{#body => "ok", #timeout => 5000}`
has type `#{#body => String, #timeout => Integer}`, so passing `opts` to a
shape-typed parameter is checked key by key. Any other literal infers
`Dictionary(K, V)`.

**Shape-aware operations.** Only these use the per-key types, and the key must
have a singleton symbol type (a literal `#k`, or a local bound to one):

| Operation | Required key | Optional key | Key not in shape |
|---|---|---|---|
| `at: #k` | `T` | `T` (raises at run time if absent) | closed: warning; open: `Object` |
| `at: #k ifAbsent: [b]` | `T` | `T \| B` | closed: warning; open: `Object \| B` |
| `at: #k ifPresent: [:v \| ...]` | block gets `T` | block gets `T` | closed: warning; open: block gets `Object` |
| map pattern `#{#k => v}` | `v :: T` | `v :: T` | closed: warning; open: `v :: Object` |
| `at: #k put: v` | shape with `#k => typeof(v)`, required | same | shape gains `#k`, required |

Every other message (`keys`, `do:`, `collect:`, `removeKey:`, `merge:`, ...)
treats the shape as `Dictionary(K, V)`. On a union receiver (`S | Nil`) a
keyed read answers the union of each member's result.

**Diagnostics** are warnings (ADR 0100), and name the offending key: a literal
checked against a shape reports a missing required key, an unknown key in a
closed shape, or a wrong value type. A misspelt key gets a suggestion:
`#maxFramSize` against a closed `#maxFrameSize` reports
``key `#maxFramSize` is not named by the closed expected shape — did you mean `#maxFrameSize`?``
when the target key is optional, and ``missing required key `#maxFrameSize` — did you misspell it as `#maxFramSize`?``
when it is required.

**FFI mapping.** The spec reader maps Erlang map types with atom keys to
shapes: `k := T` becomes `#k => T`, `k => T` becomes `?#k => T`, and a general
key field (`atom() => term()`) adds a trailing `...`. Maps with no atom keys
stay `Dictionary`. `(Erlang uri_string) parse: url` therefore answers a closed
shape with seven optional keys, or the error tuple. Value types are whatever
the spec reader already produced, so `unicode:chardata()` fields stay loose.

**Runtime.** None. Shapes are erased like every other annotation, a shape in a
signature still emits `map()` in the Erlang `-spec`, and a shape-typed value is
an ordinary `Dictionary`. A shape is a claim about maps the program builds
itself (options, config) or that a trusted FFI spec describes. It does not
validate anything: keep runtime validators for value ranges and for callers
that build the map dynamically.

**Class metadata.** A shape field is recorded as `Dictionary` in class
metadata (BT-4788): the metadata is stored as atoms, which are limited to 255
bytes, and a shape's text can exceed that. Code in the defining package sees
the shape; a package that reads the class from its compiled metadata sees
`Dictionary`, so a key the shape would have checked is not checked there.
Declare a [type alias](#named-type-aliases-type-declarations-adr-0108) in the package's own source if its users
need the shape.

**What to shape.** Shape leaf option sets (`WebSocketOptions`). Keep shared or
generic option bags, and any map whose keys are added at runtime, as
`Dictionary(Symbol, Object)`.

**External data.** Do not use shapes for JSON or YAML. Their keys are strings
(shapes take symbol keys only) and their types are erased, so a shape over
decoded data is an unchecked claim that looks like a guarantee. Parse external
data into [`Value` classes](guide-classes-and-values.md#value-subclass-in-depth) at the boundary instead.

**Tooling.** Redefining a shape alias re-checks its use sites through the same
hot-reload trigger as any alias. The LSP offers key completion after `at: #`
on a shape-typed receiver and hover showing a key's type. In the REPL,
`type Point = #{...}` echoes `"Point"` and `Beamtalk help: Point` shows the expansion.

### Control Flow Narrowing

When the type checker recognises a type-testing pattern followed by `ifTrue:` / `ifFalse:`, it narrows the variable's type inside the block scope:

<!-- btskip: shows `@expect` directives, which need an enclosing method -->
```beamtalk
// class identity check — narrows to exact class
process: x :: Object =>
  x class =:= Integer ifTrue: [
    x + 1          // x is Integer here — has '+'
  ]
  x + 1            // x is Object here — no narrowing outside the block

// kind check — narrows to class including subclasses
process: x :: Object =>
  (x isKindOf: Number) ifTrue: [
    x abs           // x is Number here
  ]

// early return narrows the rest of the method
validate: x :: Object =>
  x isNil ifTrue: [^nil]
  x doSomething    // x is non-nil for the remainder

// isKindOf: guard-and-return also narrows the rest of the method (BT-2825)
render: coll :: Printable | Nil -> String =>
  coll isNil ifTrue: [^""]
  (coll isKindOf: List) ifFalse: [^""]
  items :: List := coll   // no `@expect type` needed — coll is List here
  items inject: "" into: [:acc :item | acc ++ item asString]
```

**Supported narrowing patterns:**

| Pattern | Narrows to | Scope |
|---|---|---|
| `x class =:= Foo ifTrue: [...]` | `x` is `Foo` in true block | True block only |
| `(x isKindOf: Foo) ifTrue: [...]` | `x` is `Foo` in true block | True block only |
| `(x isKindOf: Foo) ifFalse: [...]` | `x` is `T \ Foo` in false block | False block only |
| `(x isKindOf: Foo) ifFalse: [^...]` | `x` is `Foo` after the statement | Rest of method |
| `(x isKindOf: Foo) ifTrue: [^...]` | `x` is `T \ Foo` after the statement | Rest of method |
| `(x isKindOf: Foo) ifTrue: [^...] ifFalse: [...]` | `x` is `T \ Foo` after the statement | Rest of method |
| `x isNil ifTrue: [^...]` | `x` is non-nil after the statement | Rest of method |
| `x isNil ifTrue: [self error: "..."]` | `x` is non-nil after the statement | Rest of method |
| `x isNil ifFalse: [...]` | `x` is non-nil in false block | False block |
| `x isNil ifFalse: [^...]` | `x` is nil after the statement | Rest of method |
| `x isNil ifTrue: [^...] ifFalse: [...]` | `x` is non-nil in false block | False block |
| `x ifNotNil: [:v \| ...]` | `v` is non-nil in block | Block only |
| `x ifNil: [...] ifNotNil: [:v \| ...]` | `v` is non-nil in notNil block | NotNil block |
| `x notNil ifTrue: [...]` / `x notNil ifFalse: [^...]` | same as `x isNil` with the branches swapped: `x` is non-nil in the true block / after the statement | True block / rest of method |
| `x notNil and: [...]` | `x` is non-nil in block, including nested block-argument positions | Block only |
| `x isNil or: [...]` | `x` is non-nil in the block (it runs only when `x isNil` was false) | Block only |
| `(a isNil or: [b isNil]) ifTrue: [^...]` | every tested var is non-nil after the statement | Rest of method |
| `(a isNil or: [b isNil]) ifFalse: [...]` | every tested var is non-nil in false block | False block |
| `(a notNil and: [b notNil]) ifFalse: [^...]` | every tested var is non-nil after the statement | Rest of method |
| `(a notNil and: [b notNil]) ifTrue: [...]` | every tested var is non-nil in true block | True block |
| `(p and: [x notNil]) ifTrue: [...]` (`p` is any condition the checker does not read) | `x` is non-nil in true block | True block |
| `(x isNil or: [p]) ifTrue: [^...]` / `(x isNil or: [p]) ifFalse: [...]` | `x` is non-nil after the statement / in the false block | Rest of method / false block |
| `(x notNil and: [k isKindOf: Foo]) ifTrue: [...]` | `x` is non-nil and `k` is `Foo` in true block | True block |
| `(x notNil and: [y notNil and: [p]]) ifTrue: [...]` | `x` and `y` are non-nil in true block | True block |
| `x isNil not ifTrue: [...]`, `(k isKindOf: Integer) not ifTrue: [^...]`, `(a isNil or: [b isNil]) not ifTrue: [...]` | `not` swaps the true and false facts, so each narrows as its un-negated dual would; it composes with `and:` / `or:` in either position | True block / rest of method |
| `[x notNil] whileTrue: [...]`, `[n notNil and: [p]] whileTrue: [...]`, `[n isNil] whileFalse: [...]` | the condition block's last expression narrows the start of the loop body, as `ifTrue:` / `ifFalse:` would, also for a variable the loop assigns: until the assignment. A `self.<field>` test narrows until a self-send or a write to the field, as in a branch arm (BT-4713, BT-4788, BT-7336) | Loop body |
| `[x isNil] whileTrue: [...]`, `[x notNil] whileFalse: [...]` | the opposite of what the body starts with: `x` is non-nil after the statement (BT-7336) | Rest of method |
| `(x := self next) notNil ifTrue: [...]`, `[(x := self next) notNil] whileTrue: [...]` | same as a test of `x` itself, for every test in this table (BT-7336) | As for the test of `x` |
| `c := x notNil. c ifTrue: [...]` (also `ifFalse:`, `not`, `and:` / `or:`, `whileTrue:`, post-guard) | a local assigned a condition stands for what that condition proves. Dropped when the local or any variable it tests is reassigned, when a block assigns either, and for `self.<field>` tests; an alias never proves more than the inline test (BT-4714) | Branch arms / loop body / method remainder, as for the inline test |
| `(p or: [x notNil]) ifTrue: [...]`, `(x notNil or: [p]) ifTrue: [...]`, `(x isNil and: [p]) ifFalse: [...]` | **no narrowing** — the other side may have decided the answer | — |
| `x =:= #sym ifTrue: [^...]` | `x` is `T \ #sym` after the statement | Rest of method |
| `x == #sym ifTrue: [^...]` | `x` is `T \ #sym` after the statement | Rest of method |
| `(x respondsTo: #sel) ifFalse: [^...]` | `x` narrows post-guard | Rest of method |
| `(x =:= false) ifTrue: [^...]` | `x` is `T \ False` after the statement | Rest of method |
| `(x == true) ifTrue: [^...]` | `x` is `T \ True` after the statement | Rest of method |
| `(x =:= false) ifTrue: [...] ifFalse: [...]` | `x` is `False` in the true block, `T \ False` in the false block | Each block |
| `(x =:= nil) ifFalse: [...]` / `(x =:= nil) ifTrue: [^...]` | same as `x isNil` | False block / rest of method |
| `(x =/= nil) ifTrue: [...]` / `(x =/= nil) ifFalse: [^...]` | same as `x notNil`: `x` is non-nil in the true block / after the statement | True block / rest of method |
| `x isError ifTrue: [...]`, `x isOk ifFalse: [...]`, `x ifError: [:e \| ...]`, the `ifError:` block of `x ifOk:ifError:` | a local `x :: Result(T, E)` is known to be the error variant, so `^x` fits any `Result(U, E)` return; sends on `x` are typed as before (BT-5290) | That block only |

**Known gaps (accepted, BT-4788).** The checker misses these on purpose; each is a missed warning or a wider type, never a crash.

- **Self-sends and `self.<field>` narrowing.** A send to `self` or `super` drops the field narrowings before the next statement, since the callee may reassign the field. The checker does not see a self-send that happens through an alias (`me := self. me reset`), through a block stored and run later, through a block that runs more than once (a self-send late in a loop body is not seen by an earlier statement of the next pass; a direct `self.f := ...` there is), or through a method that catches the exception internally. A field narrowing may survive these. Narrow into a local (`f := self.f`) when the value must stay stable.
- **Tail `match:`.** An arm that is a bare `^expr` leaves the method, so it contributes `Never` to the `match:`; a `match:` that is the method's last statement gets those `^` types back in its return type. That holds only for the bare, unparenthesised tail `match:`. If it is parenthesised, wrapped in `^`, assigned, or nested in another expression, the `^` types are not restored, so a mismatch against the declared return type can go unreported. Collecting `^` types for the whole body conflicts with the `then: [:x | ^x]` → `Never` rule and needs its own design.

The diverging-guard pattern (`isNil ifTrue: [self error: "..."]`) recognises any block whose body infers as `Never` — including calls to `error:`, `notImplemented`, or any `-> Never` method — not just non-local returns (`^`). Narrowing also works on `self.field` reads: inside `self.field isNil ifFalse: [...]`, the field narrows to non-nil within the block.

**`notNil and:` (BT-2872):** `x notNil and: [...]` narrows `x` to non-nil for the whole block argument — not just where `x` is a further send's receiver, but in any nested position, including as an argument to a binary send inside a further-nested block (`local notNil and: [local > 0 and: [5 >= local]]` narrows `local` inside `5 >= local` too). The narrowing does not survive past the block — a later unguarded use of `x` after the `and:` send is unaffected.

**Mixed `and:` / `or:` chains (BT-4710):** every condition has two sets of facts — what is true of each variable when it answers `true`, and when it answers `false`. A single test (`isNil`, `notNil`, `isKindOf:`, …) contributes its own narrowing. `a and: [b]` is true only when both are, so it carries both sides' true facts (`b` is checked under `a`'s); it is false when *either* is, so only a variable both sides narrow stays narrowed, to the union of the two types. `or:` is the dual. `c not` answers the same two sets swapped (BT-4711). A part the checker does not understand (a plain `Boolean`, a multi-statement block, a call) contributes no facts but does not stop the rest of the chain from narrowing. `ifTrue:`, `ifFalse:`, `ifTrue:ifFalse:`, early return, the lazy `and:` / `or:` blocks and the loops all read the same facts.

**Loops (BT-4713, BT-7336):** the condition of `whileTrue:` / `whileFalse:` is evaluated again before every run of the body, so what its last expression proves holds at the start of each run, whatever the previous one assigned. That makes the usual loop that reads until `nil` check without an annotation:

```beamtalk
parents := #{"leaf" => "branch", "branch" => "root"}
size := 0
node := parents at: "leaf" ifAbsent: [nil]     // String | Nil
[node notNil] whileTrue: [
  size := size + node size                     // node is a String here
  node := parents at: node ifAbsent: [nil]     // String | Nil again, from here on
]
size                                           // => 10
node                                           // => nil
```

The test is applied to every type the variable can have when the loop starts over, not only to the one it had before the loop, so `[line notNil]` leaves in a value of another type that the body assigns. An assignment anywhere in the body ends the narrowing for the statements after it, including one in a nested block or a `match:` arm; an inner block that runs more than once and assigns the variable never sees the narrowed type. The statement after the loop starts with the opposite of the condition, since a `^` or an error in the body leaves the method rather than only the loop. This holds only for a loop that is a statement of its own, not for one in a cascade or inside another expression. Both blocks must be written in place: a condition or body held in a variable is not read. Of `[(a := self next) notNil and: [(b := self next) notNil]] whileTrue: [...]` only `a` is narrowed, because an assignment in the block of an `and:` / `or:` drops what is known of that variable.

**Combined nil-guards (BT-4107):** an `or:`-chain of `isNil` tests narrows *every* tested variable — `(a isNil or: [b isNil]) ifTrue: [^nil]` proves both `a` and `b` non-nil afterwards (`or:` is false only when both disjuncts are false), and both are non-nil inside the `ifFalse:` arm. Dually, `(a notNil and: [b notNil]) ifFalse: [^nil]` proves both non-nil afterwards, and both are non-nil inside the `ifTrue:` arm. The complementary directions are disjunctive and never narrow: an `or:` guard that holds (or an `and:` guard that fails) only proves *some* variable is nil, not which. As a consequence, a lone `a notNil` test narrows too (`ifFalse: [^...]` post-guard, `ifTrue:` in-branch).

**`isKindOf:` guard-and-return (BT-2825):** the same diverging-guard treatment `isNil` gets also applies to `isKindOf:` — `(x isKindOf: Foo) ifFalse: [^default]` proves `x` is `Foo` for the rest of the method, and `(x isKindOf: Foo) ifTrue: [^default]` proves `x` is `T \ Foo`. This also closes a related gap: when `x`'s declared type is a Protocol (e.g. `Printable`) and `Foo` is a concrete class, the narrowed type collapses to the bare `Foo` — a runtime `isKindOf: Foo` check is a stronger proof than the protocol annotation, so the narrowed value is assignable to a `Foo`-typed local without an `@expect type` escape hatch.

**`nil` equality (BT-4712):** `x =:= nil` and `x == nil` narrow exactly like `x isNil`; `x =/= nil` and `x /= nil` narrow like `x notNil`. Either operand order works (`nil =:= x`), and the tests narrow inside `and:` / `or:` blocks too. `nil` is the only instance of `UndefinedObject`, so the equality test and `isNil` are the same fact.

**Boolean-literal equality (BT-4638):** `x =:= false` and `x =:= true` (also `==`, and either operand order) narrow exactly like `x isKindOf: False` / `x isKindOf: True`, because `true` and `false` are the only instances of the sealed classes `True` and `False`. `(x =:= false) ifTrue: [^0]` removes `False` from `x` afterwards (`Integer | False` becomes `Integer`). The negated spellings `/=` and `=/=` are not narrowed. Testing a variable whose *inferred* type can never be that boolean also produces the "comparison can never be true" hint: after `n := 3`, `(n =:= false)` reports that `Integer` is never a `False`. As with `isKindOf:`, a declared (annotated) type does not fire the hint, since annotations are unverified promises and a defensive guard against them is legitimate.

**Singleton-equality guard-and-return (BT-3369):** the same diverging-guard treatment extends to singleton-equality checks — `x == #undefined ifTrue: [^false]` proves `x` is not `#undefined` for the rest of the method, narrowing to `T \ #undefined`. Both `==` and `=:=` are accepted (they are provably equivalent for atom/symbol comparisons). `respondsTo:` guards also carry forward: `(x respondsTo: #foo) ifFalse: [^default]` narrows `x` post-guard.

### Conditional Return Type Inference

`ifTrue:ifFalse:` on `Boolean` (and `True`/`False`) is declared as `Block(R), Block(R) -> R` — the type checker unifies both arms to a common return type. The result of a conditional expression is now statically typed rather than `Dynamic`:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
x := condition ifTrue: [42] ifFalse: [0]
// x is inferred as Integer (not Dynamic)

result isOk ifTrue: [result unwrap] ifFalse: [default]
// inferred as the common type of both arms
```

The solo forms — `ifTrue: [...]` and `ifFalse: [...]` — can't unify to a bare `R` the way the two-armed form does: `Boolean>>ifTrue:`/`ifFalse:` are deliberately declared with no return type, because on an unnarrowed `Boolean` receiver the checker can't statically prove whether `True` or `False` handles the send, and the sibling override (e.g. `False>>ifTrue:`) never invokes the block — it returns `self` instead. Rather than collapsing all the way to `Dynamic`, a solo send infers the union of that `Boolean` self-branch and the block's own return type (BT-2868):

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
flag :: Boolean := x > y
flag ifTrue: [1]
// inferred as Boolean | Integer, not Dynamic

flag ifFalse: ["no"]
// inferred as Boolean | String
```

A receiver already narrowed to exactly `True` or `False` (e.g. inside an `x isKindOf:`-style guard, or after control-flow narrowing) is unaffected — `True>>ifTrue:`/`False>>ifFalse:` declare concrete `-> R` return types and resolve normally, without the extra `Boolean` union member.

`ifNil:ifNotNil:` (and `ifNotNil:ifNil:`) on nullable receivers also infers a branch-union return type — `typeof(nilBranch) | typeof(notNilBranch)`. A branch containing a non-local return (`^`) contributes `Never`, leaving only the surviving branch's type:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
name :: String | nil := dictionary at: "name"
result := name ifNil: ["unknown"] ifNotNil: [:n | n size]
// result is inferred as String | Integer

value := name ifNil: [^nil] ifNotNil: [:n | n]
// value is inferred as String (nil branch contributes Never, skipped)
```

The solo forms — `ifNil: [...]` and `ifNotNil: [:v | ...]` — infer the same way, unioning the block's return type with the "self" branch (executed when the nil-check doesn't match):

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
name :: String | nil := dictionary at: "name"
name ifNil: ["unknown"]
// inferred as String (T | R, where T = String and R = String both dedup)

count :: Integer | nil := dictionary at: "count"
count ifNil: ["none"]
// inferred as Integer | String (T | R)

name ifNotNil: [:n | n size]
// inferred as Integer | Nil (R | Nil)
```

### Union + Narrowing Compose

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
name :: String | nil := dictionary at: "name"
name isNil ifTrue: [^"unknown"]
name size              // name is narrowed to String — nil eliminated by early return
```
