# ADR 0164: Recursive and Parametric Type Aliases

## Status
Proposed (2026-12-20)

## Context

### Problem statement

ADR 0108 added transparent `type` aliases and deferred two forms on purpose, as one deferral:

* **Recursive aliases.** `type JsonValue = Nil | Boolean | Integer | Float | String | List(JsonValue) |
  Dictionary(String, JsonValue)`. Today every self-reference, direct or through other aliases, is a
  `type alias cycle` error at declaration time.
* **Parametric aliases.** `type Option(T) = T | Nil`. `type Name(...) = ...` is reserved and a parse error.

Both need the same change: an alias reference can no longer always be replaced by its expansion at the point it is
resolved. A recursive alias has no finite expansion, and a parametric alias has no expansion until it has arguments.

The cost of the gap is that tree-shaped data loses its element types. The Scheme interpreter in `examples/sicp`
(PR #6784, `src/scheme/scheme_reader.bt` and `src/scheme/scheme_eval.bt`) declares:

```beamtalk
/// ... a recursive alias (`List(SchemeExpr)`) is not supported yet.
type SchemeExpr = SchemeSymbol | List | Integer | Boolean | String | Nil

/// A built-in procedure: it takes the evaluated argument list and answers the result.
type SchemePrimitive = Block(List, Object)

type SchemeValue = SchemeExpr | Float | SchemeLambda | SchemePrimitive
```

A Scheme list holds nested expressions, but `SchemeExpr` can only say `List`, so every element read from one is
`Dynamic`. The code gets types back with block-parameter annotations (`exprs collect: [:each :: SchemeExpr | ...]`
in `evalAll:in:`, `evalAnd:in:`, `evalOr:in:`) and a typed-local cast in `call:args:`
(`result :: SchemeValue := prim value: args`), because `SchemePrimitive` cannot say that it answers a
`SchemeValue`: `Block(List(SchemeValue), SchemeValue)` would be a cycle through `SchemeValue`. The stdlib has the
same problem: `stdlib/src/json.bt` declares `type JsonValue = Nil | Boolean | Integer | Float | String | List |
Dictionary`, so the value of `(Json parse: text) at: "items"` is a bare `List` of `Dynamic`. ASTs, configuration
trees, HTML nodes and Erlang's own `-type json() :: ... | [json()]` all have this shape.

Parametric aliases are smaller but common: `type Option(T) = T | Nil`, `type Callback(T) = Block(T, Nil)`,
`type Table(V) = Dictionary(String, V)`, `type Pair(A) = Tuple(A, A)`. Without them every signature spells the
pattern out, which is the verbosity ADR 0108 was written to remove.

### Current state

* **Aliases expand eagerly.** `AliasRegistry` (`semantic_analysis/alias_registry.rs`) stores each alias's
  `TypeAnnotation`. `resolve_declared_type` replaces a reference by the resolved expansion and tags the result with
  `TypeProvenance::Aliased { name, span }` so hover and diagnostics can print `Name (expansion)`
  (`type_checker/types.rs`). The tag does not survive `difference`, `intersect` or `union_of`.
* **Cycles are errors.** `find_cycles` runs a package-wide DFS over the alias reference graph. Its post-order is the
  resolution order. It runs again on every live redefinition (`redefine_alias`) and when dependency aliases are
  seeded (`add_pre_loaded`). A rejected redefinition leaves the table as it was.
* **Types are structured.** ADR 0161 replaced the string rules with one `assignable(actual, expected, hierarchy,
  mode)` over `InferredType`, and added `TypeVar`, `Singleton` and an unresolved-`Self` marker. Expanding an alias
  at the boundary records the aliases it touched (`AliasDeps`), which hot reload uses.
* **Generics.** Classes and protocols take type parameters (ADR 0068): `Result(T, E)`, `List(E)`,
  `Dictionary(K, V)`, and `Block(A, ..., R)` where the last argument is the return type. Substitution is positional.
  Any single uppercase letter that is not a class is an implicit method-local type parameter. A bare generic
  (`Result`) gets `Dynamic` arguments. Bounds were removed (BT-5347).
* **Single-letter alias names are reserved** for type parameters, and an unbound single letter on an alias RHS is
  "unbound type parameter `T` ... parametric aliases are not yet supported".
* **Specs.** `spec_codegen.rs` emits a named `-type 'Name'() :: ...` per alias, and `-spec`s refer to it. `List(E)`
  becomes `[E]`, `Block` becomes `fun(...)`, `Dictionary` and `Set` become `map()`, other generics become `any()`.
  A reference to an alias from another package becomes `any()`.

### Constraints

* **Gradual typing.** Type mismatches stay warnings (ADR 0025, ADR 0100). Declaration-time structural errors are
  allowed, as ADR 0108's cycle and collision errors are.
* **Erasure.** A `JsonValue` at run time is a plain term. Nothing at run time may depend on an alias.
* **One representation, one rule** (ADR 0161). No text-based shortcut. A new form is a new `InferredType` arm.
* **Every algorithm must terminate on every alias the checker accepts.** That includes assignability, equality,
  narrowing, exhaustiveness, display, sendability, the `internal` leakage walk and spec emission.
* **Hot reload** (ADR 0105, ADR 0108): a live redefinition can make an alias recursive, or change its arity.
* **Structured types in the checker only** (`lint-banned-patterns`, ADR 0161 rule 4): nothing here may judge a type
  from its name text.

## Decision

### 1. Syntax

A `type` declaration may take parameters in parentheses, the same way a class does:

```beamtalk
/// A value that may be missing.
type Option(T) = T | Nil

type Callback(T) = Block(T, Nil)
type Table(V) = Dictionary(String, V)

/// A JSON document.
type JsonValue =
  | Nil | Boolean | Integer | Float | String
  | List(JsonValue)
  | Dictionary(String, JsonValue)

/// A value, or a list of trees.
type Tree(T) = T | List(Tree(T))
```

* Parameters follow the class rule (ADR 0068): uppercase identifiers, conventionally one letter, separated by
  commas, no bounds. A parameter is in scope only on its alias's right-hand side.
* `type` stays a contextual keyword. The lookahead becomes `type` + uppercase identifier + (`=` or `(`).
* A recursive alias needs no marker. Recursion is a property of the reference graph, which the checker computes.
* Uses look like generic class uses: `x :: Option(Integer)`, `-> Tree(String)`, `List(Option(Symbol))`.

### 2. Two kinds of alias, one rule for which is which

The alias reference graph has an edge from `A` to every alias named on `A`'s right-hand side. Its strongly connected
components are computed package-wide, as `find_cycles` already does.

* An alias in a component with a cycle (including a self-edge) is **recursive**.
* Every other alias, with or without parameters, is **non-recursive**.

**Non-recursive aliases keep ADR 0108's eager expansion.** A reference is replaced by the alias's right-hand side,
with the arguments substituted for the parameters, and is tagged `Aliased` for display. Nothing about today's
aliases changes. `Option(Integer)` resolves to `Integer | Nil` with display name `Option(Integer)`.

**A reference to a recursive alias is resolved to a lazy named reference**, a new `InferredType` variant:

```rust
/// A reference to an alias in a recursive group (ADR 0164), unfolded on demand.
AliasRef { name: EcoString, args: Vec<InferredType>, provenance: TypeProvenance },
```

An `AliasRef` is unfolded only when a rule needs to see inside it, and only one level at a time (§4). Everything
else carries it by name, so element types, residuals and diagnostics keep the name `JsonValue` instead of an
infinite or flattened expansion.

### 3. Which recursive aliases are accepted

Three declaration-time checks replace today's blanket cycle error. All three are errors, like ADR 0108's cycle
error, and run wherever the cycle check runs today (batch, seeding, every live redefinition).

**3a. Every cycle is guarded.** Each cycle in the reference graph must pass through a *type constructor*: an
argument of a generic class or protocol application (`List(…)`, `Array(…)`, `Set(…)`, `Dictionary(…)`,
`Tuple(…)`, `Block(…)`, `Result(…)` or any user generic), or a value of a map-shape field (`#{#children =>
List(Node)}`, `#{#next => Node | Nil}`). `|`, `&` and `\` are not constructors, and neither is a non-recursive
parametric alias, because it is transparent: guardedness is checked on the right-hand side after non-recursive
aliases are expanded, so `type A = Option(A)` is the unguarded `A | Nil`.

```beamtalk
type Bad = Bad | Integer            // error: unguarded
type Ok  = Integer | List(Ok)       // fine
```

This is the contractiveness condition of equi-recursive type systems. It guarantees that unfolding a reference
until a constructor appears takes at most as many steps as there are aliases in its component.

**3b. Recursion is regular.** Inside a recursive component, every reference to an alias of the same component must
give that alias its full number of arguments, and each argument must be one of the referring alias's own
parameters, written bare (a parameter name, not a type built from one). The arguments may come in any order, and a
parameter may be repeated. This is the exact rule the phase-3 check implements:

```beamtalk
type Tree(T) = T | List(Tree(T))                    // fine
type Swap(A, B) = Tuple(A, B) | List(Swap(B, A))    // fine: reordered, still only A and B
type Same(A, B) = Tuple(A, B) | List(Same(A, A))    // fine: repeated, still only A and B
type Nest(T) = T | Nest(List(T))                    // error: argument grows
type Tree2(T) = T | List(Tree2)                     // error: write Tree2(T)
```

Any use from outside, `Tree(Integer)`, then reaches only finitely many distinct references (every argument of
every one of them is one of the outside arguments), so every rule that
records "already visited" pairs (§4) terminates. Non-regular ("nested") recursion would need polymorphic recursion;
the motivating cases do not need it.

**3c. No recursive reference on the right of `\`.** `type A = Object \ List(A)` is rejected. ADR 0102's
`difference` needs its excluded side in normal form, and an unfoldable excluded side has none. A recursive alias
may still appear on the left of `\`, and on either side of `&`.

A component that fails 3a still reports today's message, with the path, and says what is missing (see Error
examples).

### 4. How the checker uses an `AliasRef`

**Unfolding.** `unfold(AliasRef{name, args})` returns the alias's resolved body with `args` substituted for its
parameters. The substitution is simultaneous, so a use-site argument that happens to be named like a parameter is
not captured. `head_normal(t)` unfolds a top-level `AliasRef`, and the `AliasRef` members of a top-level union,
until none is left; by 3a this ends within the component size. The bodies live in a resolved-alias table built
with the alias registry, and the context `assignable` already receives carries that table next to the hierarchy.
A body is never stored inside the type as an `Arc` back-pointer: a recursive body would make an `Arc` cycle, and
the per-file alias scoping of ADR 0108 and ADR 0161 means the table, not the type, knows which body a name has.

**Assignability is equi-recursive and coinductive.** `assignable(actual, expected)` keeps a set of assumed pairs
for the current query. When either side is an `AliasRef`, the pair (keyed by the two types' structural equality) is
looked up: if it is assumed, the answer is `true`; otherwise it is added, the `AliasRef` side is head-normalised,
and the ordinary arms run. By 3b the set of pairs is finite, so the query ends. This is the classic
Amadio–Cardelli algorithm, and it is what makes two independently written aliases with the same structure
interchangeable, as ADR 0108's transparency requires:

```beamtalk
type JsonA = Nil | Integer | List(JsonA)
type JsonB = Nil | Integer | List(JsonB)
a :: JsonA := #(1, nil, #(2))
b :: JsonB := a                     // no warning: same type
```

Variance comes from the expansion, as for any alias: no variance is declared on alias parameters. Modes (`Lenient`,
`Strict`) and the D-rows of ADR 0161 apply unchanged to the unfolded form. A fixed unfolding budget per query (64)
is a backstop against a checker bug, not part of the semantics: if it is ever reached the answer is the gradual
one (compatible), and a debug build fails a test.

**Equality.** `PartialEq` on `AliasRef` compares name and arguments. That is what `TypeMap` lookups, union dedup
and tests use. "Same type" in the semantic sense is assignability both ways.

**Unions.** `union_of` keeps an `AliasRef` member as one member and never unfolds it. Two members dedup only if
they are equal by `PartialEq`.

**Narrowing and exhaustiveness.** `isNil`, class tests, `match:` type patterns and `matchExhaustive:` work on
`head_normal` of the scrutinee, so ADR 0102, 0106 and 0107 apply unchanged. The residual is a normal union whose
inner `AliasRef`s are kept:

```beamtalk
v :: JsonValue := Json parse: text
v isNil ifFalse: [
  // v :: Boolean | Integer | Float | String | List(JsonValue) | Dictionary(String, JsonValue)
]
v matchExhaustive: [
  nil -> 0;
  b :: Boolean -> 1;
  i :: Integer -> 2;
  f :: Float -> 3;
  s :: String -> 4;
  l :: List -> l size;       // l :: List(JsonValue); `l first` :: JsonValue
  d :: Dictionary -> d size
]
```

**Sends.** A send to an `AliasRef` receiver resolves against its head-normal form, as a send to the spelled-out
union would. `(l :: List(JsonValue)) first` answers `JsonValue`, by name, without unfolding.

**Generic substitution.** The walkers that substitute class and method type variables (ADR 0068) descend into an
`AliasRef`'s arguments. Inside `Actor subclass: Cache(K, V)`, `state: m :: Tree(V)` becomes `Tree(Integer)` in a
`Cache(String, Integer)`.

**Other walks** visit each alias body at most once per walk, keyed by alias name (and arguments where they
matter): ADR 0103 sendability assumes a visited `AliasRef` sendable; ADR 0108's `internal` leakage check walks each
reachable right-hand side once instead of the infinite expansion; type coverage counts an `AliasRef` as typed.

### 5. Parametric aliases and the existing generics

* **Instantiation.** `Option(Integer)` resolves its arguments first, then substitutes them into the body. Arguments
  may be any type, including type variables of the enclosing class or method: `foo: x :: Option(T) -> T` makes `T`
  a method-local type parameter exactly as `foo: x :: List(T) -> T` does, because `infer_method_local_params`
  already walks generic arguments.
* **Arity at use sites** follows generic classes. A bare `Option` gets `Dynamic` for every argument, with no
  diagnostic, like a bare `Result`. Too many or too few arguments warn, and missing ones are `Dynamic`. Arguments
  to an alias without parameters warn with the same wording the checker uses for classes (`JsonValue has no type
  parameters but was given type arguments`).
* **Composition with classes.** Aliases and classes compose freely in both directions: `type Table(V) =
  Dictionary(String, V)`, `List(Option(Integer))`, `Result(Tree(String), Error)`.
* **`Block(...)`.** An alias over `Block` keeps `Block`'s rule that the last argument is the return type:
  `type Callback(T) = Block(T, Nil)` takes one `T` and answers `Nil`; `type Reducer(A, X) = Block(A, X, A)` takes
  two. Recursion through `Block` is guarded, which is what SICP needs:

  ```beamtalk
  type SchemePrimitive = Block(List(SchemeValue), SchemeValue)
  type SchemeValue = SchemeExpr | Float | SchemeLambda | SchemePrimitive
  ```

* **No higher kinds.** A parameter cannot take arguments (`type Apply(F, T) = F(T)` is an error), and a parametric
  alias cannot be used as an argument without its own arguments meaning "the constructor": `List(Option)` is
  `List(Option(Dynamic))`.
* **No defaults and no bounds**, matching class parameters since BT-5347.
* **Parameters must be used.** An unused parameter warns: aliases are transparent, so `type Tagged(T) = Integer`
  makes `Tagged(String)` and `Tagged(Symbol)` the same type, which is never what the author meant. Branded types
  remain out of scope, as in ADR 0108.

### 6. Dialyzer specs

Erlang types are recursive and parametric already, so emission is direct:

```beamtalk
type Option(T) = T | Nil
type Tree(T) = T | List(Tree(T))
type JsonValue = Nil | Boolean | Integer | Float | String | List(JsonValue) | Dictionary(String, JsonValue)

Object subclass: Walker
  depth: t :: Tree(Integer) -> Option(Integer) => // ...
```

```erlang
-type 'Option'(T) :: T | 'nil'.
-type 'Tree'(T) :: T | ['Tree'(T)].
-type 'JsonValue'() :: 'nil' | boolean() | integer() | float() | binary() | ['JsonValue'()] | map().
-spec 'depth:'('Tree'(integer())) -> 'Option'(integer()).
```

Beamtalk parameter names are valid Erlang type variables as written. A recursive occurrence under a constructor that
spec codegen widens (`Dictionary` → `map()`, other generics → `any()`) is lost in the spec, which stays a sound
over-approximation. `-export_type` follows today's alias emission, with the right arity. References to another
package's alias still become `any()` (ADR 0108's existing limitation, not changed here). A test compiles the
emitted attributes with `erlc +warnings_as_errors` and runs Dialyzer over a module using them.

### 7. Packages and hot reload

* `AliasInfo` gains `params`. Compiled metadata without the field reads as no parameters, so packages built before
  this change still load.
* A recursive component never spans packages: a dependency cannot name its consumer's aliases. A consumer alias
  may refer to a dependency's recursive alias; that is a plain reference. Seeding (`add_pre_loaded`) re-runs the
  component checks of §3 instead of `find_cycles`, so a hand-edited or stale metadata file cannot bring in an
  unguarded cycle.
* **Dependencies for re-checking.** An annotation that resolves to, or through, a recursive alias records the
  whole reference closure of that alias (every alias reachable from its right-hand side), not only the names its
  resolution happened to unfold. A live redefinition of any alias in the closure re-checks the annotation.
* **Redefinition** re-runs §3 over the package graph, then re-checks dependents, which re-resolve from the stored
  annotation (ADR 0108). This is how an arity change (`Option(T)` → `Option(T, E)`) reaches its use sites as
  arity warnings, and how an alias that becomes recursive changes its dependents from eager expansions to
  `AliasRef`s. A rejected redefinition leaves the table unchanged, as today.

### 8. REPL, LSP and the browser

Display never prints more than one unfolding of an `AliasRef`. Inner references print by name. In this session,
`Tree` is declared at the prompt and `Beamtalk help:` is shown for the same declaration loaded from a file.

```
> type Tree(T) = T | List(Tree(T))
=> "Tree"
> t :: Tree(Integer) := #(1, #(2, 3))
=> #(1, #(2, 3))
> Beamtalk help: Tree
type Tree(T) = T | List(Tree(T))

  A value, or a list of trees.

Declared in: src/tree.bt:2
```

* **REPL echo.** A declaration echoes its name as a String, `"Tree"` without parameters, extending ADR 0108's
  convention. This is a REPL display value, so it needs the maintainer's confirmation (open question 1).
* **`Beamtalk help:` / `:help`** show the declaration as written, with parameters, then the doc comment and
  "Declared in:". No expansion is printed for a recursive alias: the declaration line is the finite description.
* **Hover** on a variable shows the name and one level: `t :: Tree(Integer) (Integer | List(Tree(Integer)))`;
  `v :: JsonValue (Nil | Boolean | Integer | Float | String | List(JsonValue) | Dictionary(String, JsonValue))`.
  A non-recursive instantiation shows its expansion as today: `Option(Integer) (Integer | Nil)`.
* **Diagnostics** name the alias: `Type mismatch: declared as Tree(Integer), got Symbol`.
* **LSP.** Go-to-definition on a recursive self-reference jumps to the declaration; find-references includes it;
  completion inside a declaration's right-hand side offers its parameters; semantic tokens mark them as type
  parameters.
* **System Browser / `browse-type-aliases`** rows gain `params` and `recursive`. Update
  `docs/development/surface-parity.md`: `:help`, hover and MCP must agree.

### Error examples

Declaration-time errors (with ADR 0108's existing cycle, collision and single-letter errors):

```beamtalk
type Loop = Loop | Integer
// ⛔ Error: type alias cycle: `Loop` → `Loop` is not guarded by a type constructor
//    hint: put the recursive reference inside a generic type, e.g. `List(Loop)`

type Ab = Bc | Integer
type Bc = Option(Ab)
// ⛔ Error: type alias cycle: `Ab` → `Bc` → `Ab` is not guarded by a type constructor
//    (`Option` is an alias, so it does not guard)

type Nest(T) = T | Nest(List(T))
// ⛔ Error: recursive reference `Nest(List(T))`: each argument must be a parameter of `Nest`, written bare
//    (`List(T)` is not); for example `Nest(T)`

type Tree2(T) = T | List(Tree2)
// ⛔ Error: recursive reference `Tree2` needs 1 argument, a parameter of `Tree2` written bare: `Tree2(T)`

type NotList = Object \ List(NotList)
// ⛔ Error: a recursive alias cannot appear on the right of `\` (in `NotList`)

type Pair(T, T) = Tuple(T, T)
// ⛔ Error: duplicate type parameter `T` in type alias `Pair`

type Box(String) = List(String)
// ⛔ Error: type parameter `String` of `Box` has the name of a class; use a type parameter name such as `T`

type Apply(F, T) = F(T)
// ⛔ Error: type parameter `F` cannot take type arguments

type Timeout = Integer | T
// ⛔ Error: unbound type parameter `T` in type alias `Timeout`; declare it: `type Timeout(T) = ...`
```

Warnings (declaration-time or use-site, like the matching class-generic warnings):

```beamtalk
type Tagged(T) = Integer
// ⚠ Warning: type parameter `T` is not used in `Tagged`; aliases are transparent, so it has no effect

x :: Option(Integer, String) := nil
// ⚠ Warning: type alias `Option` takes 1 type argument but was given 2

j :: JsonValue(Integer) := nil
// ⚠ Warning: JsonValue has no type parameters but was given type arguments

t :: Tree(Integer) := #sym
// ⚠ Warning: Type mismatch: declared as Tree(Integer), got #sym
```

### Follow-through in the repository

* `stdlib/src/json.bt`: `JsonValue` becomes the recursive form shown in §6 (open question 2).
* `examples/sicp`: `SchemeExpr` uses `List(SchemeExpr)`, `SchemePrimitive` becomes
  `Block(List(SchemeValue), SchemeValue)`, and the casts in `call:args:` and the block-parameter annotations in
  `evalAll:in:`, `evalAnd:in:` and `evalOr:in:` are removed.

## Prior Art

| Language | Parametric aliases | Recursive aliases | What we take |
|---|---|---|---|
| **TypeScript** | `type Option<T> = T \| undefined`; transparent, erased. | Allowed since 3.7 when the recursion is under an array, tuple or object type (`type Json = ... \| Json[] \| { [k: string]: Json }`). An unguarded one is TS2456 "Type alias 'A' circularly references itself". Comparison uses depth heuristics, and deep instantiation fails with TS2589 "Type instantiation is excessively deep and possibly infinite". | The guarded-recursion rule and the user-visible model: the alias name in tooltips, no fold/unfold. We do not take the depth heuristics: regularity (§3b) lets our check terminate without a guess. |
| **Gleam** | `type Headers = List(#(String, String))`; aliases may take parameters. | A type alias cannot refer to itself. Recursion goes through custom types, which are nominal. | Parametric aliases with the class-generic syntax `Name(T)`. We go further than Gleam on recursion because Beamtalk has no nominal sum types for plain data: a JSON value *is* a list or map at run time, not a constructor. |
| **Elixir typespecs / Erlang** | `@type tree(a) :: a \| [tree(a)]`, `-type tree(T) :: T \| [tree(T)].` | Allowed, transparent, checked by Dialyzer (which approximates recursive types by unfolding them to a fixed depth). Elixir's set-theoretic checker (1.17+) does not read typespecs yet. | The semantics, which is what ADR 0108 already adopted for non-recursive aliases, and direct `-type` emission (§6). We decide assignability exactly instead of by bounded unfolding. |
| **OCaml** | `type 'a pair = 'a * 'a`; abbreviations are transparent. | `type t = t list` is rejected as a cyclic abbreviation (except with `-rectypes`). Recursion goes through variants and records, which are nominal. Recursive abbreviations through objects and polymorphic variants must be regular: OCaml rejects a definition whose recursive use changes the parameters ("type int t should be 'a t"). | The regularity rule (§3b), including its reason: it keeps the set of unfoldings finite. We cannot take OCaml's nominal route, for the same reason as Gleam. |
| **Smalltalk / Newspeak** | No static types. | — | Nothing to preserve; this is compile-time vocabulary only. |

## User Impact

* **Newcomer (TypeScript, Python typing):** `type Option(T) = T | Nil` and `type Json = ... | List(Json)` are what
  they would write first. The one surprising rule is guardedness, and its error says what to do.
* **Smalltalk developer:** no runtime change, no new objects or messages. Code without annotations never sees this.
  Tree-shaped data that a Smalltalker would model with plain collections can now be described without introducing a
  class per node kind.
* **Erlang/Elixir developer:** this is `-type tree(T) :: T | [tree(T)]` for Beamtalk, and the emitted specs say so.
* **Production operator:** nothing changes at run time or in hot-code loading. Live alias redefinitions re-check
  their dependents as today.
* **Tooling developer:** one new `InferredType` variant, one unfolding function and one coinductive rule. Display is
  finite by construction. Every exhaustive `match` on `InferredType` gains an arm.

## Steelman Analysis

### Chosen: lazy `AliasRef` for recursive components, eager substitution for the rest

* 🧑‍💻 **Newcomer:** "Both forms I expected work, existing aliases behave exactly as before, and hover never prints
  something infinite."
* 🎩 **Smalltalk purist:** "It names the shape my collections already have; no class per tree node."
* ⚙️ **BEAM veteran:** "It is Erlang's `-type` model, recursion and parameters included, and the specs match."
* 🏭 **Operator:** "Compile-time only. The risky new machinery is confined to recursive aliases; existing code takes
  the old path."
* 🎨 **Language designer:** "The new variant appears only where it is needed, and contractiveness plus regularity
  give a termination argument rather than a depth limit."

### Alternative B: every alias reference becomes a lazy `AliasRef`

* 🎨 **Language designer:** "One mechanism instead of two. Names survive everywhere, including element types and
  narrowing residuals of non-recursive aliases, which ADR 0108 had to give up."
* 🧑‍💻 **Newcomer:** "`List(RestartStrategy)`'s element would hover as `RestartStrategy`, not the expanded union."
* **Why not chosen:** it changes the representation of every existing alias. Every rule that matches on a `Union`
  or `Singleton` would first have to head-normalise, every one of them is a place to forget it, and ADR 0161 has
  just finished one migration of every caller. The display gain is real but cosmetic, and it can be added later
  for non-recursive aliases without changing the language (open question 8).

### Alternative C: anonymous μ-types (`Mu { var, body }` with bound recursion variables)

* 🎨 **Language designer:** "This is the textbook equi-recursive representation. It is closed under substitution,
  independent of any table, and equality up to unfolding is well studied."
* ⚙️ **BEAM veteran:** "No registry lookups in the checker's core."
* **Why not chosen:** it loses the name, which is what users read in hover and diagnostics, so display would have
  to rebuild it. Alpha-equivalence and the recording of hot-reload dependencies by alias name would both need extra
  machinery. A named reference with a table is how TypeScript and Dialyzer carry recursive types for the same
  reason.

### Alternative D: unfold recursive aliases to a fixed depth, then `Dynamic`

* 🏭 **Operator:** "Trivially terminates, and it is roughly what Dialyzer does."
* 🎩 **Smalltalk purist:** "The smallest change to the checker."
* **Why not chosen:** the answer depends on the depth: a value nested one level deeper than the limit silently
  loses its type, and hover output grows with the depth. The precise algorithm is not much harder once 3a and 3b
  hold.

### Alternative E: model trees with classes (status quo plus `sealed Value subclass:`)

* 🎩 **Smalltalk purist:** "A Scheme pair or a JSON node is an object; give it a class."
* 🏭 **Operator:** "Nothing new in the checker."
* **Why not chosen:** JSON from `Json parse:`, Erlang terms from FFI and Scheme lists built from literals are plain
  lists and maps at run time. Wrapping them means converting every value at every boundary. Nominal data already
  has its lane (ADR 0060/0107); this ADR is for structural data.

### Alternative F: parametric aliases now, recursion later

* 🏭 **Operator:** "Half the risk, and `Option(T)` is the more common request."
* **Why not chosen:** ADR 0108 asked for one decision because both forms need the same move away from eager
  expansion, and the parametric part decides how arguments flow into an `AliasRef` (§3b, §4). The phased plan
  below still ships non-recursive parametric aliases first (phase 2), so the delivery order is the same.

### Tension points

* Language designers prefer B (one mechanism); operators and the ADR 0161 history favour A (no change to existing
  aliases). A leaves B open.
* Some users will want non-regular recursion (`Nest(List(T))`) for finger-tree-style data. It is rare in BEAM code,
  and OCaml's experience is that regularity is the right default for abbreviations.

## Alternatives Considered

Covered in the Steelman Analysis (B to F). Two smaller variants were dropped:

* **An explicit `rec type` marker** (as OCaml's `type nonrec` in reverse). The checker computes recursion from the
  graph, so a marker could only disagree with it; an error for a missing marker adds nothing.
* **Treating `|` as a guard** (allowing `type A = A | Integer` as "the least fixpoint", which is just `Integer`).
  It accepts declarations that are almost always mistakes, and unfolding would no longer be bounded by 3a.

## Consequences

### Positive

* JSON, ASTs, Scheme expressions and other trees keep their element types; the SICP casts and block-parameter
  annotations go away.
* `Option(T)`, `Callback(T)`, `Table(V)` remove repeated spelled-out unions in signatures.
* Assignability between recursive aliases is exact and terminates by construction, with structurally equal aliases
  interchangeable as ADR 0108 promised.
* Names survive inside recursive types (`List(JsonValue)`), so hover and diagnostics stay short.
* Emitted Dialyzer specs become recursive and parametric like hand-written Erlang ones.

### Negative

* A new `InferredType` variant touches every exhaustive `match` on it, and every rule that looks inside a type must
  head-normalise first. Forgetting to is the main bug risk, and it fails quietly (an `AliasRef` treated as an
  unknown class is compatible with everything). Phase 4 must audit every arm.
* Two paths for aliases (eager and lazy) is more to understand than one.
* `assignable` gains a per-query assumption set, which costs something on recursive types; nothing on others.
* A recursive `JsonValue` in the stdlib turns some currently silent `Dynamic` sends in user code into warnings.
* Non-regular recursion is not expressible.

### Neutral

* No runtime, dispatch or Core Erlang change; only `-type`/`-spec` attributes change.
* Branded or opaque aliases remain out of scope (ADR 0108).
* Type-level computation (conditional or mapped types) is out of scope.

## Implementation

To be broken into an epic with `/plan-adr` once accepted. Each phase reports its diagnostic delta on `stdlib/`,
`examples/` and `just test-learn`, and runs `scripts/check-package-repos.sh`, as ADR 0161 did.

| Phase | Work | Components | Size |
|---|---|---|---|
| 1 | Parser, AST (`TypeAliasDefinition.params`), unparse, `beamtalk fmt`; `AliasInfo.params` and metadata; declaration checks for parameters (duplicate, shadows a class, takes arguments, unused); the unbound-parameter message points at the new syntax. Coordinate with BT-6523: alias parameters are known names on their alias's right-hand side. | parser, `alias_registry.rs`, validators | M |
| 2 | Non-recursive parametric aliases: instantiation with simultaneous substitution, `Aliased` display name with arguments, use-site arity warnings, method-local type parameters through alias arguments, leakage walk over instantiations. | `type_checker` resolution | M |
| 3 | Alias graph: strongly connected components, guardedness (3a), regularity (3b), the `\` rule (3c), replacing `find_cycles` in batch, seeding and redefinition. Recursive components are still rejected at the end of this phase, with the new messages. | `alias_registry.rs` | M |
| 4 | `InferredType::AliasRef`, the resolved-alias table in the `assignable` context, `unfold`/`head_normal`, coinductive `assignable` with the budget backstop, equality, `union_of`, substitution walkers, and every exhaustive match arm. Recursive aliases are accepted from here. | `type_checker/types.rs`, `validation/` | L |
| 5 | Consumers: narrowing, `match:`/`matchExhaustive:`, sends on an `AliasRef` receiver, sendability, type coverage, protocol conformance, diagnostic display. | `type_checker` | M |
| 6 | Specs: parametric and recursive `-type`, `'Name'(args)` at spec sites, `-export_type` arity; `erlc +warnings_as_errors` and Dialyzer test. | `spec_codegen.rs` | M |
| 7 | Hot reload: reference-closure dependency edges, §3 on redefinition, arity re-checks of dependents. | `alias_registry.rs`, runtime re-check trigger | M |
| 8 | Tooling: hover, `:help`/`Beamtalk help:`, REPL echo (after confirmation), LSP definition/references/completion/semantic tokens, `browse-type-aliases` fields, VS Code sidebar, `surface-parity.md`. | language service, REPL, MCP | M |
| 9 | Docs (`beamtalk-language-features.md` § Named Type Aliases, `beamtalk-syntax-rationale.md`), recursive `JsonValue` in the stdlib, SICP follow-through. | docs, stdlib, examples | M |
| 10 | Proof over a generated corpus: a property test generates random alias graphs (guarded and not, regular and not, with parameters) and checks that the §3 checks accept exactly the graphs that are guarded (3a) and regular as §3b defines it (bare parameters, any order, repeats allowed) and that `head_normal`, `assignable`, display, sendability and the leakage walk terminate on all accepted ones. E2E btscript for the REPL and specs. | tests | M |

Phases 1–2 deliver parametric aliases on their own. Phases 3–5 deliver recursion. No phase needs a runtime change.

Shared modules this goes through rather than duplicating: `AliasRegistry` stays the one alias table (the resolved
bodies are built from it); `resolve_declared_boundary` stays the one boundary (ADR 0161); `assignable` stays the one
rule; `for_each_type_child` stays the one annotation walker for validators.

## Migration Path

No existing program changes meaning: every alias accepted today is non-recursive and takes the same path. Code that
works around the gap (bare `List` members, casts) keeps working and can be tightened at leisure. Changing
`JsonValue` to the recursive form may add warnings in code that relied on `Dynamic` elements; the fix is a narrowing
`match:` or an annotated local.

## Open Questions for the Maintainer

1. **REPL echo** for `type Tree(T) = ...`: `"Tree"` or `"Tree(T)"`? Recommendation: `"Tree"`, the declared name,
   as ADR 0108 does.
2. **Recursive `JsonValue` in the stdlib** in this epic? Recommendation: yes, as its own phase-9 issue gated by the
   diagnostic delta on the canary packages.
3. **A stdlib `Option(T)`?** Recommendation: no. `T | Nil` is already short, and the name invites confusion with
   Rust/OCaml option types that are nominal. Users can declare it.
4. **Bare reference to a parametric alias** (`x :: Tree`): silent `Dynamic` arguments, like a bare generic class,
   or a warning? Recommendation: silent, for consistency with classes.
5. **Parameter names**: the class rule (any uppercase identifier) or single letters only? Recommendation: the class
   rule, with the shadowing error.
6. **Unused parameter**: warning or error? Recommendation: warning (gradual-typing policy).
7. **Recursive reference on the right of `\`**: forbid in this ADR? Recommendation: forbid; lift it if a real use
   appears.
8. **Lazy references for non-recursive aliases too** (Alternative B) later, for display? Recommendation: not now;
   revisit if users report losing alias names in element types.

## References

* Related issues: BT-6525 (this ADR), BT-2628 / BT-2893 (ADR 0108 and its epic), BT-6312 (ADR 0161 epic),
  BT-6523 (unknown type names; alias parameters must be known names), BT-6526 (protocol return types; found in
  the same SICP work), BT-2827 (typed JSON APIs), PR #6784 (`examples/sicp` types)
* Related ADRs: ADR 0068 (generics, type parameters), ADR 0102 (set-theoretic types, `\`/`&`), ADR 0103
  (sendability), ADR 0105 (live re-check), ADR 0106 (`matchExhaustive:`), ADR 0107 (leaf-type exhaustiveness),
  ADR 0108 (type aliases), ADR 0147 (map shapes), ADR 0161 (structured type compatibility)
* Documentation: `docs/beamtalk-language-features.md` § Named Type Aliases, § Parametric Types — Generics,
  § Dialyzer Spec Generation
* External: [TypeScript 3.7 recursive type aliases](https://www.typescriptlang.org/docs/handbook/release-notes/typescript-3-7.html#more-recursive-type-aliases);
  [Gleam type aliases](https://tour.gleam.run/data-types/type-aliases/);
  [Erlang types and function specifications](https://www.erlang.org/doc/system/typespec.html);
  [Elixir typespecs](https://hexdocs.pm/elixir/typespecs.html);
  [OCaml type definitions](https://ocaml.org/manual/latest/typedecl.html);
  R. Amadio and L. Cardelli, "Subtyping Recursive Types", TOPLAS 15(4), 1993
