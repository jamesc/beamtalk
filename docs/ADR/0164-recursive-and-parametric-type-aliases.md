# ADR 0164: Recursive and Parametric Type Aliases

## Status
Accepted (2026-12-20). The maintainer accepted the decision and the recommendation for each of the ten open
questions on 2026-12-20; the answers are under [Decided questions](#decided-questions).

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
declares (`src/scheme/scheme_reader.bt:8`, `src/scheme/scheme_eval.bt:6` and `:11`):

```beamtalk
/// A `List` holds nested expressions. Its elements stay untyped because a
/// recursive alias (`List(SchemeExpr)`) is not supported yet.
type SchemeExpr = SchemeSymbol | List | SchemePair | Integer | Float | Boolean | String | Nil

/// A built-in procedure: it takes the evaluated argument list and answers the result.
type SchemePrimitive = Block(List, Object)

type SchemeValue = SchemeExpr | SchemePromise | SchemeLambda | SchemePrimitive
```

A Scheme list holds nested expressions, but `SchemeExpr` can only say `List`, so every element read from one is
`Dynamic`. The code gets types back with block-parameter annotations (`exprs collect: [:each :: SchemeExpr | ...]`
in `evalAll:in:`, and `exprs do: [:expr :: SchemeExpr | ...]` in `evalAnd:in:` and `evalOr:in:`) and a typed-local
cast in `call:args:` (`result :: SchemeValue := prim value: args`), because `SchemePrimitive` cannot say that it
answers a `SchemeValue`: `Block(List(SchemeValue), SchemeValue)` would be a cycle through `SchemeValue`. The stdlib
has the same problem: `stdlib/src/json.bt` declares `type JsonValue = Nil | Boolean | Integer | Float | String |
List | Dictionary`, so the value of `(Json parse: text) at: "items"` is a bare `List` of `Dynamic`. ASTs,
configuration trees, HTML nodes and Erlang's own `-type json() :: ... | [json()]` all have this shape.

Parametric aliases are smaller but common: `type Option(T) = T | Nil`, `type Callback(T) = Block(T, Nil)`,
`type Table(V) = Dictionary(String, V)`, `type Pair(A) = Tuple(A, A)`. Without them every signature spells the
pattern out, which is the verbosity ADR 0108 was written to remove.

Every motivating recursive case above is non-parametric. Parametric *and* recursive aliases (`Tree(T)`) have no
user in the repository yet; Alternative G and decided question 9 schedule them last.

### Current state

* **Aliases expand eagerly.** `AliasRegistry` (`semantic_analysis/alias_registry.rs`) stores each alias's
  `TypeAnnotation`, never a resolved type. `resolve_declared_type` replaces a reference by the resolved expansion and
  tags the result with `TypeProvenance::Aliased { name, span }` so hover and diagnostics can print
  `Name (expansion)` (`type_checker/types.rs`). The tag does not survive `difference`, `intersect` or `union_of`.
* **Several other expanders exist beside the resolver**, each with its own cycle guard: the block-parameter
  expander `expand_declared_aliases_bounded(…, 16)` (`type_checker/inference/blocks.rs:860`), the 16-step
  `alias_expansion` loop (`type_checker/validation/compat.rs:405`), and `InternalAliasExpander`
  (`alias_expansion.rs:44`), which inlines `internal` aliases into exported signatures and, on a cycle, leaves the
  bare name.
* **Cycles are errors.** `find_cycles` runs a package-wide DFS over the alias reference graph. Its post-order is the
  resolution order. It runs again on every live redefinition (`redefine_alias`) and when dependency aliases are
  seeded (`add_pre_loaded`). A rejected redefinition leaves the table as it was.
* **Types are structured.** ADR 0161 replaced the string rules with one `assignable(actual, expected, hierarchy,
  mode)` over `InferredType`, and added `TypeVar`, `Singleton` and an unresolved-`Self` marker. The rule's context,
  `Judge` (`type_checker/assignability.rs:93`), holds the hierarchy and the protocol registry; it has no alias
  table. `(_, Union)` is decided by `any` over the members (`assignability.rs:198`), so the rule backtracks.
* **The type algebra has no alias table either.** `difference` and `intersect` (`type_checker/type_algebra.rs`)
  take the hierarchy only, and `difference` falls through to "nothing removable" for a `TypeVar`
  (`type_algebra.rs:850`), so `T \ Nil` stays `T`.
* **Generics.** Classes and protocols take type parameters (ADR 0068): `Result(T, E)`, `List(E)`,
  `Dictionary(K, V)`, and `Block(A, ..., R)` where the last argument is the return type. Substitution is positional.
  Any single uppercase letter that is not a class is an implicit method-local type parameter, inferred by matching
  the declared parameter type's base class name against the argument's (`inference/generics.rs:401`), without
  expanding aliases. A bare generic (`Result`) gets `Dynamic` arguments. Giving arguments to a class without
  parameters warns (`type_checker/protocol.rs:462`); a wrong *number* of arguments to a generic class does not.
  Bounds were removed (BT-5347).
* **`Self`** in an annotation is taken from the caller's substitution map (`type_resolver.rs`,
  `merge_substitutions`), so it means the receiver at the use site.
* **Incremental builds** record what each file's analysis consulted (`consulted.rs`); `AliasRegistry::get` records
  the alias name it reads. In the REPL the current turn's alias wins over an earlier one with the same name.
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
  narrowing, exhaustiveness, display, sendability, the `internal` leakage walk, every alias expander and spec
  emission.
* **No stored pre-computed types** (ADR 0108, ADR 0161): the alias table holds annotations, and anything resolved
  from it must not outlive the analysis that resolved it, or the incremental build and hot reload go stale.
* **Hot reload** (ADR 0105, ADR 0108): a live redefinition can make an alias recursive, or change its arity.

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
  commas, no bounds. A parameter is in scope only on its alias's right-hand side. A lowercase parameter and an
  empty list (`type Foo() = …`) are errors (decided questions 11 and 12).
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
AliasRef { name: EcoString, args: Vec<InferredType>, decl: AliasDeclId, provenance: TypeProvenance },
```

`decl` identifies the declaration the reference was resolved against (§7), so references to two different
declarations of the same name are never equal. An `AliasRef` is unfolded only when a rule needs to see inside it,
one level at a time (§4). Everything else carries it by name, so element types, residuals and diagnostics keep the
name `JsonValue` instead of an infinite or flattened expansion.

### 3. Which recursive aliases are accepted

Declaration-time checks replace today's blanket cycle error. All are errors, like ADR 0108's cycle error, and run
wherever the cycle check runs today (batch, seeding, every live redefinition). **All of them are checked on the
right-hand side after non-recursive aliases in it are expanded**, because those aliases are transparent: with
`type Id(X) = X`, `type Tree(T) = T | List(Tree(Id(T)))` is checked as `T | List(Tree(T))` and accepted, and
`type A = Option(A)` is checked as the unguarded `A | Nil`.

**3a. Every cycle is guarded.** Each cycle in the reference graph must pass through a *type constructor*: an
argument of a generic class or protocol application (`List(…)`, `Array(…)`, `Set(…)`, `Dictionary(…)`,
`Tuple(…)`, `Block(…)`, `Result(…)` or any user generic), or a value of a map-shape field (`#{#children =>
List(Node)}`, `#{#next => Node | Nil}`). `|`, `&` and `\` are not constructors, and neither is a non-recursive
parametric alias.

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
every one of them is one of the outside arguments), so the unfolding memo and the assumption stack of §4 stay
finite. Non-regular ("nested") recursion would need polymorphic recursion; the motivating cases do not need it.

**3c. Restricted operators and forms in a recursive body.**

* Nothing on the right of `\` may mention an alias of the same component: `type A = Object \ List(A)` is
  rejected. ADR 0102's `difference` needs its excluded side in normal form, and an unfoldable one has none.
* A reference to an alias of the same component may appear as an operand of `\` (left) or `&` only *inside* a
  constructor: `type A = Integer | (List(A) & Printable)` is fine, `type A = List(A) | (A & Printable)` is
  rejected. This keeps `difference` and `intersect` from meeting an `AliasRef` while a body is being resolved.
* `Self` is rejected in a recursive alias's body. `Self` takes its meaning from the use site's receiver, and an
  `AliasRef` is unfolded far from any use site. (Non-recursive aliases keep today's behaviour.)

A component that fails 3a still reports today's message, with the path, and says what is missing (see Error
examples).

### 4. How the checker uses an `AliasRef`

**Unfolding.** `unfold(AliasRef{name, args})` substitutes `args` for the parameters in the alias's *declared*
right-hand side (its `TypeAnnotation`, as stored today) and resolves the result through the ordinary resolver, the
same path a non-recursive alias takes. The substitution is simultaneous, so a use-site argument that happens to be
named like a parameter is not captured. Resolving after substituting means a body such as `(T \ Nil) | List(...)`
reduces once `T` is known, which substituting into an already-resolved body would not (`difference` leaves a
`TypeVar` untouched). The result is memoized per `(decl, args)` for the current analysis (§7). `head_normal(t)`
unfolds a top-level `AliasRef`, and the `AliasRef` members of a top-level union, until none is left; by 3a this ends
within the component size.

**The alias table is new plumbing.** No checker context has it today. One context struct, built where the resolver
already has the alias registry, carries hierarchy, protocols and the unfold memo, and replaces `Judge` as what these
take:

* `assignable` and `argument_slot_assignable` (`assignability.rs`);
* `difference` and `intersect` (`type_algebra.rs`), which head-normalise an `AliasRef` operand before their arms run;
* `contains_shape` (`shape_assignability.rs:194`), which decides `Block`-slot variance;
* `non_nil_type` (`inference/flow.rs:638`) and the other narrowing helpers;
* return-type write-back (`return_type_writeback.rs`) and the return-refinement check (`validation/returns.rs`).

Each of these that walks into types keeps a visited set of `(decl, args)` so a recursive type is walked once.

**Assignability is equi-recursive and coinductive.** `assignable(actual, expected)` keeps a stack of assumed pairs
along the current derivation path. When either side is an `AliasRef`, the pair (keyed by the two types' structural
equality) is looked up on the stack: if it is there, the answer is `true`; otherwise it is pushed, the `AliasRef`
side is head-normalised, the ordinary arms run, and the pair is popped on return. Because assumptions are popped,
an assumption made inside a branch of `(_, Union) => any(...)` that fails cannot answer a later branch; a set kept
for the whole query would, and the result would depend on member order. A pair proven `false` may be cached for the
rest of the query (an extra assumption can only make an answer more true, so a `false` stays `false`); a `true` is
kept only as long as what it rests on (amendment below). By 3b there are finitely many pairs, so the query
ends. This is the Amadio–Cardelli algorithm with path-scoped assumptions, and it is what makes two independently
written aliases with the same structure interchangeable, as ADR 0108's transparency requires:

```beamtalk
type JsonA = Nil | Integer | List(JsonA)
type JsonB = Nil | Integer | List(JsonB)
a :: JsonA := #(1, nil, #(2))
b :: JsonB := a                     // no warning: same type
```

*Amendment (2026-12-24, [BT-7109](https://linear.app/beamtalk/issue/BT-7109)): a `true` is kept on a trail.* This
section first said that a `true` is not cached unless it was reached without an open assumption. A pair that holds was
then judged again on every path to it, and in a group of aliases that all name each other there are exponentially many
paths: twelve such aliases took more than 40 seconds. The query now keeps one trail of pairs in the order they were
entered, both those still being judged and those judged `true` meanwhile. A pair found on the trail answers `true`.
When a pair turns out `false`, the trail is cut back to where that pair was entered, so the pair and everything entered
after it are gone, and the pair joins the `false` ones. The trail and the `false` pairs are forgotten when the query
ends.

No answer changes. Call a pair *true* when it is in the greatest set of pairs closed under the arms (each pair's arms
answer `true` when the pairs of the set answer `true`); that is what the algorithm without a trail decides. The arms are
monotone: each reads the answers it asks for positively, `disjoint` and the slots of a `Block` included, so one more
`true` among them can only make its own answer more true.

* *A `false` is right.* Assume every pair answered `false` so far is not true. When a true pair is judged, each pair its
  arms ask for that is true answers `true`: from the trail, or, by induction, from being judged. By monotonicity the
  pair answers `true`. So a pair answered `false` is not true.
* *A `true` is right.* At every moment, each finished pair on the trail had its arms answer `true` from pairs that are
  on the trail. Cutting keeps this: when a pair `p` turns out `false`, a finished pair entered before `p` was also
  finished before `p` was entered (the pairs entered before `p` and not finished are the ones `p` is judged for), so it
  rests on pairs entered before `p`, which all stay. An unfinished pair loses no answer it has used either: that
  answer came from a pair entered before `p`. When the outermost pair answers `true`, no pair is open, so the
  trail is a set closed under the arms, and every pair in it is true.

The cost is polynomial. A pair is judged again only after a cut, a cut needs a pair that turns out `false`, and that
happens to a pair once per query. With `P` pairs a query judges at most `P` pairs between two cuts, `P * (P + 1)` in
all; when every pair holds it judges each once. `alias_trail_property.rs` compares the answers with those of the
algorithm without a trail over random groups of aliases, and `alias_walk_steps.rs` counts the unfoldings.

There is no fixed unfolding budget. The bound is the number of distinct `(decl, args)` keys the memo can hold, which
3a and 3b make finite and which is computed from the reference closure (for a non-parametric alias, its size). A
70-member union checked against `JsonValue` splits into 70 pairs but unfolds `JsonValue` once. Exceeding the
computed bound means a checker bug: the answer is the gradual one (compatible), and the generated-corpus test of
phase 3 fails.

Variance comes from the expansion, as for any alias: no variance is declared on alias parameters. Modes (`Lenient`,
`Strict`) and the D-rows of ADR 0161 apply unchanged to the unfolded form.

**Equality.** `PartialEq` on `AliasRef` compares `decl`, name and arguments. That is what `TypeMap` lookups, union
dedup and tests use. "Same type" in the semantic sense is assignability both ways.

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

**Other walks** visit each alias body at most once per walk: ADR 0103 sendability assumes a visited `AliasRef`
sendable; ADR 0108's `internal` leakage check walks each reachable right-hand side once; type coverage counts an
`AliasRef` as typed.

**The other alias expanders** stop at a recursive alias instead of relying on their depth guards:

* `expand_declared_aliases_bounded` (block-parameter types) and the `alias_expansion` loop in `compat.rs` expand
  non-recursive aliases as today and leave a reference to a recursive alias as its name, which the resolver then
  turns into an `AliasRef`. Their depth bounds stay as a backstop only.
* `InternalAliasExpander` cannot inline an `internal` recursive alias: there is no finite text to inline, and today's
  cycle cut would leave a bare internal name that a consumer reads as an unknown class. An `internal` recursive alias
  in an exported signature is therefore a leakage error, with the hint to make the alias public.

### 5. Parametric aliases and the existing generics

* **Instantiation.** `Option(Integer)` resolves its arguments first, then substitutes them into the declared body
  and resolves that. Arguments may be any type, including type variables of the enclosing class or method.
* **Method-local type parameters through an alias.** Today `infer_method_local_params` matches a declared
  parameter's base class name against the argument's (`inference/generics.rs:401`) on the *unexpanded* declared
  type, so `foo: x :: Option(T) -> T` would never bind `T`. Phase 2 expands non-recursive aliases in declared
  parameter types before matching, so the declared type is `T | Nil`, and teaches the matcher to bind a union's one
  type-variable member to the argument type less the union's other members (`Integer | Nil` against `T | Nil` binds
  `T := Integer`). Through a recursive alias, `T` is bound only when the argument is an `AliasRef` to the same
  declaration (`Tree(Integer)` against `Tree(T)` binds positionally); otherwise it is not inferred and is `Dynamic`,
  as for any unbound method-local parameter.
* **Arity at use sites.** A bare `Option` gets `Dynamic` for every argument, with no diagnostic, like a bare
  `Result`. Giving arguments to an alias without parameters warns with the class wording
  (`JsonValue has no type parameters but was given type arguments`). Too many or too few arguments to a parametric
  alias also warn, and missing ones are `Dynamic`. That count warning is **new**: classes have no such check today
  (decided question 10). The count warning applies only when one or more arguments are given: a bare alias with no
  arguments (`Option`, `Tree`) stays silent.
* **Composition with classes.** Aliases and classes compose freely in both directions: `type Table(V) =
  Dictionary(String, V)`, `List(Option(Integer))`, `Result(Tree(String), Error)`.
* **`Block(...)`.** An alias over `Block` keeps `Block`'s rule that the last argument is the return type:
  `type Callback(T) = Block(T, Nil)` takes one `T` and answers `Nil`; `type Reducer(A, X) = Block(A, X, A)` takes
  two. Recursion through `Block` is guarded, which is what SICP needs:

  ```beamtalk
  type SchemeExpr = SchemeSymbol | List(SchemeExpr) | SchemePair | Integer | Float | Boolean | String | Nil
  type SchemePrimitive = Block(List(SchemeValue), SchemeValue)
  type SchemeValue = SchemeExpr | SchemePromise | SchemeLambda | SchemePrimitive
  ```

  `SchemeValue` and `SchemePrimitive` form one component; its only cycle passes through `Block`.
* **No higher kinds.** A parameter cannot take arguments (`type Apply(F, T) = F(T)` is an error), and a parametric
  alias used as an argument without its own arguments is the bare form: `List(Option)` is `List(Option(Dynamic))`.
* **No defaults and no bounds**, matching class parameters since BT-5347.
* **Parameters must be used.** An unused parameter warns: aliases are transparent, so `type Tagged(T) = Integer`
  makes `Tagged(String)` and `Tagged(Symbol)` the same type, which is never what the author meant. Branded types
  remain out of scope, as in ADR 0108.

### 6. Dialyzer specs

Erlang types are recursive and parametric already, so emission is direct:

```beamtalk
type Option(T) = T | Nil
type Tree(T) = T | List(Tree(T))
type Table(V) = Dictionary(String, V)
type JsonValue = Nil | Boolean | Integer | Float | String | List(JsonValue) | Dictionary(String, JsonValue)

Object subclass: Walker
  depth: t :: Tree(Integer) -> Option(Integer) => // ...
```

```erlang
-type 'Option'(T) :: T | 'nil'.
-type 'Tree'(T) :: T | ['Tree'(T)].
-type 'Table'(_V) :: map().
-type 'JsonValue'() :: 'nil' | boolean() | integer() | float() | binary() | ['JsonValue'()] | map().
-spec 'depth:'('Tree'(integer())) -> 'Option'(integer()).
```

* Beamtalk parameter names are valid Erlang type variables as written.
* A parameter that does not appear in the *emitted* body is written with a leading `_`. Spec codegen widens
  `Dictionary` to `map()` and other generics to `any()`, so `Table(V)` loses `V`; `-type 'Table'(V) :: map().`
  fails `erlc +warnings_as_errors` with "type variable 'V' is only used once (is unbound)", and `'Table'(_V)`
  compiles (both checked with `erlc` on OTP from `.tool-versions`).
* A recursive occurrence under a widened constructor is lost in the spec, which stays a sound over-approximation.
* `-export_type` follows today's alias emission, with the right arity. References to another package's alias still
  become `any()` (ADR 0108's existing limitation, not changed here).
* A test compiles the emitted attributes with `erlc +warnings_as_errors` and runs Dialyzer over a module using them.

### 7. Packages, incremental builds and hot reload

* `AliasInfo` gains `params`. Compiled metadata without the field reads as no parameters, so packages built before
  this change still load.
* A recursive component never spans packages: a dependency cannot name its consumer's aliases. A consumer alias
  may refer to a dependency's recursive alias; that is a plain reference. Seeding (`add_pre_loaded`) re-runs the
  checks of §3 instead of `find_cycles`, so a hand-edited or stale metadata file cannot bring in an unguarded cycle.
* **The unfold memo is not a stored type.** It lives for one file's analysis (one REPL turn, one LSP analysis) and
  is dropped with it, exactly like today's per-call alias memo in `resolve_type_annotation`. Nothing resolved is
  stored on `AliasInfo`, `ClassInfo` or package metadata, so ADR 0108's "no pre-computed `InferredType`" and ADR
  0161's rejected `ClassInfo` cache both still hold. A re-check re-resolves from the stored annotation.
* **Consulted recording.** Every unfold reads the alias through `AliasRegistry::get`, which records the name. Deciding
  that an alias is recursive reads its whole reference closure, and every name in that closure is recorded as
  consulted, so an edit in another file that makes an alias recursive (or not) invalidates every file that used it.
* **Stale references.** An `AliasRef` can outlive its analysis only in a REPL binding's type. On unfold, its `decl`
  is looked up: if the declaration is still current, it unfolds; if the name was removed, or redeclared (in the REPL
  the current turn wins), it unfolds to `Dynamic` with a "type alias redefined" reason, and the hot-reload re-check
  replaces it. If the alias stopped being recursive, the current declaration is resolved as a non-recursive alias.
  Because `decl` is part of `PartialEq`, two bodies under one name are never equal.
* **Dependencies for re-checking.** An annotation that resolves to, or through, a recursive alias records the whole
  reference closure of that alias, not only the names its resolution happened to unfold. A live redefinition of any
  alias in the closure re-checks the annotation.
* **Redefinition** re-runs §3 over the package graph, then re-checks dependents, which re-resolve from the stored
  annotation. This is how an arity change (`Option(T)` → `Option(T, E)`) reaches its use sites as arity warnings,
  and how an alias that becomes recursive changes its dependents from eager expansions to `AliasRef`s. A rejected
  redefinition leaves the table unchanged, as today.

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
  convention. The maintainer confirmed this REPL display value (decided question 1).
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

type Both = List(Both) | (Both & Printable)
// ⛔ Error: `Both` is used directly as an operand of `&` in its own definition; put it inside a generic type

type Chain = Self | List(Chain)
// ⛔ Error: `Self` cannot be used in the recursive type alias `Chain`

type Pair(T, T) = Tuple(T, T)
// ⛔ Error: duplicate type parameter `T` in type alias `Pair`

type Box(String) = List(String)
// ⛔ Error: type parameter `String` of `Box` has the name of a class; use a type parameter name such as `T`

type Apply(F, T) = F(T)
// ⛔ Error: type parameter `F` cannot take type arguments

type Timeout = Integer | T
// ⛔ Error: unbound type parameter `T` in type alias `Timeout`; declare it: `type Timeout(T) = ...`

internal type Node = Integer | List(Node)
Object subclass: Walker
  walk: n :: Node => // ...
// ⛔ Error: internal recursive type alias `Node` appears in the public signature `walk:`;
//    a recursive alias cannot be inlined, so make `Node` public
```

Warnings. The first and third are new; the second reuses the class wording:

```beamtalk
type Tagged(T) = Integer
// ⚠ Warning: type parameter `T` is not used in `Tagged`; aliases are transparent, so it has no effect

j :: JsonValue(Integer) := nil
// ⚠ Warning: JsonValue has no type parameters but was given type arguments

x :: Option(Integer, String) := nil
// ⚠ Warning: type alias `Option` takes 1 type argument but was given 2

t :: Tree(Integer) := #sym
// ⚠ Warning: Type mismatch: declared as Tree(Integer), got #sym
```

### Follow-through in the repository

* `stdlib/src/json.bt`: `JsonValue` becomes the recursive form shown in §6 (decided question 2).
* `examples/sicp`: `SchemeExpr` uses `List(SchemeExpr)`, `SchemePrimitive` becomes
  `Block(List(SchemeValue), SchemeValue)`, and the cast in `call:args:` and the `:: SchemeExpr` block-parameter
  annotations in `evalAll:in:`, `evalAnd:in:` and `evalOr:in:` are removed. The `SchemeExpr` doc comment that says
  recursion is not supported goes.

## Prior Art

| Language | Parametric aliases | Recursive aliases | What we take |
|---|---|---|---|
| **TypeScript** | `type Option<T> = T \| undefined`; transparent, erased. | Allowed since 3.7 when the recursion is under an array, tuple or object type (`type Json = ... \| Json[] \| { [k: string]: Json }`). An unguarded one is TS2456 "Type alias 'A' circularly references itself". Comparison uses depth heuristics, and deep instantiation fails with TS2589 "Type instantiation is excessively deep and possibly infinite". | The guarded-recursion rule and the user-visible model: the alias name in tooltips, no fold/unfold. We do not take the depth heuristics: regularity (§3b) lets our check terminate without a guess. |
| **Python 3.12 (PEP 695)** | `type ListOrSet[T] = list[T] \| set[T]`. | The `type` statement's value is evaluated lazily, so `type Json = dict[str, Json] \| list[Json] \| str \| int \| None` is legal. Checkers (mypy, Pyright) treat aliases transparently. | The closest syntactic peer: a dedicated `type` statement with parameters, recursion allowed without a marker, laziness as the mechanism. |
| **Gleam** | `type Headers = List(#(String, String))`; aliases may take parameters. | A type alias cannot refer to itself. Recursion goes through custom types, which are nominal. | Parametric aliases with the class-generic syntax `Name(T)`. We go further than Gleam on recursion because Beamtalk has no nominal sum types for plain data: a JSON value *is* a list or map at run time, not a constructor. |
| **Elixir typespecs / Erlang** | `@type tree(a) :: a \| [tree(a)]`, `-type tree(T) :: T \| [tree(T)].` | Allowed, transparent, checked by Dialyzer (which approximates recursive types by unfolding them to a fixed depth). Elixir's set-theoretic checker (1.17+) does not read typespecs yet. | The semantics, which is what ADR 0108 already adopted for non-recursive aliases, and direct `-type` emission (§6). We decide assignability exactly instead of by bounded unfolding. |
| **OCaml** | `type 'a pair = 'a * 'a`; abbreviations are transparent. | `type t = t list` is rejected as a cyclic abbreviation (except with `-rectypes`). Recursion goes through variants and records, which are nominal. Recursive abbreviations through objects and polymorphic variants must be regular: OCaml rejects a definition whose recursive use changes the parameters ("type int t should be 'a t"). | The regularity rule (§3b), including its reason: it keeps the set of unfoldings finite. We cannot take OCaml's nominal route, for the same reason as Gleam. |
| **Rust** | `type Grid<T> = Vec<Vec<T>>`; transparent. | A type alias that refers to itself is a cycle error; recursion goes through `struct`/`enum`. | Confirms that parametric aliases are useful on their own (the smaller v1 of Alternative G). |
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
  finite by construction. Every match on `InferredType` (exhaustive or not) has to decide what an `AliasRef` means.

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
  for non-recursive aliases without changing the language (decided question 8).

### Alternative C: anonymous μ-types (`Mu { var, body }` with bound recursion variables)

* 🎨 **Language designer:** "This is the textbook equi-recursive representation. It is closed under substitution,
  independent of any table, and equality up to unfolding is well studied."
* ⚙️ **BEAM veteran:** "No registry lookups in the checker's core."
* **Why not chosen:** it loses the name, which is what users read in hover and diagnostics, so display would have
  to rebuild it. Alpha-equivalence and the recording of hot-reload dependencies by alias name would both need extra
  machinery. A named reference with a table is how TypeScript and Dialyzer carry recursive types for the same
  reason.

### Alternative D: iso-recursive types (explicit fold and unfold)

* 🎨 **Language designer:** "Iso-recursive checking is simpler: a recursive type equals only itself, and fold/unfold
  points are explicit, so no coinduction is needed."
* **Why not chosen:** fold and unfold are operations on terms. Beamtalk aliases are transparent and erased, so there
  is no term to put them on, and a user would have to write a conversion where none exists at run time. A language
  that wants iso-recursion gets it from nominal types, which Beamtalk already has as classes (Alternative F).

### Alternative E: compare `AliasRef`s nominally (by declaration), gradually otherwise

* 🏭 **Operator:** "No coinduction, no assumption stack: `JsonValue` against `JsonValue` is true by name, and any
  other comparison unfolds one level and then treats a nested reference as `Dynamic`."
* 🎨 **Language designer:** "Simple to state and obviously terminating."
* **Why not chosen:** it gives up transparency: `JsonA` and `JsonB` above would only be compatible by the gradual
  escape, so real mismatches below the first level go unreported (`List(List(Symbol))` against `JsonValue` would
  pass). It is a reasonable fallback if phase 4 proves too costly, and it can be swapped in without changing the
  language.

### Alternative F: unfold recursive aliases to a fixed depth, then `Dynamic`

* 🏭 **Operator:** "Trivially terminates, and it is roughly what Dialyzer does."
* 🎩 **Smalltalk purist:** "The smallest change to the checker."
* **Why not chosen:** the answer depends on the depth: a value nested one level deeper than the limit silently
  loses its type, and hover output grows with the depth. The precise algorithm is not much harder once 3a and 3b
  hold.

### Alternative G: a smaller v1, with parametric aliases and non-parametric recursive aliases only

Ship `Option(T)`-style parametric aliases that are not recursive, and recursive aliases that take no parameters
(`JsonValue`, `SchemeExpr`, `SchemeValue`, `SchemePrimitive`). A recursive alias with parameters (`Tree(T)`) stays a
declaration error, "recursive type aliases cannot take parameters yet".

* 🏭 **Operator:** "Every motivating case in the repository is in this subset. It removes §3b, `AliasRef` arguments,
  the substitution walkers' descent into them, method-local inference through a recursive alias, and argument-keyed
  memo and assumption entries. That is most of the review findings' surface."
* 🎨 **Language designer:** "The termination argument becomes trivial: the memo holds at most one entry per alias in
  the closure. `AliasRef` can keep an `args` field that is always empty, so lifting the restriction later changes no
  representation."
* 🧑‍💻 **Newcomer:** "I get JSON and ASTs typed now; a generic tree is rarer."
* **Why not chosen as the decision:** the design for `Tree(T)` is decided here, so that the representation, the
  regularity rule and the error messages exist before anyone writes code against the subset, and so a later ADR does
  not reopen this one. **The delivery plan follows Alternative G**: recursive aliases with parameters are the last
  phase (phase 7), which the maintainer can drop or defer without touching phases 1–6 (decided question 9: it is held until a real use appears).

### Alternative H: model trees with classes (status quo plus `sealed Value subclass:`)

* 🎩 **Smalltalk purist:** "A Scheme pair or a JSON node is an object; give it a class."
* 🏭 **Operator:** "Nothing new in the checker."
* **Why not chosen:** JSON from `Json parse:`, Erlang terms from FFI and Scheme lists built from literals are plain
  lists and maps at run time. Wrapping them means converting every value at every boundary. Nominal data already
  has its lane (ADR 0060/0107); this ADR is for structural data.

### Alternative I: parametric aliases now, recursion in a later ADR

* 🏭 **Operator:** "Half the risk, and `Option(T)` is the more common request."
* **Why not chosen:** ADR 0108 asked for one decision because both forms need the same move away from eager
  expansion, and the parametric part decides how arguments flow into an `AliasRef` (§3b, §4). The phased plan still
  ships non-recursive parametric aliases first (phase 2).

### Tension points

* Language designers prefer B (one mechanism); operators and the ADR 0161 history favour the chosen design (no change
  to existing aliases). It leaves B open.
* Operators prefer G's scope for v1; designers want `Tree(T)` decided now. The plan does both: decide the whole
  design, deliver it in G's order, and let the maintainer stop before the last phase.
* Some users will want non-regular recursion (`Nest(List(T))`) for finger-tree-style data. It is rare in BEAM code,
  and OCaml's experience is that regularity is the right default for abbreviations.

## Alternatives Considered

Covered in the Steelman Analysis (B to I). Two smaller variants were dropped:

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

* A new `InferredType` variant has to be handled at every site that looks inside a type: the exhaustive matches, and
  also about 160 `if let` / `let … else` / `matches!` sites on `InferredType` outside tests (counted on `main` at
  `70a9543`) and `_ =>` arms (for example `argument_slot_assignable`'s whitelist of
  plain members, and `returns.rs`'s `_ => None`). Forgetting one fails quietly (an `AliasRef` treated as an unknown
  class is compatible with everything, or skipped). Phase 4 audits all of them.
* The alias table and unfold memo are new plumbing through `assignable`, `difference`, `intersect`,
  `contains_shape`, narrowing and return-type write-back.
* Two paths for aliases (eager and lazy) is more to understand than one.
* `assignable` gains a per-query assumption stack, which costs something on recursive types; nothing on others.
* A recursive `JsonValue` in the stdlib turns some currently silent `Dynamic` sends in user code into warnings.
* Non-regular recursion, `Self` in a recursive alias and a recursive alias used directly with `&` are not
  expressible, and an `internal` recursive alias cannot appear in an exported signature.

### Neutral

* No runtime, dispatch or Core Erlang change; only `-type`/`-spec` attributes change.
* Branded or opaque aliases remain out of scope (ADR 0108).
* Type-level computation (conditional or mapped types) is out of scope.

## Implementation

To be broken into an epic with `/plan-adr` once accepted. Each phase reports its diagnostic delta on `stdlib/`,
`examples/` and `just test-learn`, and runs `scripts/check-package-repos.sh`, as ADR 0161 did. The termination proof
lands before recursive aliases are accepted (phase 3), not after.

| Phase | Work | Components | Size |
|---|---|---|---|
| 1 | Parser, AST (`TypeAliasDefinition.params`), unparse, `beamtalk fmt`; `AliasInfo.params` and metadata; declaration checks for parameters (duplicate, shadows a class, takes arguments, unused). The unbound-parameter message points at the new syntax. Coordinate with BT-6523: alias parameters are known names on their alias's right-hand side. | parser, `alias_registry.rs`, validators | M |
| 2 | Non-recursive parametric aliases: instantiation (substitute into the declared body, then resolve), `Aliased` display name with arguments, the new count warning, method-local inference through expanded aliases (§5), the leakage walk and `InternalAliasExpander` over instantiations, `expand_declared_aliases_bounded` and `compat.rs` `alias_expansion` with arguments, parametric `-type` emission with `_` for unused parameters. | resolution, `spec_codegen.rs` | M |
| 3 | Alias graph and the termination proof: strongly connected components, the §3 checks after non-recursive expansion, replacing `find_cycles` in batch, seeding and redefinition, consulted recording of closures. A property test generates random alias graphs (guarded and not, regular and not, with and without parameters) and checks that §3 accepts exactly the guarded, regular ones (bare parameters, any order, repeats allowed). Recursive components are still rejected at the end of this phase, with the new messages. | `alias_registry.rs`, tests | M |
| 4 | Non-parametric recursive aliases: `InferredType::AliasRef` (with an always-empty `args`), `decl` ids, the context struct and unfold memo, `unfold`/`head_normal`, path-scoped coinductive `assignable`, `difference`/`intersect`/`contains_shape`/narrowing/write-back taking the context, equality, `union_of`, the other expanders stopping at recursive aliases, the `internal` recursive leakage error, and the audit of every `InferredType` match, `if let`, `matches!` and `_ =>` site. The phase-3 property test is extended to check that `head_normal`, `assignable`, display, sendability and the leakage walk terminate on every accepted graph and stay within the computed bound. Recursive aliases without parameters are accepted from here. | `type_checker`, `alias_expansion.rs` | L |
| 5 | Consumers and specs: narrowing, `match:`/`matchExhaustive:`, sends on an `AliasRef` receiver, sendability, type coverage, protocol conformance, diagnostic display; recursive `-type` emission, `erlc +warnings_as_errors` and Dialyzer test. | `type_checker`, `spec_codegen.rs` | M |
| 6 | Hot reload, tooling and docs: closure dependency edges, `decl`-checked stale references, §3 on redefinition, arity re-checks; hover, `:help`/`Beamtalk help:`, REPL echo, LSP definition/references/completion/semantic tokens, `browse-type-aliases` fields, VS Code sidebar, `surface-parity.md`; `beamtalk-language-features.md` § Named Type Aliases and `beamtalk-syntax-rationale.md`; recursive `JsonValue` and the SICP follow-through; E2E btscript. | runtime re-check trigger, language service, REPL, MCP, docs, stdlib, examples | M |
| 7 | Recursive aliases with parameters (`Tree(T)`): §3b enforced instead of "cannot take parameters yet", `AliasRef` arguments, generic substitution into them, `(decl, args)` memo keys, same-declaration method-local inference, the property test extended to parametric graphs. Held until a real user appears (decided question 9). | `type_checker` | M |

Phases 1–2 deliver parametric aliases on their own. Phases 3–6 deliver recursive aliases without parameters, which
covers every motivating case. Phase 7 completes the design. No phase needs a runtime change.

Shared modules this goes through rather than duplicating: `AliasRegistry` stays the one alias table (the unfold memo
is built from it per analysis); `resolve_declared_boundary` stays the one boundary (ADR 0161); `assignable` stays
the one rule; `for_each_type_child` stays the one annotation walker for validators. The existing expanders,
`expand_declared_aliases_bounded` (`inference/blocks.rs`), `alias_expansion` (`validation/compat.rs`) and
`InternalAliasExpander` (`alias_expansion.rs`), are changed in place to stop at recursive aliases; no new expander
is added. If phase 4 finds that two of them can become one, that is a follow-up, not part of this ADR.

## Migration Path

No existing program changes meaning: every alias accepted today is non-recursive and takes the same path. Code that
works around the gap (bare `List` members, casts) keeps working and can be tightened at leisure. Changing
`JsonValue` to the recursive form may add warnings in code that relied on `Dynamic` elements; the fix is a narrowing
`match:` or an annotated local.

## Decided Questions

The draft (2026-12-20) left ten questions open. The maintainer answered all ten the same day, each with the draft's
recommendation. They are kept here with their answers.

1. **REPL echo** for `type Tree(T) = ...`. *Decided:* `"Tree"`, the declared name without parameters, as ADR 0108
   does (§8).
2. **Recursive `JsonValue` in the stdlib.** *Decided:* yes, in phase 6, gated by the diagnostic delta on the canary
   packages.
3. **A stdlib `Option(T)`.** *Decided:* no. `T | Nil` is already short, and the name invites confusion with the
   nominal option types of Rust and OCaml. Users can declare it.
4. **Bare reference to a parametric alias** (`x :: Tree`). *Decided:* silent, with `Dynamic` arguments, like a bare
   generic class (§5).
5. **Parameter names.** *Decided:* the class rule (any uppercase identifier, conventionally one letter), with an
   error when a parameter has the name of a class (§5, Error examples).
6. **Unused parameter.** *Decided:* a warning, under the gradual-typing policy.
7. **Restrictions in recursive bodies** (§3c: nothing from the component on the right of `\`, no direct operand of
   `&`, no `Self`). *Decided:* keep them; lift one if a real use appears.
8. **Lazy references for non-recursive aliases** (Alternative B). *Decided:* not now; revisit if users report
   losing alias names in element types.
9. **Scope of v1** (Alternative G). *Decided:* the whole design is decided by this ADR. Phase 7 (recursive aliases
   with parameters, `Tree(T)`) is a separate issue, scheduled only when a real user of a parametric recursive alias
   appears. Phases 1–6 cover every motivating case.
10. **Argument-count warning for generic classes.** *Decided:* yes, as its own small issue with the alias wording,
    gated by measuring how many new warnings it adds. As for aliases, it applies only when one or more arguments
    are given: a bare generic with no arguments (`Result`, `Tree`) stays silent.
11. **An empty parameter list** (`type Foo() = …`). *Decided (2026-12-21):* a parse error, "empty type parameter
    list; write `type Foo = …`". The same question for classes is a separate issue.
12. **Lowercase parameter names** (`type Box(t) = …`). *Decided (2026-12-21):* an error, "type parameter `t` of
    `Box` must start with an uppercase letter".

**Open questions:** none. The first ten were decided on 2026-12-20, and 11 and 12 on 2026-12-21.

## Implementation Tracking

**Epic:** BT-6535
**Issues:** BT-6536 (phase 1: parse and register parametric aliases), BT-6537 (phase 2: instantiate non-recursive parametric aliases), BT-6538 (phase 3: alias graph components, guardedness and regularity), BT-6539 (phase 4a: `AliasRef`, the judge context and the match audit), BT-6547 (phase 4b: unfolding and coinductive assignability; recursive aliases accepted), BT-6540 (phase 5: narrowing, exhaustiveness, sends and specs), BT-6542 (phase 6: hot reload, docs and the end-to-end script). Outside the epic: BT-6541 (phase 7, recursive aliases with parameters, deferred) and BT-6543 (argument-count warning for generic classes).
**Status:** Planned (2026-12-20).

## References

* Related issues: BT-6525 (this ADR), BT-2628 / BT-2893 (ADR 0108 and its epic), BT-6312 (ADR 0161 epic),
  BT-6523 (unknown type names; alias parameters must be known names), BT-6526 (protocol return types; found in
  the same SICP work), BT-2827 (typed JSON APIs), PR #6784 (`examples/sicp` types, merged)
* Related ADRs: ADR 0068 (generics, type parameters), ADR 0102 (set-theoretic types, `\`/`&`), ADR 0103
  (sendability), ADR 0105 (live re-check), ADR 0106 (`matchExhaustive:`), ADR 0107 (leaf-type exhaustiveness),
  ADR 0108 (type aliases), ADR 0147 (map shapes), ADR 0161 (structured type compatibility)
* Documentation: `docs/beamtalk-language-features.md` § Named Type Aliases, § Parametric Types — Generics,
  § Dialyzer Spec Generation
* External: [TypeScript 3.7 recursive type aliases](https://www.typescriptlang.org/docs/handbook/release-notes/typescript-3-7.html#more-recursive-type-aliases);
  [PEP 695: Type Parameter Syntax](https://peps.python.org/pep-0695/);
  [Gleam type aliases](https://tour.gleam.run/data-types/type-aliases/);
  [Erlang types and function specifications](https://www.erlang.org/doc/system/typespec.html);
  [Elixir typespecs](https://hexdocs.pm/elixir/typespecs.html);
  [OCaml type definitions](https://ocaml.org/manual/latest/typedecl.html);
  [Rust type aliases](https://doc.rust-lang.org/reference/items/type-aliases.html);
  R. Amadio and L. Cardelli, "Subtyping Recursive Types", TOPLAS 15(4), 1993
