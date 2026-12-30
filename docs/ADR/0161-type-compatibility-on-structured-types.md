# ADR 0161: Decide Type Compatibility on a Structured Type, Not on Type-Name Strings

## Status
Implemented (2026-12-16)

## Context

### The problem

"Is A assignable to B" is answered in more than one place, on two representations. The nominal rules in
`crates/beamtalk-core/src/semantic_analysis/type_checker/validation/compat.rs` (1,526 lines) take type *names* as
`&EcoString` and take each type apart by scanning the text:

* a union is `contains('|')` plus a top-level scanner (`union_members`);
* a singleton is a leading `#` (`is_symbol_singleton_name`);
* a generic is `split_once('(')` and its arguments are re-parsed from the text (`parse_generic_type_string`);
* `Nil` is renamed to `UndefinedObject` by name (`resolve_type_alias`), and *only* `Nil`.

The rest of the checker holds `InferredType`. Past bugs came from this boundary (BT-4042 union value types,
BT-4220 tuple arity, ADR 0147 map shapes splitting on `|`), and tests such as
`is_type_compatible_does_not_split_inside_shape` pin them one at a time.

**Owner direction (2026-12-15): types are compared only as structured types.** The string rules are deleted at the
end, never kept as a fallback, and every text source is parsed once at the boundary.

### What exists today

The inventory, the differential measurement and the migration plan are in
[`docs/development/type-compatibility-structured-spec.md`](../development/type-compatibility-structured-spec.md)
(BT-6064). The facts this decision rests on:

* **Rules on text.** `is_type_compatible` (25 + 1 call sites), `is_assignable_to` (21),
  `is_assignable_to_with_variance` (2), `metatype_assignable_to` and its `_part` (7, passing the string rule as a
  `fn` pointer), `type_args_match`, `is_return_type_refinement` (8 callers; it renders its leaves with
  `to_string()`), `known_type_compatible_with_*`, `fits_class_member`, `classify_union_members` (whose predicates are
  the text rules), plus the override checks in `overrides.rs` and `trait_expansion.rs`, which hand the *whole
  annotation text* (unions included) to `is_type_compatible`.
* **Text scanned outside `compat.rs`**: `selectors.rs:371-395` and `inference/generics.rs:344`
  (`split_generic_base`/`split_top_level` on declared text), `selectors.rs:537` and `send/receiver.rs:1415`
  (`contains('|')` on a class name), `protocol.rs:764` (render then `type_string_references_class_param`) and
  `protocol.rs:190-199` (`intersection_parts` on a rendered `A & B`).
* **A second subtype relation** in `type_algebra.rs` (`intersect`, `difference`: their own `is_subclass_of` and
  singleton rules), which does not call any of the above.
* **Two producers still hand the checker text it parses itself**: `ProtocolMethodRequirement.return_type` /
  `param_types` are `EcoString`s rendered from the AST and re-parsed by `receiver.rs:1824`, and ETF bare atoms go
  through `DeclaredType::parse`, which has no grammar for `\` or `&` (so those silently become a nominal class
  named `A & B`). The other sources (generated builtins, annotations, FFI specs, aliases) are structured or already
  parsed once; the LSP only renders types for display.
* **No independent structured answer exists.** `shape_assignable`'s `Known`-vs-`Known` arm, `type_args_compatible`,
  `fits_class_member` and `is_return_type_refinement` all call back into `is_type_compatible`.
* **The forms disagree.** A differential over 453 type texts (205,209 ordered pairs per rule; builtins, the `.bt`
  corpus, type literals from the existing tests, seeds; three passes: as written, aliases expanded, per-`examples/`
  hierarchies) finds 57,415 disagreeing pairs for `is_type_compatible` and 25,369 for `is_assignable_to` in the first
  pass, which fall into ten decisions (17 directional groups; spec § 4). Four are real inconsistencies a caller can
  reach: a union inside a type argument is accepted (`Array(Integer | String)` → `Array(Integer)`); a union on the
  actual side is accepted by `is_type_compatible` but not by `is_assignable_to`; `is_assignable_to`'s union-expected
  arm is lenient where its plain arm is strict; a lowercase `nil` member disables the check for a whole union (no
  production occurrence).
* **Parse-at-boundary is free.** Measured on the 232-module corpus: the effect is below the run-to-run noise, with a
  bound of about 2 % of analysis time (3,551 `is_type_compatible` calls per pass at ~525 ns extra each).

### Constraints

* The structured type must cover what the string carries. It nearly does; four things are naming conventions inside
  `Known { class_name }` or lost at the boundary: type variables, symbol singletons, `Self`, alias names (spec § 2).
  Under the owner direction none of them may stay a convention.
* Aliases are per-file (ADR 0108, `alias_seeding_replay.rs`) and recorded in `referenced_aliases` for hot reload, so
  expansion at the boundary must return the aliases it touched.
* BT-6044 (shared `PackageContext`, #6356, #6362, #6380) has landed. It changes how the hierarchy reaches the checker
  (one shared `Arc<ClassInfo>`), not the rule signatures, so it blocks nothing here.
* Annotations stay warnings (ADR 0025 amendment); this is checker-internal, but D4/D6/D7/D8 change which warnings
  appear.

## Decision

1. **One compatibility rule, over `InferredType`.** `assignable(actual: &InferredType, expected: &InferredType,
   hierarchy, mode)` replaces **every** rule above: `is_type_compatible`, `is_assignable_to`,
   `is_assignable_to_with_variance`, `type_args_match`, `type_args_compatible`,
   `same_base_type_args_compatible`, `is_return_type_refinement`, `known_type_compatible_with_*`, `fits_class_member`,
   `metatype_assignable_to` and `metatype_assignable_to_part` (no `tower` parameter), the string predicates of
   `classify_union_members`, and the override checks. `mode` is `Lenient` (an unknown class is compatible: the
   argument/return rule) or `Strict` (no unknown-class escape: the slot rule). Shape, set-operator and metatype
   rules become arms of it rather than pre-routes. `type_algebra`'s `intersect`/`difference` and `assignable` share
   one leaf "class X is below class Y" function instead of keeping two subtype relations.
2. **Text is parsed once, at the boundary that still has text,** by one function
   (`resolve_declared_boundary(&DeclaredType, hierarchy, aliases) -> (InferredType, alias_deps)`; a `&str` entry
   exists only for tests and is deleted or `cfg(test)` at the end). A caller that holds a `DeclaredType` or
   `InferredType` passes it; no rule renders to a string and re-parses. The text-scanning sites outside `compat.rs`
   match on `DeclaredType`/`InferredType` structure.
3. **The representation gaps are closed with variants, not accessors:** `InferredType::TypeVar { name }` (replaces
   `is_type_var_placeholder`, 27 uses; a prerequisite of caller migration), `InferredType::Singleton { name }`
   (replaces the `#` prefix in `class_name`, 32 uses), an explicit unresolved-`Self` marker, and structural alias
   expansion that records its dependencies. `ProtocolMethodRequirement` stores `DeclaredType` (and bounds stored
   resolved). `DeclaredType::parse` learns `&` and `\` (round-trip property test) before an unreadable text becomes a
   boundary error.
4. **The string rules are deleted** once every caller is migrated. `string_utils`' `union_members`,
   `split_top_level`, `split_generic_base`, `intersection_parts` and `is_symbol_singleton_name` have no checker user
   left; `DeclaredType::parse` keeps the scanning it needs *privately* in `declared_type.rs` (not copied). A
   `lint-banned-patterns` entry forbids `&str` and `&EcoString` type-name parameters, and `contains('|')` /
   `starts_with('#')` on a type or class name, in `validation/`, `inference/`, `shape_assignability.rs`,
   `trait_expansion.rs` and `protocol_registry.rs`.
5. **The disagreement groups are decided** (owner, 2026-12-15; spec § 4, questions 1–12):

   | Row | Decision |
   |---|---|
   | D1 map shape, D2 metatype | structured; the pre-routes become arms (no behaviour change) |
   | D3 `Self`, D5 type variable | gradual (`true`) in both modes; `Self` explicit and opaque |
   | D4 lowercase `nil`/`true`/`false`, bare `Nil` in the strict rule | reject non-members; the strict rule aliases `Nil` |
   | D6 union inside a type argument | every member must fit; `Array(A \| B)` → `Array(A)` is rejected |
   | D7 union on the actual side | every member must fit, in both modes |
   | D8 union on the expected side | strict throughout (only changes unknown classes, protocols, the `Class` shortcut) |
   | D9 `Class` shortcut | deleted once class literals infer `Meta` (own step, verified first) |
   | D10 `Dynamic`/`Never` | `Never` actual true in both modes; `Dynamic` → `Never` true (gradual) |

   Override-parameter contravariance (both override checks used the covariant rule with (child, parent)) was a
   separate issue, not changed here; BT-6320 made both override checks ask `assignable(parent, child)` for a
   parameter (an override may widen a parameter, not narrow it; return types stay covariant).
6. **The differential stays as the guard** until step 5: a non-ignored test snapshots its group counts over a fixed
   in-repo universe at step 2, re-baselined deliberately in each caller-migration PR, and becomes a
   reference-versus-oracle-table test once the string rules are gone.

Migration is the 24-PR plan in spec § 5: rule, boundary function and snapshot test first (wired to nothing);
representation PRs (`TypeVar`, `Singleton`, `Self`, protocol requirement storage, `&`/`\` parsing, structural
aliases); caller migration split per file with a diagnostic delta on `stdlib/` and `examples/` as the gate; the
text-scanning sites and the `Class` shortcut as their own steps; deletion; guard.

### What it looks like

Today, one question, three spellings of the same type:

```rust
// compat.rs: a union actual is "an unknown class", so this is true.
TypeChecker::is_type_compatible(&"Integer | String".into(), &"Integer".into(), h)  // true

// the structured sibling, same file, same question:
TypeChecker::type_args_compatible(&known("Array", [int]), &known("Array", [union([int, string])]), h) // false
```

After:

```rust
// one resolved type in, one rule; the boundary parses text exactly once.
let (actual, deps) = resolve_declared_boundary(&declared_actual, h, aliases);
let (expected, _)  = resolve_declared_boundary(&declared_expected, h, aliases);
assignable(&actual, &expected, h, Mode::Lenient)   // every union member must fit
```

## Prior Art

* **Elixir's set-theoretic type checker** (Castagna, Duboc, Valim; shipped incrementally from Elixir 1.17): types are
  sets of values on *one* structured representation (unions, intersections, negation, `dynamic()` for the gradual
  part), and subtyping is set containment decided over that structure, never over rendered names. Beamtalk already
  has the operators (ADR 0102) and a `Dynamic` escape (ADR 0100); this ADR removes the second, text-based decider.
  We adopt: one representation, one subtype relation, `dynamic` as gradual rather than as an unknown name.
* **TypeScript** `isTypeAssignableTo(source: Type, target: Type)`: unions are `Type` objects with a member list
  (flag `Union`), literals are a distinct `Type` (`"ok"`), never a `|`-scan or a prefix on a name. We adopt the
  distinct `Singleton` and `TypeVar` forms; we do not adopt TypeScript's structural object compatibility.
* **Gleam**: the type checker unifies a `Type` value;
  source text exists only in the parser and the pretty-printer, and an annotation is converted to a `Type` once.
  We adopt the "annotation → `Type` at the boundary, nothing re-parses it" discipline.
* **Pyright / mypy** keep `Literal["ok"]` as its own type; same lesson as TypeScript for singletons.
* What we reject: keeping text as the interchange form (the original implementation's convenience, and the style of
  Dialyzer's older string `typesig`). Beamtalk already produces structure at almost every source.

## User Impact

* **Newcomer / Smalltalk developer:** diagnostics become consistent. The same union, `nil` or generic argument gets
  the same answer whether it is a parameter, a return, a slot or an override. A few warnings that are silently
  missing today appear (D4/D6/D7); a few spurious ones from the strict rule on type variables disappear (D5).
* **Erlang/BEAM developer:** FFI-spec types are already `InferredType`; unchanged.
* **Operator:** none.
* **Tool authors (LSP, MCP):** none; they only render types.
* **Compiler contributors:** one rule to read and to test; no "does this site go through the string path or the
  shape path" question; adding a type form is one arm.

## Steelman Analysis

### Alternative: keep the string rules and add the missing cases
* **Contributor cohort:** the string rules work, 1,526 lines are reviewed, and every past bug is pinned by a test.
  Adding the `nil`, union-in-argument and `Class`-with-generics fixes is three small PRs.
* **Against:** that is how the file reached 1,526 lines. Each fix is a new `contains`/`strip_suffix` branch in a
  function that must also stay consistent with `is_assignable_to` and the structured helpers; the differential shows
  the two string entry points already disagree on 25 k pairs, and a third representation (`DeclaredType`) exists
  beside them. The fixes do not remove the next class of bug. And it contradicts the owner direction.

### Alternative: make the *string* the single form (render everything once)
* **Tooling cohort:** strings are trivially serialisable, diffable and loggable.
* **Against:** `InferredType` already carries what text cannot (provenance, alias display, dynamic reasons, shapes,
  set operators); a string would have to drop them or re-parse them. Four of the checker's rules (shapes, set
  operators, metatypes, protocols) are already structural.

### Alternative: migrate to `DeclaredType` as the rule's input
* **Simplicity cohort:** it is span-free, serialisable and already stored in `MethodInfo`.
* **Against:** it is syntactic. Aliases, `Nil`, substitution and `Self` are unresolved in it, so the rule would
  repeat the resolver. It remains the stored form and the input of the boundary function.

### Tension
Whether the structured rule should be *stricter* than today (D4/D6/D7/D8 add warnings) or reproduce the string
behaviour exactly and tighten later. This ADR records each group as a decision up front, because reproducing a known
hole on purpose (`Integer | String | nil` accepting a `Float`) is the worse default; the per-PR diagnostic-delta
gate limits the blast radius.

## Alternatives Considered

### Fix the string rules in place
```rust
// the kind of fix this alternative is: one more branch in is_type_compatible
if actual.contains('|') && !actual.starts_with("#{") {
    return union_members(actual).iter().all(|m| Self::is_type_compatible(&(*m).into(), expected, hierarchy));
}
```
Rejected: it makes `is_type_compatible` agree with `is_assignable_to` on one case and leaves the representation
split, the other rules (`is_return_type_refinement`, `fits_class_member`, `type_algebra`) and the ~12 text-scanning
sites untouched. The differential shows the string rules and their structured siblings already disagree.

### Keep a string fallback behind the structured rule
```rust
fn compatible(a: &InferredType, e: &InferredType, h: &ClassHierarchy) -> bool {
    assignable(a, e, h, Mode::Lenient) || TypeChecker::is_type_compatible(&a.display_name(), &e.display_name(), h)
}
```
Rejected by the owner direction: a fallback keeps the representation, doubles the rules to maintain, and makes a
rejected pair acceptable again whenever the string rule is lenient.

### One big-bang rewrite PR
Rejected: 25 + 21 + 2 + 7 call sites across 10 files, ~12 text-scanning sites, owner decisions that change
diagnostics. A single PR cannot be reviewed against a diagnostic delta. The plan keeps the old rule alive behind the
differential until the last caller moves, then deletes it (no permanent fallback).

### Cache the resolved `InferredType` on `ClassInfo`
Rejected for now: the parse costs ≤ 2 % of analysis; a cache on the shared `Arc<ClassInfo>` (BT-6044) would have to
be keyed on the per-file alias registry (ADR 0108), which BT-6044 made file-independent.

## Consequences

### Positive
* One answer per question; the ten disagreement groups become ten recorded decisions.
* About 2,100 lines of string scanning, adapters and helpers deleted, about 1,500 added (the rule itself is ~230);
  the net is smaller and there is one representation.
* `shape_assignable`'s circular dependency on the string rule and `type_algebra`'s second subtype relation are gone.
* A new type form (or set operator) needs one arm, not a branch per string function.

### Negative
* Some programs gain warnings (D4/D6/D7/D8); some lose spurious ones (D5). Needs the diagnostic-delta gate.
* New `InferredType` variants (`TypeVar`, `Singleton`) touch every exhaustive `match` on it.
* 24 PRs, with the caller migration the largest part.

### Neutral
* Parse-at-boundary adds no measurable time (spec § 6).
* `DeclaredType::parse` stays, privately scanning, for ETF bare atoms and legacy artifacts; once it reads `&` and
  `\` an unreadable text becomes an error at the boundary instead of a silent nominal class.

## Implementation

Affected: `beamtalk-core/src/semantic_analysis/{type_checker,trait_expansion,protocol_registry,string_utils}` and
`class_hierarchy/declared_type.rs`; no codegen, runtime, CLI, LSP or REPL change. Steps and sizes (spec § 5):

| Step | Effort | Size |
|---|---|---|
| 2a rule + boundary + snapshot test; 2b real set-operator / metatype / protocol / shape arms and corpus registries | M, M | +230, +250 |
| 3a `TypeVar`; 3b `Singleton`; 3c `Self`; 3d protocol requirement storage; 3e `&`/`\` parsing; 3f structural aliases | M, M, S, M, M, M | +120, +100, +40, +60, +120, +60 |
| 4a-1…4a-4 arguments, returns, overrides/trait/protocol_args, shapes | M, M, S, M | ~+140 / −240 |
| 4b-1, 4b-2 assignment, construction; 4c metatype; 4d refinement; 4e variance; 4f set operators/`fits_*`; 4g type-args; 4h shared leaf; 4i text-scanning sites; 4j `Class` shortcut | M, M, M, M, S, M, S, S, M, S | ~+290 / −710 |
| 5 delete string rules and helpers | M | −700 |
| 6 lint guard, re-baseline snapshot | S | +40 |

Effort: S ≈ a day, M ≈ 2–3 days. The differential
(`type_checker/tests/bt6064_compat_differential.rs`, `#[ignore]`d until step 2a) is the safety net; it moves from
comparing the string rules with a test-local reference to comparing them with the promoted rule.

## Implementation Tracking

**Epic:** BT-6312
**Issues:** BT-6313 (phase 1), BT-6314 (phase 2), BT-6315 (phase 3), BT-6316 (phase 4), BT-6317 (phase 5), BT-6318 (phase 6), BT-6319 (phase 7)
**Related:** BT-6320 (override-parameter contravariance, follow-up to this ADR)
**Status:** Implemented (2026-12-16)

| Phase | Spec steps | Issue | PR | Status |
|---|---|---|---|---|
| 1. The rule, the boundary function, the shared class-order leaf, real arms for set operators, metatypes, protocols and shapes, and the non-ignored snapshot test | 2a, 2b | BT-6313 | #6555 | Done |
| 2. `InferredType::TypeVar` and `Singleton` variants; `Self` at the boundary (`SelfUnresolved`); structural alias expansion | 3a, 3b, 3c, 3f | BT-6314 | #6579 | Done |
| 3. `ProtocolMethodRequirement` stores `DeclaredType`; `DeclaredType::parse` reads `&` and `\` | 3d, 3e | BT-6315 | #6552 | Done |
| 4. Lenient callers (arguments, returns, overrides, trait signatures, FFI) ask `assignable` | 4a-1 to 4a-4, 4g | BT-6316 | #6592 | Done |
| 5. Strict callers (slots, assignments, class objects, variance, set operators) ask `assignable`; bounded type parameters removed | 4b to 4f, 4h | BT-6317, BT-6351 | #6602, #6608 | Done |
| 6. Generic and singleton sites read the structure; the `Class` shortcut goes once class literals and class-method `self` infer `Meta` | 4i, 4j | BT-6318 | #6610 | Done |
| 7. The string rules, their helpers and `rule_class_name` are deleted; the lint keeps them out; the snapshot is re-baselined to the reference-versus-oracle form. One behaviour change: a parameter typed with a *generic* protocol (`:: Pair(Integer)`) is now conformance-checked as its protocol (its selectors; the type argument has no effect on the check, as for any gradual protocol parameter), where the text path (`Pair(Integer)` names no protocol) never checked it; a test pins it and the ten-package build is unchanged | 5, 6 | BT-6319 | #6623 | Done |

BT-6355 (#6613) was found after phase 4: four package repos stopped compiling, and the phase warning tables had not
covered them. It added D11 (a value typed `Object`, `Behaviour` or `Class` may be the class object a metatype
parameter asks for, leniently) and D12 (a union in an expected type-argument slot is gradual for an extracted FFI
spec, and where a shape meets a typed `Dictionary`), and `scripts/check-package-repos.sh`, which every later step ran.

**D11 for variables (owner, 2026-12-30, BT-7447).** D11 holds in three places: an argument, a return value and an
annotated variable. With `c :: Class`, `c :: Behaviour` or `c :: Object`, all of these are accepted, and so is
`P class` with a protocol `P` in place of `Integer class`:

| Place | Example |
|---|---|
| argument | `self take: c`, where `take:` declares `t :: Integer class` |
| return value | `probe: c :: Class -> Integer class => c` |
| variable | `v :: Integer class := c` |

Before, the variable warned although the other two did not. The alternative, to check `Class` strictly in all three
places, was rejected: http, mint, catalina and buccaneer pass such values on (BT-6355). A state slot
(`state: t :: Integer class`) is judged by the strict rule and still warns.

## Migration Path

No user-facing migration. Internal: each migration PR states its diagnostic delta on `stdlib/`, `examples/` and
`just test-learn`; an approved delta cites the D-row and the owner's answer.

## References
- Related issues: BT-6064 (this spec), BT-6044 (shared `PackageContext`, landed), BT-4042, BT-4220
- Related ADRs: ADR 0025 (gradual typing, annotations stay warnings), ADR 0068 (generics and variance),
  ADR 0100 (gradual `Dynamic`), ADR 0102 (set-theoretic types), ADR 0108 (type aliases), ADR 0144 (protocol
  metatypes), ADR 0147 (map shapes)
- Documentation: [`docs/development/type-compatibility-structured-spec.md`](../development/type-compatibility-structured-spec.md)
