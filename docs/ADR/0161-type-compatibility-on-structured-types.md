# ADR 0161: Decide Type Compatibility on a Structured Type, Not on Type-Name Strings

## Status
Proposed (2026-12-15)

## Context

### The problem

"Is A assignable to B" is answered in more than one place, on two representations. The nominal rules in
`crates/beamtalk-core/src/semantic_analysis/type_checker/validation/compat.rs` (1,526 lines) take type
*names* as `&EcoString` and take each type apart by scanning the text:

* a union is `contains('|')` plus a top-level scanner (`union_members`);
* a singleton is a leading `#` (`is_symbol_singleton_name`);
* a generic is `split_once('(')` and its arguments are re-parsed from the text (`parse_generic_type_string`);
* `Nil` is renamed to `UndefinedObject` by name (`resolve_type_alias`), and *only* `Nil`.

The rest of the checker holds `InferredType`. Past bugs came from this boundary (BT-4042 union value types,
BT-4220 tuple arity, ADR 0147 map shapes splitting on `|`), and tests such as
`is_type_compatible_does_not_split_inside_shape` pin them one at a time.

### What exists today

The inventory, the differential measurement and the migration plan are in
[`docs/development/type-compatibility-structured-spec.md`](../development/type-compatibility-structured-spec.md)
(BT-6064). The facts this decision rests on:

* **25 + 1 call sites** of `is_type_compatible`, 21 of `is_assignable_to`, 2 of `is_assignable_to_with_variance`,
  7 of `metatype_assignable_to` (which takes the string rule as a `fn` pointer).
* **Every string the rules receive was rendered by the caller one line earlier** from a `DeclaredType` or
  `InferredType` (`arguments.rs:461`, `overrides.rs:115`, `trait_expansion.rs:2045`, `is_return_type_refinement`).
  No producer hands the checker text that is not first structured: generated builtins emit `DeclaredType` values,
  the compiler port decodes ETF into `DeclaredType`, the FFI spec reader produces `InferredType`, and the LSP only
  renders types for display. The string form is a render/re-parse round trip, not an input format.
* **There is no independent structured answer.** `shape_assignable`'s `Known`-vs-`Known` arm, `type_args_compatible`
  and `fits_class_member` all call back into `is_type_compatible`.
* **The two forms disagree.** A differential over 453 type texts (205,209 ordered pairs; builtins, the `.bt` corpus,
  type literals from the existing tests, seeds) finds 57,415 disagreeing pairs for `is_type_compatible` and 25,369
  for `is_assignable_to`, which fall into **ten decisions** (spec § 4, D1–D10). Four are real inconsistencies a caller
  can reach: a union inside a type argument is accepted (`Array(Integer | String)` → `Array(Integer)`); a union on
  the actual side is accepted by `is_type_compatible` but not by `is_assignable_to`; `is_assignable_to`'s union-expected
  arm is lenient where its plain arm is strict (`Timeout` → `Pid` false, `Timeout` → `Pid | Port` true); a lowercase
  `nil` member disables the check for a whole union.
* **Parse-at-boundary is free.** Measured on the 232-module corpus: the effect is below the run-to-run noise, with
  a bound of about 2 % of analysis time (3,551 `is_type_compatible` calls per pass at ~530 ns extra each).

### Constraints

* The structured type must cover what the string carries. It nearly does: type variables, symbol singletons and
  `Self` are naming conventions inside `Known { class_name }` (spec § 2, Gaps 1–3).
* Aliases are per-file (ADR 0108, `alias_seeding_replay.rs`) and recorded for hot reload, so the boundary needs the
  `AliasRegistry`.
* BT-6044 (shared `PackageContext`, #6356/#6362/#6380) has landed. It changes how the hierarchy reaches the checker
  (one shared `Arc<ClassInfo>`), not the rule signatures, so it is not a prerequisite.
* Annotations stay warnings (ADR 0025 amendment); this is a checker-internal change, but D4/D6/D7/D8 change which
  warnings appear.

## Decision

1. **One compatibility rule, over `InferredType`.** `assignable(actual: &InferredType, expected: &InferredType,
   hierarchy, mode)` replaces `is_type_compatible`, `is_assignable_to`, `is_assignable_to_with_variance`,
   `type_args_match`, `type_args_compatible`, `same_base_type_args_compatible` and the
   `known_type_compatible_with_*` pair. `mode` is `Lenient` (an unknown class is compatible, the argument/return
   rule) or `Strict` (no unknown-class escape, the slot rule); that is the only difference between today's two
   entry points once D8 is settled. Shape, set-operator and metatype rules become arms of it rather than
   pre-routes.
2. **Text is parsed once, at the boundary that still has text,** by one function
   (`resolve_declared_type_in(&DeclaredType::parse(text), …)` today). A caller that holds a `DeclaredType` or
   `InferredType` passes it; no rule renders to a string and re-parses.
3. **Three representation gaps are closed so the rule never inspects a name:** an `InferredType::TypeVar`
   variant (replaces `is_type_var_placeholder`, 29 uses), a singleton accessor or variant (replaces the `#`-prefix
   test in 32 places), and an explicit unresolved-`Self` marker.
4. **The string rules are deleted** once every caller is migrated; a `lint-banned-patterns` entry keeps
   `&EcoString` type-name parameters out of `validation/`.
5. **Each disagreement group (spec § 4, D1–D10) is decided by the owner before the rule it affects is
   migrated.** The recommended answers are: structured for every group, with D10's `Dynamic` → `Never` left as a
   named owner decision. Whatever is decided is recorded as a one-line change to the reference rule, then a test.

Migration is the seven-step plan in the spec (§ 5): rule and boundary function first (wired to nothing), three
independent representation PRs, per-caller migration gated by a diagnostic delta on `stdlib/` and `examples/`,
then deletion. Net about +830 / −1,480 source lines.

## Prior Art

* **Gleam, Elm, OCaml compilers** type-check on a resolved structured type; text appears only in the parser and the
  pretty-printer. A rule that re-parses a rendered type does not exist there because there is no rendering step in
  the middle.
* **TypeScript's** `isTypeAssignableTo` takes `Type` objects; a union is a flagged `Type` with a member list, never
  a `|`-scan. We adopt that shape.
* **Pyright/mypy** keep a literal type (`Literal["ok"]`) as a distinct type, not a magic prefix on a class name. The
  singleton accessor/variant follows that.
* What we reject: keeping text as the interchange form (Dialyzer's older string `typesig`). Beamtalk already
  produces structure at every source; the string is only a convenience of the original implementation.

## User Impact

* **Newcomer / Smalltalk developer:** diagnostics become consistent. The same union, `nil` or generic argument
  gets the same answer whether it is a parameter, a return, a slot or an override. A few warnings that today are
  silently missing appear (D4/D6/D7/D8); a few spurious ones from `is_assignable_to`'s strict rule on type variables
  disappear (D5).
* **Erlang/BEAM developer:** FFI-spec types are already `InferredType`; unchanged.
* **Operator:** none.
* **Tool authors (LSP, MCP):** none; they only render types.
* **Compiler contributors:** one rule to read and to test; no "does this site go through the string path or the
  shape path" question.

## Steelman Analysis

### Alternative: keep the string rules and add the missing cases
* **Contributor cohort:** the string rules work, 1,526 lines are reviewed, and every past bug is pinned by a test.
  Adding the `nil`, union-in-argument and `Class`-with-generics fixes is three small PRs.
* **Against:** that is how the file reached 1,526 lines. Each fix is a new `contains`/`strip_suffix` branch in a
  function that must also stay consistent with `is_assignable_to` and the structured helpers; the differential shows
  the two string entry points already disagree on 25 k pairs, and a third representation (`DeclaredType`) exists
  beside them. The fixes do not remove the next class of bug.

### Alternative: make the *string* the single form (render everything once)
* **Tooling cohort:** strings are trivially serialisable, diffable and loggable.
* **Against:** `InferredType` already carries what text cannot (provenance, alias display, dynamic reasons,
  shapes, set operators); a string would have to drop them or re-parse them. Four of the checker's rules
  (shapes, set operators, metatypes, protocols) are already structural.

### Alternative: migrate to `DeclaredType` as the rule's input
* **Simplicity cohort:** it is span-free, serialisable and already stored in `MethodInfo`.
* **Against:** it is syntactic. Aliases, `Nil`, substitution and `Self` are unresolved in it, so the rule would
  repeat the resolver. It remains the stored form and the entry to the boundary function.

### Tension
Whether the structured rule should be *stricter* than today (D4/D6/D7/D8 add warnings) or reproduce the string
behaviour exactly and tighten later. This ADR recommends deciding each group explicitly, because reproducing a
known hole (`Integer | String | nil` accepts a `Float`) on purpose is the worse default; the diagnostic-delta gate in
each migration PR limits the blast radius.

## Alternatives Considered

### Fix the string rules in place (above)
Rejected: does not remove the representation split, and the differential shows the string rule and its own
structured siblings already disagree.

### One big-bang rewrite PR
Rejected: 25 + 21 + 2 + 7 call sites across 10 files, with owner decisions that change diagnostics. A single PR
cannot be reviewed against a diagnostic delta. The plan keeps the old rule alive behind the differential until the
last caller moves.

### Cache the resolved `InferredType` on `ClassInfo`
Rejected for now: the parse costs ≤ 2 % of analysis; a cache on the shared `Arc<ClassInfo>` (BT-6044) would have to
be keyed on the per-file alias registry (ADR 0108), which is the thing BT-6044 made file-independent.

## Consequences

### Positive
* One answer per question; the 10 disagreement groups become 10 recorded decisions.
* ~1,480 lines of string scanning and its adapters deleted (≈ 550 in `compat.rs` and the call-site adapters
  alone), replaced by ~230.
* `shape_assignable`'s circular dependency on the string rule is gone.
* A new type form (`TypeVar`, a new set operator) needs one arm, not a branch per string function.

### Negative
* Some programs gain warnings (D4/D6/D7/D8); some lose spurious ones (D5). Needs the diagnostic-delta gate and an
  owner decision per group.
* New `InferredType` variants touch every exhaustive `match` on it (the `TypeVar` PR).
* Seven PRs, with the caller migration the largest.

### Neutral
* Parse-at-boundary adds no measurable time (spec § 6).
* `DeclaredType::parse` stays, for ETF bare atoms and legacy artifacts. Its inability to read `\` and `&` becomes
  an error at the boundary instead of a silent nominal class; no current producer emits them.

## Implementation

Affected: `beamtalk-core/src/semantic_analysis/{type_checker,trait_expansion,protocol_registry}` and
`class_hierarchy/declared_type.rs`; no codegen, runtime, CLI, LSP or REPL change. Phases and per-step size and
dependencies: spec § 5. The differential test
(`type_checker/tests/bt6064_compat_differential.rs`, `#[ignore]`d) is the safety net: it moves from comparing the
string rule with a test-local reference to comparing it with the promoted rule, then becomes the regression table.

## Migration Path

No user-facing migration. Internal: each migration PR states its diagnostic delta on `stdlib/`, `examples/`, and
`just test-learn`; an approved delta cites the D-row.

## References
- Related issues: BT-6064 (this spec), BT-6044 (shared `PackageContext`, landed), BT-4042, BT-4220
- Related ADRs: ADR 0025 (gradual typing, annotations stay warnings), ADR 0068 (generics and variance),
  ADR 0100 (gradual `Dynamic`), ADR 0102 (set-theoretic types), ADR 0108 (type aliases), ADR 0144
  (protocol metatypes), ADR 0147 (map shapes)
- Documentation: [`docs/development/type-compatibility-structured-spec.md`](../development/type-compatibility-structured-spec.md)
