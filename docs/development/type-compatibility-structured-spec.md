# Type compatibility on a structured type, not on type-name strings (BT-6064 spec)

**Status:** implemented (ADR 0161, 2026-12-16). The string rules, the `#[ignore]`d differential and cost tests and the `COMPAT_HOOK` described below are deleted (BT-6319); the structured reference stays in `bt6064_compat_differential.rs` as the oracle for `bt6313_assignable_snapshot.rs`, and the reproduction commands below ran at `5802aa8`. Owner decisions 1–12 made 2026-12-15 (all recommended answers accepted). Revised after the independent review of #6542. As first written (at `5802aa8`) the spec changed no behaviour: it added this
document, [ADR 0161](../ADR/0161-type-compatibility-on-structured-types.md), and one `#[ignore]`d test
module (`crates/beamtalk-core/src/semantic_analysis/type_checker/tests/bt6064_compat_differential.rs`) plus a
`cfg(test)`-only hook in `compat.rs` that was unset by default.
**Base:** `main` at `5802aa8`; line numbers below are at that commit.
**Owner direction (2026-12-15):** *types are compared only as structured types.* The string rules are deleted at
the end, never kept as a fallback, and every text source is parsed once at the boundary.

The type checker answers "is A assignable to B" in several places, on two representations. The nominal rules in
`type_checker/validation/compat.rs` (1,526 lines) take type *names* as `&EcoString` and take each type apart by
scanning the text: `contains('|')`, a leading `#`, `split_once('(')`, a `Nil` rename. Beside them, the checker holds
`InferredType`, and about a dozen other sites decide things by scanning type text. This report inventories every
rule, says what the structured type lacks, lists where text enters, measures how the two forms disagree, plans
the migration and measures the cost.

How to reproduce every number below:

```bash
# the differential (≈3 s): three passes, seven rules, every disagreeing pair grouped by cause
cargo test -p beamtalk-core --lib bt6064_string_vs -- --ignored --nocapture
# explain single pairs: BT6064_PAIRS='Float =>> Integer | String | nil; Integer =>> Class'
BT6064_PAIRS='Float =>> Integer | String | nil' \
  cargo test -p beamtalk-core --lib bt6064_explain -- --ignored --nocapture
# cost (release): per-decision, call count, and corpus analysis today vs parse-at-boundary
cargo test --release -p beamtalk-core --lib bt6064_cost -- --ignored --nocapture --test-threads=1
```

## 1. Inventory

Counts are production call sites (non-test code, comment lines excluded, a function passed as a value counted once)
at `5802aa8`. `trait_expansion.rs` is counted by hand because the counting script stops at that file's first
`#[cfg(test)]`.

### 1a. Rules that decide compatibility or assignability

| Rule | Where | Input | Callers |
|---|---|---|---|
| `is_type_compatible(actual, expected, h)` | `validation/compat.rs:39` | **text** `&EcoString` | 25 (+1 `trait_expansion.rs:2047`): 10 inside `compat.rs`, `arguments.rs` 4, `returns.rs` 5, `shape_assignability.rs` 2, `overrides.rs` 1, `protocol_args.rs` 1, `assignment.rs` 1, `send/ffi.rs` 1 |
| `is_assignable_to(value, declared, h)` | `compat.rs:645` | **text** | 21: `assignment.rs` 9, `construction.rs` 6, `compat.rs` 6 |
| `is_assignable_to_with_variance(…, registry)` | `compat.rs:726` | **text** | 2 (`protocol.rs`) |
| `metatype_assignable_to(value, declared, h, registry, tower)` | `compat.rs:419` | **text** declared; structured `ClassObjectType` value; plus a **function pointer** to one of the two text rules above | 7 |
| `metatype_assignable_to_part` | `compat.rs:444` | **text**: `strip_suffix(" class")`, `union_members`, `intersection_parts` on the declared text | 1 (the line above) |
| `type_args_match(actual, expected, h)` | `compat.rs:271` | **text**, re-parses args with `parse_generic_type_string` | 2 (both in `compat.rs`) |
| `type_args_compatible(expected, actual, h)` | `compat.rs:321` | `InferredType`, but its head calls `is_type_compatible(act_name, exp_name)` on bare names | 3 |
| `same_base_type_args_compatible` | `compat.rs:375` | `&str` base + `&[InferredType]` args | 4 (`returns.rs` 3) |
| `is_return_type_refinement(actual, expected, h)` | `compat.rs:167` | `DeclaredType`, but **renders the leaves** (`actual.to_string()` at `compat.rs:~203`) and calls `is_type_compatible` | 8 (`protocol_registry.rs` 5, `overrides.rs` 1, `compat.rs` 2) |
| `known_type_compatible_with_expected` / `_with_union_member` | `validation/returns.rs:445`, `:513` | `&EcoString` actual + `InferredType` expected; both end in `is_type_compatible` | 1 / 2 (`returns.rs`) |
| `classify_union_members` / `_with` | `validation/protocol_args.rs:61`, `:74` | `&[InferredType]` plus a predicate; the predicates every caller passes are the text rules | 4 (`compat.rs` 1, `protocol_args.rs` 2, `construction.rs` 1) |
| `shape_assignable(actual, expected, h)` | `shape_assignability.rs:217` | `InferredType` (the one genuinely structured rule) | 12 (7 outside the file) |
| `known_assignable` (inside `shape_assignable`) | `shape_assignability.rs:370` | `InferredType`, but `Known`-vs-`Known` **calls back into `is_type_compatible(aname, ename)`** | via `shape_assignable` |
| `set_operator_accepts` (`\`, `&`) | `compat.rs:1033` | `InferredType` | 5 |
| `fits_union_member`, `conforms_to_protocol`, `fits_class_member`, `fits_any_slot` | `compat.rs:1182`, `:1234`, `:1334`, `:1286` | `InferredType`; `fits_class_member` calls `is_type_compatible(class_name, &class.display_name())` | 6 (`fits_class_member`), all in `compat.rs` |
| override check in `trait_expansion` | `trait_expansion.rs:2047` | **text** from `TypeAnnotation::type_name()` (the full annotation, unions included) | 1 |
| override param check | `validation/overrides.rs:128` | **text** `child_t.to_string()` of the full declared type | 1 |
| `type_algebra.rs` `intersect` / `difference` | `type_algebra.rs:631`, `:810` | `InferredType`, but with **their own nominal subsumption** (`h.is_subclass_of(bn, an)`) and their own singleton rules (`is_symbol_singleton`) | does **not** call `assignable`; see fact 5 |
| `resolve_alias_structural` | `compat.rs:961` | text→text alias expansion run before the rules above | 3 (`arguments.rs` 1, `construction.rs` 2) |

### 1b. Text-scanning decisions outside `compat.rs`

These do not answer "is A assignable to B" but they take a type apart by scanning its text, so they block deleting
`split_generic_base`/`union_members`/`split_top_level`/`intersection_parts`/`is_symbol_singleton_name`.

| Site | What it does on text |
|---|---|
| `validation/selectors.rs:371-395` (`unify_nested_class_params`) | `split_generic_base(declared)` and `split_top_level(inner, ',')` on a declared type **`&str`** to bind class type params from a generic argument |
| `validation/selectors.rs:537` | `is_symbol_singleton_name(class_name) && !class_name.contains('|')`: decides the effective receiver class from a **class name** that may be a union spelled as text |
| `inference/generics.rs:344` | `split_generic_base(param_type)` + `split_top_level` on declared param text to unify method-local type params |
| `inference/send/receiver.rs:1415` | `!class_name.contains('|')` on a `Known` class name: a union held as a class name |
| `inference/send/receiver.rs:1824` | `DeclaredType::parse(ret)` on a **protocol requirement's return type text** (`ProtocolMethodRequirement.return_type`, see § 3) |
| `protocol.rs:764` | `expected_declared.to_string()` then `type_string_references_class_param` (text) |
| `protocol.rs:190-199` | `intersection_parts` on a rendered `A & B` leaf that `DeclaredType::parse` could not read |
| `inference/assignment.rs` (10 uses of `union_members`) | splits declared unions by text before calling `is_assignable_to` |

### 1c. Facts that matter for the plan

1. **There is no independent structured answer today.** `shape_assignable` is structured for shapes, unions and the
   dictionary view, but its `Known`-vs-`Known` arm re-enters the string rule, and `type_args_compatible`,
   `fits_class_member`, `is_return_type_refinement` and `known_type_compatible_with_*` do the same. "Structured"
   and "string" are one rule with two front doors. The differential therefore needs a reference written over
   `InferredType` (`ref_assignable` and its set-operator, metatype and refinement arms, in the test).
2. **The text is re-created at the call site.** `arguments.rs:461`, `overrides.rs:115`, `is_return_type_refinement`,
   `protocol.rs:764` and `trait_expansion.rs:2045` hold a `DeclaredType`, render it with `.to_string()` /
   `type_name()` / `.display_name()`, then call a rule that re-parses it.
3. **Two rules are passed as function pointers** (`tower: fn(&EcoString, &EcoString, &ClassHierarchy) -> bool` into
   `metatype_assignable_to`, 7 call sites), which makes the string signature part of an API shape.
4. **Rules are partly pre-routed by feature.** Shapes go to `shape_assignable` and set operators to
   `set_operator_accepts` *before* the string rules (`arguments.rs:458`, `assignment.rs`); metatypes go to
   `metatype_assignable_to`. The string rules are only ever the nominal fallback, so most "string rule can't judge
   this" cases are unreachable today (§ 4 marks which disagreements are reachable).
5. **`type_algebra.rs` is a second subtype relation.** `intersect` and `difference` decide `A <: B` themselves for
   two `Known` classes (and for singletons). It must not call `assignable` if `assignable` calls it (set operators
   are an arm of `assignable`), so the shared piece, "class `X` is below class `Y` in the hierarchy, singleton
   rules included", is a leaf both call (one function under both, per `architecture-principles.md` §
   Duplication & the Shared-Leaf-Module Pattern). Step 4h.

## 2. Target representation

**Is `InferredType` enough to be the single input?** Almost. The `Known`, `Union`, `Meta`, `ProtocolMeta`,
`Dynamic`, `Never`, `Negation`, `Intersection` and `Shape` variants cover every construct the string form carries
*except* the four below, each of which today is a naming convention inside a `class_name: EcoString` (or lost at
the boundary). **Per the owner direction, none of them may stay a naming convention:** the structured type gains a
variant for each, or the rule would still be scanning a name.

| String-form content | In `InferredType`? | Gap, and what closes it |
|---|---|---|
| Builtin / unresolved class names | `Known { class_name }` | None. "Unknown class ⇒ compatible" is hierarchy knowledge at decision time, not representation. |
| `Nil` (also lowercase `nil`/`true`/`false`) | The resolver maps to `UndefinedObject`/`True`/`False` (verified: `to_structured("nil")` is `Known(UndefinedObject)`) | None once text is parsed at the boundary; the string rules alias only `"Nil"` and only in `is_type_compatible` (D4). |
| Metatypes `X class`, `P class` | `Meta`, `ProtocolMeta` | None; the string rules never see them (pre-routed, D2). |
| Map shapes | `Shape` | None (D1). |
| Union, difference, intersection | `Union`, `Negation`, `Intersection` | **Text boundary only:** `DeclaredType::parse` cannot read `\` or `&`; see § 3 (`ProtocolMethodRequirement` renders them). Step 3e. |
| **Type variables** (`T`, `E`, `K`, `V`) | `Known { class_name: "T" }` | **Gap 1.** Told apart from a class by `is_type_var_placeholder(name, hierarchy) = is_generic_type_param(name) && !hierarchy.has_class(name)`: a name heuristic that needs the hierarchy at decision time (27 non-test uses). **Required before caller migration (step 3a → 4):** an `InferredType::TypeVar { name }` variant, so the rule never asks "is this name a class" and a user `Object subclass: E` is not ambiguous; then `is_type_var_placeholder` is deleted. |
| **Symbol singletons** (`#ok`) | `Known { class_name: "#ok" }` | **Gap 2.** The `#` prefix is the representation (`is_symbol_singleton_name` / `starts_with('#')`: 32 non-test uses; `type_algebra.rs` has a private copy `is_symbol_singleton`). **A `Singleton { name }` variant** (step 3b), not an accessor over the same string. |
| **`Self`, `Self class`** | `resolve_declared_type_in` in `Declared` context yields `Dynamic(Unknown)` | **Gap 3.** The distinction "opaque, skip" (what `declared_type_is_opaque` does with `DeclaredType::SelfType`) is lost at the boundary. Step 3c: substitute the receiver before the boundary, or `DynamicReason::SelfUnresolved`. |
| **Alias names** (`RestartStrategy`, `Timeout`) | `Known` of an unregistered class until `AliasRegistry` expands it | **Gap 4 (boundary).** Today a text→text pre-pass (`resolve_alias_structural`, 3 callers) re-parses; ADR 0108 needs every alias touched recorded in `referenced_aliases` for hot reload. Step 3f: structural expansion that returns the alias dependencies. |
| Protocol-ness (`Printable`) | `Known` + `hierarchy.is_protocol_class` | None; a registry lookup, same as today. |
| Protocol requirement types | **Text** (`ProtocolMethodRequirement`) | **Gap 5 (storage).** Step 3d stores `DeclaredType`. (Type-parameter bounds, once stored here as text, were removed from the language: BT-5347.) |
| Variance (`is_covariant_class`) | Hierarchy lookup | None. |

`DeclaredType` is the span-free, serialisable, *syntactic* sibling and is what `MethodInfo` stores. It does not
replace `InferredType` as the rule's input: it carries no resolution (aliases, substitution, `Nil`, `Self`), so the
rule would repeat the resolver's work. The shape of the answer is **`DeclaredType` → (resolve once, at the entry) →
`InferredType` → one structured rule**.

## 3. Where strings enter

"Text" below means a type spelled as a string that the checker has to take apart. Measured by reading every
producer of `class_name`/`param_types`/requirement types. **The first revision of this section said no producer
hands the rules text; that was wrong** (rows marked ✗).

| Source | Form today | Parse once at the boundary? |
|---|---|---|
| Generated builtins (`class_hierarchy/generated_builtins.rs`, 255 distinct signature types in the differential) | **Structured.** Each `MethodInfo` is emitted as `DeclaredType::simple/generic/union(...)`. Never text. | Already is. |
| Package interface / hierarchy artifacts (`ClassInfo` serde, `compiler-port/decode.rs`) | Structured for generics, unions, singletons (`term_to_declared_type`). A **bare atom** goes through `DeclaredType::parse` (`decode.rs:83`, and `state_types`, `decode.rs:168`). | Yes, if `DeclaredType::parse` can read everything an emitter writes. ✗ It cannot read `\` or `&`; step 3e. |
| Source annotations (`TypeAnnotation`) | AST, then `DeclaredType::from(&TypeAnnotation)` (no text). `TypeAnnotation::type_name()` is a *rendering*; 49 non-test sites call it. | Yes. The render-then-reparse in `trait_expansion`/`overrides` disappears with step 4. |
| ✗ **Protocol method requirements** (`protocol_registry.rs:49-51`: `return_type: Option<EcoString>`, `param_types: Vec<Option<EcoString>>`) | **Text rendered from the AST** (`ProtocolMethodRequirement::new` stores `TypeAnnotation::type_name`) and **re-parsed inside the checker**: `receiver.rs:1824` (`DeclaredType::parse(ret)`), `judged_return_type`, `is_return_type_refinement` callers. Because `type_name()` renders `A & B` / `A \ B` and `DeclaredType::parse` has no grammar for them, the checker also carries a patch: `protocol.rs:190-199` re-splits a rendered `A & B` with `intersection_parts`, and its comment names "BEAM metadata, protocol requirements" as the sources. | **Not yet.** Step 3d stores `DeclaredType` in `ProtocolMethodRequirement` (built with `DeclaredType::from(&TypeAnnotation)`), which removes the render/re-parse and the `intersection_parts` patch. |
| Native (Erlang FFI) specs | `native_types.rs:90 map_type_name(&str)`: the **one true text source**, a string from a `.beam` spec reader, already converted into `InferredType` with `TypeStringContext::Extracted`. | Yes, already parsed once, at the registry. |
| REPL variable types | `InferredType`. | n/a |
| LSP (`hover_provider.rs`, `signature_text.rs`, `completion_provider.rs`) | **Output only**: `return_type.to_string()` for display. The LSP never feeds text *into* a compatibility rule. | n/a |
| Aliases | `AliasInfo.annotation` is a `TypeAnnotation`. | Yes, via `alias_expansion` / `resolve_type_annotation_with_alias_deps`; step 3f adds the structural pass. |

**Does anything emit `\` or `&` as text?** Yes: `type_name()` renders them for every `Intersection`/`Difference`
annotation, and the protocol registry stores that rendering. Zero such texts appear in the differential's universe
(the builtins, the `.bt` corpus and the test literals contain no type-text literal with them), which is why the
differential cannot see this gap. Step 3e must therefore either teach `DeclaredType::parse` both operators with the
parser's precedence and prove it with a round-trip property test (`parse(t.to_string()) == t` over generated
types), or store `DeclaredType` everywhere text is produced so the parse is never reached. Only after one of those
holds does an unreadable text become a boundary *error* instead of today's silent nominal `Simple(whole_string)`.

Conclusion: **two producers (the protocol registry and ETF bare atoms) still hand the checker text** that the
checker parses itself, plus ~12 sites that scan text they were given (§ 1b). The remaining producers hand
`DeclaredType` or `InferredType` and the string rules receive a render of it. Parse-at-boundary is therefore
(a) removing render/re-parse round trips and (b) moving the two remaining parses to the boundary function.

## 4. Disagreements

Method (see the test's module doc). The universe is 453 distinct type texts: 255 from the builtin hierarchy, 252
from the `.bt` corpus under `stdlib/src` and `examples/`, 237 type-shaped literals harvested from the type-checker
and semantic-analysis Rust tests, 63 hand-written seeds of past bug shapes (overlaps counted in each).
Seven rules are compared, each against a reference written over `InferredType` after parsing both sides at the
boundary: `is_type_compatible`, `is_assignable_to`, `is_assignable_to_with_variance`, `is_return_type_refinement`,
`type_args_compatible`, `metatype_assignable_to` (a class-object value, eight class names) and
`set_operator_accepts` (five `\`/`&` declared types built the way the resolver builds them). Three passes:

1. **Pass 1:** builtin hierarchy, type texts as written (453 types, 205,209 pairs per mode).
2. **Pass 2:** the same universe with every alias expanded first, the way production expands it before it calls a
   rule (434 types, 188,356 pairs). A pair is not a disagreement merely because `Timeout` is an unknown class.
3. **Pass 3:** each of the 101 `examples/` modules with classes, in a hierarchy built from that module (so its
   user classes are known), over its own types plus the seed list (354,479 pairs per mode).

Not callable from a test, hence **not yet compared** (step 2 must add them, with visibility changes or a promoted
module): `shape_assignable` (it re-enters the string rule), `known_type_compatible_with_*` (private to `returns.rs`),
`fits_union_member` / `fits_class_member` / `conforms_to_protocol` (private; `conforms_to_protocol` needs a protocol
registry built from the corpus), `classify_union_members`, and the `Meta`/`ProtocolMeta` arms with a real
`ProtocolRegistry`. The reference answers `true` for `ProtocolMeta` and protocol-typed values because the universe
has no protocol registry: that is a stated gap of the reference, not a rule.

**A pair count is not a bug count.** Most pairs are the cross product of unrelated types; the number to read is the
*group*: one decision each. Groups for the two main entry points are in the table in the appendix, **one row per
direction** (the string rule saying `true` where the reference says `false`, and the reverse), with pass 1, pass 2
and pass 3 counts. "Production" counts pairs where both texts occur in the builtins or the `.bt` corpus.

| Mode | Pass 1 disagreeing pairs | of which production | Pass 2 (aliases expanded) | Pass 3 (`examples/`) |
|---|---:|---:|---:|---:|
| `is_type_compatible` | 57,415 (28.0 %) | 9,784 | 54,058 | 90,234 |
| `is_assignable_to` | 25,369 (12.4 %) | 7,212 | 18,950 | 83,055 |
| `is_assignable_to_with_variance` | 25,369 (the same pairs; variance adds none on this universe) | — | 18,950 | 83,055 |
| `is_return_type_refinement` | 6,070 | — | 3,040 | 49,340 |
| `type_args_compatible` | 298 | — | 343 | 202 |
| `metatype_assignable_to` | 368 | — | 336 | 3,232 |
| `set_operator_accepts` | 3 | — | 3 | 101 |

The other four rules fall into the same causes. `is_return_type_refinement`'s 6,070 are overwhelmingly D4 (a
lowercase `nil` union member: `String | nil` accepts `Pid`); `type_args_compatible`'s 298 are D6-adjacent (it skips a
union *expected* argument by design: `List(List)` → `List(String | Nil)` is accepted); `metatype_assignable_to`'s 368
are D1 (`Actor` → `#{}`, the string tower sees an unknown class), D4 and D3 (`Actor` → `Self class`);
`set_operator_accepts` differs on 3 pairs (2 production), all "a class outside `Object`'s subtree such as `Erlang`
against `Object \ Integer`", not analysed further. Pass 3 is dominated by pairs between a module's user classes and
the seeds (unknown to the *other* rule's hierarchy), so its counts are larger and mostly D2/D4/D5/D7; the group
causes are unchanged.

### Decisions (owner, 2026-12-15): all twelve recommended answers accepted

The owner accepted every recommended answer below on 2026-12-15; each is the decision, not an open question. ADR 0161
accepts them as its Decision 5.

Structure (the plan depends on these):

1. **Singleton as a variant?** **Decided: yes**, `InferredType::Singleton { name }` (step 3b). An accessor that
   keeps `#` in `class_name` keeps the string encoding and violates the direction.
2. **`TypeVar` required before caller migration?** **Decided: yes**, step 3a before any step 4 PR, so
   `is_type_var_placeholder` can be deleted and the rule never asks the hierarchy "is this name a class".
3. **Protocol requirement types stored as `DeclaredType`?** **Decided: yes** (step 3d), with the bounds stored
   as a resolved protocol reference; this removes the render/re-parse and the `protocol.rs:190-199` patch.

Semantics (each row of the table below is one decision; string rule says → structured rule says):

4. **D4: a lowercase `nil` member in a union rejects non-members?** Today `Float` → `Integer | String | nil` is
   accepted (any actual matches the unknown-class member `nil`). **Decided: yes, reject.** Zero production
   occurrences; seeds only. Also `is_assignable_to("Nil", "UndefinedObject")` is false today: recommended **true**.
5. **D6: `Array(A | B)` → `Array(A)` rejected?** Today accepted by both string rules (the union argument is taken as
   one unknown name); `type_args_compatible` already requires every member to fit. **Decided: yes, reject.**
   May surface new warnings: step 4a-1's diagnostic-delta gate decides whether it ships with that PR.
6. **D7: every member of an actual union must fit?** Today `is_type_compatible` accepts `Integer | String` →
   `Integer` and rejects reordered equal singleton unions; `is_assignable_to` does neither. **Decided: yes,
   all members**, one rule for both modes. Reachable through the override parameter checks.
7. **D8: strict inside unions?** Today `is_assignable_to` is strict on a plain expected type but falls back to the
   lenient rule for each union member. **Decided: yes, strict throughout.** With aliases expanded and every
   class known, D8 only manifests for classes unknown to the hierarchy, protocols and the `Class` shortcut (D9); it
   is a consistency fix more than a new-warning source.
8. **D3/D5: `Self` and type variables gradual?** Today the strict rule rejects `A` → `B` and `Integer` → `Self`
   (unknown classes), the lenient rule accepts. **Decided: yes, gradual (true) everywhere**, `Self` explicit
   and opaque as `is_return_type_refinement` already treats it.
9. **D10: `Dynamic` → `Never` true?** Today false (compat) / false (strict); gradual typing (ADR 0100) says true.
   **Decided: true** for `Dynamic`; `Never` as actual is true in both modes (it is the bottom type).
10. **D9: delete the `Class` shortcut once class literals infer `Meta`?** **Decided: yes**, as its own step
    (4i), after a check that every class-reference expression infers `Meta`; today the shortcut is a workaround
    ("class references are currently inferred as their concrete class name") and misses generics.
11. **Override-parameter contravariance as a separate issue?** Both override checks call the covariant rule with
    (child, parent); a parameter should be contravariant. **Decided: yes, file separately**; it is a
    behaviour change this spec does not make.
12. **Keep the differential as a fixed oracle?** **Decided: yes**: at step 2 commit a non-ignored test that
    snapshots the group counts (for a fixed in-repo universe, not the live corpus, so a stdlib edit does not
    break it), and re-baseline it deliberately in each step 4 PR. Delete it only when step 5 has removed the
    string rules, keeping the reference-vs-oracle-table form.

Rows D1/D2 needed no decision (pre-routed; "structured" is the existing behaviour once the pre-routes become arms).
Each decision is applied as a one-line change to the reference rule when it is promoted in step 2a, and the group
disappears from the report.

| # | Cause | Minimal example (hand-checked with `bt6064_explain`) | String / reference | Reach | Decision # |
|---|---|---|---|---|---|
| D1 | Map shape: the string rule has no `#{…}` class | `#{#a => Integer}` → `Integer` | compat true / false | P | none |
| D2 | Metatype `X class` seen as an unknown class | `Integer` → `Integer class` | compat true / false | P | none |
| D3 | `Self`: the boundary resolves it to `Dynamic`; the string is an unknown class | `Integer` → `Self` | assignable false / true | R | 8 |
| D4 | lowercase `nil`/`true`/`false`; bare `Nil` in the strict rule | `Float` → `Integer \| String \| nil` | compat true / false | T (lowercase), R (strict `Nil`, 26 production pairs) | 4 |
| D5 | Type variable under the strict rule | `A` → `B` | assignable false / true | R | 8 |
| D6 | Union inside a type argument | `Array(Integer \| String)` → `Array(Integer)` | compat true, assignable true / false | R | 5 |
| D7 | Union on the actual side | `Integer \| String` → `Integer`; `#permanent \| #transient` → `#transient \| #permanent` | compat true / false; compat false / true | R (override checks) | 6 |
| D8 | Union expected, strict rule falls back to the lenient one | `Ets` → `Class \| Nil` (the `Class` shortcut); `Report(T)` → `Pid \| Port` (a class unknown to the hierarchy); `Timeout` → `Pid` is false but `Timeout` → `Pid \| Port` is true while aliases are unexpanded | assignable true / false | R, only for unknown classes, protocols, `Class` | 7 |
| D9 | `Class` shortcut tests `has_class` on unstripped text | `Array(Integer)` → `Class` (vs `Integer` → `Class`) | compat false / true | R | 10 |
| D10 | `Dynamic` / `Never` | `Never` → `Ets`; `Dynamic` → `Never` | assignable false / true | R | 9 |

Re-running with aliases expanded (pass 2) removes the alias-leniency pairs, as the review asked: **D6's `Timeout`
example was alias leniency** (`Timeout` is an alias, unknown to the hierarchy until expanded) and is replaced above
by the verified `Array(Integer | String)` pair, which survives expansion (pass 2 still counts 838 compat pairs in D6).
**D8's pass-1 pairs were mostly unexpanded aliases**: pass 2 keeps 159 compat and 278 assignable pairs, all through
the `Class` shortcut or a class unknown to the hierarchy (`Report(T)` from `examples/`); with only known classes and no
shortcut there is no D8 disagreement, because the union arm's leniency is exactly the unknown-class escape. D8 is
therefore a consistency decision, not a source of new warnings.

Honest limits of this measurement:

* The reference is *my* port of the documented rules, not an oracle. Where it and a rule differ I verified the
  rule's behaviour with `bt6064_explain`, but the recommended answers are my judgement (the owner accepted all twelve on 2026-12-15). My first run of the new
  modes showed the reference itself was wrong in four places (type variables nested in generics, the gradual cases,
  nominal disjointness for shapes and class objects, the documented `type_args_compatible` skip); they are fixed in
  the test and the counts above are from the fixed reference.
* The reference still re-enters `is_type_compatible` through `shape_assignable` for any pair that contains a shape
  (D1 groups), answers `true` for every `ProtocolMeta` and protocol-typed value (no registry in the universe), and
  reduces `Meta` to one subclass check. Writing real arms for those is step 2b, before the reference is promoted.
* `is_assignable_to_with_variance` is run with an empty `ProtocolRegistry`.
* Program-level diagnostic deltas (how many warnings change on `stdlib/` and `examples/`) are *not* measured here;
  they are the gate in § 5 step 4.

## 5. Migration

Each step is one PR; sizes are source lines excluding tests (±30 %), with an effort (S ≈ a day, M ≈ 2–3 days,
L ≈ a week). "Independent" means it can land in any order relative to the others of its tier.

**BT-6044 ordering.** BT-6044 (shared `PackageContext`) has **landed**: #6356, #6362 and #6380, merged 2026-12-13,
all in this base. It changes how the hierarchy reaches the checker (one shared `Arc<ClassInfo>` per package, not a
per-file clone), not the rule signatures: every rule here already takes `&ClassHierarchy`, as does the boundary
function. No step has to wait for it. Nothing below caches a resolved `InferredType` on a shared `ClassInfo`:
aliases are per-file (`alias_seeding_replay.rs`) and § 6 shows the parse is not worth caching.

| Step | What | Adds / deletes | Effort | Depends on |
|---|---|---|---|---|
| **0** | This PR: spec, ADR 0161 (Accepted), the differential. | docs + ~1,500 test | — | — |
| **1** | The owner answers questions 1–12: **done (2026-12-15), all recommended answers accepted.** | 0 | — | 0 |
| **2a** | `type_checker/assignability.rs`: `assignable(actual: &InferredType, expected: &InferredType, h, Mode)` (the reference promoted, ~180 lines), plus the boundary function `resolve_declared_boundary(&DeclaredType, h, aliases) -> (InferredType, alias_deps)`. **A non-ignored test** snapshots the group counts of the differential over a fixed in-repo universe (builtins + a checked-in seed list, not the live corpus). Wired to nothing. | +~230 / 0 | M | 1 |
| **2b** | Real reference arms and modes for what the differential cannot call yet: set-operator, metatype (with a `ProtocolRegistry` built from the corpus), protocol conformance, `shape_assignable`'s `Known` arm (breaking the re-entry), `known_type_compatible_with_*`, `fits_*`, `classify_union_members`; a hierarchy, protocol registry and alias registry built from the corpus and seeds with `\`/`&`, class-literal `Meta`, open and closed shapes, and `Dynamic` reasons. | +~250 (mostly in `assignability.rs`) | M | 2a |
| **3a** | `InferredType::TypeVar { name }` replaces `is_type_var_placeholder` (27 uses) and the `has_class` ambiguity. **Prerequisite of every step 4 PR.** | +~120 / −~50 | M | 2a |
| **3b** | `InferredType::Singleton { name }` replaces the `#`-prefix convention in `class_name` (32 uses, plus `type_algebra`'s private `is_symbol_singleton`). Prerequisite of 4. | +~100 / −~80 | M | independent of 3a |
| **3c** | `Self` at the boundary: substitute the receiver first, or `DynamicReason::SelfUnresolved` (Gap 3). | +~40 / −~20 | S | independent |
| **3d** | `ProtocolMethodRequirement` stores `DeclaredType` (return, params) built with `DeclaredType::from(&TypeAnnotation)`; type-parameter bounds are gone (BT-5347, nothing to store). Removes `receiver.rs:1824`'s `parse` and the `protocol.rs:190-199` `intersection_parts` patch. | +~60 / −~80 | M | independent |
| **3e** | `DeclaredType::parse` learns `&` and `\` (precedence as in the parser), with a round-trip property test `parse(to_string(t)) == t` over generated types; or proof that no remaining producer emits them (ETF bare atoms from `class_meta.rs`). Only then does an unreadable text become a boundary error. | +~120 / −0 | M | 3d (shrinks the producers) |
| **3f** | Structural alias expansion that returns the alias dependencies (so `referenced_aliases` is still fed, ADR 0108); replaces `resolve_alias_structural`'s text pass (3 callers). | +~60 / −~50 | M | 2a |
| **4a-1** | Argument checks: `arguments.rs` (`check_known_arg`, `classify_union_arg_compat`), `send/ffi.rs` move to `assignable(.., Lenient)`. Diagnostic-delta gate on `stdlib/`, `examples/`, `just test-learn`. | +~40 / −~60 | M | 2a, 3a, 3b, 3c, 3f |
| **4a-2** | Return checks: `returns.rs` (`known_type_compatible_with_*`, `same_base_type_args_compatible`). | +~40 / −~90 | M | 4a-1 |
| **4a-3** | `overrides.rs`, `trait_expansion.rs:2047`, `protocol_args.rs`: the render-and-re-parse sites become `DeclaredType` → boundary → `assignable`. | +~30 / −~40 | S | 4a-1 |
| **4a-4** | `shape_assignability.rs`: `known_assignable` no longer calls `is_type_compatible`; shapes become an arm of `assignable`. Deletes the pre-route `if`s (D1). | +~30 / −~50 | M | 4a-1, 2b |
| **4b-1** | `inference/assignment.rs` (9 callers + its `union_members` splitting) to `assignable(.., Strict)`. | +~40 / −~90 | M | 2a, 3a, 3b |
| **4b-2** | `construction.rs` (6 callers). | +~30 / −~50 | M | 4b-1 |
| **4c** | `metatype_assignable_to` and `_part` take `&InferredType` and a protocol registry; the `tower: fn` parameter goes (7 callers). | +~40 / −~150 | M | 4a-1, 4b-1 |
| **4d** | `is_return_type_refinement` (8 callers, `protocol_registry.rs`) takes resolved types, no `to_string()` render. | +~30 / −~70 | M | 3d, 4a-1 |
| **4e** | `is_assignable_to_with_variance` (`protocol.rs`, 2 callers) onto `assignable` with a variance flag; `protocol.rs:764` stops rendering. | +~30 / −~95 | S | 4b-1 |
| **4f** | `set_operator_accepts`, `fits_*`, `conforms_to_protocol`, `classify_union_members(_with)` (4 callers) move off the text predicates. | +~20 / −~60 | M | 4a-1, 4b-1 |
| **4g** | `type_args_match`, `type_args_compatible`, `same_base_type_args_compatible` fold into `assignable`'s argument arm; `parse_generic_type_string` goes. | +~20 / −~110 | S | 4a-2 |
| **4h** | The shared leaf under `assignable` and `type_algebra::{intersect,difference}`: one "class X is below class Y (singletons included)" function both call (§ 1c fact 5). | +~40 / −~60 | S | 3b |
| **4i** | Text-scanning sites of § 1b: `selectors.rs:371-395` and `inference/generics.rs:344` match a `DeclaredType::Generic` instead of splitting text; `selectors.rs:537` and `receiver.rs:1415` stop testing `contains('|')` on a class name (a `Union` is a `Union`). | +~80 / −~120 | M | 3a, 3b |
| **4j** | **D9 as its own step:** verify every class-reference expression infers `Meta` (a test over the corpus), then delete the `Class` shortcut (`compat.rs`, `arguments.rs:1016`'s `class_shortcut_applies`). | +~30 / −~40 | S | 4a-1, owner question 10 |
| **5** | Delete the string rules and helpers: `is_type_compatible`, `is_assignable_to`, `…_with_variance`, `type_args_match`, `parse_generic_type_string`, `type_string_references_class_param`, `resolve_type_alias`, `resolve_type_keyword_static`, `resolve_alias_structural`, `is_type_var_placeholder`, `resolve_boundary_text(&str)` (or `#[cfg(test)]`), the `.to_string().into()` adapters at call sites. `string_utils`'s `union_members`, `split_top_level`, `split_generic_base`, `intersection_parts`, `is_symbol_singleton_name`, `base_name_of_string`: **no checker code may keep them**; `DeclaredType::parse` is the only user and the helpers it needs move into `declared_type.rs` private (not duplicated; the rest are deleted). | 0 / −~450 in `compat.rs`, ~−250 elsewhere | M | all 4x |
| **6** | Guard: widen `lint-banned-patterns` to forbid `&str` **and** `&EcoString` type-name parameters, and `contains('|')` / `starts_with('#')` on a type or class name, in `validation/`, `inference/`, `shape_assignability.rs`, `trait_expansion.rs`, `protocol_registry.rs`, `compat`; re-baseline the snapshot test to the reference-vs-oracle-table form. | +~40 / −0 | S | 5 |

Totals: about **+1,500 / −2,100** source lines over 24 PRs (the large rows are 2a/2b, 3a, 3b, 4c, 4i). The rule
itself is ~230 lines (2a); the deletions are 4x and 5. Independent tiers: **{3a, 3b, 3c, 3d, 3f}** (3e after 3d);
within tier 4 the dependency column is the order, and 4a-2/4a-3/4a-4, 4b-2, 4d, 4e, 4h can proceed in parallel
once their parents land.

Risk to watch: the string rules' *accidental* leniency (unknown class ⇒ true, union actual ⇒ true) hides real type
errors in the stdlib today; making it exact can surface warnings (D4/D6/D7). That is why each step 4 PR carries a
diagnostic-delta gate and why the decisions (§ 4) come first.

### The package gate (BT-6355)

`stdlib/`, `examples/` and `just test-learn` do not cover the ten package repos
(`agents`, `announcements`, `buccaneer`, `catalina`, `hpack`, `http`, `linear`,
`mint`, `oauth`, `yaml` under `jamesc/beamtalk-*`), and phase 4 changed what four of
them report. Every step 4 PR and every later phase therefore also runs

```bash
just build
scripts/check-package-repos.sh target/debug/beamtalk /tmp/pkg-new      # the branch
scripts/check-package-repos.sh <main's beamtalk>        /tmp/pkg-base  # a `main` worktree
diff -r /tmp/pkg-base/out /tmp/pkg-new/out
```

and puts the diff in its warning-change table, one row per added or removed
diagnostic, each citing a D-row. A new diagnostic with no D-row is a bug in the
rule, as on `stdlib/`; only a diagnostic that is true of the package (it
declares `Object` where it means `Symbol | String`) is fixed in the package.

## 6. Cost

Prototype: a `cfg(test)`-only hook at the top of `is_type_compatible` (`COMPAT_HOOK` in `compat.rs`, unset by
default, committed) routes the rule through parse-at-boundary plus the reference (`to_structured` × 2 +
`ref_assignable`): the worst case, where the checker keeps handing text in and every call re-parses. Corpus = every
`.bt` under `stdlib/src` and `examples/` (232 modules), whole-module `analyse()`, **release build, 9 runs per
configuration after one warm-up**, median and min..max in ms. Reproduce:
`cargo test --release -p beamtalk-core --lib bt6064_cost -- --ignored --nocapture --test-threads=1`
(`bt6064_cost_corpus_prototype` prints the four rows, `bt6064_cost_call_count` the call count,
`bt6064_cost_per_decision` the micro numbers). Three separate invocations, each in one process with "today"
measured twice to expose drift:

| Invocation | today | parse each call + reference | parse cached by text + ref | today (again) |
|---|---|---|---|---|
| 1 | 97.4 [88.6..102.4] | 98.6 [93.3..110.7] | 97.6 [90.4..114.1] | 134.6 [89.9..137.7] |
| 2 | 106.9 [92.6..136.3] | 93.6 [91.9..101.9] | 94.7 [91.8..112.9] | 88.6 [87.8..89.8] |
| 3 | 97.6 [89.2..100.7] | 115.6 [95.0..127.7] | 92.6 [90.5..107.5] | 91.1 [87.5..99.0] |

The same configuration ("today") moves 89–135 ms between rows and invocations, more than any difference between
configurations. (The text→type cache of the "cached" row is cleared per module, because each module has its own
hierarchy and a name must not resolve against another module's classes.) **The prototype cannot be told apart from today by this measurement; the effect is below the
noise floor (≈±20 % on this re-run).** (An earlier revision of this report mixed 7- and 9-run figures and four invocations; the
table above is one consistent re-run, and every number in it is reproducible with the command above.)

A bound that does not depend on that noise: one corpus analysis pass makes **3,551 calls** to `is_type_compatible`.
Microbenchmark over 400 types (160 k pairs, median of 9 runs, ns per decision, min..max):

| | ns/decision |
|---|---:|
| string rule (today) | 165 [158..170] |
| structured rule, types already parsed (parse at entry) | 191 [182..204] |
| parse both sides every call + structured rule | 689 [678..732] |

Worst case (parse every call): 3,551 × (689 − 165) ≈ **1.9 ms of ≈ 92 ms, about 2 %**. Parse-at-entry costs
+26 ns × 3,551 ≈ 0.09 ms, **0.1 %**. Only `is_type_compatible` was rerouted; `is_assignable_to` and friends have 21 +
2 + 7 more call sites with call counts of the same order, so even doubling the bound leaves it under ~5 %.
Conclusion: **no performance reason to cache the parse or to keep strings.**

## Appendix: all groups of the two main entry points, one row per direction

Pairs, with "production" (both texts occur in the builtins or the `.bt` corpus) in parentheses. "—" means the group
did not occur in that pass.

| Rule | Group | String says → reference says | Pass 1: pairs (production) | Pass 2, aliases expanded | Pass 3, `examples/` hierarchies | Example |
|---|---|---|---:|---:|---:|---|
| `is_type_compatible` | D1 | false → true | 14 (0) | 14 (0) | — | `List(#{#a => Integer})` → `Class` |
| `is_type_compatible` | D1 | true → false | 30,804 (0) | 30,266 (0) | — | `#a` → `#{}` |
| `is_type_compatible` | D2 | true → false | 2,846 (460) | 2,709 (459) | 28,608 (0) | `Actor class \| Supervisor class \| DynamicSupervisor class \| Nil` → `Ets` |
| `is_type_compatible` | D3 | false → true | 162 (11) | — | 820 (0) | `Self` → `Never` |
| `is_type_compatible` | D3 | true → false | 78 (42) | — | — | `R \| Nil` → `Result(Self, Error)` |
| `is_type_compatible` | D4 | true → false | 3,850 (0) | — | 23,047 (0) | `#a` → `nil` |
| `is_type_compatible` | D5 | false → true | 156 (6) | 144 (33) | — | `E \| T` → `#permanent \| #transient \| #temporary` |
| `is_type_compatible` | D5 | true → false | 2,272 (1,250) | 2,268 (1,272) | 2,744 (0) | `R \| Nil` → `Ets` |
| `is_type_compatible` | D6 | false → true | 20 (4) | 22 (8) | 202 (0) | `Block(V \| Nil, V)` → `Class` |
| `is_type_compatible` | D6 | true → false | 680 (111) | 838 (265) | 2,840 (0) | `Pid \| Nil` → `Block(V \| Nil, V)` |
| `is_type_compatible` | D7 | false → true | 24 (2) | 24 (2) | 202 (0) | `List(Integer) \| Nil` → `Class` |
| `is_type_compatible` | D7 | true → false | 16,186 (7,652) | 17,452 (9,622) | 30,354 (2) | `Pid \| Nil` → `Ets` |
| `is_type_compatible` | D8 | false → true | 160 (122) | 159 (121) | — | `Bag(E)` → `Class \| Nil` |
| `is_type_compatible` | D9 | false → true | 162 (123) | 161 (122) | 1,316 (0) | `Bag(E)` → `Class` |
| `is_type_compatible` | D10 | false → true | 1 (1) | 1 (1) | 101 (0) | `Dynamic` → `Never` |
| `is_assignable_to` | D1 | false → true | 3,632 (0) | 2,399 (0) | — | `#{}` → `A` |
| `is_assignable_to` | D1 | true → false | 6,543 (0) | 6,389 (0) | — | `#{}` → `#ok \| Nil` |
| `is_assignable_to` | D2 | false → true | 91 (12) | 71 (10) | 4,545 (0) | `Actor class \| Supervisor class \| DynamicSupervisor class \| Nil` → `A` |
| `is_assignable_to` | D2 | true → false | 621 (263) | 583 (259) | 3,636 (0) | `Ets` → `Actor class \| Supervisor class \| DynamicSupervisor class \| Nil` |
| `is_assignable_to` | D3 | false → true | 2,170 (1,184) | — | 19,488 (0) | `A` → `Self` |
| `is_assignable_to` | D3 | true → false | 3 (3) | — | — | `Result(Self, Error)` → `Timeout \| Duration` |
| `is_assignable_to` | D4 | false → true | 182 (24) | — | 6,262 (0) | `A` → `Nil` |
| `is_assignable_to` | D4 | true → false | 231 (2) | — | 2,828 (0) | `Nil` → `Timeout \| Duration` |
| `is_assignable_to` | D5 | false → true | 8,610 (3,789) | 8,077 (3,681) | 32,791 (0) | `A` → `C` |
| `is_assignable_to` | D5 | true → false | 24 (20) | 4 (4) | — | `Object \| T` → `Class \| Nil` |
| `is_assignable_to` | D6 | false → true | 10 (2) | 11 (4) | 202 (0) | `Block(V \| Nil, V)` → `Dynamic` |
| `is_assignable_to` | D6 | true → false | 264 (69) | 179 (88) | 810 (0) | `Timeout` → `Block(V \| Nil, V)` |
| `is_assignable_to` | D7 | false → true | 66 (37) | 71 (46) | 1,117 (0) | `Pid \| Nil` → `Dynamic` |
| `is_assignable_to` | D7 | true → false | 292 (172) | 59 (44) | — | `Pid \| Nil` → `Class \| Nil` |
| `is_assignable_to` | D8 | true → false | 1,765 (1,038) | 278 (97) | 2,030 (0) | `Ets` → `Class \| Nil` |
| `is_assignable_to` | D9 | false → true | 6 (5) | 6 (5) | 202 (0) | `Never` → `Class` |
| `is_assignable_to` | D10 | false → true | 859 (592) | 823 (559) | 9,144 (0) | `Never` → `Ets` |
