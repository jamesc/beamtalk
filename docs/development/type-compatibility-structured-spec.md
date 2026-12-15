# Type compatibility on a structured type, not on type-name strings (BT-6064 spec)

**Status:** report for owner review. No behaviour change: this document and one
`#[ignore]`d test (`crates/beamtalk-core/src/semantic_analysis/type_checker/tests/bt6064_compat_differential.rs`).
**Base:** `main` at `5802aa8`. **Draft decision record:** [ADR 0161](../ADR/0161-type-compatibility-on-structured-types.md) (Proposed).

The type checker answers "is A assignable to B" in several places, on two
representations. The compatibility rules in
`type_checker/validation/compat.rs` (1,526 lines) take type *names* as
`&EcoString` and take each type apart by scanning the text: `contains('|')`, a
leading `#`, `split_once('(')`, a `Nil` rename. The rest of the checker holds
`InferredType`. This report inventories the rules, says what the structured
type lacks, lists where text enters, measures how often and where the two
sides disagree, and plans the migration.

How to reproduce every number below:

```bash
# the differential (≈1 s): lists every disagreeing pair, grouped by cause
cargo test -p beamtalk-core --lib bt6064_string_vs -- --ignored --nocapture
# explain single pairs: BT6064_PAIRS='Float =>> Integer | nil; Integer =>> Class'
BT6064_PAIRS='Float =>> Integer | String | nil' \
  cargo test -p beamtalk-core --lib bt6064_explain -- --ignored --nocapture
# per-decision and whole-corpus timing
cargo test --release -p beamtalk-core --lib bt6064_cost -- --ignored --nocapture --test-threads=1
```

## 1. Inventory

Counts are production call sites (non-test code, comment lines excluded, a
function passed as a value counted once) at `5802aa8`; `trait_expansion.rs` is
counted by hand because the counting script stops at its first `#[cfg(test)]`.

| Rule | Where | Input | Callers |
|---|---|---|---|
| `is_type_compatible(actual, expected, h)` | `validation/compat.rs:39` | **text** `&EcoString` | 25 (+1 `trait_expansion.rs:2047`): 10 inside `compat.rs`, `arguments.rs` 4, `returns.rs` 5, `shape_assignability.rs` 2, `overrides.rs` 1, `protocol_args.rs` 1, `assignment.rs` 1, `send/ffi.rs` 1 |
| `is_assignable_to(value, declared, h)` | `compat.rs:645` | **text** | 21: `assignment.rs` 9, `construction.rs` 6, `compat.rs` 6 |
| `is_assignable_to_with_variance(…, registry)` | `compat.rs:726` | **text** | 2 (`protocol.rs`) |
| `metatype_assignable_to(value, declared, h, registry, tower)` | `compat.rs:419` | **text** declared, structured `ClassObjectType` value, plus a **function pointer** to one of the two rules above | 7 |
| `type_args_match(actual, expected, h)` | `compat.rs:271` | **text**, re-parses args with `parse_generic_type_string` | 2 (both in `compat.rs`) |
| `type_args_compatible(expected, actual, h)` | `compat.rs:321` | `InferredType`, but its head calls `is_type_compatible(act_name, exp_name)` on bare names | 3 |
| `same_base_type_args_compatible` | `compat.rs:375` | `&str` base + `&[InferredType]` args | 4 (`returns.rs` 3) |
| `is_return_type_refinement(actual, expected, h)` | `compat.rs:167` | `DeclaredType`; **re-stringifies** leaves (`.to_string()`) to reach `is_type_compatible` | 8 (`protocol_registry.rs` 5, `overrides.rs` 1) |
| `known_type_compatible_with_expected` | `validation/returns.rs:445` | `&EcoString` actual + `InferredType` expected | 1 (`returns.rs`; also used for the union-member sibling `known_type_compatible_with_union_member`, 2) |
| `shape_assignable(actual, expected, h)` | `shape_assignability.rs:217` | `InferredType` (the one genuinely structured rule) | 12 (7 outside the file) |
| `known_assignable` (inside `shape_assignable`) | `shape_assignability.rs:370` | `InferredType`, but `Known`-vs-`Known` **calls back into `is_type_compatible(aname, ename)`** | via `shape_assignable` |
| `set_operator_accepts` (`\`, `&`) | `compat.rs:1033` | `InferredType` | 5 |
| `fits_class_member`, `fits_union_member`, `conforms_to_protocol` | `compat.rs:1182–1334` | `InferredType`, `fits_class_member` calls `is_type_compatible(class_name, &class.display_name())` | 6 |
| override check in `trait_expansion` | `trait_expansion.rs:2047` | **text** from `TypeAnnotation::type_name()` (full annotation, unions included) | 1 |
| override param check | `validation/overrides.rs:128` | **text** `child_t.to_string()` of the full declared type | 1 |
| `resolve_alias_structural` | `compat.rs:961` | text→text alias expansion, run before the rules above | 4 |

Facts that matter for the plan:

1. **There is no independent structured answer today.** `shape_assignable` is
   structured for shapes, unions and the dictionary view, but its
   `Known`-vs-`Known` arm re-enters the string rule, and
   `type_args_compatible`/`fits_class_member` do the same. "Structured" and
   "string" are one rule with two front doors. The differential therefore
   needs a reference written over `InferredType` (`ref_assignable`, in the
   test); where it differs, that is a finding.
2. **The text is re-created at the call site.** `arguments.rs:461`,
   `overrides.rs:115`, `is_return_type_refinement` and several others hold a
   `DeclaredType` or `InferredType`, render it with `.to_string()` /
   `.display_name()`, then call a rule that re-parses it. There is no source
   of text that is *born* as text and stays text (see § 3).
3. **Two rules are passed as function pointers** (`tower: fn(&EcoString, &EcoString, &ClassHierarchy) -> bool`
   into `metatype_assignable_to`, 7 call sites), which makes the string
   signature part of an API shape.
4. **Rules are partly pre-routed by feature.** Shapes go to `shape_assignable`
   and set operators to `set_operator_accepts` *before* the string rules
   (`arguments.rs:458`, `assignment.rs`); metatypes go to
   `metatype_assignable_to`. The string rules are only ever the nominal
   fallback, so most "string rule can't judge this" cases are unreachable
   today (§ 4 marks which disagreements are reachable).

## 2. Target representation

**Is `InferredType` enough to be the single input?** Almost. The `Known`,
`Union`, `Meta`, `ProtocolMeta`, `Dynamic`, `Never`, `Negation`,
`Intersection` and `Shape` variants cover every construct the string form
carries *except* the five below, each of which today is a naming convention
inside a `class_name: EcoString`.

| String-form content | In `InferredType`? | Gap |
|---|---|---|
| Builtin / unresolved class names | `Known { class_name }` | None. "Unknown class ⇒ compatible" is hierarchy knowledge at decision time, not representation. |
| `Nil` (also lowercase `nil`/`true`/`false`) | Resolver maps to `UndefinedObject`/`True`/`False` (verified: `to_structured("nil")` is `Known(UndefinedObject)`) | None once text is parsed at the boundary. The string rules alias only `"Nil"` (`resolve_type_alias`); see D4. |
| Metatypes `X class`, `P class` | `Meta`, `ProtocolMeta` | None. The string rules never see them (pre-routed, D2). |
| Map shapes | `Shape` | None. |
| Union, difference, intersection | `Union`, `Negation`, `Intersection` | `DeclaredType::parse` cannot read `\` or `&`. Zero such texts occur in the builtins, the `.bt` corpus or the test literals, so only a *future* text source would hit it. |
| **Type variables** (`T`, `E`, `K`, `V`) | `Known { class_name: "T" }` | **Gap 1.** Told apart from a class by `is_type_var_placeholder(name, hierarchy) = is_generic_type_param(name) && !hierarchy.has_class(name)`: a name heuristic that needs the hierarchy at decision time. 29 non-test uses. A `TypeVar` variant removes the dependency and the ambiguity (a user `Object subclass: E`). |
| **Symbol singletons** (`#ok`) | `Known { class_name: "#ok" }` | **Gap 2.** The `#` prefix is the representation: `is_symbol_singleton_name` / `starts_with('#')` are tested in 32 non-test places. |
| **`Self`, `Self class`** | `resolve_declared_type_in` in `Declared` context yields `Dynamic(Unknown)` | **Gap 3.** The distinction "opaque, skip" (what `is_return_type_refinement`'s `declared_type_is_opaque` does with `DeclaredType::SelfType`) is lost at the boundary. The boundary must either substitute the receiver first (callers know it) or keep a `Dynamic(DynamicReason::SelfUnresolved)`. |
| **Alias names** (`RestartStrategy`, `Timeout`) | `Known` of an unregistered class until `AliasRegistry` expands it | **Gap 4 (boundary, not type).** The adapter needs the registry; today `resolve_alias_structural` is a text→text pre-pass and callers then re-parse. Alias dependencies must keep flowing into `referenced_aliases` (ADR 0108 hot reload). |
| Protocol-ness (`Printable`) | `Known` + `hierarchy.is_protocol_class` | None. A registry lookup, same as today. |
| Variance (`is_covariant_class`) | Hierarchy lookup | None. |

`DeclaredType` is the span-free, serialisable, *syntactic* sibling and is what
`MethodInfo` stores. It does not replace `InferredType` as the rule's input:
it carries no resolution (aliases, substitution, `Nil`), so the rule would
repeat the resolver's work. The shape of the answer is **`DeclaredType` →
(resolve once, at the entry) → `InferredType` → one structured rule**.

## 3. Where strings enter

"Text" below means a type spelled as a string that the checker has to take
apart. Measured by reading every producer of `class_name`/`param_types`.

| Source | Form today | Parse once at the boundary? |
|---|---|---|
| Generated builtins (`class_hierarchy/generated_builtins.rs`, 255 distinct signature types in the differential) | **Structured.** Each `MethodInfo` is emitted as `DeclaredType::simple/generic/union(...)` values. Never text. | Already is. |
| Package interface / hierarchy artifacts (`ClassInfo` serde, `compiler-port/decode.rs`) | Structured for generics, unions, singletons (`term_to_declared_type`). A **bare atom** goes through `DeclaredType::parse` (`decode.rs:83`), also `state_types` (`decode.rs:168`). | Yes: `DeclaredType::parse` is already the one parse. Unreadable `\`/`&` texts degrade to a nominal `Simple` (documented in `declared_type.rs:138`); make that an error at the boundary. |
| Source annotations (`TypeAnnotation`) | AST, then `DeclaredType::from(&TypeAnnotation)` (no text). `TypeAnnotation::type_name()` is a *rendering*; `trait_expansion.rs:2045` and 49 other sites call it. | Yes, and the render-then-reparse in `trait_expansion`/`overrides` disappears. |
| Native (Erlang FFI) specs | `native_types.rs:90 map_type_name(&str)`: the **one true text source**, a string from a `.beam` spec reader, already resolved through `resolve_type_string` into `InferredType` with `TypeStringContext::Extracted`. | Yes, already parsed once, at the registry. |
| `perform:`-style / REPL types | No text: REPL variable types are `InferredType`. | n/a |
| LSP (`hover_provider.rs`, `signature_text.rs`, `completion_provider.rs`) | **Output only**: `return_type.to_string()` for display. The LSP never feeds text *into* a compatibility rule. | n/a |
| Aliases | `AliasInfo.annotation` is a `TypeAnnotation`. | Yes, via `alias_expansion`/`resolve_type_annotation_with_alias_deps`. |

Conclusion: **no producer hands the rules text that is not first a
`DeclaredType` or `InferredType`.** The only genuine text source is the FFI spec
line, already converted to `InferredType`. Every string the rules receive was
rendered by the caller one line earlier (`arguments.rs:461`,
`overrides.rs:115`, `known_type_compatible_with_expected`'s `actual_ty`,
`trait_expansion.rs:2045`, `compat.rs:~203`). Parse-at-boundary is therefore not
a new parser: it is *removing* a render/re-parse round trip. The adapter
`resolve_declared_type_in(&DeclaredType::parse(text), …)` in the test is only
needed for the differential and for any caller migrated later than its
callee.

## 4. Disagreements

Method (see the test's module doc): 453 distinct type texts (255 from the
builtin hierarchy, 252 from the `.bt` corpus under `stdlib/src` and
`examples/`, 237 type-shaped literals harvested from the type-checker and
semantic-analysis Rust tests, 63 hand-written seeds of past bug shapes;
overlaps counted in each) × 453 = 205,209 ordered pairs, three modes. The
string side is called exactly as production calls it. The structured side is
`ref_assignable`, written once over `InferredType` after parsing both texts at
the boundary. Column "prod" counts pairs where *both* texts occur in the
builtins or the `.bt` corpus.

| Mode | Disagreeing pairs | of which prod |
|---|---:|---:|
| `is_type_compatible` | 57,415 (28.0 %) | 9,784 |
| `is_assignable_to` | 25,369 (12.4 %) | 7,212 |
| `is_assignable_to_with_variance` | 25,369 (same pairs; variance adds no disagreement on this universe) | — |

Most pairs are the cross product of unrelated types, so **a pair count is not a
bug count**. The number to read is the *group*: one decision each. D1 and D2
are `string=true` because the string rule sees `#{…}` / `X class` as "a class
I don't know", which is by design: callers pre-route those (§ 1 fact 4). They
are listed so the owner sees that the string rule cannot be trusted off its
route, and because the route (an `if` per call site) is the thing being
removed.

"Reachable" means a real call path can pass such a pair to the string rule
today: **R** reachable, **P** pre-routed so unreachable, **T** reachable only
from tests/seeds.

The owner decides each group. Recommended answer in the last column; each row
has a minimal example, hand-checked with `bt6064_explain`.

| # | Group (cause) | compat / assignable pairs (prod) | Minimal example (`actual → expected`) | String says | Structured says | Reach | Recommended |
|---|---|---|---|---|---|---|---|
| **D1** | Map shape: string rule has no `#{…}` class | 30,818 (0) / 10,175 (0) | `#{#a => Integer}` → `Integer` | compat **true** (unknown class) | false | P | **Structured.** No behaviour change (callers pre-route). Deleting the pre-route `if`s is the point. `shape_assignable`'s class-vs-class arm becomes the one rule. |
| **D2** | Metatype `X class` seen as an unknown class | 2,846 (460) / 712 (275) | `Integer` → `Integer class` | compat **true** | false (an instance is not a class object) | P | **Structured.** Already routed to `metatype_assignable_to`; its `tower` fn-pointer parameter disappears. |
| **D3** | `Self` / `Self class`: boundary resolves to `Dynamic`; string treats it as a class name | 240 (53) / 2,173 (1,187) | `Integer` → `Self` | assignable **false** (unknown class, strict has no escape) | true (Dynamic) | R (`is_return_type_refinement` marks it opaque ⇒ true first) | **Structured, opaque⇒true,** and make it explicit (Gap 3). Matches the documented override/conformance behaviour. |
| **D4** | Lowercase `nil`/`true`/`false`; `Nil` aliased in compat only | 3,850 (0) / 413 (26) | `Float` → `Integer \| String \| nil` | compat **true**: the member `nil` is an unknown class, so *any* actual matches the union | false | T for compat (lowercase never occurs in production); R for the bare-`Nil` pairs in `is_assignable_to` (26 production) | **Structured (false).** Real hole: one lowercase `nil` member disables the check for the whole union. Also `is_assignable_to("Nil", "UndefinedObject")` is **false** (only `is_type_compatible` aliases `Nil`): structured true. Blast radius of the lowercase form: none (seeds only); the production pairs counted are the bare-`Nil` ones, which only the strict rule mishandles (bare `Nil` is folded into D4 for `is_assignable_to` only; compat aliases it). |
| **D5** | Type variable: strict string rule has no escape for it; compat unions with a variable collapse | 2,428 (1,256) / 8,634 (3,809) | `A` → `B` (both unregistered, single letters) | assignable **false** | true (gradual) | R (callers skip declared type params first, e.g. `construction.rs` `type_param_names.contains(..)`) | **Structured (true).** A type variable is gradual everywhere else (`is_return_type_refinement`, `type_args_match`, `metatype_assignable_to_part`); strict mode is the odd one out. |
| **D6** | Union inside a type argument: slot-compare takes `Integer \| String` as one name | 700 (115) / 274 (71) | `Array(Integer \| String)` → `Array(Integer)` | compat **true**, assignable **true** | false | **R** (`type_args_match` from `is_type_compatible`/`is_assignable_to` on any `Known` with args that reaches the string path) | **Structured (false).** The *other* path in the same file, `type_args_compatible`, already requires every member to fit (BT-4042); two answers to one question. May surface new warnings on `Array(A \| B)` flowing into `Array(A)`: run the diagnostic delta (§ 5 step 4a) before merging. |
| **D7** | Union on the actual side: `is_type_compatible` does not split it (unknown base ⇒ true); `is_assignable_to` does (BT-4042) | 16,210 (7,654) / 358 (209) | `Integer \| String` → `Integer` | compat **true** | false (every member must fit) | **R** (override param check passes whole annotation text, `overrides.rs:115`, `trait_expansion.rs:2045`; ordinary arguments pre-split via `classify_union_members`) | **Structured (all members).** Note: `#permanent \| #transient` → `#transient \| #permanent` is **false** in compat today (reordered equal unions, a plain bug) and true in assignable and structured. Separate, out-of-scope question surfaced here: an override *parameter* should be contravariant, but both checks call the covariant rule with (child, parent). Not decided by this work. |
| **D8** | Union on the expected side: `is_assignable_to`'s union arm falls back to the *lenient* compat rule, so strict mode is not strict there | 160 (122) / 1,765 (1,038) | `Timeout` → `Pid \| Port` (`Timeout` is an alias, unknown to the hierarchy) | assignable **true** (lenient member rule), whereas `Timeout` → `Pid` alone is **false** | false | **R** (`assignment.rs`, `construction.rs`) | **Structured (strict throughout).** Inconsistent today: `is_assignable_to(Timeout, Pid)` is false but `is_assignable_to(Timeout, Pid \| Port)` is true (verified). Needs alias expansion at the boundary first (Gap 4), or `Timeout` stays "unknown ⇒ true" in both. |
| **D9** | `Class` shortcut tests `has_class` on the *unstripped* text | 162 (123) / 6 (5) | `Array(Integer)` → `Class` (vs `Integer` → `Class`) | compat **false** for the generic, **true** for the bare class | true for both | **R** (arg checks suppress the shortcut for non-class-literals, `arguments.rs:1008`) | **Structured.** The shortcut exists because class references are "currently inferred as their concrete class name"; once every class reference is `Meta { C }`, delete it. **Verify first** that class literals infer `Meta` on every path (§ 5 step 4a gate). |
| **D10** | `Dynamic` / `Never` | 1 (1) / 859 (592) | `Never` → `Ets`; `Dynamic` → `Never` | assignable **false** for `Never` actual (not a registered class); compat **false** for `Dynamic` → `Never` | true (bottom type; gradual) | R | **Structured for `Never` actual** (it is the documented bottom type; compat already says true). **Owner decision for `Dynamic` → `Never`:** gradual says true, today's string says false. 1 production pair. |
| D11–D13 | Reserved buckets (singleton, generic args, plain class pair): **empty** after the universe was cleaned of non-types and bare `Nil` was folded into D4. | 0 | — | — | — | — | — |

Reading the table: rows D6, D7, D8, D4 change diagnostics and are the ones
that need a decision; D1/D2/D9 are cleanups with no intended change; D3/D5 are
representation gaps (§ 2) that make the string rule differ from its own
neighbours; D10 is a one-pair question. A decision of "string rule is right"
for any row is cheap to record: the reference rule in the differential gets one
line changed and the group disappears from the report.

Honest limits of this measurement:

* The reference is *my* port of the documented rules, not an oracle. Where it
  and the string rule differ I verified the string behaviour with
  `bt6064_explain`, but "recommended" is a judgement the owner may overrule.
* Alias names are not expanded in the differential (no registry), so alias-typed
  texts (`Timeout`, `LogLevel`) appear as unknown classes on both sides. D8's
  production pairs are mostly that.
* `is_assignable_to_with_variance` is run with an empty `ProtocolRegistry`:
  protocol-typed arguments are not exercised.
* Program-level diagnostic deltas (how many warnings change on `stdlib/` and
  `examples/`) are *not* measured here; they are the gate in § 5 step 4.

## 5. Migration

Each step is one PR. Line figures are source lines excluding tests, ±30 %.
"Independent" means it can land in any order relative to the others of its tier.

**BT-6044 ordering.** BT-6044 (shared `PackageContext`) has **landed**: #6356,
#6362, #6380, merged 2026-12-13, all in this base (a local `git log --grep
BT-6044` finds nothing only because this checkout is shallow, 50 commits). It
changes how the hierarchy reaches the checker (one shared `Arc<ClassInfo>` per
package, not a per-file clone) but not the rule signatures: every rule here
already takes `&ClassHierarchy`, and so does the adapter. No step has to wait
for BT-6044, and nothing below caches a resolved `InferredType` on a shared
`ClassInfo`: aliases are per-file (`alias_seeding_replay.rs`), and § 6 shows
the parse is not worth caching.

| Step | What | Adds / deletes | Depends on |
|---|---|---|---|
| **0** | This PR: spec, ADR 0161 (Proposed), the ignored differential. | +~1,100 test/docs / 0 | — |
| **1** | Owner decides D1–D10 (a table edit; the reference changes by a line per group). | 0 | 0 |
| **2** | `type_checker/assignability.rs`: `assignable(actual: &InferredType, expected: &InferredType, h, Mode)` (the reference promoted out of the test, ~180 lines) and `resolve_boundary_text(&str, h) -> InferredType`. Wired to nothing; the differential switches from `ref_assignable` to it. | +~230 / 0 | 1 |
| **3a** | `InferredType::TypeVar { name }` replaces `is_type_var_placeholder` (29 uses) and the `hierarchy.has_class` ambiguity. | +~120 / −~50 | 2 (not required, but removes the hierarchy dependence from the rule) |
| **3b** | Singleton accessor `InferredType::singleton_name()` (or a `Singleton` variant) replaces the `#`-prefix test in 32 places. | +~60 / −~60 | independent of 3a/3c |
| **3c** | `Self` handling at the boundary: substitute-before or `DynamicReason::SelfUnresolved` (Gap 3). | +~40 / −~20 | independent |
| **4a** | Move `is_type_compatible`'s 25 callers to `assignable(.., Lenient)`: argument checks, return checks, protocol args, override checks (`DeclaredType` resolved once instead of `.to_string()`), `trait_expansion`, `shape_assignable`'s class arm (removes the circularity). Gate: diagnostic delta on `just test-stdlib`, `just test-learn` and the examples is empty or each change is a D4/D6/D7/D8 row the owner approved; verify class literals infer `Meta` (D9). The biggest step: split per file if it exceeds ~600 changed lines (arguments+returns; overrides+trait_expansion+protocol_args; shape+assignment). | +~150 / −~250 | 2; 3a/3b/3c recommended first |
| **4b** | Move `is_assignable_to`'s 21 callers (`assignment.rs`, `construction.rs`) to `assignable(.., Strict)`. | +~80 / −~140 | 2; independent of 4a if D5/D8 decided |
| **4c** | Fold `type_args_match`, `type_args_compatible`, `same_base_type_args_compatible` into `assignable`'s argument arm (they are already half structured; the string `parse_generic_type_string` goes). | +~30 / −~110 | 4a |
| **4d** | `metatype_assignable_to` takes `&InferredType` declared and drops its `tower: fn` parameter (7 call sites). | +~40 / −~150 | 4a, 4b |
| **4e** | `is_assignable_to_with_variance` (protocol.rs, 2 sites) onto `assignable` with a variance flag. | +~30 / −~95 | 4b |
| **4f** | `known_type_compatible_with_expected` / `_with_union_member` take `&InferredType` actual. | +~15 / −~60 | 4a |
| **5** | Delete the string rules and their helpers: `is_type_compatible`, `is_assignable_to`, `…_with_variance`, `type_args_match`, `parse_generic_type_string`, `type_string_references_class_param`, `resolve_type_alias`, `resolve_type_keyword_static`, `resolve_alias_structural`'s text pass, the `.to_string().into()` adapters at call sites, and the `string_utils` helpers only they use (`intersection_parts`, parts of `split_top_level`; `union_members`/`split_generic_base` stay for `DeclaredType::parse`). | 0 / −~450 in `compat.rs` + ~−100 elsewhere | 4a–4f |
| **6** | Guard: add a `lint-banned-patterns` entry that bans `&EcoString` type-name parameters in `validation/` and `compat`; keep the differential as a regression test against a fixed oracle table, or delete it. | +~30 / −~700 test | 5 |

Net: about +830 / −1,480 source lines (the differential's ~700 test lines
are extra, step 6), most of the deletions landing in steps 4–5; the rule itself
is ~230 lines (step 2). Independent tiers: **{3a, 3b, 3c}**
together; **{4a, 4b}** once 2 and the decisions exist (and 4e after 4b, 4c/4f
after 4a); 4d needs both 4a and 4b.

Risk to watch: the string rule's *accidental* leniency (unknown class ⇒
true, union actual ⇒ true) hides real type errors in the stdlib today; making
it exact can surface warnings (D6/D7/D8). That is why step 4 carries a
diagnostic-delta gate and why the decisions come first.

## 6. Cost

Prototype: an uncommitted thread-local hook at the top of
`is_type_compatible` (diff in the appendix) routes it through parse-at-boundary
plus the reference (`to_structured` × 2 + `ref_assignable`), i.e. the worst
case: the checker keeps handing text in and every call re-parses. Corpus =
every `.bt` under `stdlib/src` and `examples/` (232 modules), whole-module
`analyse()`, release build, 9 runs per configuration after a warm-up, median
and min..max in ms; one process, configurations interleaved with a repeat of
"today" to expose drift. Three separate invocations:

| Run | today | parse each call + ref | parse cached by text + ref | today (again) |
|---|---|---|---|---|
| 1 | 107.3 [97.9..136.3] | 99.7 [97.6..107.8] | 94.4 [93.1..106.1] | 99.2 [92.5..164.8] |
| 2 | 94.8 [92.6..112.5] | 94.0 [93.1..94.6] | 91.8 [90.5..95.3] | 91.2 [90.8..94.0] |
| 3 | 88.4 [85.6..96.7] | 92.0 [88.9..99.6] | 95.1 [89.3..117.0] | 97.6 [95.6..114.5] |
| 4 | 88.7 [87.9..104.2] | 90.2 [89.0..116.8] | 95.3 [93.3..102.4] | 93.0 [92.4..109.2] |

The same configuration ("today") moves 88–107 ms between invocations, more
than any difference between configurations. **The prototype cannot be told
apart from today by this measurement; the effect is below the noise floor
(≈±8 %).**

A bound that does not depend on that noise: one corpus analysis pass makes
**3,551 calls** to `is_type_compatible`. Microbenchmark over 400 types (160 k
pairs, median of 7 runs, ns per decision, min..max):

| | ns/decision |
|---|---:|
| string rule (today) | 157 [156..160] |
| structured rule, types already parsed (parse at entry) | 183 [182..186] |
| parse both sides every call + structured rule | 686 [673..701] |

Worst case (parse every call): 3,551 × (686 − 157) ≈ **1.9 ms of ≈ 92 ms,
about 2 %**. Parse-at-entry costs +26 ns × 3,551 ≈ 0.09 ms, **0.1 %**. Only
`is_type_compatible` was rerouted; `is_assignable_to` and friends have 21 + 2 +
7 more call sites with call counts of the same order, so even doubling the bound
leaves it under ~5 %. Conclusion: **no performance reason to cache the parse or
to keep strings.**

## Appendix: prototype hook (not committed)

```diff
--- a/crates/beamtalk-core/src/semantic_analysis/type_checker/validation/compat.rs
+++ b/crates/beamtalk-core/src/semantic_analysis/type_checker/validation/compat.rs
@@ -23,6 +23,12 @@ use super::super::{InferredType, TypeChecker};
+#[cfg(test)]
+thread_local! {
+    pub(crate) static BT6064_HOOK: std::cell::Cell<Option<fn(&EcoString, &EcoString, &ClassHierarchy) -> bool>> =
+        const { std::cell::Cell::new(None) };
+}
+
 impl TypeChecker {
@@ -41,6 +47,13 @@ impl TypeChecker {
     ) -> bool {
+        #[cfg(test)]
+        if let Some(f) = BT6064_HOOK.with(std::cell::Cell::get) {
+            BT6064_HOOK.with(|c| c.set(None));
+            let r = f(actual, expected, hierarchy);
+            BT6064_HOOK.with(|c| c.set(Some(f)));
+            return r;
+        }
         // Resolve `Nil` to `UndefinedObject` so hierarchy lookups succeed.
--- a/crates/beamtalk-core/src/semantic_analysis/type_checker/validation/mod.rs
+++ b/crates/beamtalk-core/src/semantic_analysis/type_checker/validation/mod.rs
-mod compat;
+pub(in super::super) mod compat;
```

The hook function was `|a, e, h| ref_assignable(&to_structured(a, h), &to_structured(e, h), h, true)`
(cached variant: the same behind a text→`InferredType` `HashMap`).
