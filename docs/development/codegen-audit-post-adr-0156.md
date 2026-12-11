# Codegen audit after ADR 0156: what else can go (BT-6002)

Report only. No code is deleted or changed by this audit. The measurements used temporary
instrumentation that was **not** committed (see [Method](#method)).

**Base.** Measured on `eaa0a1e` (after #6248, #6250, #6252 and #6254) plus instrumentation.
BT-5997 (#6257) landed on `main` while the audit ran; it changes only
[question 4](#4-list-ops-and-the-fold-early-exit), which is answered against `6ebaa89`
(`main` with #6257). Function names below are stable across that change; line numbers are from
`eaa0a1e` and drift by a few lines.

## Verdict

**Is the lowering fit for purpose?** It is correct and it is verified, but it is not lean.
Three findings carry the weight.

1. **`StateAcc` is no longer needed for actors or class methods; it still is for value types
   with a field write.** Seven loop-mode guards in `ThreadingPlan` (`new_impl`) still treat a
   field write, a self-send or a control-flow mutation as something to thread. In cell scope
   (actor methods, closures, class methods) none of them threads anything now. Relaxing them,
   behind a temporary switch, left `build-stdlib`, `test-stdlib` and all 10,562 BUnit tests
   passing and the verifier clean. `StateAcc` loops fell from **1,107 to 264** of 5,411 in the
   corpus and from **175 to 8** of 281 source loops in the seven real packages (62% of them today; 57% with the test loops).
   `ConditionStateEffects` and the value-type field-write guard are the two that are still
   needed: relaxing either fails the verifier.
2. **About 2,500 lines of production code in `core_erlang/` are reached by no test tier and no
   real compile; about 2,000 more are reached only by Rust unit tests.** Most of it is the
   old threaded actor-method reply lowering (`lower_reply_*`, `lower_arm_*`, `lower_foldl_*`),
   whose classifier `classify_body_expr` is no longer the path actor methods take.
3. **Ten of the twelve `StateAccFallbackReason` variants are write-only labels.** Only
   `NoThreadedLocals` and `ConditionStateEffects` are read by production code. Several of the
   labels are also wrong: `ValueTypeContext` hides the real guard, and `ControlFlowMutations`
   is the `else` of `diagnose_guard_failure`.

A fourth, smaller finding is a harness bug: `just verify-threaded-ir`'s histogram prints an
empty "Actor" row, because every actor loop now reports `scope=ClassMethod`
([C7](#candidates)).

## Method

| Quantity | How it was measured |
|---|---|
| Loop modes (Q1, Q2) | Temporary `PLAN` line written from `ThreadingPlan::new_impl` (mode, reason, scope flags, every body-effect flag), plus the committed BT-5947 census (`BEAMTALK_THREADING_MODE_CENSUS`) extended with `closure=`/`meth=`. Nodes counted once per `file:line@offset`. |
| Corpus | `build-stdlib` (forced, `BEAMTALK_CORE_SNAPSHOT_DIR`), `test-stdlib` and `test` in `stdlib/` (bootstrap, BUnit and fixtures), compile-only. |
| `just build` | Run with the census on. The stdlib build was incremental, so it added 3 nodes. Examples: 0 nodes (see below). |
| Real packages | Shallow clones of the seven public repos at the SHAs below; `beamtalk build` from a clean `_build`, plus `beamtalk test` compile-only (`BEAMTALK_CORE_SNAPSHOT_ONLY`). Nothing pushed. |
| Test tiers | The same census on the fast tier and the corpus tier of `cargo llvm-cov nextest --workspace` (raw lines, not deduplicated; the test fixtures have no source path). |
| Dead code (Q5) | `cargo llvm-cov`: fast tier, then corpus tier (`just test-rust` and `just test-corpus` filtersets), then an instrumented `beamtalk` running `build-stdlib`, `test-stdlib`, BUnit `test` and the seven package builds. Functions merged by source span across binaries. |
| Guard experiments (Q2, Q3) | A temporary `BT_EXP` environment switch in `new_impl` that ignores one guard in one scope. Each run: compile-only corpus with debug assertions (the `ThreadedIr` verifier panics on a violation), then the real `test-stdlib` and BUnit. |

Package SHAs: exdura `a7fade2`, symphony (`beamtalk-symphony`) `4274c66`, agents `1c0a665`,
http `8860cf9`, mint `63ce766`, buccaneer `158afcf`, catalina `9cfc7f4`. All seven were
reachable. `jamesc/symphony` does not exist; the repo is `jamesc/beamtalk-symphony`.

**Limits.**

- **REPL not measured.** The REPL compiles in the `beamtalk-compiler-port` process, which the
  coverage profile does not instrument. Anything only the REPL reaches shows as "tests only"
  or "dead" and is flagged `unmeasured` below. Two `repl_protocol` tests
  (`e2e_built_project_source_path_survives_reload_and_sync`,
  `e2e_library_project_program_package_and_sync`) failed under the coverage build; they are
  project-reload tests and unrelated to codegen. `cli_logs` tests were not run.
- **Zero coverage is not proof of death.** A function with a live caller whose call line never
  ran can be a coverage gap (a missing test) rather than dead code. The table marks which.
- **Test-pass is not proof of a guard's absence.** AGENTS.md requires a state-threading fix to
  be general: an invariant, a `VerifyError` that fails before the fix, and a generated-corpus
  proof. The experiments show the guards can go; they are not that proof.
- **Rust tests under the relaxation were not run.** Snapshots would change by design (modes
  differ). Only `build-stdlib`, `test-stdlib`, BUnit and the verifier were run.

## 1. Loop shapes

A loop site is one `ThreadingPlan` (a `whileTrue:`/`to:do:`/`timesRepeat:`/`repeat` loop or a
stateful list-op fold). Method kind is the generator scope when the plan was built:
*actor method* is an instance method body lowered in cell mode, *actor closure* a block inside
one, *class method* any class-side method, *value type* an instance method of a value class.

### Stdlib, bootstrap and BUnit corpus (5,411 sites)

| method kind | DirectParams | TupleAcc | StateAcc | total |
|---|--:|--:|--:|--:|
| actor method (cell) | 359 | 958 | 462 | 1,779 |
| actor closure | 4 | 372 | 1 | 377 |
| class method | 358 | 618 | 262 | 1,238 |
| value type | 417 | 1,218 | 382 | 2,017 |
| **all** | **1,138** | **3,166** | **1,107** | **5,411** |

`StateAcc` is 20% of sites. By node kind (census): 1,445 `ConditionalLoop` nodes
(`whileTrue:` and counted loops; 1,138 of them `DirectParams`) and 4,020 `Threaded` nodes
(folds and conditionals; 3,166 of them `TupleAcc`). The census sees 54 more `StateAcc` nodes
than the plan count: the condition closure of a `whileTrue:` whose condition has state effects
is a separate `StateAcc` frame.

### The seven real packages (354 sites, source and tests)

| package | src DP/TA/SA | test DP/TA/SA | `StateAcc` share |
|---|---|---|--:|
| mint | 4/1/11 | 3/0/5 | 16/24 |
| agents | 0/0/0 | 2/0/1 | 1/3 |
| catalina | 1/3/5 | 3/0/4 | 9/16 |
| buccaneer | 5/12/24 | 22/4/15 | 39/82 |
| http | 9/13/38 | 12/0/0 | 38/72 |
| exdura | 12/16/40 | 0/0/1 | 41/69 |
| symphony | 15/15/57 | 0/0/1 | 58/88 |

| method kind | DirectParams | TupleAcc | StateAcc | total |
|---|--:|--:|--:|--:|
| actor method (cell) | 3 | 8 | 11 | 22 |
| class method | 39 | 19 | 100 | 158 |
| value type | 46 | 37 | 91 | 174 |
| **all** | **88** | **64** | **202** | **354** |

In the real packages `StateAcc` is **57%** of sites, not 20%, and it is almost all class-side
and value-type code (191 of 202). The reasons are three: `SelfSendInBody` 126,
`ValueTypeContext` 74, `ControlFlowMutations` 2 (src and tests together; the census counts
206 nodes, which includes 4 `ConditionStateEffects` condition frames).

### Other sources

- **Examples (`examples/`)**: 0 plans. `just build` does not compile them; building each
  example package with the census on wrote no node, because none of their loops writes an
  outer local or a field.
- **Test tiers, raw plan constructions** (fixtures repeat, so these are weights, not site
  counts): fast tier 17,643 (TA 7,995, SA 6,178, DP 3,470); corpus tier 253,287 (DP 54,317,
  TA 88,507, SA 110,463).

## 2. `StateAccFallbackReason`: reached, and needed?

"Reached" is a count of sites. "Needed" asks whether the loop would be wrong if the guard
behind the reason were lifted for that kind. Column K: A actor method/closure (cell), C class
method, V value type. Counts are corpus / seven packages. The experiment names are in
[the experiments table](#the-guard-experiments).

| Reason | Reached by (corpus / packages) | Minimal example | Still needed? |
|---|---|---|---|
| `None` | n/a | n/a | n/a |
| `SelfSendInBody` | A 59/10, C 33/66, V 28/50 | `xs do: [:x \| total := total + (self weigh: x)]` | **No, in every kind** (`ss` in A and C, `vss` in V: verifier clean, BUnit green). The guard predates cell mode; in cell scope and class methods a self-send rebinds nothing. |
| `ValueTypeContext` | C 228/33, V 287/41 | a value-type fold whose block writes a local and holds a conditional | **No.** Never read. It is a *mask*: `determine_fallback_reason` tests the context before the guards, so the true cause (`cf`, `cw` or nested counted loop in the flag table) is hidden. Class methods reach it because a value class's class side has `context == ValueType`. |
| `ControlFlowMutations` | A 324/1, V 10/0 | `xs do: [:x \| x > 0 ifTrue: [n := n + 1]. self.total := self.total + x]` | **No** (`cf` in A, `vcf` in V: clean and green; `vcf` alone moves 420 sites off `StateAcc`). It is also the `else` of `diagnose_guard_failure`, so it labels cases no guard names. |
| `NoThreadedLocals` | V 54/0 | value type: `1 to: n do: [:i \| self.count := self.count + i]` (only `Self` rides the loop) | **Yes for V.** The verifier reads it (`ClassMethodDefect::StateAccLoopWithoutLocals`), and the value-type field-write guard fails the verifier when lifted (`vfw`: `TupleAccWithFamily`). Unreachable in A and C. |
| `ConditionStateEffects` | A 18/0 (+4 packages) | `[self.n < 3] whileTrue: [i := i + 1]` where the condition writes a field or sends to `self` | **Yes.** Lifting it fails the verifier (`cond`: `ConditionFamilyNotCarried`). The 4 package nodes are the condition frame, which `while_loops.rs` builds with this reason hard-coded. |
| `NestedListOpCrossScope` | A 37/0 | `xs do: [:x \| ys do: [:y \| sum := sum + y]]` with a cross-scope write | Probably (not tested). It guards `DirectParams`; nothing lifted it. Residual after the relaxation: 36. |
| `InlineConditionalThreadedWrite` | A 11/0 (8 packages after relaxation) | `xs do: [:x \| x > 1 ifTrue: [n := n + 1]]` as a tuple-acc fold | Probably (not tested). It is the largest residual: **59** corpus sites and all 8 residual package sites. Next guard to attack. |
| `NonLocalReturn` | A 11/0, V 1/0 | `xs do: [:x \| self.seen := x. x > 2 ifTrue: [^x]]` | **No in A** (drops from 12 to 1 under the relaxation). It says "a `^` carries the whole `State`", which is not true in cell mode. One value-type site remains. |
| `NotLetrec` | A 2, C 1, V 2 | a fold plan built with neither option allowed | Label only: the callers never ask for an optimised mode. Never read. |
| `DestructureAsLastExpr` | A 1 | `xs do: [:x \| {a, b} := x foo]` as the last statement | Probably (not tested). One site; tuple-acc repack. |
| `Tier2ValueCallOnThreaded` | none in corpus, packages or `just build` | a threaded local assigned from a `value:` call result | **Test-fixture only** (1 hit in the fast tier, 118 raw in the corpus tier). No real program reaches it. Candidate for the label collapse; the guard stays. |

**Only two reasons are read by production code**: `NoThreadedLocals` (`verify.rs`) and
`ConditionStateEffects` (`while_loops.rs`, constructed). The other ten are set in `plan.rs`
and read by the census and a few tests.

**The two the owner suspected dead, and the third:** `SelfSendInBody` and
`ControlFlowMutations` are *reached* (hundreds of sites) but *not needed*;
`ConditionStateEffects` is reached and **needed**. `ControlFlowMutations` is reached 324 times
in actor methods, which is the opposite of "dead", but the guard behind it does nothing there.

### The guard experiments

All runs on `eaa0a1e` + instrumentation, `BT_EXP` read in `new_impl`. "Verify" is the
compile-only corpus with debug assertions; "Real" is `test-stdlib` and BUnit executed.

| Switch | Guard ignored | Scope | Verify | Real (BUnit) | `StateAcc` sites (corpus) |
|---|---|---|---|---|--:|
| `ss` | `has_self_sends` | actor + class (non-value) | clean | not run alone | 1,107 → 1,062 |
| `fw` | `field_writes` | actor + class (non-value) | clean | not run alone | 1,107 → 976 |
| `cf` | `has_cf_mutations` | actor + class (non-value) | clean | not run alone | 1,107 → 999 |
| `cond` | `cond_has_state_effects` | actor + class (non-value) | **fails** `ConditionFamilyNotCarried` | n/a | n/a |
| `vss` | `has_self_sends` | value type | clean | not run alone | 1,107 → 1,018 |
| `vcf` | `has_cf_mutations` | value type | clean | not run alone | 1,107 → 687 |
| `vcw` | `has_conditional_threaded_writes` | value type | clean | not run alone | 1,107 → 1,087 |
| `vnc` | `has_nested_counted_loop_mutation` | value type | clean | not run alone | 1,107 → 1,052 |
| `vfw` | `field_writes` | value type | **fails** `TupleAccWithFamily` | n/a | n/a |
| `ss fw cf vss` | the four cell-scope guards (`vss` is the value-type self-send) | | clean | **10,562/10,562** | not measured |
| `ss fw cf vss vcf vcw vnc` | all seven | | clean | **10,562/10,562** | **1,107 → 264** (actor method 462 → 153, class 262 → 10, value type 382 → 101, closure 1 → 0) |

With all seven lifted, real-package source loops go from 175 `StateAcc` of 281 to **8**
(all `InlineConditionalThreadedWrite`); every package still builds. The 264 residual corpus
sites are: `InlineConditionalThreadedWrite` 59, `NoThreadedLocals` 54, `ControlFlowMutations`
46 (the `else` fallthrough), `ValueTypeContext` 43, `NestedListOpCrossScope` 36,
`ConditionStateEffects` 19, `NotLetrec` 5, `DestructureAsLastExpr` 1, `NonLocalReturn` 1.

## 3. Is `StateAcc` still needed?

**Yes, today. Not for long in actors and class methods; for value types, in a smaller form.**

- It is chosen for 20% of corpus sites and 57% of real-package sites, so it cannot be deleted
  by itself. Its remaining *real* users after the seven guards are lifted are:
  1. a `whileTrue:` condition with state effects (`ConditionStateEffects`);
  2. a value-type loop or fold that carries only `Self` (`NoThreadedLocals`, 54) or writes a
     field (`vfw`);
  3. the inline-conditional write (`InlineConditionalThreadedWrite`, 59), nested list ops (36),
     a destructure as the last expression (1) and `NotLetrec` fold plans (5), none of which
     was tested for removal.
- `ThreadingMode::StateAcc(StateAccFallbackReason::None)` is built by hand in
  `conditionals.rs` and `exception_handling.rs` only inside `#[cfg(test)]` fixtures; the census
  never sees a `StateAcc:None` row. The production constructions outside `plan.rs` are the
  `conditional_arms.rs` arm wrapper (`registered_state_acc_threads`) and the `while_loops.rs`
  condition frame.
- **What deleting it for non-value scopes would remove** (estimate, not measured): the 17
  functions named for `StateAcc` packing (`generate_pack_prefix`, `generate_exit_stateacc`,
  `append_repack_stateacc_doc`, `generate_tuple_extract_suffix_doc`,
  `list_op_needs_stateacc_fallback` and friends) total about 560 lines including tests, about
  350 in production. The map-mode branches in `while_loops.rs`, `counted_loops.rs`,
  `fold_driver.rs` and `emit.rs` are on top of that, probably another 700 to 1,000 lines, but
  most of them stay while value types need them. `NestedStateAccFallbackUnderDirectParams` and
  `ClassMethodDefect::StateAccLoopWithoutLocals` are the verifier errors tied to the mode.
  Counting references, 109 files mention `StateAcc` (1,113 mentions, mostly comments and tests).
- A value type that needs `Self` threaded is outside this audit; merging that with the actor
  lowering needs an ADR (question 6).

## 4. List ops and the fold early-exit

Checked on `6ebaa89` (BT-5997 merged).

- **The stateful fold and the early-exit now share one mechanism, in cell frames only.**
  `fold_driver.rs` wraps the fold lambda in `skip_when_decided` for `anySatisfy:`,
  `allSatisfy:`, `detect:` and `detect:ifNone:` (`FoldOp::decided`), and since #6257 also for
  `takeWhile:` (cell frame, `StillTaking`) and, with an inline `case`, `dropWhile:`
  (`StillDropping`). The gate is a leading `TupleAcc` slot (`ListOpKind::TwoSlot`), the same
  slot the epilogue reads. So the gate slots and the early-stop lowering are already one
  shape.
- **What still differs.** Class and value-type folds still evaluate every element and answer
  a list pair for `partition:` (#6257 says so). The epilogue therefore keeps its own
  `StillTaking`/`StillDropping` `case` (`fold_epilogue.rs`, about 46 lines) and the list-pair
  `partition:` branch (about 8 lines), gated by `in_cell_frame`, in addition to the new guard.
- **Sharing opportunity.** Once class and value-type folds take the same decision as actors
  (an owner decision, as the PR says), the epilogue `case` in `takeWhile:`/`dropWhile:` is
  redundant and `guard_decided` can be driven by one per-op spec (decided value, decided slot,
  skip arm), replacing `decided()` plus the two special arms. Estimate: about 45 lines net, and
  `in_cell_frame` leaves `epilogue`'s signature. That is
  [C6](#candidates). Nothing here changes the `TupleAcc` gate-slot counts or
  `EarlyExitGateSlotMismatch`.
- BT-5997 does not change any of the plan-level counts in this report.

## 5. Dead code found by coverage

Union of: fast tier, corpus tier, `build-stdlib`, `test-stdlib`, BUnit and the seven package
builds. Test modules and `#[cfg(test)]` code are excluded; nested closures are counted with
their function.

- **133 production functions, 2,486 lines, reached by nothing measured** ("dead").
- **194 production functions, 2,807 lines, reached by Rust tests but by no CLI workload**
  ("tests only"); 43 of those (777 lines) are REPL or tooling (`lower_repl_*`,
  `generate_legacy_method_clause`, census, fault injectors) and are `unmeasured`, leaving
  **151 functions, 2,030 lines** of real "tests only".

By file (dead lines / tests-only lines, REPL and tooling excluded):

| File | dead | tests only |
|---|--:|--:|
| `gen_server/methods.rs` | 703 | 475 |
| `dispatch_codegen/self_dispatch.rs` | 448 | 0 |
| `control_flow/conditional_arms.rs` | 316 | 63 |
| `value_type_codegen/conditionals.rs` | 235 | 42 |
| `control_flow/body.rs` | 216 | 122 |
| `statement_kinds.rs` | 155 | 20 |
| `intrinsics/block_calls.rs` | 0 | 143 |
| `threaded_expr.rs` | 2 | 111 |
| `threaded_ir/emit.rs` | 1 | 118 |
| `threaded_prelude.rs` | 81 | 3 |
| `value_type_codegen/body.rs` | 45 | 3 |
| `expr_shape.rs`, `dispatch_codegen/ffi.rs`, `gen_server/dispatch.rs`, `driver.rs`, `threaded_ir/verify.rs` | | 74, 59, 53, 56, 62 |

**What the dead code is.** `lower_body_exprs_with_reply_in_sites` classifies each statement of
an actor method into a `BodyExprKind` and lowers it. `lower_method_definition_body_with_reply`
sends every actor instance method to `lower_cell_actor_method_body` first
(`actor_cell_mode_applies`), so the classifier's mutation arms never run in a real compile:
`lower_reply_field_assignment_control_flow` (128 lines), `lower_reply_early_return` (124),
`lower_reply_self_field_at_put_control_flow` (87), `lower_reply_destructure_assignment_control_flow`
(67), `lower_reply_tier2_value_call` (61), `lower_reply_local_assign_tier2` (47),
`lower_reply_local_assign_self_send` (36), `lower_reply_error_send` (31),
`lower_reply_super_send` (24) and the helpers only they call. The sibling arm lowerings
(`lower_arm_*` 316 lines in `conditional_arms.rs`; `lower_foldl_tier2_value_call`,
`lower_foldl_actor_self_send` and their `_last_expr` helpers in `body.rs`; `statement_kinds.rs`'s
`lower_stmt_self_field_at_put`/`self_clear_field`) are the same shape. The self-dispatch
family (`generate_self_dispatch_call_doc_for` 117 lines, `generate_self_dispatch_error_clause`
78, `generate_sealed_self_dispatch`, `generate_direct_sealed_call`,
`generate_discarding_self_dispatch`, `safe_dispatch_call_doc`) is reachable only from these.
The only measured caller of `lower_body_exprs_with_reply` is the non-cell fallback and the REPL
`generate_legacy_method_clause` (workspace bindings), which is the unmeasured part.

**Coverage gaps, not dead code** (a live caller whose branch never ran; add a test instead of
deleting): `ensure_cleanup_from_cell` and `ensure_cell_refresh_doc` in `control_flow/ensure.rs`
(24 lines; their `ensure:` callers are live), `nlr_throw_stmt` in `nlr.rs` (24),
`generate_late_field_read` (8), `emit_vt_exception_tuple_unwrap_to_var` (26).

**Verifier checks.** Not audited by this method: a `VerifyError` arm is *meant* to be
uncovered (it fires on a bug), so zero coverage of an error construction is not a finding. The
52 `VerifyError` variants and the surviving `Fault`s were not counted for reachability.

## 6. Value types (information only)

`value_type_codegen/` is 6,122 lines (406 of them tests). The loop and fold lowering is
**already shared**: value types go through the same `ThreadingPlan` (`CodeGenContext::ValueType`
in `select_tuple_acc`, `packs_from_fresh_map`), which is why 382 of the 1,107 `StateAcc`
corpus sites are value types. What is **duplicated** is the statement walker and the
conditional lowering:

| Value-type file | Lines | Actor counterpart | Lines |
|---|--:|---|--:|
| `value_type_codegen/body.rs` | 1,454 | `gen_server/methods.rs` + `control_flow/body.rs` | 1,929 + 1,958 |
| `value_type_codegen/conditionals.rs` | 1,461 | `control_flow/conditionals.rs` + `conditional_arms.rs` | 1,557 + 1,126 |
| `value_type_codegen/dispatch.rs`, `open_chains.rs`, `mod.rs` | 1,115 + 615 + 1,071 | `gen_server/dispatch.rs`, `callbacks/*` | not comparable |

`value_type_codegen/conditionals.rs` has 235 lines nothing reaches
(`emit_vt_conditional_case_to_var`, `build_vt_conditional_branch_value_parts`,
`vt_conditional_local_rebinds`); that is [C2](#candidates). Merging the two walkers would need
an ADR and is out of scope.

## Candidates

Lines are production lines that would go, excluding the unit tests that pin them (not counted;
expect the test deletion to be of the same order). Risk is about what a wrong deletion costs.
"Protect" is a test that fails if the deleted code was needed.

| ID | Candidate | Lines | Risk | Test that protects it |
|---|---|--:|---|---|
| C1 | Dead threaded actor-method reply and arm lowering: `lower_reply_*`, `lower_arm_*`, `lower_foldl_*` arms, `lower_stmt_self_field_at_put`/`self_clear_field`, the self-dispatch family, `emit_actor_threaded_*`, `generate_block_value_inline_with_mutations`, and the `BodyExprKind` variants they serve. 1,945 dead + about 940 tests-only | **~2,880** | Medium. The unmeasured REPL `generate_legacy_method_clause` path may still reach part of it; split C1a (dead in every tier) from C1b (tests only). | `stdlib/test/actor_threading_constructs_test.bt`, `mutation_matrix_test.bt`, `bt4367arm_local_grid_test.bt`, the `actor_threading_corpus.bt` fixture, and `just test-repl-protocol` with the compiler-port instrumented (the prerequisite step). A deleted kind that is still produced becomes an unclassified-statement compile error rather than silent miscompilation. |
| C2 | Dead value-type conditional machinery: `emit_vt_conditional_case_to_var`, `build_vt_conditional_branch_value(_parts)`, `vt_conditional_local_rebinds`, `emit_vt_exception_tuple_unwrap_to_var`, `vt_construct_threaded_locals` | **~325** | Medium (live callers in `threaded_expr.rs`; confirm the route is unreachable, not just untested). | `stdlib/test/value_type_mutation_matrix_test.bt`; add one value-type conditional-with-write case per deleted shape first if it is a gap. |
| C3 | Collapse `StateAccFallbackReason` to `None`, `NoThreadedLocals`, `ConditionStateEffects` and a diagnostic label for the census: delete `ValueTypeContext`, `SelfSendInBody`, `NestedListOpCrossScope`, `Tier2ValueCallOnThreaded`, `InlineConditionalThreadedWrite`, `ControlFlowMutations`, `NotLetrec`, `DestructureAsLastExpr`, `NonLocalReturn`, `diagnose_guard_failure` and the `Display` arms | **~95 net** (113 gross) | Low. Write-only labels. Do it after C4, because C4 changes which labels exist. | The seven `determine_fallback_reason` tests in `control_flow/plan/tests.rs` (edited to the three variants); the census histogram script. |
| C4 | Lift the seven guards in cell scope and value types (`ss`, `fw`, `cf`, `vss`, `vcf`, `vcw`, `vnc`). Not a deletion: about 25 lines change, `StateAcc` sites fall from 1,107 to 264 and from 175 to 8 in the packages. | ~25 changed | Medium. Needs the invariant stated per scope kind, a `VerifyError` that fails before the fix and a generated-corpus proof (AGENTS.md rule); the experiments are evidence, not that proof. | `just verify-threaded-ir`, `just test-corpus`, BUnit 10,562; new `VerifyError` plus a generated corpus per scope kind. |
| C5 | Delete `StateAcc` for actor and class scopes after C4 and after the three residual families (inline conditional write, nested list op, destructure). `StateAcc` stays for value types and `ConditionStateEffects`. | ~350 prod, probably 700 to 1,000 more in map-mode branches (estimate) | High. State-threading lowering. | `just test-corpus`, `just core-diff` (set `ci:core-diff`) and the per-family corpora. |
| C6 | Unify the fold early-exit: one per-op spec for `decided()`/`guard_decided`, drop the epilogue `StillTaking`/`StillDropping` `case` and the list-pair `partition:` branch once class and value-type folds match the actors (owner decision needed) | ~45 net | Low once the decision is made. | `MutationMatrixTest` (`testTakeWhileOuterLocalMutation`, `testDropWhileOuterLocalMutation`, `testPartitionOuterLocalMutation`), `fold_acc_shape_agreement.rs`, snapshot `foldl_tuple_acc_actor_codegen`. |
| C7 | Fix the census histogram: `ScopeKind::ClassMethod` covers `threads_no_actor_state()` (class method or actor closure), so every actor loop reports `ClassMethod` and the "Actor" row is empty. Report method kind (instance/closure/class/value/REPL) instead. | ~40 (script plus census) | Low. | A fixture census file with one line per kind checked against the expected table. |
| C8 | Remove or test the other test-only items: `emit_stateacc_fallback_diagnostic` (21), `BindOp::Unpack` (marked test-only in `ir.rs`), `flatten_uses_self_sufficient`, `compute_direct_call_eligible` | ~70 | Low to medium; check each one's use outside the CLI first. | None needed beyond the existing tests that call them. |

Not recommended: the fault injectors (`inject_local_rebind_fault`, `rebuild_relay_at_site_fault`)
are test seams by design; the `ensure`/NLR coverage gaps need tests, not deletion.

## Proposed follow-up issues

Drafts; file them in Linear. Sizes use the `item-size` scale (XS, S, M, L). Order is the order to
do them in; each blocks the next unless noted. Labels for all: `codegen`, `Refactor`.

1. **Measure the REPL path under coverage** (XS, `Research`). Instrument
   `beamtalk-compiler-port` and run `just test-repl-protocol` under `cargo llvm-cov`, so C1 and
   C8 can separate "REPL only" from "dead". *Acceptance:* the 43 `unmeasured` functions in
   this report are each classified; the two project-reload `repl_protocol` failures are
   triaged. *Files:* `Justfile`, a coverage script. *Blocks:* 3, 4.
2. **Fix the ThreadingMode histogram scope mapping** (XS, `Bug`, (C7)). Add method kind to the
   census; make `scripts/ci/threading-mode-histogram.py` print actor, closure, class, value
   and REPL rows; add a fixture test. *Files:* `threaded_ir/census.rs`, `verify.rs`,
   `scripts/ci/threading-mode-histogram.py`. *No dependency.*
3. **Delete the dead threaded actor-reply lowering, part 1: dead in every tier** (M, (C1a)).
   Remove the 1,945 dead lines and the `BodyExprKind` variants that only they serve; move the
   tests that pin them. *Acceptance:* `just ci` green, `just core-diff` empty,
   `just test-corpus` green; no coverage-zero function remains in the listed files.
   *Blocked by:* 1.
4. **Delete the dead threaded actor-reply lowering, part 2: tests only** (M, (C1b)). About 940
   lines reached only by unit tests, including `lower_body_exprs_with_reply` and
   `lower_method_body_with_reply` if the REPL path (issue 1) shows them unused.
   *Blocked by:* 1, 3.
5. **Delete the dead value-type conditional machinery** (S, (C2)). *Blocked by:* none; do with 3.
6. **Lift the cell-scope loop guards** (M, (C4), part 1: `ss`, `fw`, `cf`, `cond` stays).
   State the invariant per scope kind, add a `VerifyError` that fails on the repro first, prove
   it over a generated corpus. *Acceptance:* `StateAcc` sites in actor and class code in the corpus
   fall from 725 to about 165 (measured with all seven guards lifted; this issue lifts four); BUnit and `just test-corpus` green; `ci:corpus` and
   `ci:core-diff` labels set. *Blocked by:* 2 (so the effect is measurable).
   **Done (BT-6013).** `LoopGuards` in `control_flow/plan.rs` states the invariant per scope
   kind; `ClassMethodDefect::StateAccLoopForLiftedGuard` rejects a cell-scope `StateAcc` loop
   labelled `SelfSendInBody`; `cell_loop_guard_lift_corpus` proves it (`Fault::KeepCellLoopGuards`
   puts the old guards back). Actor and class `StateAcc` sites in the corpus: 749 to 262 (actor
   method 481 to 172, actor closure 1 to 0, class method 267 to 90); value types unchanged at
   416. The remaining 36 actor-method `ControlFlowMutations` are not a cf guard: they are
   nested counted loops that `diagnose_guard_failure`'s `else` labels by default.
7. **Lift the value-type loop guards** (M, (C4), part 2: `vss`, `vcf`, `vcw`, `vnc`).
   `vfw` stays. Same acceptance rules as 6. *Blocked by:* 6.
8. **Attack the residual `StateAcc` families** (L, split into one issue per family:
   `InlineConditionalThreadedWrite` 59 corpus / 8 package sites; `NestedListOpCrossScope` 36;
   `DestructureAsLastExpr` and `NotLetrec`). *Blocked by:* 6, 7.
9. **Collapse `StateAccFallbackReason`** (S, (C3)). *Blocked by:* 6, 7 (so the labels are
   final).
10. **Unify the fold early-exit and give class and value-type folds the actor semantics**
    (S, (C6)). Needs an owner decision on class and value-type `takeWhile:`/`dropWhile:`/
    `partition:` (the question #6257 left open); one issue for the decision, one for the code.
    *Blocked by:* the decision; BT-5997 is done.
11. **Delete `StateAcc` for actor and class scopes** (L, (C5)). *Blocked by:* 8.
12. **Tidy the remaining test-only helpers** (XS, (C8)). *Blocked by:* 1.

Separately noted in #6243 and not part of this audit: a `partition:` result's keys print as
`"matching"`/`"nonMatching"` but do not compare equal to those string literals.
