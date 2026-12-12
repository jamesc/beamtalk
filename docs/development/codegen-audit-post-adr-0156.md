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

### 3.1 After families A to E: what is left in actor and class scopes (BT-6019)

Measured on `6042a7e` (BT-6031 to BT-6034 merged) with the census body of
`just verify-threaded-ir` (`build-stdlib`, `test-stdlib` and the stdlib `test` run, census on,
`BEAMTALK_CORE_SNAPSHOT_ONLY=1`): 5,830 distinct `Threaded`/`ConditionalLoop` nodes.

| method kind | `StateAcc` nodes | of |
|---|--:|--:|
| actor method | 40 | 1,891 |
| actor closure | 0 | 381 |
| class method | 6 | 1,387 |
| value type | 153 | 2,171 |

- **A loop is two census nodes** (a `Threaded` node and its `ConditionalLoop` node), so the 46
  actor and class nodes are **23 loops**: 19 actor and 3 class `ConditionStateEffects` loops
  (BT-6035's 19 and 3) and one actor nested counted loop with a tier-2 value call.
- **All 46 are fixtures** under `stdlib/test/fixtures/` (`bt3746stateful_while_actor`,
  `bt4584while_condition_destructure_actor`, `bt4313unary_while_*`, `bt4002while_field_condition_actor`,
  `mutation_corpus_actor`, `self_send_position_counter`, `nested_counted_loop_lift_actor`).
  Hand-written `stdlib/src`, `examples/` and the BUnit tests have none.
- **The seven real packages plus `beamtalk-collections`** (shallow clones of `jamesc/beamtalk-*`,
  `beamtalk build` and `beamtalk test` with the census on, compile only): **0** actor or class
  `StateAcc` nodes, in source and tests. The only `StateAcc` in them is value-type test code:
  symphony 2 nodes (`test/codex/agent_runner_test.bt`) and buccaneer 6 nodes
  (`test/http1/bounded_stream_test.bt`).
- **Value types: 153 nodes**, by reason. Before BT-6019's label fix: `NoThreadedLocals` 54,
  `NestedCountedLoopMutation` 33, `ConditionStateEffects` 32, `Other` 24, `ControlFlowMutations` 10.
  After it (same 153 nodes, the `ValueType context` mask no longer hides a named guard):
  `ConditionStateEffects` 55, `NoThreadedLocals` 54, `NestedCountedLoopMutation` 33,
  `ControlFlowMutations` 10, `Other` 1. The actor and class rows are unchanged in count (40 and 6)
  and now read `ConditionStateEffects` 38 + 6, `NestedLoopIsStateAcc` 1 and
  `Tier2ValueCallOnThreaded` 1 (previously the two actor and three class loop nodes read `Other`).
  They keep every map-mode branch, so none of `generate_pack_prefix`, `generate_exit_stateacc`,
  `append_repack_stateacc_doc` or the `while_loops.rs`, `counted_loops.rs`, `fold_driver.rs` and
  `emit.rs` map branches is actor/class-only. `list_op_needs_stateacc_fallback` was retired in BT-6033.
- **Counting.** The task that opened BT-6019 quoted 85 loops (50 actor method, 35 class method).
  That was not reproduced: this run gives 46 nodes, 23 loops. Two nodes per loop explains the
  23-versus-46 difference but not 85; the run the 85 came from was not identified (the corpus
  tier, `just test-corpus`, was not run for this measurement).

**Decision (owner, BT-6019): do not delete the map-mode code.** An actor or class loop may be
`StateAcc` for two reasons only, and the verifier now says so:

1. `ConditionStateEffects`: a `whileTrue:` condition that writes an outer local. Inherent until
   BT-6035 (deferred).
2. `Tier2ValueCallOnThreaded` (and `NestedLoopIsStateAcc` for the loop that nests it): a threaded
   local assigned from a tier-2 value call or an inlined evaluated block. Liftable by the same
   frame-returns-a-tuple change as BT-6035; not done.

`ClassMethodDefect::StateAccLoopForUnexpectedReason` rejects any other reason in a cell scope
(`ScopeKind::ClassMethod`, which every actor method, actor closure and class method maps to).
Proof: `class_method_rejects_state_acc_loop_for_an_unexpected_reason` (hand-built IR; it failed
with no error before the check) and `cell_scope_state_acc_loops_have_only_the_reasons_that_stay`
(the generated grid of `cell_loop_guard_lift_corpus`, plus the shapes that stay).
The class-method `Other("ValueType context")` mask is fixed: a class loop whose condition writes a
local now reports `ConditionStateEffects`, as an actor loop does.

## 4. List ops and the fold early-exit

Checked on `6ebaa89` (BT-5997 merged).

- **The stateful fold and the early-exit now share one mechanism, in every frame (BT-6008).**
  `fold_driver.rs` wraps the fold lambda in `skip_when_decided` for `anySatisfy:`,
  `allSatisfy:`, `detect:` and `detect:ifNone:` (`FoldOp::decided`), and since #6257 also for
  `takeWhile:` (`StillTaking`) and, with an inline `case`, `dropWhile:`
  (`StillDropping`). The gate is a leading `TupleAcc` slot (`ListOpKind::TwoSlot`), the same
  slot the epilogue reads. So the gate slots and the early-stop lowering are already one
  shape.
- **What differed, and no longer does (BT-6008).** Class and value-type folds used to evaluate
  every element and answer a list pair for `partition:`, gated by `in_cell_frame`. The gate is
  gone: every frame takes the early-exit guard and `beamtalk_list:partition_result/2`. The
  epilogue still keeps its own `StillTaking`/`StillDropping` `case` (`fold_epilogue.rs`, about
  46 lines) in addition to the guard.
- **Sharing opportunity.** Now that class and value-type folds take the same decision as actors
  (BT-6008), the epilogue `case` in `takeWhile:`/`dropWhile:` is
  redundant and `guard_decided` can be driven by one per-op spec (decided value, decided slot,
  skip arm), replacing `decided()` plus the two special arms. Estimate: about 45 lines net
  (`in_cell_frame` already left `epilogue`'s signature in BT-6008). That is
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
| C8 | **Resolved by BT-6016: nothing to delete, all four kept.** `emit_stateacc_fallback_diagnostic` is called by `emit_loop_convention_diagnostic` (the documented `BEAMTALK_CODEGEN_DIAGNOSTICS=1` / `BEAMTALK_WARN_STATEACC=1` loop report; the CLI workloads never set the variable, so they never reached it). `flatten_uses_self_sufficient` is the `uses:` flattening of the self-sufficient path of `generate_module`, which any caller that passes no `AnalysisResult` takes (public API, benches, examples, `write_core_erlang`); deleting it would leave `uses:` unflattened there and change generated code. `compute_direct_call_eligible` is reached by the REPL (Appendix A) through `set_direct_call_eligible_from_hierarchy`; the integration tests `repl_codegen_smoke.rs` (`repl_sealed_stateless_class_method_emits_direct_call`, `repl_non_sealed_class_method_emits_guarded_direct_call`, `repl_beamtalk_class_named_emits_direct_call`) and the repl-protocol cases cover it. `BindOp::Unpack` is `#[cfg(test)]` (absent from release builds) and is the only way to construct the `ThreadingModeUnpackMismatch` check that ADRs 0111/0128/0156 and `debugging.md` cite; deleting it would orphan that verifier variant and weaken a documented invariant, so it stays as a test seam like the fault injectors. | 0 | None. | The tests named above. |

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
   **Done (BT-6015), three of four.** `LoopGuards { value_type }` lifts `vss`, `vcf` and `vcw`;
   `vnc` (nested counted loop) stays because lifting it fails
   `bt2363_nested_counted_loops::test_nested_times_repeat_threads_outer_local`.
   `StateAccLoopForLiftedGuard` now also rejects a value-type `StateAcc` loop labelled
   `SelfSendInBody` or `InlineConditionalThreadedWrite`; `value_type_loop_guard_lift_corpus`
   proves it (`Fault::KeepValueTypeLoopGuards`). Value-type `StateAcc` sites in the corpus:
   425 to 175 (the estimate of about 101 assumed `vnc` as well).
   **Family B done (BT-6032).** The nested counted-loop guard is lifted in a cell scope
   (`LoopGuards::nested_counted_loops_need_state`) unless the inner counted loop is itself
   `StateAcc` (`BodyEffects::nested_counted_loop_is_state_acc`); a value type keeps it. The case has its own
   label, `StateAccFallbackReason::NestedCountedLoopMutation`, so it no longer hides as
   `ControlFlowMutations` (actor) or `Other("ValueType context")` (class);
   `StateAccLoopForLiftedGuard` rejects a cell-scope loop carrying it, and
   `nested_counted_loop_lift_corpus` proves it (`Fault::KeepNestedCountedLoopGuard`). Actor and
   class `StateAcc` sites in the corpus: 298 to 249 (actor method 180 to 151, class method 118
   to 98; the new fixtures add 7 and 3 `StateAcc` loops of their own, which keep the guard because
   the inner loop is itself `StateAcc`).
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
    **Resolved differently (BT-6019).** Not deleted: value types still choose `StateAcc` for 153
    nodes, so the map-mode branches stay (§ 3.1). Actor and class code is `StateAcc` only for
    `ConditionStateEffects` and the tier-2 value call, in fixtures only, and a verifier check
    enforces it.
12. **Tidy the remaining test-only helpers** (XS, (C8)). *Blocked by:* 1.

Separately noted in #6243 and not part of this audit: a `partition:` result's keys print as
`"matching"`/`"nonMatching"` but do not compare equal to those string literals.


## Appendix A. The REPL compile path under coverage (BT-6009)

§ 5 could not see the REPL, because it compiles inside the `beamtalk-compiler-port` process.
This appendix measures that process and re-classifies the `unmeasured` and "dead" functions.

### A.1 Answer

| | Functions | Lines |
|---|--:|--:|
| Production `fn` items in `core_erlang/` reached by no Rust test and no CLI workload ("dead") | 61 | 2,405 |
| ... of which the REPL reaches | **0** | **0** |
| Reached by Rust tests but by no CLI workload ("tests only") | 119 | 2,487 |
| ... of which the REPL reaches | **35** | **656** |
| ... of which nothing reaches except unit tests (REPL included) | 84 | 1,831 |

- **`lower_body_exprs_with_reply`, `lower_body_exprs_with_reply_in_sites`,
  `lower_method_body_with_reply` and `generate_legacy_method_clause`: the REPL does not reach
  any of them.** It served 28,162 requests (7,793 `compile_expression`) and reached none. The
  only non-test caller of `generate_legacy_method_clause` is `generate_dispatch`, which the
  REPL does not run (it is reached by `generate_actor_module` for compiled class files).
- **The REPL reaches none of the dead functions.** Everything in A.4 is safe from the REPL's
  point of view; BT-6011 (dead in every tier) can proceed on this evidence.
- **The REPL does reach 35 tests-only functions (A.3).** BT-6014 must keep them. Two of them are on the § Candidates deletion lists:
  `generate_block_value_inline_with_mutations` (C1: remove from the list) and
  `compute_direct_call_eligible` (C8: removed from the list; see C8).

### A.2 Method, and what went wrong first

Recipe: `just coverage-repl` (`scripts/coverage-repl.sh`). Classification:
`scripts/coverage-fn-classify.py`. The other profiles were rebuilt the way § Method describes
(Rust fast and corpus tiers for `beamtalk-core`, `-codegen`, `-repl` and `-compiler-port`, 8,948
tests; CLI workloads `build-stdlib`, `test-stdlib` (233 tests) and BUnit `test` (10,565 tests)).
Functions are keyed by the first line of their entry region, so generic instantiations merge.

Three things made the first attempts measure almost nothing. Each is handled in the script:

1. **The main REPL node does not use the instrumented port.** `ProcessManager::start` does not set
   `BEAMTALK_COMPILER_PORT_BIN` (only the library-project node does), so the BEAM finds the
   port relative to the workspace, at `target/debug/`: the uninstrumented build. The profile
   then held 34 port requests. With the variable set it holds 28,162. A sanity check in the
   script fails the run below 1,000.
2. **Killed ports lose their profile.** The tests end a node with `SIGKILL`; the instrumented
   port never writes its profile at exit. The script uses continuous mode (`%c` in
   `LLVM_PROFILE_FILE` with `-Cllvm-args=-runtime-counter-relocation`), which keeps the counters in a
   memory-mapped file.
3. **A stale BEAM node fails the suite.** A node left over from an earlier run holds
   `beamtalk_e2e_test@localhost`; every REPL-spawning test then fails with "Timed out waiting for
   BEAM node to report its port". The script refuses to start while one is registered with epmd.

**Limits.** The REPL profile is `just test-repl-protocol` only (14 tests; 36 `repl_protocol`
tests exist, 22 are not `--ignored`). Code that only a REPL user reaches and no case exercises
(for example `wrap_repl_eval_body` needs top-level `^`; the 35 below were reached, so the cases
do cover it) shows as "not reached". For the 84 in A.3 that means *no test or workload reaches
it*, not *no user can*; a deletion there should still check the static callers. The seven
package builds of § Method were not re-run, so "dead" here is "unreached by the tiers and
workloads listed". The audit counted 133 functions (2,486 lines) and 194 (2,807 lines) because it
counted nested closures as functions; this appendix counts source `fn` items, so function
counts differ (61 and 119) and line totals are close (2,405 and 2,487). The audit's list of the
43 `unmeasured` functions was not kept, so A.3 and A.4 classify every function in both sets
instead.

### A.3 Tests-only functions the REPL reaches (keep)

| Function | File:line | Lines |
|---|---|--:|
| `generate_repl_arm_inline` | `control_flow/conditional_arms.rs:108` | 11 |
| `construct_base_state` | `control_flow/conditionals.rs:579` | 10 |
| `control_flow_tuple_to_threaded_value` | `control_flow/conditionals.rs:975` | 15 |
| `continues` | `control_flow/exception_handling.rs:128` | 7 |
| `repl_try_do_tier2_tuple_doc` | `control_flow/exception_handling.rs:823` | 7 |
| `compute_direct_call_eligible` | `driver.rs:813` | 15 |
| `set_direct_call_eligible_from_hierarchy` | `generator/accessors.rs:314` | 7 |
| `set_supervisor_classes_from_hierarchy` | `generator/accessors.rs:326` | 13 |
| `hide_var` | `generator/accessors.rs:570` | 3 |
| `eager` | `generator/context.rs:113` | 13 |
| `bind_inline_block_value_args` | `intrinsics/block_calls.rs:1286` | 21 |
| `generate_block_value_inline_with_mutations` | `intrinsics/block_calls.rs:1320` | 122 |
| `with_source` | `options.rs:152` | 4 |
| `injects_verifier_violation` | `options.rs:195` | 3 |
| `field_write_name_and_span` | `patterns/match_lowering.rs:542` | 9 |
| `wrap_repl_eval_body` | `repl_nlr.rs:83` | 26 |
| `repl_return_statement` | `repl_nlr.rs:120` | 11 |
| `repl_return_token` | `repl_nlr.rs:137` | 18 |
| `build_method_body` | `threaded_ir/build.rs:692` | 12 |
| `with_repl_binding` | `threaded_ir/ir.rs:1425` | 13 |
| `lower_repl_construct_tuple` | `threaded_producers.rs:189` | 80 |
| `repl_cached_bindings_written_by` | `threaded_producers.rs:279` | 5 |
| `repl_frame_bindings_written_by` | `threaded_producers.rs:310` | 5 |
| `holds_repl_map_binding` | `threaded_producers.rs:337` | 4 |
| `repl_seed_restore_doc` | `threaded_producers.rs:415` | 20 |
| `repl_nlr_state_doc` | `threaded_producers.rs:444` | 34 |
| `unseed_repl_params` | `threaded_producers.rs:484` | 26 |
| `repl_producer_cached_bindings` | `threaded_producers.rs:533` | 6 |
| `drop_cached_repl_bindings` | `threaded_producers.rs:546` | 6 |
| `repl_adoption_prelude` | `threaded_producers.rs:583` | 41 |
| `with_repl_arm_rebind_frame` | `threaded_rebind_sites.rs:459` | 10 |
| `registered_state_acc_threads` | `threaded_rebind_sites.rs:474` | 13 |
| `with_repl_arm_producer_sites` | `threaded_rebind_sites.rs:496` | 21 |
| `verified_repl_root_prelude_doc` | `threaded_rebind_sites.rs:865` | 38 |
| `hide` | `variable_context.rs:127` | 7 |

### A.3b Tests-only functions nothing but unit tests reaches

| File | Functions | Lines | Names |
|---|--:|--:|---|
| `blocks.rs` | 1 | 25 | `generate_unrun_writing_block` |
| `class_method_codegen.rs` | 1 | 8 | `class_method_block_param_example` |
| `class_registry.rs` | 1 | 24 | `gate_on_registration_ok` |
| `control_flow/body.rs` | 1 | 122 | `lower_foldl_control_flow_with_mutations` |
| `control_flow/conditional_arms.rs` | 1 | 63 | `lower_arm_control_flow_with_mutations` |
| `control_flow/counted_loops.rs` | 1 | 29 | `generate_repeat` |
| `control_flow/plan.rs` | 1 | 9 | `convention_label` |
| `control_flow/util.rs` | 1 | 10 | `construct_locals_in_place` |
| `dispatch_codegen/ffi.rs` | 1 | 59 | `inline_result_doc` |
| `driver.rs` | 4 | 39 | `generate_module`, `flatten_uses_self_sufficient`, `self_sufficient_package`, `generate` |
| `dropped_assignment_probe.rs` | 3 | 27 | `record`, `recording`, `corpus` |
| `dynamic_site_report.rs` | 6 | 139 | `describe_type`, `describe_provenance`, `describe_routed`, `dynamic_site_description`, `describe_gate`, `describe_supervisor_family` |
| `ensure_nlr_relay.rs` | 1 | 22 | `rebuild_relay_at_site_fault` |
| `erlang_types.rs` | 10 | 38 | `new`, `name`, `from_selector`, `fmt`, `from_beamtalk_ident`, `fresh`, `fmt`, `raw`, `as_atom`, `fmt` |
| `error.rs` | 2 | 13 | `fmt`, `span` |
| `expr_shape.rs` | 1 | 74 | `selector_dispatches_via_self` (line 489, the free fn) |
| `expressions.rs` | 1 | 11 | `class_side_field_write_error` |
| `fault.rs` | 7 | 47 | `bit`, `is_active`, `set`, `with`, `drop`, `record_producer`, `recording_producers` |
| `gen_server/dispatch.rs` | 2 | 96 | `generate_legacy_method_clause`, `build_dispatch_clause` |
| `gen_server/methods.rs` | 8 | 457 | `lower_method_body_with_reply`, `lower_body_exprs_with_reply`, `lower_body_exprs_with_reply_in_sites`, `lower_reply_pure`, `lower_reply_local_assign_control_flow`, `lower_reply_local_assign_pure`, `lower_reply_control_flow_with_mutations`, `local_assign_reply_doc` |
| `generator/accessors.rs` | 1 | 21 | `emit_stateacc_fallback_diagnostic` |
| `generator/body_state.rs` | 1 | 3 | `deref` |
| `generator/version.rs` | 2 | 34 | `push_state_bind`, `bind_tuple_state` |
| `options.rs` | 2 | 8 | `with_codegen_diagnostics`, `with_injected_verifier_violation` |
| `patterns/destructure.rs` | 2 | 17 | `generate_destructure_bindings`, `generate_destructure_bindings_from_var` |
| `primitive_bindings.rs` | 3 | 28 | `len`, `find_selector`, `build_binding_table` |
| `primitives/actor_types.rs` | 1 | 3 | `no_extra` |
| `sequencing.rs` | 1 | 35 | `capture_argument_list_doc` |
| `statement_kinds.rs` | 1 | 8 | `root` |
| `threaded_expr.rs` | 2 | 106 | `emit_actor_threaded_last_stmts`, `emit_actor_threaded_assign_rhs_stmts` |
| `threaded_ir/emit.rs` | 6 | 109 | `fresh_temp_var`, `render_nlr_throw`, `foreign_clause_head`, `foreign_reraise`, `render_ensure_foreign_clause`, `render_ensure_shared_clause` |
| `threaded_ir/ir.rs` | 1 | 28 | `fmt` |
| `threaded_ir/verify.rs` | 1 | 8 | `verify_errors_to_diagnostic` |
| `threaded_prelude.rs` | 1 | 3 | `inline_producer_construct` |
| `threaded_rebind_sites.rs` | 2 | 58 | `is_family_only_fold_value_site`, `inject_local_rebind_fault` |
| `threading_analysis.rs` | 1 | 6 | `block_writes_outer_local` |
| `value_type_codegen/body.rs` | 1 | 3 | `generate_vt_empty_body` |
| `value_type_codegen/conditionals.rs` | 1 | 41 | `generate_vt_exception_construct_open` |

### A.4 Dead functions (the REPL reaches none)

| File | Functions | Lines | Names |
|---|--:|--:|---|
| `actor_state_access.rs` | 1 | 3 | `new` |
| `blocks/tier2_value_calls.rs` | 2 | 26 | `get_inline_block_captured_mutations`, `generate_tier2_value_call_doc` |
| `class_registry.rs` | 1 | 19 | `is_self_error_body` |
| `control_flow/analysis.rs` | 1 | 19 | `emit_self_send_in_loop_diagnostic` |
| `control_flow/body.rs` | 4 | 216 | `lower_foldl_tier2_value_call`, `lower_foldl_actor_self_send`, `lower_self_send_last_expr`, `lower_tier2_value_call_last_expr` |
| `control_flow/conditional_arms.rs` | 5 | 302 | `lower_arm_tier2_value_call`, `lower_arm_destructure_assignment_control_flow`, `lower_arm_destructure_assignment_producer`, `lower_arm_self_field_at_put_control_flow`, `lower_arm_field_assignment_control_flow` |
| `control_flow/ensure.rs` | 2 | 24 | `ensure_cleanup_from_cell`, `ensure_cell_refresh_doc` |
| `control_flow/list_ops/fold_driver.rs` | 1 | 3 | `from` |
| `control_flow/local_assign.rs` | 1 | 14 | `lower_destructure_bind_from_var` |
| `dispatch_codegen/self_dispatch.rs` | 9 | 448 | `generate_self_dispatch_error_clause`, `generate_self_dispatch`, `self_dispatch_result_value`, `generate_self_dispatch_parts`, `generate_discarding_self_dispatch`, `generate_self_dispatch_call_doc_for`, `generate_sealed_self_dispatch`, `generate_direct_sealed_call`, `safe_dispatch_call_doc` |
| `expr_shape.rs` | 1 | 3 | `selector_dispatches_via_self` (line 746; the wrapper method that delegates to the free fn) |
| `expressions.rs` | 1 | 8 | `generate_late_field_read` |
| `gen_server/methods.rs` | 14 | 706 | `thread_send_arguments`, `lower_cf_field_assignment_binds`, `lower_reply_early_return`, `lower_reply_field_assignment_control_flow`, `lower_reply_self_field_at_put_control_flow`, `lower_reply_destructure_assignment_control_flow`, `lower_reply_local_assign_tier2`, `lower_reply_local_assign_self_send`, `lower_reply_super_send`, `lower_reply_error_send`, `lower_reply_tier2_value_call`, `destructure_reply_doc`, `threaded_value_reply_doc`, `emit_tuple_unpack_reply` |
| `nlr.rs` | 1 | 24 | `nlr_throw_stmt` |
| `statement_kinds.rs` | 5 | 167 | `deliver_last_value`, `lower_stmt_dispatching_self_send`, `lower_stmt_field_assignment`, `lower_stmt_self_field_at_put`, `lower_stmt_self_clear_field` |
| `threaded_ir/census.rs` | 3 | 64 | `mode_label`, `record`, `collect` |
| `threaded_prelude.rs` | 3 | 80 | `sequenced_self_dispatch`, `super_send_producer`, `state_var_after_prelude` |
| `value_type_codegen/body.rs` | 2 | 45 | `emit_vt_exception_tuple_unwrap_to_var`, `vt_construct_threaded_locals` |
| `value_type_codegen/conditionals.rs` | 4 | 234 | `emit_vt_conditional_case_to_var`, `build_vt_conditional_branch_value`, `build_vt_conditional_branch_value_parts`, `vt_conditional_local_rebinds` |

### A.5 The two `repl_protocol` failures

Both tests pass on a normal build of this branch's base (`e2e_built_project_source_path_survives_reload_and_sync`
and `e2e_library_project_program_package_and_sync` together: 2 passed in 5 s), and the whole
`--ignored` suite passes (14 of 14) on a normal build and under the coverage build. I could not
reproduce either failure, and found no bug in either. The failures in the audit's run match the
stale-node failure in A.2 item 3 (a node from an earlier run holding the node name); I saw that
cascade on my own first runs, where four REPL-spawning tests failed with the port timeout until the
stale processes were killed. I did not see the two named tests fail that way, so this is the likely
cause, not a confirmed one.
