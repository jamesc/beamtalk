# ADR 0156: A Single Home for Actor State in Compiled Methods

## Status

Implemented (2026-12-11), all phases under epic BT-5945. Accepted (2026-12-09): Option 1 (cell only), with the conditions in
[Owner decisions](#owner-decisions). Option 2 with strict (syntactic) regions was
the recorded fallback had condition C3 failed; see [C3 re-run](#c3-re-run-bt-5947).

Amends [ADR 0137](0137-actor-closures-see-live-state.md) (which chose the current
split) and [ADR 0111](0111-lowered-ir-verifier-for-state-threading.md)
(the verifier whose actor-state rules it retires). The amendment notes landed with
Phase 4 (BT-5951).

## Owner decisions

Decided 2026-12-09, answering [What the owner decides](#what-the-owner-decides):

1. **Per-access cost (Q1, Q2):** accepted. About 1.0x on a real actor call
   (resolution about ±10%), including self-send-heavy work, is acceptable.
2. **`Hybrid` (Q3):** may be lost. It is selected by 4 of 5,764 loops, all in one
   regression fixture, and by none of ten package repos.
3. **`ensure:` (Q4):** accepted. An `ensure:` cleanup sees every write the code
   made, including a raising callee's, whatever the callee's shape (7, 9, 9 in the
   example above). This is the intended new behaviour: it replaces a
   shape-dependent answer with a consistent one, and is listed in the CHANGELOG.
4. **Threshold (Q5):** condition C3 below.
5. **`^` in a loop body (BT-5981, decided 2026-12-10):** changed. A method with a
   `^` in a loop body lowers in cell mode, with no threaded opt-out. Inside such
   a loop, a non-boolean conditional receiver that implements the selector and
   calls the block now runs the arm (its writes land, its `^` leaves the
   method), where the threaded lowering raised `stateful_block_dispatch`. A
   receiver that does not understand the selector raises `does_not_understand`
   in both lowerings. `NonBooleanConditionalReceiverTest` pins the new
   behaviour; it is listed in the CHANGELOG.

Conditions, each a gate in [Implementation](#implementation):

- **C1, exception rule pinned before anything is deleted.** `on:do:` keeps
  today's rollback: the handler continues with the state from before the
  protected block (`OnDoCatch` snapshot and restore). `ensure:` follows decision
  3. Tests that pin both rules (the `on:do:` rollback, the three `ensure:` cases
  above, an error escaping a callback, `^` from inside a protected block) land in
  Phase 0, pass against the threaded code where its behaviour is kept, and gate
  Phases 1 and 2. Every runtime catch site that carries on after an error without
  `protect/1` is listed and given an explicit rule in the same phase.
- **C2, evaluation order pinned.** The order in which a field read is evaluated
  relative to a send in the same expression (erlc argument order) is stated as a
  rule, made explicit by the lowering where it would otherwise depend on erlc,
  and covered by a test in Phase 0.
- **C3, the lower-noise re-run.** `bench_actor_state_home.escript` is re-run on
  quieter (production-like) hardware in Phase 0. If Option 1's real self-send
  cost exceeds 1.05x, implement Option 2 with strict regions instead. C1 and C2
  hold under either option.

## Context

### The problem

An actor's fields have two homes in generated code.

- A method body threads a versioned `State` variable (`State`, `State1`, …)
  through straight-line code, loops and conditionals. A field read is
  `maps:get/2` on the current version; a write binds the next one.
- A closure, a callee that is not a statically resolved self-send, and
  anything else that runs user code reads and writes the process-dictionary
  cell (`beamtalk_actor_state`, ADR 0137).

Any call that may run user code in the actor's process must therefore move the
state between the two homes: store the current `State` to the cell, make the
call, take the cell back into the next `State` version. The compiler calls this
bracket a `SyncedCall` (`threaded_ir/emit.rs`). A missed bracket is not a
crash. It is a stale read, and the build only fails if a verifier rule happens
to catch the shape.

This is the same "runtime reconciliation" shape that ADR 0130 removed for class
variables (ADR 0153 later removed class variables altogether).

### What it costs in the compiler today

Measured on `main` at `09e2474` (2026-12-09).

| Area | Where | Size today |
|---|---|---|
| Bracket classification, `SyncedCall` emission, guarded-operator loop markers, read-source choke point | `core_erlang/synced_call.rs`, `synced_call/probe.rs` | 2,598 + 225 lines |
| Closure cell mode (field read/write through the cell) | `core_erlang/actor_state_access.rs` | 456 lines |
| `ensure:` write-through, exit store | `ensure_write_through` (`generator/mod.rs`, `control_flow/ensure.rs`, `threaded_ir/emit.rs`), `with_exit_store` | scattered |
| Verifier | `threaded_ir/verify.rs` | 65 `VerifyError` variants, 15 of them exist to catch a missed bracket or a stale cell (below) |
| Fault injection | `core_erlang/fault.rs` | 59 `Fault` variants, 13 of them aimed at those 15 |
| Loop modes | `threaded_ir/ir.rs` `ThreadingMode` | 4 (`DirectParams`, `TupleAcc`, `Hybrid`, `StateAcc` with 14 `StateAccFallbackReason`s, 3 of which are about brackets or `^`) |
| Tests that exist only for the bracket rules | `core_erlang/tests/{synced_calls,synced_call_sites_corpus,guarded_op_loops,stale_read_sites,field_write_sites,nlr_closure_call_corpus,hybrid_field_rebind_corpus,hybrid_loop_nlr_corpus,tuple_acc_state_read_corpus,tier2_merge}.rs` | about 4,100 lines |

The bracket rules also accumulate fixes one shape at a time: BT-4121, BT-4179,
BT-4180, BT-4369, BT-4523, BT-4524, BT-4532, BT-4606, BT-4612, BT-4633,
BT-5210 and BT-5291 are all "a call that may run user code was not recognised
as one" or "a read took the wrong home".

### Constraints

- "Gate 1" to "gate 4" are the Phase 0 gates of ADR 0137's design note,
  `docs/development/actor-state-cell.md` §7: (1) a ten-read, three-write
  intrinsic-only method at most 1.05x; (2) a bracketed in-process send at most
  10 ns dearer; (3) a self-send call site unchanged; (4) zero
  `UnbracketedUserCodeSend` over the corpus.
- Method calling convention `dispatch(Selector, Args, Self, State) ->
  {reply, R, NewState}` and the `gen_server` callback contract (`actor-state-cell.md` §5
  table) are not up for change here.
- Value types (`Self` family, immutable) and class methods have no cell and no
  actor `State`. Whatever is decided, they keep threading.
- BT-5913 (typed value carrier) and BT-5922 (retire the either-shape carrier
  sites) are independent of this decision and proceed regardless.
- Generated Core Erlang for actors changes under Options 1 and 2, so the
  byte-identical `core-diff` harness cannot gate them (see
  [Migration](#migration)).

### The questions this ADR must answer

| Question (from BT-5918) | Short answer | Where |
|---|---|---|
| Per-field-access cost of cell-only | Reads ≈ a map lookup. Writes cost one `erlang:put` ≈ 14 ns, plus a tuple. The 13-access gate-1 body 1.4x with live writes (1.6x–2.0x with no-op writes); tight field loops 0.6x–2x depending on GC; self-send 1.7x–1.8x | [Measurements](#measurements) |
| Are `Hybrid` and `TupleAcc` worth their verifier cost | `TupleAcc` yes (1.6x–2.5x faster than `StateAcc` on folds, and it carries locals, which no option touches). `DirectParams` yes (about 10x–40x). `Hybrid` is 15x–18x faster than the alternatives on the one loop shape it serves; measured over 10 package repos and the stdlib test corpus: **0 real loops select it outside one regression fixture** (4 loops) — see [Real code](#real-code) | [Loop modes](#loop-modes) |
| `on:do:`, `ensure:`, NLR under each option | Cell write persists on an exception; threaded state rolls back. Option 1 needs a snapshot and restore at every actor `on:do:` | [Semantics](#semantics-on-do-ensure-and-non-local-return) |
| Value-type `self` and class methods | No cell. They keep threading; the family framework survives all three options | [Class methods and value types](#class-methods-and-value-type-self) |
| Does the REPL bindings map become a fourth family | It already rides the `State` prefix. The prefix cannot be deleted; rename it to a `Bindings` family | [REPL bindings](#repl-bindings) |
| What each option retires | Option 1: 15 `VerifyError`, 13 `Fault`. Option 2: 5 + 3 made structural, 3 `Fault`. BT-5913/5922 retire 3 more under every option | [Deletion inventory](#deletion-inventory) |
| Why did ADR 0137 not choose cell-only | **It did weigh it**: its Alternatives Considered section has "A cell for every field access" (the first draft), rejected at 3.7x–6.9x. The issue's suspicion is wrong; the measurements here show why the figure was that high | [Prior decisions](#did-adr-0137-weigh-cell-only) |
| Migration: staged or one switch | Option 3 staged behind `core-diff`. Option 2 and 1 staged by scope kind behind a temporary flag, gated by the agreement corpora, not by `core-diff` | [Migration](#migration) |

## Options

All three keep the user-visible rule of ADR 0137 unchanged (a block sees the
actor's live fields inside the actor and a creation-time snapshot elsewhere).
Nothing a Beamtalk author writes changes under any option, with one
improvement noted under Option 1.

The running example, in real Beamtalk syntax (verified against
`runtime/perf/self_send_bench/src/ssb_untyped_counter_actor.bt` and
`stdlib/test/actor_closure_cell_test.bt`):

```beamtalk
Actor subclass: Counter
  state: count = 0

  bump =>
    self.count := self.count + 1
    self.count

  tick: n =>
    self.count := 0
    [self.count < n] whileTrue: [self.count := self.count + 1]
    n

  guarded: n =>
    [self.count := self.count + 1. self bump. n / 0] on: Error do: [:e | self.count]
```

### Option 1: Cell only

In an actor instance method a field read is a cell get and a write is a cell
put. No `State` family is threaded in actor instance methods. A call that may
run user code needs no bracket, so the compiler does not need to know which
calls those are.

Generated shape for `bump` (bare Erlang for readability; the compiler emits
Core Erlang through `Document`/`docvec!` leaves):

```erlang
bump(_Args, _Self, _State) ->
    C0 = maps:get(count, element(2, erlang:get('$bt_actor_state'))),
    C1 = add(C0, 1),                          % guarded `+`; slow path sends, no bracket
    {O, M} = erlang:get('$bt_actor_state'),
    erlang:put('$bt_actor_state', {O, maps:put(count, C1, M)}),
    %% each method exit answers the cell: {reply, R, take()}
    {reply, maps:get(count, element(2, erlang:get('$bt_actor_state'))), take()}.
```

This is **not** the lowering actor closures use today. Closure cell mode
(`actor_state_access.rs` `cell_field_read_doc`/`cell_field_write_doc`) calls
`beamtalk_actor_state:get/3` and `put/3`, the API path with its `at_home`
check and creation-time capture, which is what the benchmarks below call
`o1_api` (2.3x–4.5x) and which closures must keep because a block can run away
from home. Option 1 needs a **new inline lowering for method bodies** beside it,
and the 260-cell closure corpus tests the API path, not the inline one. Cell
mode does supply the structure (a field write is an expression with a side
effect, a self-send is an ordinary message), so the work is a second lowering
of the same shape, not a redesign.

Option 1 also changes contracts the status quo relies on, found by review:

- **Method answer and ABI.** Today the generated `handle_cast`
  (`gen_server/callbacks/messages.rs`) uninstalls the cell and commits the
  state the *method answered*; `with_exit_store` merely copies it to the cell.
  Under Option 1 each method exit must answer `take()` (or the wrapper must
  take the cell before it uninstalls). `beamtalk_actor_state:super_send/5`
  raises `actor_state_unreachable` when an away method answers a state other
  than the one it was given (`{reply, _, _Changed}`), `call_foreign/3`,
  `reflect_cell/2` and `adapt/1` read the answer, and `invoke_resolved/6`'s
  direct exit is gated by the `threads_actor_state` meta flag. Each needs
  rework, the flag changes meaning, and `module_abi` must be bumped (as ADR
  0137 did) because old code passing `State` to new code that ignores it reads
  a cell that is behind, silently. The Phase 1 gate must include mixed-mode
  cells (old superclass with new subclass and the reverse).
- **Native methods still answer `NewState`.** `native:` methods are hand-written
  Erlang. `call_foreign/3`'s conflict detection therefore stays.
- **Operand order becomes observable.** Today `self.x` is `maps:get/2` on a
  fixed version, so evaluation order does not matter. Under Option 1 it is
  `erlang:get`, which is impure: in `self f: self.x g: (self incX)` erlc may
  run `incX` first. `operand_order_check.rs` rates `erlang:get` as READS but
  only scans list cells and map literals. The sequencer would have to treat
  every field read as order-sensitive against any sibling that may run code,
  which is the "may run user code" question again (BT-5339 is the precedent for
  `late` fields).
- **No cell, no method.** A compiled method entered with no cell installed
  would fail with `badarg` rather than a structured error. Today a method with
  no bracketed call runs without a cell. Every direct entry into `dispatch/4`
  must install one.

**On the cost axis:** every write pays a pdict put. Reads are cheap. Most
actor methods write a handful of fields.

**On the compiler axis:** the "may this call run user code" classifier
(`classify_send`, `classify_inlined`, `classify_loop`, `classify_binary`,
`no_user_code`) is no longer a *correctness* input for actor-state reads. It is
not deleted outright: `is_no_user_code_send` also feeds late-field definite
assignment (`method_frame.rs` → `late_assigned.rs`), and operand ordering (above)
needs a related question answered. What goes is the largest source of
conventions-only invariants: call-site brackets whose absence is a silent stale
read.

### Option 2: Cell as home, `StateN` as a local cache

The cell is the home. The IR builds a cache: `State` is loaded from the cell at
the start of a straight-line region, threaded locally, stored back before a
call that may run user code and at the region's end, and reloaded after the
call. Call sites do not bracket; the IR builder does, in one place.

```erlang
%% a region with no user-code call: one take, one store
tick_region(N, Self) ->
    S0 = take(),
    S1 = maps:put(count, 0, S0),
    ...                                        % threaded StateN inside the region
    store(Sk),
    N.

%% a call that may run user code splits the region
S3 = ...,
store(S3),                                     % IR-inserted, not call-site-emitted
R  = beamtalk_message_dispatch:send(Recv, 'do:', [Block]),
S4 = take(),
```

Loop-carried state across a call cannot be a threaded parameter (the call
ends the region), so a loop with a user-code call keeps its state in the cell
across iterations and each iteration is a region. A loop with no such call is
one region and can keep today's `Hybrid` shape as its cache.

**On the cost axis:** two models. *Strict regions* (every call that may run
user code ends a region, loop back edges flush) is what `o2` measures below: it
costs 1.0x on straight-line code, 1.4x on a loop that calls out, 2.5x on a
self-send. *Option 2 with `actor-state-cell.md` §2's threaded-self-send exception and the
cache carried across loop back edges* is the status quo's code by construction
(`sq` already stores before a call, takes after it, and threads across the back
edge), so its run-time cost is about 1.0x and its question is only complexity.
The strict model is a pessimistic bound, not a prediction. Keeping the
exception keeps the `State` family and the `{reply, R, NewState}` convention.

**On the compiler axis:** the classifier stays, because the IR builder needs
it to place region boundaries. What goes is the call-site bracketing, the
guarded-operator loop markers, the stateless-loop rules and the Hybrid
bracket checks. The soundness obligation does not change: a call misclassified
as "no user code" is still a stale read.

A variant of Option 2, measured in [Real code](#4-option-2-with-syntactic-cache-regions): **regions bounded syntactically**
(a region ends at every call that is not a known intrinsic, so no classifier
and no `no_user_code` marks, sound by construction) with **static dirty
tracking** (store only if a write happened since the last flush). Gate 1's own
workload (`wide_rw`, intrinsics only) is one region and would stay at 1.0x. It
trades a larger number of region boundaries (more stores, fewer proofs) for
removing the classifier from the correctness path. On the workloads here, where
every iteration writes before the call, dirty tracking saves nothing, so I did
not build a variant to measure; a corpus-wide count of boundaries would decide
it.

### Option 3: Status quo, with the typed carrier and whole-method IR making the invariants structural

Keep two homes. BT-5913 (typed `Lowered`/`ThreadedValue` carrier) and BT-5922
(retire the remaining `Lowered::into_doc` sites; BT-5922 counts about 33, a grep of uses finds 47 on `2d4bb13`, so treat the count as unreliable; it does not affect this decision) delete the carrier-shape
`VerifyError`s. Later steps (typed `Let`/`Seq` in place of
`ThreadedStmt::Statement(Document)`, whole-method IR) make state-mutating
steps structural. The bracket rules stay and get better checkers over time.

**On the cost axis:** zero per-access cost, by construction.

**On the compiler axis:** the bracket machinery stays. Whole-method IR makes
each rule checkable; it does not remove the need for the rule.

## Measurements

### How they were made

Hand-written Erlang in the shape the compiler generates, run in one VM, one
scheduler (`+S 1`), interleaved by rotating the variant order each batch, each
timed call in a fresh process. Nothing was built into the compiler, so there is
no compiler prototype to review.

- `runtime/perf/bench_actor_state_home.escript` (new, kept) generates one
  module per workload and variant from the tables at the top of the script.
  It aborts if any variant ends in a different actor state from `sq`, and
  prints the number of garbage collections inside each timed call. Its
  `prims` mode times the isolated cell primitives. The `sq` access shape (a
  `maps:get` per read, a `maps:put` per write, an `is_number` guard before each
  arithmetic operator) was read off `beamtalk build` output of
  `runtime/perf/self_send_bench`. **`counter` is a simplified model** of
  `SsbUntypedCounterActor loop:`: the compiled loop also allocates a condition
  closure per iteration and unpacks a `{Bool, StateAcc}` tuple with two
  `element/2`, which Option 1 would also avoid and `sq` here does not pay.
- `runtime/perf/bench_loop_modes.escript` (new, kept) times the existing
  hand-written simulations in `runtime/perf/bench_block_threading.erl`
  against each other and against Option 1's cell loop.
- The real compiler output was timed with `runtime/perf/self_send_bench`
  (`beamtalk run SsbMain counters`) and
  `benchmarks/dispatch-overhead/run.sh time 9`.
- Both escripts are in `just test-perf-smoke`.

Host: Intel Xeon @ 2.30 GHz, 4 vCPU shared container, OTP 28, load average
0.2 to 0.9 during the runs. Compiler: `beamtalk 0.8.0-edge+817a925` (the
sysroot's runtime beams were used for `beamtalk_actor_state`). `main` was
`09e2474` when the numbers were taken. An independent re-run on another host
(OTP 28.5) reproduced the `wide_rw` row within a few percent.

Variants:

| Variant | What it is |
|---|---|
| `sq` | Status quo: threaded `State` map; `store`/`take` bracket around each call that may run user code |
| `o1_api` | Option 1, every access through `beamtalk_actor_state:get/2` and `put/3` (the closure path's `get/3` adds a capture argument; the home check is the same) |
| `o1_tag` | Option 1, inline `erlang:get`/`erlang:put` on today's `{Owner, Map}` cell |
| `o1_bare` | Option 1, inline, the cell holds the bare map. The floor for any pdict cell |
| `o2` | Option 2 with **strict regions**: `take()` at region entry, `store()` before a call that may run user code and at region exit, `take()` after, back edges flush, self-sends bracketed |

Workloads (one iteration = one loop turn; the guarded `+` and the
`is_number` guards are identical in every variant):

| Workload | Per iteration |
|---|---|
| `wide_live` | 10 reads and 3 **live** writes (each written field is read back and changes every iteration, so every `maps:put` allocates, as the body of `ssb_field_probe_actor.bt` does); 10-key state. **The gate-1 workload.** |
| `wide_rw` | the same reads, with 3 writes of an *unchanged* value. Such a `maps:put` allocates nothing, so this is the no-allocation bound, not a realistic body. An earlier draft reported it as the headline |
| `wide_big_map` | `wide_rw` on a 50-key state (past the flatmap limit) |
| `read_only` | 10 reads, 1 write |
| `counter` | `[self.count < n] whileTrue: [self.count := self.count + 1]`: 2 reads, 1 write (simplified, above) |
| `ucall` | 2 reads, 2 writes and one call that may run user code (`bench_ucode:send/3`, an external call to `erlang:max/2`) |
| `self_send` | one self-send to a compiled method that bumps a field, a read and a write |

`bench_ucode:send/3` is far cheaper than `beamtalk_message_dispatch:send/3`, so
the relative cost of a bracket in `ucall` is an upper bound. In `self_send` the
Option 1 callee answers `ok` without the exit `take()` that the sketch shows, so
its row is understated by about 5 ns per call.

Every workload is a loop of 100,000 iterations in a fresh process, so none of
them measures "straight-line code" as such; where this ADR says straight-line it
means a loop body with no call in it.

### Headline results

Median ns per iteration, two independent runs (A / B), 31 batches of 100,000
iterations each, in a process started with a **16,000,000-word minimum heap,
which gives zero garbage collections in every timed call** (the GCs column in the
appendix is 0 throughout). The ratio is the mean of the two runs' ratios to
`sq`. The full table with batch min–max, and the 1,000,000-word and
default-heap runs, is in the [appendix](#appendix-raw-numbers).

| Workload | `sq` | `o1_tag` | `o1_bare` | `o1_api` | `o2` (strict regions) |
|---|--:|--:|--:|--:|--:|
| `wide_live` (10R + 3 live W) | 87 / 87 | 124 / 126 (1.44x) | 121 / 121 (1.39x) | 264 / 269 (3.07x) | 86 / 87 (1.00x) |
| `wide_rw` (10R + 3 no-op W) | 70 / 72 | 145 / 141 (2.02x) | 114 / 112 (1.59x) | 325 / 317 (4.54x) | 70 / 70 (0.99x) |
| `wide_big_map` (no-op W, 50 keys) | 83 / 82 | 132 / 128 (1.57x) | 119 / 119 (1.44x) | 344 / 337 (4.12x) | 82 / 83 (1.00x) |
| `read_only` (10R + 1W) | 63 / 64 | 79 / 80 (1.26x) | 80 / 78 (1.25x) | 182 / 184 (2.89x) | 64 / 64 (1.01x) |
| `counter` (2R + 1W, simplified) | 16 / 16 | 33 / 32 (1.99x) | 30 / 29 (1.80x) | 68 / 67 (4.13x) | 18 / 18 (1.09x) |
| `ucall` (call + 2R + 2W) | 56 / 55 | 71 / 67 (1.25x) | 66 / 65 (1.18x) | 128 / 129 (2.33x) | 77 / 76 (1.38x) |
| `self_send` | 40 / 41 | 66 / 82 (1.83x) | 65 / 70 (1.67x) | 113 / 116 (2.84x) | 102 / 102 (2.52x) |

What the table says:

1. **With live writes, an inline cell costs 1.4x on the gate-1 body**
   (`wide_live`: +37 ns for 10 reads and 3 writes), against 1.6x–2.0x when the
   writes are no-ops (`wide_rw`). The no-op rows are not the gate-1 body; the
   difference is what an allocating `maps:put` costs the threaded version that
   the cell version pays too. The runtime API path (`o1_api`) costs 3.1x–4.5x.
   That is the figure that matches ADR 0137's rejection of "a cell for every
   field access" (3.7x–6.9x). The difference between `o1_api` and `o1_tag` is
   the home check (`at_home/1`: pid compare, owner compare). Option 1 is only
   viable with an inline form.
2. **Writes dominate; reads are close to free.** Isolated (`prims` mode, 1M-word
   heap, median of 15, two runs): `beamtalk_actor_state:take()` 5.1 ns,
   `erlang:put/2` 14.6 ns, a get-and-retag of the `{Owner, Map}` cell 14.6 ns–15.0
   ns, `beamtalk_actor_state:store/1` 26.6 ns–27.2 ns. A `read_only` body (10 reads, 1
   write) costs +16 ns; a `wide_live` body (3 writes) +37 ns.
3. **Strict-region Option 2 is free on loops with no call in them (1.0x) and
   costs 1.4x on a loop that calls out every iteration**, because a region needs a
   `take()` at its top and a `store()` at its end that the threaded loop does
   not. This is a pessimistic model: carrying the cache across the back edge,
   as `sq` does, removes the cost.
4. **Strict-region Option 2 makes the self-send 2.5x**, because the model
   brackets the self-send and adds a `take`/`store` inside the callee. Option 1
   makes it 1.7x–1.8x here. Keeping `actor-state-cell.md` §2's threaded self-send (see
   `actor-state-cell.md` §2) returns Option 2 to 1.0x at the price of keeping
   the `State` family. `o2` also uses `beamtalk_actor_state:store/1` (27 ns,
   which reads the owner first) and stores whether or not a write happened.
   Option 1's self-send delta (+26 ns to +42 ns) is two field writes, one in the
   caller and one in the callee, plus the callee's exit `take()`; it is not the
   cost of the call, which needs no bracket and no `State` argument.
5. **The bracket measures about three times what Phase 0 recorded, mostly
   because of the host.** `store/1` + `take()` is 30 ns–31 ns here. The Phase 0
   figure of 7.8 ns to 9.0 ns was a *bare* `erlang:put`/`erlang:get` pair on an
   untagged cell (`pair_cell` in `bench_adr0137_gates.escript`). That same
   bare pair measures 24 ns on this host (`prims` mode) and 14.6 ns on the
   independent reviewer's, so the hosts differ by about 1.6x–3x, and the
   runtime API's extra work over a bare pair (the owner read, the tag) is 6 ns here
   and about 12 ns there. The extra cost sits in process-dictionary
   operations, which are the numerator of every `o1` ratio and absent from
   `sq`'s intrinsic code, so the ratios may **not** carry over: Option 1 may
   look better or worse on the target hardware. Re-run the script there
   before relying on them (commands in the appendix).

### Garbage collection moves the answer by more than the mechanism does

The same loops at the default heap (a fresh process starts at 233 words and
grows):

| Workload | `sq` | `o1_tag` | `o1_bare` | `o1_api` | `o2` (strict regions) |
|---|--:|--:|--:|--:|--:|
| `wide_live` (10R + 3 live W) | 218 / 210 | 138 / 142 (0.65x) | 131 / 136 (0.62x) | 264 / 274 (1.26x) | 110 / 112 (0.52x) |
| `wide_rw` (10R + 3 no-op W) | 71 / 70 | 131 / 135 (1.88x) | 117 / 117 (1.65x) | 305 / 312 (4.35x) | 69 / 69 (0.97x) |
| `wide_big_map` (no-op W, 50 keys) | 82 / 82 | 137 / 135 (1.66x) | 125 / 124 (1.52x) | 303 / 302 (3.68x) | 82 / 83 (1.00x) |
| `read_only` (10R + 1W) | 93 / 92 | 96 / 97 (1.05x) | 82 / 81 (0.89x) | 236 / 240 (2.58x) | 76 / 76 (0.82x) |
| `counter` (2R + 1W, simplified) | 57 / 57 | 37 / 37 (0.65x) | 35 / 34 (0.60x) | 90 / 89 (1.57x) | 58 / 59 (1.03x) |
| `ucall` (call + 2R + 2W) | 66 / 69 | 85 / 88 (1.28x) | 76 / 77 (1.13x) | 146 / 148 (2.18x) | 91 / 95 (1.37x) |
| `self_send` | 55 / 54 | 106 / 91 (1.80x) | 72 / 71 (1.31x) | 124 / 124 (2.28x) | 96 / 96 (1.76x) |

At the default heap the ordering **flips** on the allocating loops: `wide_live`
`sq` is 218 / 210 ns against 138 / 142 for `o1_tag`, `read_only` 93 / 92 against
96 / 97. The GCs column in the appendix shows why this is not the access
mechanism: `sq` collects 75–376 times per call and the cell variants 1,600–11,000
times, yet `sq` is slower. An independent re-run measured `sq`'s young heap
growing to 20,000–33,000 words while the cell variants stayed under 3,000. The
effect is a property of how a fresh process's heap grows under a loop that
threads a map through its arguments, not of how a field is read or written.
`runtime/perf/self_send_bench` shows it in real compiled output:
`actor_counter_loop_untyped` and `actor_counter_loop_typed` compile to the same
`StateAcc` loop (the typed one without the `+` slow path) and measured 20.2–21.6
ns and 61.5–66.9 ns per iteration in six runs, in either order. I did not find
the cause of that gap either.

So the default-heap ratios say nothing about Option 1's mechanism, and the
GC-free table above is the one that does. A long-lived actor has a grown heap
and is closer to the GC-free regime for a loop like this, but no row here is a
long-lived actor: the measurement that decides it is a real, warmed
`gen_server` callback (measured in [Real code](#3-a-real-warmed-actor)). Until then the
honest claim about a tight field loop is "between 0.6x and 2x".

### Loop modes

Existing simulations in `runtime/perf/bench_block_threading.erl`, timed by
`runtime/perf/bench_loop_modes.escript` (21 batches, two runs; the two runs
agree within 12% on every row, most within 5%; the table is run A, 1M-word heap, ns per
iteration, batch min–max in brackets). Default-heap numbers are in the
appendix.

| Loop shape | Mode | ns/iter | vs `StateAcc` |
|---|---|--:|--:|
| counted loop, 1 local | `StateAcc` | 11.8 [11.1–21.2] | 1.00x |
| | `DirectParams` | 1.1 [1.1–1.3] | 0.10x |
| local + 1 field | `StateAcc` (status-quo fallback) | 28.5 [25.0–32.0] | 1.00x |
| | `Hybrid` (fields as loop params) | 1.7 [1.6–1.8] | 0.06x |
| | Option 1: cell get/put + `DirectParams` local, bare cell | 24.6 [23.6–28.6] | 0.86x |
| | Option 1: same, tagged cell | 36.1 [34.2–41.6] | 1.27x |
| `do:` with a local | `StateAcc` | 12.4 [10.8–14.6] | 1.00x |
| | `TupleAcc` | 7.5 [5.9–10.3] | 0.61x |
| `collect:` with a local | `StateAcc` | 37.9 [34.1–62.6] | 1.00x |
| | `TupleAcc` | 19.2 [13.7–22.3] | 0.51x |
| `inject:into:` | `StateAcc` | 12.8 [10.6–19.4] | 1.00x |
| | `TupleAcc` | 5.9 [4.9–8.3] | 0.46x |

- **`DirectParams` and `TupleAcc` carry locals, not actor state.** They belong
  to ADR 0131 and are untouched by all three options; they are worth their
  cost on these numbers.
- **What each mode costs the verifier** (by variant, fault and corpus; the
  benefit column is the table above):

  | Mode | `VerifyError`s | `Fault`s | Corpora and code |
  |---|---|---|---|
  | `DirectParams` | `NestedStateAccFallbackUnderDirectParams`, `ThreadingModeUnpackMismatch` (shared) | none | `plan.rs` selection |
  | `TupleAcc` | `TupleAccWithFamily`, `TupleAccUnpackModeMismatch`, `UnpackShapeMismatch`, `BareAccTargets`, `FoldAccShapeMismatch`, `EarlyExitGateSlotMismatch`, `TupleAccStateReadNotEntryState`, `ThreadingModeUnpackMismatch` | `TupleAccNoEntryCapture`, `TupleAccRepackFromAmbientState`, `ForceStateAccFold`, `BareFoldTupleRepack` | `fold_acc.rs` (304), `tuple_acc_state_read_corpus.rs` (216) |
  | `Hybrid` | `NlrThrowInHybridLoop`, the hybrid half of `UnbracketedGuardedOperator` | `HybridAdmitsNlr` | `hybrid_field_rebind_corpus.rs` (205), `hybrid_loop_nlr_corpus.rs` (199), `checkout_hybrid_loop`, 2 fallback reasons |

  Only `TupleAccStateReadNotEntryState` and `TupleAccNoEntryCapture` of
  `TupleAcc`'s cost is about actor state; the rest is about locals and stays
  under every option.
- **`Hybrid` is the one mode whose value depends on this decision.** For a
  loop that writes one field and one local it is 15x–18x faster than the
  `StateAcc` fallback or Option 1's bare-cell loop, and 21x faster than Option
  1's tagged cell (36.1 against 1.7 ns), the form `super_send/5` needs. Option 1 deletes it. Option
  2 keeps it, as the region cache of a loop with no user-code call.
- **How many real loops select `Hybrid`: measured, see [Real code](#real-code).**
  Zero in ten package repos; four in the stdlib test corpus, all in one
  regression fixture (`bt4121tally_actor.bt`).

### Context for the absolute numbers

From `benchmarks/dispatch-overhead/run.sh time 9` on this host, net of the
bare loop: an actor sync call (`p7`) 1,830 ns, an actor method (`s4`) 1,934
ns, `on: Error do:` with no raise (`e1`) 51 ns, `ensure:` with no raise
(`e2`) 2 ns. A method that writes three fields pays about +35 ns to +40 ns under
Option 1 with live writes (up to +75 ns when the writes are no-ops), about 2% of
the call that runs it. The cost is visible only in
code whose time is the field access: tight field loops, and self-send chains.

## Real code

Everything above is a synthetic loop in a fresh process. This section measures
the real thing, four ways. Host and method are as in
[How they were made](#how-they-were-made); the extra scripts are
`runtime/perf/loop_mode_histogram.py` (with `loop_mode_probe.patch`),
`actor_static_profile.py`, `bench_actor_real.escript`, `lower_actor_state.py` and
the `actor_real_bench/` package.

### 1. Which loop mode the compiler selects for real loops

A temporary probe (`runtime/perf/loop_mode_probe.patch`, **not** shipped: a
five-line `eprintln!` in `ThreadingPlan::threading_mode`, the one place a plan's
mode becomes the IR's) logged the mode of every loop and fold the compiler
lowered while building: `stdlib/src`, the whole BUnit corpus `stdlib/test`
(compiled by `beamtalk test`), and `beamtalk build` of each package below
(a clone of `jamesc/beamtalk-<name>`, `src/` only; dependency files compiled into
a repo's build are dropped). The bootstrap `.btscript` corpus lowers no loop
through this path (0 lines). Counted once per `file:line`.

| Corpus | Loops | Actor: `DirectParams` / `TupleAcc` / **`Hybrid`** / `StateAcc` | Value type: `DirectParams` / `TupleAcc` / `Hybrid` / `StateAcc` |
|---|--:|---|---|
| stdlib (`src` + `test`) | 5,764 | 288 / 1,079 / **4** / 1,176 | 760 / 1,830 / 0 / 627 |
| exdura | 19 | 3 / 0 / **0** / 15 | 0 / 0 / 0 / 1 |
| symphony | 12 | 0 / 0 / **0** / 8 | 0 / 0 / 0 / 4 |
| buccaneer | 30 | 0 / 0 / **0** / 2 | 4 / 9 / 0 / 15 |
| catalina | 9 | 0 / 0 / **0** / 2 | 1 / 2 / 0 / 4 |
| http | 6 | 0 / 0 / **0** / 1 | 0 / 0 / 0 / 5 |
| watcher | 13 | 0 / 0 / **0** / 10 | 3 / 0 / 0 / 0 |
| mint | 13 | 0 / 0 / **0** / 0 | 4 / 1 / 0 / 8 |
| liquid | 23 | 0 / 0 / 0 / 0 | 6 / 2 / 0 / 15 |
| agents, collections | 0 | none | none |

Columns are the probe's `ctx`: `Actor` is an actor instance method; `Value type` is every other context (value classes, class methods).

`StateAccFallbackReason` over all corpora, actor loops: `NoThreadedLocals` 623,
`ControlFlowMutations` 283, `GuardedOperator` 154, `SelfSendInBody` 64,
`NestedListOpCrossScope` 36, `ConditionStateEffects` 24, `Tier2ValueCallOnThreaded`
13, `SyncedUserCodeCall` 11, `NonLocalReturn` 5, `NotLetrec` 1. Value-type loops:
`ValueTypeContext` 518, `SelfSendInBody` 93, `NoThreadedLocals` 54,
`GuardedOperator` 11, `NotLetrec` 3. Per repo, the actor reasons are:
exdura `NoThreadedLocals` 11, `ControlFlowMutations` 2, `GuardedOperator` 1,
`SyncedUserCodeCall` 1; symphony `NoThreadedLocals` 8; watcher `NoThreadedLocals`
10; buccaneer `SelfSendInBody` 1, `NoThreadedLocals` 1; catalina `SyncedUserCodeCall`
1, `SelfSendInBody` 1; http `SelfSendInBody` 1.

**Every `Hybrid` loop in the corpus** (all in one stdlib regression fixture for
BT-4121, which exists to exercise exactly this mode):

| Loop | Mutated fields | Read-only fields | Locals | Would hit the 15x–18x case? |
|---|--:|--:|--:|---|
| `bt4121tally_actor.bt:203` | 1 | 1 | 1 | yes (1 field written + 1 local) |
| `bt4121tally_actor.bt:221` | 1 | 1 | 1 | yes |
| `bt4121tally_actor.bt:242` | 1 | 0 | 1 | yes |
| `bt4121tally_actor.bt:260` | 1 | 0 | 1 | yes |

So `Hybrid` is selected by 4 of 5,764 loops, none in production-shaped code and
none in any of the ten repos. Most real actor loops (`NoThreadedLocals`: nothing
to optimise) already run the `StateAcc` fallback that Option 1 would replace
with a cell loop: for those, Option 1's measured loop cost is 0.86x–1.27x of what
they pay today (the "local + 1 field" rows above), and the compiler does less
work for them. The `DirectParams` loops (288 actor, 760 value) do not touch actor
state and are unchanged under every option.

### 2. Static profile of real actor code

`actor_static_profile.py` (a regex scan, so approximate) over the instance
methods of every class that descends from `Actor`, `src/` only, ten repos:

| Repo | Actor classes | Methods | Reads / method | Writes / method | Self-sends / method | Methods with a write | Methods with a self-send | Methods with a loop |
|---|--:|--:|--:|--:|--:|--:|--:|--:|
| exdura | 10 | 103 | 2.7 | 0.9 | 1.0 | 33% | 55% | 15% |
| symphony | 4 | 62 | 1.8 | 0.4 | 1.4 | 29% | 56% | 19% |
| agents | 2 | 36 | 1.1 | 0.1 | 1.9 | 14% | 72% | 0% |
| http | 4 | 32 | 1.8 | 0.3 | 1.1 | 25% | 53% | 22% |
| buccaneer | 12 | 68 | 0.5 | 0.4 | 1.7 | 28% | 66% | 15% |
| catalina | 6 | 47 | 1.3 | 0.6 | 2.0 | 34% | 64% | 6% |
| watcher | 8 | 77 | 1.8 | 0.7 | 0.9 | 42% | 47% | 27% |
| **All** | | **425** | **1.7** | **0.6** | **1.4** | **31%** | **58%** | **16%** |

(mint, collections and liquid have no actors in `src/`.) The largest method
reads 43 fields (exdura), writes 11, and makes 13 self-sends (symphony). **5%** of
actor methods contain both a loop and a field write, which is the only shape that
could select `Hybrid`; a typical actor method is *1.7 reads, 0.6 writes and 1.4
self-sends*, against the 10 reads and 3 writes of gate 1. Real actor methods are
dominated by sends, not by field access. Reading symphony's `Orchestrator
onCodexEvent:event:` shows why: of its roughly forty operations, two are field
reads, one is a field write, and the rest are dictionary lookups, value-object
`with…:` copies and two self-sends.

### 3. A real, warmed actor

`bench_actor_real.escript` times real compiled actors through the real generated
`handle_call` (decode, `install`/`uninstall` of the cell, `safe_dispatch`,
`notify_state_change`, reply encoding) in a long-lived process, warmed with 20,000
calls first. Variants:

| Variant | What it is |
|---|---|
| `sq` | the compiler's output, unchanged |
| `ctl` | `sq` with only the module and class **renamed** (a control: identical code, so its spread from `sq` is the measurement's noise floor) |
| `o1` | Option 1, hand-lowered from the real `.core` by `lower_actor_state.py` |
| `o2` | Option 2 with syntactic regions (§4), hand-lowered the same way |

**What was hand-lowered, exactly.** `lower_actor_state.py` rewrites the `.core`
text of each module's `dispatch/4` clauses; nothing else (the generated
`handle_call`, `safe_dispatch`, the runtime, the closure cell mode) is changed, and
the variants are compiled by `erlc +from_core`. For `o1`: every `maps:get(K, StateN)`
becomes `maps:get(K, element(2, erlang:get('$bt_actor_state')))`; every
`StateM = maps:put(K, V, StateN)` becomes an `erlang:get` + `erlang:put` of the
re-tagged `{Owner, Map}` cell (the `o1_tag` shape); every `store(..)`/`take()`
bracket is deleted; every method exit answers `take()`. A self-send keeps its
(now dead) `State` argument and unpack. The `__local__*` keys that `StateAcc`
loops use for **locals** stay threaded, because locals are not actor state. For
`o2`: each method entry does `State = take()`; each self-send is bracketed with
`store(StateK)` before and `State = take()` after; a method whose compiled exit
has no store (the compiler only emits one when the method has a bracketed call)
stores its answered state; guarded operators are unchanged, since their slow
path already stores and takes. No whole-compiler change was made. **Not
hand-lowered:** loop back-edge caches, `on:do:` snapshot/restore (Option 1's
snapshot at every actor `on:do:`), `ensure:`, the `super_send`/`call_foreign`/
`adapt` rework, the `module_abi` bump and mixed-mode cells; none of the four
workloads uses them, so their cost is **not** in these numbers. Every variant must
return the same answers and end in the same actor state after 50 calls per
workload, or the run aborts; all four workloads passed.

Workloads (`actor_real_bench/src/`): **gate1** the gate-1 body with live
writes (`rb_gate1.bt`, 4 fields, 12 reads and 3 live writes); **selfsend** a method
calling four small helpers that each read or write a field
(`rb_self_send.bt`); **orch** and **eventstore** *shaped on* symphony's
`Orchestrator onCodexEvent:` (a dictionary-valued field read and written, a
counter, three self-sends) and exdura's `EventStore appendEvents:` (a
dictionary field, a counter, a loop that writes a field and a local), written
as small standalone actors because the real classes need a Linear client, ETS
tables and files. They are **models of the state-access pattern, not the real
classes**; the real classes' time is mostly ETS, file I/O and value-object work
that has no state-home dependence. The hottest real paths of exdura and symphony
were therefore *not* run through the lowered variants; §2 is the evidence about
them.

Median ns per synchronous call from one client, and calls per second at saturation
(several clients on one actor), median of rounds. Run A: `+S 1`, one client, 11
rounds of 30,000 calls, 300 ms saturation. Run B: four schedulers, 9 rounds of
10,000 calls, six concurrent clients, 1,000 ms saturation. The first column
after the name is median / p99 latency, the second is throughput; each is
followed by its ratio to `sq`.

| Workload | Var | A: median / p99 ns | A: vs `sq` | A: calls/s vs `sq` | B: median / p99 ns | B: vs `sq` | B: calls/s vs `sq` |
|---|---|--:|--:|--:|--:|--:|--:|
| gate1 | `sq` | 2,681 / 7,354 | 1.00x | 1.00x | 2,980 / 8,374 | 1.00x | 1.00x |
| | `ctl` | 2,649 / 7,581 | 0.99x | 0.85x | 2,966 / 8,973 | 1.00x | 1.04x |
| | `o1` | 2,775 / 8,782 | 1.04x | 0.95x | 2,979 / 8,297 | 1.00x | 1.00x |
| | `o2` | 2,669 / 9,412 | 1.00x | 0.77x | 2,964 / 8,902 | 1.00x | 1.00x |
| selfsend | `sq` | 3,009 / 9,311 | 1.00x | 1.00x | 3,479 / 12,677 | 1.00x | 1.00x |
| | `ctl` | 2,885 / 9,038 | 0.96x | 1.11x | 3,155 / 10,573 | 0.91x | 1.04x |
| | `o1` | 3,034 / 9,883 | 1.01x | 1.10x | 3,236 / 10,888 | 0.93x | 1.08x |
| | `o2` | 3,385 / 12,103 | 1.13x | 1.11x | 3,424 / 10,296 | 0.98x | 0.99x |
| orch (shaped) | `sq` | 2,972 / 9,974 | 1.00x | 1.00x | 3,182 / 9,663 | 1.00x | 1.00x |
| | `ctl` | 4,469 / 13,371 | 1.50x | 1.03x | 3,570 / 12,452 | 1.12x | 0.94x |
| | `o1` | 2,867 / 9,740 | 0.97x | 1.17x | 3,059 / 10,846 | 0.96x | 1.04x |
| | `o2` | 3,438 / 9,091 | 1.16x | 1.07x | 3,698 / 10,023 | 1.16x | 1.00x |
| eventstore (shaped) | `sq` | 3,731 / 12,130 | 1.00x | 1.00x | 4,009 / 12,308 | 1.00x | 1.00x |
| | `ctl` | 3,902 / 13,254 | 1.05x | 1.03x | 6,474 / 18,488 | 1.62x | 0.98x |
| | `o1` | 3,284 / 12,665 | 0.88x | 1.23x | 5,072 / 14,956 | 1.27x | 1.12x |
| | `o2` | 4,176 / 13,751 | 1.12x | 1.11x | 3,875 / 16,042 | 0.97x | 1.00x |

Minor GCs of the actor process per 1,000 calls (a separate traced pass, so tracing
never perturbs the timed runs; `sq` / `o1` / `o2`): gate1 67 / 125 / 67,
selfsend 231 / 250 / 333, orch 153 / 333 / 500, eventstore 1,000 / 248 / 500
(run A). The cell variants allocate an extra `{Owner, Map}` tuple per write, which
shows as more minor collections on gate1 and orch and did not slow them; the
`eventstore` figures for `sq` are the same threaded-loop heap-growth effect shown
under [Garbage collection moves the answer](#garbage-collection-moves-the-answer-by-more-than-the-mechanism-does).

What this does and does not show:

- **A real call is 2.7 µs–4 µs**, of which the state access is tens of
  nanoseconds. The generated `handle_call` (cell install and uninstall,
  `safe_dispatch`, `notify_state_change`, reply encoding) and the scheduler hop
  dominate. That is the dilution the ADR's "2%–4% of 1.9 µs" estimate predicted,
  and it is now measured.
- **The noise floor is larger than the effect.** `ctl` runs byte-identical code to
  `sq` and still ranges from 0.85x to 1.62x between the two runs; one
  1.5x outlier is a single bad round, not a mechanism. No variant is distinguishable
  from `sq` on latency or throughput at this precision. The honest reading is
  "about 1.0x, with a resolution of roughly ±10%", **not** "proved ≤5%": 11 rounds
  per cell cannot show a 5% difference when the control moves by 10% or more.
  The per-primitive deltas (+37 ns for the gate-1 body, +26 ns–+42 ns for a
  self-send) predict 1%–2% of a 3 µs call, consistent with that.
- **Self-send, as compiled, is not the 40 ns call of the microbenchmark.** In an
  open actor the compiler emits each self-send as `safe_dispatch/3,4` behind a
  `function_exported` check and a per-send `maps:get('__class_mod__')`, with a
  `try`-shaped unpack of the answer. That is several hundred ns, so the cell's
  +26 ns–+42 ns on a self-send is a smaller share than the isolated figure
  suggests, and the strict-region `o2`'s 2.5x on self-sends (isolated) did not
  appear (0.98x–1.13x, within the noise).
- **Not measured:** loops over a field inside an actor method (the `eventstore`
  workload has one, a `StateAcc` loop of three iterations, too short to isolate
  the loop), `on:do:` snapshots, `ensure:`, and a method that does enough work
  for GC growth to matter. The run was on one 4-vCPU shared host.

### 4. Option 2 with syntactic cache regions

In this variant the local `StateN` cache spans only straight-line code containing
**no message send at all**, so the "may this run user code" classifier is not a
correctness input: anything that is a send ends a region, whether or not it can
run user code.

Which operations are sends:

| Operation | Send? | Why |
|---|---|---|
| field read `self.x`, field write | no | `maps:get`/`maps:put` on the cache |
| `+ - * < > =<` etc. **after the `is_number` guard, fast path** | no | a BIF; the fast path is inline |
| the same operator's **slow path** (non-number operand) | yes | it sends; but it is a branch, so the `store`/`take` bracket is inside the slow arm only, exactly where the compiler already emits it. The straight-line fast path keeps its cache |
| the same operator on a receiver typed `Integer`/`Float` | no | no guard, no slow path |
| a self-send | yes | the callee reads the cell |
| any `beamtalk_message_dispatch:send`, a call to a compiled class's method, a block call, `on:do:`, `ensure:` | yes | |
| a call the classifier today marks "no user code" (e.g. a collection primitive) | **yes** | this is what the syntactic rule adds: it costs a `store` + `take` (about 30 ns here, 7.8–9 ns on ADR 0137's host) where today it costs nothing |
| `ifTrue:`/`whileTrue:` and other inlined control flow | no | a loop whose body contains a send is one region per iteration (the back edge flushes) |

Effect on region size, from §2's static counts: 42% of real actor methods have no
self-send and are one region plus whatever sends they contain; the 58% that have
one split into at least two regions (mean 1.4 self-sends per method, so about 2.4
regions). A typical region holds about 1 field read and 0.4 writes. So the cache
amortises almost nothing in real code, and a region boundary is cheap relative to
the sends that cause it. Dirty tracking (store only if a field was written since
the last flush) would save the store on about 69% of methods (those with no write);
it is not in the numbers below.

Measured in §3 as `o2`: **gate1 1.00x / 1.00x**, **selfsend 1.13x / 0.98x**, orch
1.16x / 1.16x, eventstore 1.12x / 0.97x (latency, run A / run B), throughput
0.99x–1.11x. The two shaped actors show 1.16x on the orch workload in both runs
(it has three self-sends per call, each now a `store` + `take` pair and a
callee `take`), which is the one place `o2` differs from `ctl` by more than the
noise in the same direction twice. That is consistent with the isolated
`o2` self-send cost (+60 ns per bracketed self-send) and is the price of the
syntactic rule in self-send-heavy code.

### C3 re-run (BT-5947)

**Result: C3 is not claimed as passed.** Option 1's real self-send latency was
at or under 1.05x of the status quo in every one of five runs (median 0.99x,
worst 1.01x), but the noise floor of the measurement exceeds 5% in its worst
single cells, so by the rule this ADR set for itself ("if the noise floor
exceeds 5%, say so and do not claim a pass") the 1.05x bound is *consistent
with* the data and *not demonstrated* by it. Option 2 is not selected on this
evidence: nothing here refutes Option 1. The decision stays with the owner.

**Method.** `bench_actor_real.escript` (the real, warmed `gen_server`
harness of section 3; `bench_actor_state_home.escript` is the synthetic one) on
the same `actor_real_bench` actors, `beamtalk 0.8.0-edge+c4c0a6f`, OTP 28.
Five independent VM runs, each `ERL_FLAGS="+S 1:1 +sbt db"` under
`taskset -c 2` (one scheduler, bound, on one pinned CPU), 15 rounds per cell,
20,000 timed calls per round, 300 ms saturation with one client, variant order
rotated each round, 20,000 warm-up calls. `ctl` is the control: the compiler's
output renamed, byte-identical code, so its distance from `sq` is the noise.
Raw output: all five runs reproduce with `runtime/perf/actor_real_bench/build.sh`
then the command above (`... 15 20000 300 1 selfsend gate1 orch eventstore`).
**Environment:** a shared 4-vCPU Xeon container (no dedicated runner exists in
this repo's CI for it), load average 0.8 to 1.6 during the runs. This is the
same class of host as the original numbers, not the "production-like" hardware
C3 asked for; the pinning is the only noise reduction applied.

Median over the five runs [min-max] of each run's median-of-15 latency ratio to
`sq` (`sq` absolute median in ns in the second column):

| Workload | `sq` ns | `ctl` | `o1` (Option 1) | `o2` (Option 2) |
|---|--:|---|---|---|
| selfsend | 1,933 | 0.999x [0.955-1.007] | **0.988x [0.903-1.009]** | 1.153x [1.050-1.181] |
| gate1 | 1,741 | 0.994x [0.988-1.003] | 1.021x [1.018-1.027] | 0.978x [0.975-0.981] |
| orch (shaped) | 1,910 | 1.003x [1.002-1.004] | 0.952x [0.951-0.954] | 1.127x [1.119-1.184] |
| eventstore (shaped) | 2,126 | 0.996x [0.938-1.008] | 0.925x [0.876-0.927] | 1.109x [1.065-1.136] |

Throughput at saturation, same form: `ctl` 0.965x-1.068x over all cells; `o1`
selfsend 0.992x [0.916-1.101], gate1 0.976x [0.970-1.013].

**Noise floor, stated plainly.** The control's latency ratio over all 20
cells has standard deviation 1.7%, range 0.938x to 1.008x: 19 of 20 cells are
within 4.5%, and one (eventstore, run 1) is 6.2% off. Its throughput ratio has
standard deviation 2.6% and range 0.965x to 1.068x (6.8%). Per workload the
median of five runs is within 0.6% of 1.00x for `ctl` (latency). So: the
**median-of-five resolution is about 1%**, the **single-run noise floor is up
to 6.2% (latency) and 6.8% (throughput)**. The latter is above 5%, which is why
no pass is claimed. The 5% bound would need a quieter host (a dedicated runner,
or several hundred rounds) to be shown rather than bounded.

What the data does support: Option 1's `o1` latency is at or under 1.05x
of `sq` in all 20 workload-runs (worst 1.027x, gate1; selfsend worst 1.009x).
Its throughput is the weaker evidence: selfsend run 1 was 0.916x (8% fewer
calls per second), just outside the control's 6.8% throughput range, and the other four runs were 0.99x to 1.10x. The isolated self-send
primitive is still 1.75x (section "Headline results"), but through the real
`handle_call` it is diluted to under 2% of a ~1.9 µs call. Option 2
strict regions are the ones that show a cost: 1.05x to 1.18x on the
self-send-bearing workloads (median 1.11x to 1.15x), beyond the control's
latency spread in most runs.

**Inline cell form: tagged `{Owner, Map}`.** `bench_actor_state_home.escript`
(`+S 1:1`, pinned, 31 batches of 100,000, 16,000,000-word heap, 0 GCs):

| Workload | `o1_tag` ns/iter | `o1_bare` ns/iter | bare saves |
|---|--:|--:|--:|
| self_send | 68.5 | 67.5 | 1.0 ns per self-send |
| wide_live (13 accesses) | 134.8 | 129.0 | 5.8 ns per iteration |
| counter (3 accesses) | 34.2 | 30.9 | 3.3 ns per iteration |
| read_only (11 accesses) | 84.6 | 80.7 | 3.9 ns per iteration |

The bare map saves about 0.3 ns to 1 ns per access, 1 ns to 6 ns per call:
at most 0.3% of a 1.9 µs real call, well under the 1.7% control spread, and
unmeasurable end to end. The owner tag is what gives the home check (a closure
running in another process fails loudly instead of reading a stranger's
state), so **the decision is the tagged cell**, as already listed under
"A bare map in the cell". The raw `o1_api` path (3x to 4.5x isolated) stays
rejected for compiled code.

**ThreadingMode histogram.** `just verify-threaded-ir` now ends with
`scripts/ci/threading-mode-histogram.py` over a compile-only pass of
`stdlib/src`, the BUnit corpus and bootstrap-test (a census hook in the
generator, off unless `BEAMTALK_THREADING_MODE_CENSUS` is set; no change to
generated code). It counts each `Threaded`/`ConditionalLoop` node that passes through the generator's `verify_threaded_ir` once (nodes verified only through `verify_threaded_ir_after` or the opaque-gap path are not seen), so its
totals differ slightly from the section 1 probe (which counted loops and folds
at plan time, and ran before BT-5946's fixtures): each node is keyed by file,
line and byte offset. 6,184 nodes; actors `DirectParams` 287, `TupleAcc` 1,057,
**`Hybrid` 4**, `StateAcc` 1,334; non-actor `DirectParams` 775, `TupleAcc` 2,047,
`Hybrid` 0, `StateAcc` 680. `Hybrid` is still the four `bt4121tally_actor.bt`
loops. Actor `StateAcc` reasons: `NoThreadedLocals` 617, `ControlFlowMutations`
288, `ConditionStateEffects` 154, `GuardedOperator` 153, `SelfSendInBody` 58,
`NestedListOpCrossScope` 36, `Tier2ValueCallOnThreaded` 13,
`SyncedUserCodeCall` 9, `NonLocalReturn` 5, `NotLetrec` 1. The script exits
non-zero if the census file holds no nodes.

## Semantics: `on:do:`, `ensure:` and non-local return

The user-visible rule today (`actor-state-cell.md` §5, ADR 0146): an error that escapes a
callback discards its writes; `on:do:` continues with the state from before the
protected block; an `ensure:` cleanup sees every write the method made on a
normal exit or a `^`, and on an error the state at entry plus the protected
body's own lexical writes; a `^` that reaches its method commits the cell.

The mechanical difference between the homes, shown by `semantics()` in
`bench_actor_state_home.escript`:

```
threaded StateN, on:do: continues with entry State: x = 0 (write rolled back)
cell only, no snapshot: handler sees x = 1 (write persists)
cell only + on:do: snapshot/restore: handler sees x = 0 (rolled back)
```

| Concern | Status quo | Option 1 (cell only) | Option 2 (cache over cell) |
|---|---|---|---|
| `on:do:` rollback | The handler continues with the threaded entry `State` version. `OnDoCatch` also stores that version to the cell before the handler runs (`CatchWithoutStateRestore`) | The handler would see the write unless the catch restores. `OnDoCatch` takes a snapshot of the cell at entry (one `get`; maps are immutable so no copy) and restores it on catch (one `put`). `CatchWithoutStateRestore` becomes the *only* rollback mechanism and every actor `on:do:` needs it | As Option 1 at the boundary: store the cache before the protected body, snapshot, restore and reload in the catch arm. The protected body is a region boundary |
| `ensure:` cleanup | Entry stores `State`; every field write inside the protected body writes through (`ensure_write_through`) so the cleanup, which reads the cell, sees them. After an error it sees the entry state plus the body's *lexical* writes. A raising callee's writes are seen only if the callee had bracketed a call before it raised (below) | No write-through, no entry store. The cleanup sees every write, including a callee's that then raised, whatever shape the callee has. The result no longer depends on the callee | Entry store only; the body's own writes reach the cell at the region end. A raising callee's writes are visible if a region boundary (a call) preceded the raise, and not if the raise left a region holding them in its cache: the same dependence on the callee's shape as today, with a different boundary |
| `^` (NLR) | A `^` stores the current `State` to the cell before the `$bt_nlr` throw (`NlrThrowWithoutCellStore`); the boundary answers `commit(Self, State)`; the 4-tuple's `State` slot is not the state of record | A `^` stores nothing: the cell is always current. The boundary answers the cell. The actor 4-tuple's `State` slot is not needed at home, but `commit/2` still answers the carried state away from home (an away `super_send/5`) and closures stay on the API path, so the slot and `ActorNlrCommitBypassesCell` remain | A `^` ends a region, so the IR inserts the store before the throw. Same rule as today but placed by the builder |
| Error escapes a callback | Wrapper returns the pre-call state | Unchanged (the wrapper holds the entry `State`) | Unchanged |
| Closure `^` / `view/2` | Cell at home, capture away | Unchanged | Unchanged |
| `sys:get_state`, `code_change`, `hibernate` | Between callbacks the `gen_server` state is the only copy | Unchanged | Unchanged |

The `ensure:` edge, run on `main` with the installed compiler
(`beamtalk 0.8.0-edge+817a925`). The cleanup prints what it sees, because the
actor's own `seen` field cannot show it: an error that escapes the callback
discards every write, the cleanup's included.

```beamtalk
Actor subclass: Counter
  state: count = 0

  writeThenRaise =>
    self.count := 9
    self error: "boom"

  writeThenRaiseInSend =>
    self.count := 9
    #(1) do: [:x | x foo]

  lexical =>
    [self.count := 7. 1 / 0] ensure: [Transcript showCr: self.count printString]

  viaSelfSend =>
    [self writeThenRaise] ensure: [Transcript showCr: self.count printString]

  viaDoBlock =>
    [self writeThenRaiseInSend] ensure: [Transcript showCr: self.count printString]
```

Calling each through `[c lexical] on: Error do: [:e | e message]` prints
**`7`**, **`0`** and **`9`**. Today the cleanup sees the body's own write (7); it
misses the write of a callee that is a *threaded* self-send (0, the callee held
the write in its locals when it raised); and it sees the write of a callee that
had *bracketed a call* before it raised (9, the bracket stored it). The answer
depends on the callee's shape. Under Option 1 all three print what the code
wrote (7, 9, 9): every write went to the cell when it was made. Under Option 2
with strict regions the second and third print 9 (a `self error:` or a `do:`
call ends the region, which stores first); with the threaded self-send kept, the
second still prints 0. The difference is visible only through something the
cleanup does that leaves the actor (a send, a log line, a `Transcript` line), so
owner question 4 is narrow: it concerns cleanups that observe actor state and
act on it outside the actor.

Option 1 also changes, beyond the `ensure:` edge above (found by review, not
yet audited):

- erlc's argument evaluation order becomes observable for field reads
  (see Option 1, operand order);
- a runtime catcher that carries on after an error without `protect/1` would
  now see a failed callee's partial writes, which threaded state discarded.
  Every non-`on:do:` catch site in the runtime needs listing;
- a method entered with no cell installed fails with `badarg`.
`actor-state-cell.md` §5 documents the present behaviour as a limit ("Writes made by a
callee that then raised are not guaranteed"), not as a feature.

## Class methods and value-type `self`

Neither has a cell, and no option gives them one.

- **Class methods** have no actor `State`. A class has no state of its own
  (ADR 0153), and a class method runs in the caller unless its selector is
  process-bound (ADR 0142). `ScopeKind::ClassMethod` threads locals only;
  `ActorStateInClassMethod` guards that. In an actor's process the cell
  exists, but it is the *caller's* cell, not the class method's.
- **Value types** are immutable data (ADR 0042). A method returns a new value;
  there is no process identity to hang a cell on. They thread the `Self`
  family (`VersionPrefix::SelfVt`): `ConstructFamilyDropped`,
  `FoldFamilyNotCarried`, `family_slots.rs` (410 lines) and
  `value_type_codegen/` all remain.

So Options 1 and 2 delete a *consumer* of the family machinery (the actor
`State`), not the framework. Versioned vars, frames, `ConstructTuple`,
`LocalRebind`, `FoldAccumulator`, the loop plans and most of
`verify.rs` stay. The issue's estimate of "about 17" retired variants is right;
the other 49 `VerifyError`s and 45 `Fault`s are about locals, `Self`, carriers
and fold result lists.

### REPL bindings

The REPL bindings map already rides the `State` prefix. ADR 0131 §2's
`MethodBody (REPL)` row is `Bind { State_{n+1} ← Put("t", <read>) }` into the
bindings map, and `ReplCachedBindingStale` / `ReplReturnWithoutBoundary` are
about it. So Options 1 and 2 cannot delete `VersionPrefix::State`; the REPL
still needs a threaded map family.

Proposed answer, not prototyped: rename the prefix to `Bindings` (REPL only),
keep it in the same walker, and leave `State` as a cell-backed notion in
actor methods. Surface parity (`docs/development/surface-parity.md`) is
unaffected because the REPL's output and variable persistence do not change.
A REPL `Counter` actor's *methods* are compiled like any other; only the
REPL's own input expression uses the bindings family.

## Did ADR 0137 weigh cell-only?

Yes. Its Alternatives Considered section opens with:

> **A cell for every field access.** Best case: one lowering, no sync points,
> one copy of the state, and the `State` family deleted. This was the first
> draft. Why not: 3.7x to 6.9x on a field-heavy body in process, and up to 2x
> end to end, on every actor method whether it uses a block or not.

and `actor-state-cell.md` §7 says "the alternative designs either rejected
those programs or cost more on every field access". The raw data behind
3.7x–6.9x is not in the repository. My `o1_api` row (the runtime API with its
home check) lands at 2.3x–4.5x on the same kind of body, so I believe that
figure came from the API path. The inline forms are 1.25x–2.0x (1.4x on the
live-write gate-1 body).

What has changed since ADR 0137, and why that makes the question fair again:

- ADR 0153 removed class variables, so the cell is now the only such home and
  the ADR 0130 parallel no longer applies.
- The bracket rules grew a verifier, a fault corpus and a series of follow-up
  fixes (BT-4121 … BT-5291, listed in References), which is the maintenance
  cost 0137 accepted as "a missed sync point stays a build failure, never a
  stale read". They are not all one root cause: some are a call not recognised
  as user code (BT-4532, BT-4606, BT-4633, BT-5291), some are mode-selection
  rules (BT-4369, BT-4523), and BT-5210 followed a language change (the ADR 0116
  addendum). `StalePrestore` (BT-4612) cannot fire on shipped code by its own
  doc comment. A dated, root-caused count is a Phase 0 task, not a claim here.
- Closure cell mode (`actor_state_access.rs`) already exists and is tested at
  260 at-home and 6 away generated cells, but through the API path. Option 1
  needs an inline method lowering beside it (see Option 1).

What has not changed: gate 1 of `actor-state-cell.md` §7 ("a method with ten field reads and
three writes, intrinsics only, at most 1.05x today"). Option 1 fails it at
1.4x (live writes) to 2.0x (no-op writes). Accepting Option 1 means explicitly relaxing that gate.

## Deletion inventory

First pass, classified by reading each variant's doc comment in
`threaded_ir/verify.rs`, `fault.rs` and `docs/development/debugging.md`. It is
not the result of a prototype deletion. `/plan-adr` must re-verify each row
before cutting issues; a variant I call "narrowed" or "kept" may turn out to
delete, and the reverse.

### `VerifyError` variants

| Variant | Option 1 | Option 2 | Option 3 |
|---|---|---|---|
| `UnbracketedUserCodeSend` | retired | structural (builder places the boundary; one new rule replaces it) | kept |
| `UnbracketedNlrClosure` | retired | structural | kept |
| `StalePrestore` | retired | structural | kept |
| `UnbracketedGuardedOperator` | retired | retired | kept |
| `StaleStateSeedInBracketedLoop` | retired | retired | kept |
| `FieldWriteInBracketedLoop` | retired | retired | kept |
| `StaleReadInBracketedLoop` | retired | retired | kept |
| `FieldReadFromStateAcc` | retired | kept (Tier 2 closures are unchanged) | kept |
| `SyncedCallOnPrivateScratch` | retired | retired | kept |
| `FieldWriteOnPrivateScratch` | retired | uncertain | kept |
| `NlrThrowInHybridLoop` | retired | kept (Hybrid stays; a `^` there still carries every field written so far) | kept |
| `TupleAccStateReadNotEntryState` | retired | uncertain | kept |
| `FastPathOnUnsplittableBracket` | retired | kept | kept |
| `NlrThrowWithoutCellStore` | retired | kept (placed by builder) | kept |
| `ActorNlrCommitBypassesCell` | kept (`commit/2` still answers the carried state away from home) | kept | kept |
| `EnsureForeignCleanupNotStored` | retired | kept | kept |
| `CatchWithoutStateRestore` | narrowed, now the sole rollback | kept | kept |
| `StaleConstructSeed`, `ConstructFamilyDropped`, `EnsureCleanupLostOnNlr`, `NlrThrowWithoutSlot`, `ActorStateInClassMethod` | narrowed (actor half goes, `Self` and locals half stays) | kept | kept |
| `ConstructCarrierInPlace`, `UnthreadedEvaluatedBlock`, `ConstructLocalsNotRebound` | retired by BT-5913/5922 under every option | same | same |
| `StateEffectEscapesExpression` | candidate (an actor self-send whose `NewState` is dropped: an actor-`State` carrier rule) | kept | kept |
| the other 40 variants (locals, `Self` family, fold result lists, keyed folds, REPL, operand order) | kept | kept | kept (BT-5913 estimates about 5 retire; 3 are named) |

The three BT-5913/5922 variants retire under every option, because the carrier work
proceeds regardless, and are not a saving of this decision. Of them,
`ConstructCarrierInPlace` (an actor fold that hands back the next `State`) and
`UnthreadedEvaluatedBlock` (a raw `{Value, State}` tuple) are rules about the
actor-`State` carrier, so Option 1 would have retired them too.

Totals, excluding those three: Option 1 retires 15 and narrows 6, with 1
candidate. Option 2 retires 5 (`UnbracketedGuardedOperator`,
`StaleStateSeedInBracketedLoop`, `FieldWriteInBracketedLoop`,
`StaleReadInBracketedLoop`, `SyncedCallOnPrivateScratch`), makes 3 structural and
adds at least 1 (`UserCodeCallInCacheRegion`); `TupleAccStateReadNotEntryState` and
`FieldWriteOnPrivateScratch` are uncertain (a region cache still reads an entry
state and a private scratch map can still hold a field). Option 3 retires none
for the state home. Counts: 65 variants = 15 retired + 6 narrowed + 1 candidate
+ 3 carrier + 40 others (the others include `ActorNlrCommitBypassesCell`).

### `Fault` variants (`fault.rs`)

| Option | Retired |
|---|---|
| 1 (13) | `NlrThrowWithoutCellStore`, `RelayForeignOnErrorPath`, `NoBrackets`, `LegacyTier2`, `StaleStateInBracketedLoop`, `StatelessFieldWrites`, `EntryStateReads`, `NlrClosuresUnstored`, `HybridAdmitsNlr`, `PrestoreReadsBeforeOperands`, `ComparisonBracketIgnoresRightOperand`, `TupleAccNoEntryCapture`, `InlinedClassScopeBlind` |
| 2 (3) | `StaleStateInBracketedLoop`, `StatelessFieldWrites`, `EntryStateReads` |
| 3 / all | `EvaluatedBlockNotAProducer` and whichever others BT-5913/5922 list, under every option |
| candidates under 1, not counted | `SuperSendNotAProducer`, `SuperArgsNotPresequenced`, `FoldOperandFamilyOnlyInPlace`, `UnsequencedOperandInPlace`, `PlainArmOpaqueProducers`, `ReceiverPreludeInTuple`, `SeedBeforeScrutinee`: producer rules that exist because an actor `State` is threaded; each needs a per-variant read |

### Loop modes and fallback reasons

| | Option 1 | Option 2 | Option 3 |
|---|---|---|---|
| `ThreadingMode::Hybrid` | deleted | kept as the region cache of a loop with no user-code call | kept |
| `DirectParams`, `TupleAcc`, `StateAcc` | kept (locals) | kept | kept |
| `StateAccFallbackReason` | `GuardedOperator`, `SyncedUserCodeCall`, `NonLocalReturn` retired; `SelfSendInBody` probably | `GuardedOperator`, `NonLocalReturn` retired | kept |

### Files

| File | Option 1 | Option 2 | Option 3 |
|---|---|---|---|
| `synced_call.rs` (2,598) | almost all: classification, `SyncedCall` emission, guarded-op loop markers, read-source choke point, `finish_synced_calls` | classification and `finish_synced_calls` stay; guarded-op loop markers, `note_field_write`, `actor_state_read_source`, `checkout_hybrid_loop` go | kept |
| `synced_call/probe.rs` (225) and its 3 thread-locals, `CELL_STORE_EMITTED` (`emit.rs`), 2 thread-locals in `tests/synced_call_sites_corpus.rs` | deleted | probes stay (they check the builder) | kept |
| `actor_state_access.rs` (456) | kept, grows: closure cell mode becomes method cell mode | kept | kept |
| `threaded_ir/emit.rs`: `SyncedCall`, `ensure_write_through`, `with_exit_store` emission | deleted | `SyncedCall` replaced by builder-placed region edges | kept |
| `control_flow/{loop_mode,plan,while_loops,counted_loops}.rs` | Hybrid selection and bracketed-loop checkout deleted; the rest stays | bracketed-loop checkout deleted | kept |
| `tests/{synced_calls,synced_call_sites_corpus,guarded_op_loops,stale_read_sites,field_write_sites,nlr_closure_call_corpus,hybrid_field_rebind_corpus,hybrid_loop_nlr_corpus,tuple_acc_state_read_corpus,tier2_merge}.rs` (about 4,100 lines) | deleted or reduced to a cell-mode agreement corpus | about half deleted | kept |
| `beamtalk_actor_state.erl` | `note_unwound/1` and the `BEAMTALK_CHECK_NLR_COMMIT` check become unnecessary; `call_foreign/3` conflict detection **stays** (native methods answer `NewState`); `super_send/5`, `reflect_cell/2`, `adapt/1` are reworked; `store/1`'s owner read goes if the tag goes | unchanged | unchanged |

The issue counts nine thread-local probes; counting every `static` inside a
`thread_local!` block gives 13. Six belong to the bracket machinery (three in
`probe.rs`, `CELL_STORE_EMITTED` in `emit.rs`, two in
`tests/synced_call_sites_corpus.rs`) and go under Option 1; the other seven stay: `dropped_assignment_probe.rs`,
`control_flow/analysis.rs`, `reach.rs`, `threading_analysis.rs` and the three in `fault.rs`
concern locals and classification and stay under every option.

## How BT-5913 and BT-5922 fit

BT-5913 (merged: #6180, #6183, `main` at `2d4bb13`) makes `generate_expression` value-only
and routes every threading construct through `threaded_expression`. BT-5922
retires the remaining `Lowered::into_doc` sites and deletes
`ConstructCarrierInPlace`, `UnthreadedEvaluatedBlock` and
`ConstructLocalsNotRebound`. Both state "no change to actor state bracketing
or loop modes", so they are orthogonal to this decision.

| Option | Fit |
|---|---|
| 1 | Compatible, with some of the carrier work becoming unnecessary. A value-only expression type and a typed `ThreadedValue` still serve locals, `Self` and the REPL bindings. The carriers for actor `State` (`{Value, State}` tuples in arms and folds) would not need typing if they are about to go. BT-5913 has merged; BT-5922 should check what actor-`State` carrier shapes remain before it types them |
| 2 | Needed in full. The cache is a `ThreadedValue` family and the region edges are typed IR nodes |
| 3 | The whole of Option 3. BT-5913, BT-5922, the typed `Let`/`Seq` step and whole-method IR are the program |

Recommendation: BT-5913 and BT-5922 proceed regardless; nothing in this ADR
blocks them. If Option 1 is accepted, do not spend effort typing actor-`State`
carriers that Option 1 deletes (the `ThreadedValue` shapes that carry only
`State` and no `Self` or local).

## Recommendation

**Provisional ordering after the real-code measurements: Option 1, if a quieter re-run confirms the self-send number; the syntactic Option 2 is the fallback if it does not; Option 3 only if both lose clearly.** The decision stays the owner's. This is a recommendation, not a decision.

What the [real-code](#real-code) measurements changed:

- **`Hybrid` is rare, so the 15x–18x loss almost never applies.** 4 of 5,764
  loops select it, all in one BT-4121 regression fixture, and none of the ten
  package repos has one. Most real actor loops already run the `StateAcc`
  fallback Option 1 would replace. The cost the previous draft called unmeasured
  is small in practice.
- **Real actor methods are not field-bound.** The average is 1.7 reads, 0.6 writes
  and 1.4 self-sends per method (425 methods, 7 repos); only 5% have both a loop
  and a write. Through a real, warmed `gen_server` a call costs 2.7 µs–4 µs and
  neither Option 1 nor the syntactic Option 2 is distinguishable from the
  status quo at this precision (gate-1 body 1.00x–1.04x, self-send-heavy
  0.93x–1.01x for Option 1, 0.98x–1.13x for Option 2). That is the figure the
  ADR's owner questions were really about.
- **The precision is the open point.** The control (`ctl`, identical code) moves by
  up to 1.5x between runs, so these data support "about 1.0x, within roughly
  ±10%", not "at most 5%". The owner's rule below needs the second number.
  What is needed is a re-run on the target hardware, more rounds, one
  scheduler per role and the actor pinned; `bench_actor_real.escript` takes the
  round count as an argument.

Per option:

- Option 1 removes the cause, not the symptom. The classifier that decides
  "may run user code" is no longer a correctness input for actor state, so a
  new send form, a new primitive or a reflective path cannot produce a stale
  read. 15 `VerifyError`s, 13 faults, the `Hybrid` mode and about 4,100 lines
  of bracket-only tests go, and the closure cell mode that is already tested
  becomes the one lowering. Its measured costs are on the primitives (+37 ns
  for the gate-1 body, +26 ns to +42 ns for a self-send) and are small against a
  real call; its unmeasured costs are the work listed under "Not hand-lowered"
  (ABI bump, `super_send`, `on:do:` snapshots, operand order).
- Option 2 with syntactic regions removes the classifier from its correctness
  path, keeps the `State` family as a cache, and retires fewer variants (5
  against 15, plus 3 faults). Measured, it is 1.00x on the gate-1 body and
  1.0x–1.16x on self-send-heavy code (the orch-shaped actor, 1.16x in both
  runs, is the worst case). It is the option to take if the owner wants gate 1
  (1.05x) to hold *and* no classifier in the correctness path.
- Option 3 costs nothing at run time and carries no migration risk. It is the
  right choice if both of the above lose clearly. The bracket rules then remain
  the largest source of conventions in codegen, with better checkers.

**The owner's proposed decision rule** (recorded as given, not applied here):

1. **Option 1** if a real actor pays at most 5% on self-send-heavy work **and**
   `Hybrid` is rare.
2. **The syntactic Option 2** if it measures near 1.0x.
3. **Option 3** only if both lose clearly.

Where the evidence stands against that rule: `Hybrid` is rare (condition met).
The 5% condition is *not demonstrated*: Option 1 measured 1.01x and 0.93x on the
self-send workload, but the noise floor is about ±10%. The syntactic Option 2
measured 1.13x and 0.98x there, and 1.00x on gate 1. Neither loses clearly, so
Option 3 is not indicated. Rule 1 applies if a lower-noise re-run keeps Option 1
at or under 1.05x; if it does not, rule 2 applies.

Remaining measurements before acceptance:

1. `bench_actor_real.escript` and `bench_actor_state_home.escript` on the
   production hardware with more rounds, because the bracket cost differs by
   about 3x between hosts and the cost sits in the operations Option 1 adds.
2. A loop-heavy actor method in the real gen_server (the `eventstore` workload's
   three-iteration loop is too short to isolate loop cost).
3. The real exdura and symphony classes (not the shaped models) through lowered
   variants, once the hand-lowering handles ETS/closure-heavy methods.

### What the owner decides

1. Is about 1.0x (resolution ±10%) on a real actor call, with the isolated
   primitives at +37 ns for the gate-1 body and 1.4x on that body in a bare
   loop, acceptable? Gate 1 of `actor-state-cell.md` §7 (1.05x) is measured on a
   body that real methods barely resemble (10 reads and 3 writes against 1.7 and
   0.6).
2. Is the self-send cost acceptable? Option 1: +26 ns to +42 ns on the
   isolated 40 ns call, and 0.93x–1.01x of a real self-send-heavy call.
   Syntactic Option 2: 2.5x on the isolated self-send, 0.98x–1.13x on the real one.
3. Is it acceptable to lose `Hybrid`? It is selected by 4 of 5,764 loops, in one
   regression fixture, and by none of ten package repos.
4. Accept that an `ensure:` cleanup that observes actor state and acts on it
   outside the actor (a send, a log line) sees a raising callee's writes
   whatever the callee's shape, where today it sees them only for some shapes?
5. Which rule applies: the one above, or a stricter threshold once the
   lower-noise re-run is in?

## Prior Art

| System | Where a running method's mutable state lives | Lesson |
|---|---|---|
| **Pharo / Squeak** | Instance variables in the object, read and written in place by every method and block | The Smalltalk model is "one home". Beamtalk threads because the BEAM has no mutable object; the cell is the closest runtime analogue |
| **Newspeak** | Instance state behind a slot, blocks close over `self` | Same: one home, blocks and methods see it equally |
| **Erlang `gen_server`** | State is an argument and a return value; a callback that wants to share it with a spawned fun copies it | Option 3's model. It works because Erlang code is explicit about where state goes. Beamtalk's closures are not |
| **Elixir `Agent`** | State inside the process, accessed by a function passed in and run in the agent | One home, accessed through a function |
| **Elixir process dictionary** | Used for per-process context (Logger metadata, `$ancestors`) | OTP and Elixir both use the pdict for process-scoped context; the cost model here (`get` cheap, `put` ≈ 14 ns) is the known one |
| **Pony** | Behaviours run on the actor's own state; fields are plain mutable memory | One home. No equivalent of a cell is needed because there is no immutable-state encoding to reconcile |
| **Akka (Scala)** | Mutable fields on the actor class (classic), or `Behaviors.receive` returning the next behaviour with new state (typed) | Both styles coexist; the typed style is the threaded-state analogue; the stale-capture hazard (closing over mutable fields or `sender()` in a `Future`) belongs to the classic mutable style, which is the analogue of Beamtalk's closures over a live cell |

What carries over: every comparable system has exactly one home for a running
actor's mutable state. Two homes is a Beamtalk-specific consequence of
encoding mutation as immutable maps on the BEAM.

## User Impact

| Persona | Impact |
|---|---|
| **Newcomer** | None under any option. They write `self.count := self.count + 1` and it works. Option 1 removes the class of "my block saw an old value" bugs that the bracket rules guard |
| **Smalltalk developer** | Option 1 matches the Smalltalk model most closely: one home, every access sees the live value. The observable changes are listed under Semantics; the `ensure:` one is towards Smalltalk behaviour |
| **Erlang/Elixir developer** | `sys:get_state/1`, `format_status/1`, hot reload and supervision are unchanged (state is the `gen_server` state between callbacks). The generated Core reads and writes the process dictionary inside a method; OTP treats pdict context as ordinary. `recon` and `observer` are unaffected |
| **Production operator** | Option 1 adds about +35 ns to +70 ns per method that writes three fields. A tight field loop moves between 0.6x and 2x depending on garbage-collection behaviour, which I could not resolve; it needs the `gen_server` measurement. Nothing changes for hot reload (the cell lives only inside a callback) |
| **Tooling developer** | Option 1 shrinks `ThreadedIr`: fewer node kinds, fewer verifier states to explain, no bracket-region diagnostics. Option 2 adds region nodes. The LSP is unaffected: it does not read generated Core |

## Steelman Analysis

### Option 1: Cell only

| Cohort | Strongest argument |
|---|---|
| Newcomer | "My block reads my field. Why would I ever need to know about a copy?" One home means no stale-read bugs to hit and no `actor-state-abroad` caveats inside the actor |
| Smalltalk purist | "A method and a block reading `self.count` should see the same thing, always. Threading a copy through the method body is an implementation leak that the language has been apologising for since ADR 0137" |
| BEAM veteran | "Process dictionary for process-scoped context is idiomatic OTP. The `gen_server` contract is unchanged. I'd rather the compiler be boring" |
| Operator | "The cost is a few tens of nanoseconds on a call that takes two microseconds. I will take 2% for removing a class of silent wrong answers" |
| Language designer | "Every verifier rule that checks a convention is a bug waiting for the case it did not think of. Delete the convention" |

### Option 2: Cell as home, `StateN` as local cache

| Cohort | Strongest argument |
|---|---|
| Newcomer | "I don't care how it works; straight-line code is as fast as before and nothing is slower" |
| Smalltalk purist | "One home (the cell), with a cache, is how every VM treats a hot field: register-allocate between safepoints" |
| BEAM veteran | "State passed as an argument is the BEAM-native idiom. Keep it where it is cheap, and use the pdict only across calls" |
| Operator | "Zero change on straight-line code means zero regression risk on the paths I tuned" |
| Language designer | "A cache with the cell as home is the right abstraction, and the IR is where to build it. Call sites should not carry the invariant" |

### Option 3: Status quo + structural invariants

| Cohort | Strongest argument |
|---|---|
| Newcomer | "I write `self.count := self.count + 1` and it is fast and right. Don't change what works" |
| Smalltalk purist | "I don't care how the compiler moves state, I care that a block sees the field. It does, today, and nothing is slower" |
| BEAM veteran | "Threaded state is the BEAM way, and the generated code is what I would write by hand. A cell write is a hidden side effect I would have to reason about in every method" |
| Operator | "No migration, no behavioural drift, and no new failure classes. A missed bracket is a *build failure* today (gate 4: zero `UnbracketedUserCodeSend` over the corpus), and nothing in this ADR cites a stale read that shipped. Option 1 brings its own silent classes: field-read operand order under erlc, and a partial write seen by a runtime catcher; the ADR says both are not yet audited" |
| Language designer | "Making invariants structural (typed carrier, whole-method IR) is the right fix, and it is the program already underway. The bracket rules become checkable by construction without changing what the code does" |

### Tension points

- Operators and BEAM veterans split: operators weigh the 2%–4% on a method call
  and prefer Option 1 for safety; BEAM veterans weigh the extra `put` in a tight
  loop and prefer threading.
- Language designers split between Option 1 (delete the rule) and Option 3
  (type the rule). Option 3's argument is stronger if whole-method IR lands and
  no shipped stale read can be cited;
  Option 1's is stronger if the rules keep producing fixes (see the root-cause
  caveat in "Did ADR 0137 weigh cell-only?").
- Option 2 has a real case (nothing slower, one place that places boundaries)
  but its measured strict-region model is pessimistic, and its variants are the
  least measured. That, not a weak steelman, is why it is not ranked first.

## Alternatives Considered

### Cell only, via `beamtalk_actor_state:get/put` (the API path)

Rejected on the numbers: 2.3x–4.5x. This is what ADR 0137's "a cell for every
field access" measured. The inline form is the only viable Option 1.

### A bare map in the cell (no owner tag)

The floor for any pdict cell (`o1_bare` against `o1_tag`: 1.39x against 1.44x on
`wide_live`, 1.59x against 2.02x on `wide_rw`, a 2%–20% saving). It drops the owner stamp that tells the host's own state
from another actor's during a nested away `super_send/5`. Left open for the
implementation: the saving is about 15%, and the owner check is what makes
away `super_send` sound.

### Publish on write (#4447)

Keep `State` threaded and publish to the cell on every write. Rejected by ADR
0137 and again here: each lowering that discards a callee's `NewState` leaves
the published copy ahead of the real one.

### A per-class switch

Thread when no block in the class touches `self`, use the cell otherwise.
Rejected by ADR 0137 and still rejected: two lowerings, and whether a class
qualifies changes with superclasses, traits and methods added at run time.

### Make the verifier complete instead

This is Option 3.

## Consequences

### Positive

- (Options 1, 2) Fewer rules held by convention in codegen; Option 1 removes
  the classifier from the correctness path.
- (Option 1) One home for actor state in methods, no call-site-bracket stale-read class (closures keep the API path).
- (Option 1) `ensure:` after an error sees a raising callee's writes.
- (Option 3) No run-time change, no migration risk.

### Negative

- (Option 1) Gate 1 (1.05x) and gate 3 (unchanged self-send call site) of
  ADR 0137 fail: writes cost ≈ 15 ns each, self-sends +26 ns to +42 ns, tight
  field loops move by a factor of up to 2 either way depending on GC.
- (Option 1) `Hybrid` goes: 15x–18x on one loop shape, 4 of 5,764 real loops, none in ten package repos.
- (Option 1) New inline lowering beside closure cell mode; method answer convention, `super_send/5` and `module_abi` change; field-read operand order needs a sequencing rule.
- (Option 1, 2) Not byte-identical to today's Core Erlang, so the `core-diff`
  harness cannot gate the change. The agreement corpora do.
- (Option 2) Keeps the classifier and loses the threaded-self-send exception.
- (Option 3) The bracket rules remain the largest convention-held invariant set
  in codegen, with a verifier that must keep chasing new shapes.

### Neutral

- Value types, class methods and the REPL bindings thread under every option.
- BT-5913 and BT-5922 proceed under every option.
- The module ABI marker (`module_abi`, ADR 0153) must be bumped by Option 1,
  and by Option 2 if the callee convention changes: mixed old and new code
  would read a stale cell silently.

## Implementation

None under this issue. After acceptance, `/plan-adr` cuts the epic. The
proposed phases for Option 1 (Option 2 shares 0 and 1):

| Phase | Content | Gate |
|---|---|---|
| 0 | `ThreadingMode` histogram in `just verify-threaded-ir`; re-run `bench_actor_state_home.escript` on production hardware (C3); decide inline cell form (tagged or bare); land the C1 exception-rule tests and runtime catch-site list, and the C2 evaluation-order rule and test | C3 within 1.05x (else Option 2); C1 and C2 tests merged |
| 1 | Temporary compile flag: actor instance method bodies lower in cell mode. Add `OnDoCatch` snapshot/restore for every actor `on:do:`. Whole corpus compiles under both settings | Stdlib BUnit, REPL protocol, generated actor-closure corpus (260 + 6 cells) and `just verify-threaded-ir` agree under both |
| 2 | Flip the default; delete `SyncedCall`, the bracket classification (keep `is_no_user_code_send` for late-field assignment) and the bracket-only `VerifyError`s with their `Fault`s and corpora, in the order of the tables above | `just ci`, `just test-corpus` |
| 3 | Delete `Hybrid` and `BEAMTALK_CHECK_NLR_COMMIT`; rework `super_send/5`, `reflect_cell/2`, `adapt/1`; bump `module_abi`; change the meaning of the `threads_actor_state` flag | `just ci`, mixed-mode (old superclass/new subclass and reverse) cells |
| 4 | Rename the REPL prefix to `Bindings`; update `docs/development/actor-state-cell.md`, `docs/agents/expanded.md` § State-Threading Codegen, `docs/development/debugging.md`, ADR 0137 and ADR 0111 amendment notes | Docs |

## Implementation Tracking

**Epic:** BT-5945

| Issue | Phase | Gate |
|---|---|---|
| BT-5946 | 0a: pin exception and evaluation-order rules (C1, C2) | tests merged |
| BT-5947 | 0b: `ThreadingMode` histogram, lower-noise re-run, inline cell form (C3) | C3 at or under 1.05x, else Option 2 |
| BT-5948 | 1: cell-mode compile flag, `OnDoCatch` snapshot/restore, agreement oracle | blocked by BT-5946, BT-5947 |
| BT-5949 | 2: flip default, delete bracket machinery | blocked by BT-5948 |
| BT-5950 | 3: delete `Hybrid`, rework `super_send/5` and friends, bump `module_abi` | blocked by BT-5949 |
| BT-5951 | 4: docs, CHANGELOG, ADR 0137/0111 amendment notes | blocked by BT-5950 |

BT-5919 and BT-5922 proceed independently: local, `Self` and REPL-binding threading stays. BT-5922 skips carriers that hold actor `State` only.

## Migration

- **Option 3** is staged behind `core-diff:enforce`; that is the existing
  BT-5913 and BT-5922 plan.
- **Options 1 and 2** cannot be byte-identical (an actor field read becomes a
  `get` where it was a `maps:get` on a version). The agreement oracle used for
  ADR 0137 Phase 2b (compile everything with the flag on and off, run it, compare
  every answer) is the gate. ADR 0137's rejection of a *per-class* switch does
  not apply to a temporary compile-wide flag, which exists only until Phase 2.
- Staging by scope kind is possible: straight-line method bodies first, then
  conditionals, then loops. Each stage keeps the bracket rules for the scopes
  not yet moved. The cost is that the verifier has to know which scopes are
  in which mode for the duration.

## References

- Related issues: BT-5918 (this), BT-5913, BT-5922, BT-5919, BT-5903 (epic),
  BT-4121, BT-4179, BT-4180, BT-4369, BT-4523, BT-4524, BT-4532, BT-4606,
  BT-4633, BT-5291 (bracket-rule fixes of differing root cause; BT-5210 and
  BT-4612 are discussed in the text)
- Related ADRs: [0111](0111-lowered-ir-verifier-for-state-threading.md),
  [0118](0118-expression-level-state-threading-preludes.md), [0130](0130-class-variables-live-in-the-class-process.md),
  [0131](0131-outer-local-rebinds-as-threaded-value-preludes.md),
  [0137](0137-actor-closures-see-live-state.md),
  [0142](0142-class-process-owns-only-class-state.md),
  [0146](0146-non-local-return-through-ensure.md),
  [0153](0153-remove-class-variables.md)
- Documentation: `docs/development/actor-state-cell.md`,
  `docs/agents/expanded.md` § State-Threading Codegen,
  `docs/development/debugging.md` § ThreadedIr verifier
- Code: `crates/beamtalk-codegen/src/core_erlang/{synced_call.rs,
  actor_state_access.rs,fault.rs,threaded_ir/{ir,emit,verify}.rs,
  control_flow/plan.rs}`, `runtime/apps/beamtalk_runtime/src/beamtalk_actor_state.erl`
- Benchmarks: `runtime/perf/bench_actor_state_home.escript`,
  `runtime/perf/bench_loop_modes.escript`,
  `runtime/perf/bench_block_threading.erl`,
  `runtime/perf/self_send_bench`, `benchmarks/dispatch-overhead`

## Appendix: raw numbers

Reproduce:

```bash
# per-access cost (needs the runtime ebin; `beamtalk --print-sysroot` has it)
E="$(beamtalk --print-sysroot)/lib/beamtalk/lib/beamtalk_runtime/ebin"
ERL_FLAGS="+S 1" escript runtime/perf/bench_actor_state_home.escript "$E" 31 100000 16000000  # zero GCs
ERL_FLAGS="+S 1" escript runtime/perf/bench_actor_state_home.escript "$E" 31 100000 1000000   # 1-8 GCs
ERL_FLAGS="+S 1" escript runtime/perf/bench_actor_state_home.escript "$E" 31 100000           # default heap
ERL_FLAGS="+S 1" escript runtime/perf/bench_actor_state_home.escript "$E" prims

# loop modes
erlc -I runtime/apps -o "$TMPDIR" runtime/perf/bench_block_threading.erl
ERL_FLAGS="+S 1" escript runtime/perf/bench_loop_modes.escript "$TMPDIR" 21 1000000

# real compiled output
(cp -R runtime/perf/self_send_bench /tmp/b && cd /tmp/b && beamtalk run SsbMain counters)
benchmarks/dispatch-overhead/run.sh time 9 p7 s4 e1 e2
```

Run A and run B were made back to back on the same host. Each row is the
median of 31 batches of 100,000 iterations; brackets are the batch minimum
and maximum. Run with `ERL_FLAGS="+S 1"`.

**min_heap_size = 16,000,000 words (zero garbage collections in every timed call).** Median ns per iteration, run A / run B, with run A's batch min–max in brackets; GCs is the median number of garbage collections inside one timed call (run A / run B).

| workload | variant | run A median [min–max] | run B median [min–max] | ratio to `sq` (A, B) | GCs |
|---|---|--:|--:|--:|--:|
| wide_live | `sq` | 86.9 [83.0–96.3] | 86.7 [83.8–94.2] | 1.00, 1.00 | 0 / 0 |
| wide_live | `o1_tag` | 123.9 [117.2–144.9] | 126.2 [121.4–146.8] | 1.43, 1.46 | 0 / 0 |
| wide_live | `o1_bare` | 120.8 [114.5–135.3] | 121.3 [116.7–157.9] | 1.39, 1.40 | 0 / 0 |
| wide_live | `o1_api` | 263.9 [245.1–370.9] | 268.8 [256.7–355.3] | 3.04, 3.10 | 0 / 0 |
| wide_live | `o2` | 86.3 [82.9–91.4] | 86.9 [83.3–99.6] | 0.99, 1.00 | 0 / 0 |
| wide_rw | `sq` | 70.1 [68.1–82.6] | 71.5 [68.3–76.0] | 1.00, 1.00 | 0 / 0 |
| wide_rw | `o1_tag` | 144.8 [124.5–161.2] | 140.8 [123.6–159.2] | 2.07, 1.97 | 0 / 0 |
| wide_rw | `o1_bare` | 113.8 [106.3–125.1] | 111.9 [103.0–128.6] | 1.62, 1.57 | 0 / 0 |
| wide_rw | `o1_api` | 325.1 [306.5–353.6] | 317.1 [287.6–354.3] | 4.64, 4.43 | 0 / 0 |
| wide_rw | `o2` | 70.1 [68.4–71.6] | 69.8 [65.6–75.7] | 1.00, 0.98 | 0 / 0 |
| wide_big_map | `sq` | 83.1 [78.7–126.8] | 82.1 [77.8–87.2] | 1.00, 1.00 | 0 / 0 |
| wide_big_map | `o1_tag` | 131.6 [120.7–181.4] | 128.0 [119.2–208.4] | 1.58, 1.56 | 0 / 0 |
| wide_big_map | `o1_bare` | 118.8 [112.0–182.9] | 119.3 [113.0–176.1] | 1.43, 1.45 | 0 / 0 |
| wide_big_map | `o1_api` | 343.8 [325.4–446.7] | 336.9 [303.9–479.6] | 4.14, 4.10 | 0 / 0 |
| wide_big_map | `o2` | 81.7 [77.1–101.4] | 82.9 [77.4–134.2] | 0.98, 1.01 | 0 / 0 |
| read_only | `sq` | 63.0 [60.0–69.4] | 63.5 [61.7–73.6] | 1.00, 1.00 | 0 / 0 |
| read_only | `o1_tag` | 78.6 [75.0–86.0] | 80.2 [76.3–91.9] | 1.25, 1.26 | 0 / 0 |
| read_only | `o1_bare` | 80.4 [75.2–83.5] | 77.5 [74.3–96.7] | 1.28, 1.22 | 0 / 0 |
| read_only | `o1_api` | 181.6 [173.3–200.2] | 183.9 [170.9–250.4] | 2.88, 2.90 | 0 / 0 |
| read_only | `o2` | 63.9 [60.5–65.8] | 63.8 [60.6–77.3] | 1.01, 1.00 | 0 / 0 |
| counter | `sq` | 16.4 [16.0–48.9] | 16.3 [15.6–48.0] | 1.00, 1.00 | 0 / 0 |
| counter | `o1_tag` | 32.7 [31.8–41.2] | 32.5 [31.2–37.8] | 1.99, 1.99 | 0 / 0 |
| counter | `o1_bare` | 29.5 [28.6–32.4] | 29.4 [28.3–31.6] | 1.80, 1.80 | 0 / 0 |
| counter | `o1_api` | 67.7 [66.2–109.3] | 67.4 [65.7–108.2] | 4.13, 4.13 | 0 / 0 |
| counter | `o2` | 17.8 [17.0–19.1] | 18.0 [17.2–18.8] | 1.09, 1.10 | 0 / 0 |
| ucall | `sq` | 55.5 [53.2–99.9] | 55.0 [52.5–62.7] | 1.00, 1.00 | 0 / 0 |
| ucall | `o1_tag` | 70.9 [68.1–123.7] | 67.4 [64.4–78.2] | 1.28, 1.23 | 0 / 0 |
| ucall | `o1_bare` | 65.7 [62.6–114.7] | 64.7 [61.1–75.2] | 1.18, 1.18 | 0 / 0 |
| ucall | `o1_api` | 127.9 [121.5–202.0] | 129.2 [120.7–145.6] | 2.30, 2.35 | 0 / 0 |
| ucall | `o2` | 77.2 [73.4–135.1] | 75.6 [72.2–81.6] | 1.39, 1.37 | 0 / 0 |
| self_send | `sq` | 39.8 [38.4–119.1] | 41.1 [37.8–60.1] | 1.00, 1.00 | 0 / 0 |
| self_send | `o1_tag` | 65.7 [63.6–74.5] | 82.2 [77.1–118.0] | 1.65, 2.00 | 0 / 0 |
| self_send | `o1_bare` | 64.8 [63.1–72.7] | 70.2 [61.0–104.6] | 1.63, 1.71 | 0 / 0 |
| self_send | `o1_api` | 113.4 [111.6–166.7] | 116.0 [107.9–164.7] | 2.85, 2.82 | 0 / 0 |
| self_send | `o2` | 102.3 [98.6–113.1] | 101.5 [93.0–151.3] | 2.57, 2.47 | 0 / 0 |

**min_heap_size = 1,000,000 words (1 to 8 collections per call).** Median ns per iteration, run A / run B, with run A's batch min–max in brackets; GCs is the median number of garbage collections inside one timed call (run A / run B).

| workload | variant | run A median [min–max] | run B median [min–max] | ratio to `sq` (A, B) | GCs |
|---|---|--:|--:|--:|--:|
| wide_live | `sq` | 120.1 [84.3–131.7] | 116.5 [88.0–150.1] | 1.00, 1.00 | 3 / 3 |
| wide_live | `o1_tag` | 130.4 [120.6–191.2] | 130.5 [120.4–166.7] | 1.09, 1.12 | 4 / 4 |
| wide_live | `o1_bare` | 124.4 [115.8–130.4] | 127.5 [117.2–185.9] | 1.04, 1.09 | 4 / 4 |
| wide_live | `o1_api` | 271.8 [251.2–315.0] | 273.7 [251.6–318.4] | 2.26, 2.35 | 8 / 8 |
| wide_live | `o2` | 90.6 [85.2–100.4] | 93.5 [84.7–117.2] | 0.75, 0.80 | 3 / 3 |
| wide_rw | `sq` | 72.0 [69.0–72.9] | 69.6 [66.0–82.1] | 1.00, 1.00 | 0 / 0 |
| wide_rw | `o1_tag` | 137.3 [128.4–159.9] | 138.2 [123.2–159.0] | 1.91, 1.99 | 1 / 1 |
| wide_rw | `o1_bare` | 106.4 [103.7–114.5] | 105.9 [97.8–162.7] | 1.48, 1.52 | 0 / 0 |
| wide_rw | `o1_api` | 306.5 [289.5–331.2] | 298.3 [274.3–481.4] | 4.26, 4.29 | 4 / 4 |
| wide_rw | `o2` | 69.5 [67.3–72.5] | 67.6 [64.3–80.3] | 0.97, 0.97 | 0 / 0 |
| wide_big_map | `sq` | 81.2 [77.3–87.6] | 80.0 [77.7–83.9] | 1.00, 1.00 | 0 / 0 |
| wide_big_map | `o1_tag` | 125.3 [120.6–136.1] | 126.9 [121.4–137.4] | 1.54, 1.59 | 1 / 1 |
| wide_big_map | `o1_bare` | 117.7 [112.7–121.3] | 117.1 [113.2–122.5] | 1.45, 1.46 | 0 / 0 |
| wide_big_map | `o1_api` | 325.3 [309.7–395.6] | 319.8 [303.2–348.9] | 4.01, 4.00 | 4 / 4 |
| wide_big_map | `o2` | 81.3 [77.4–91.4] | 79.9 [76.6–84.5] | 1.00, 1.00 | 0 / 0 |
| read_only | `sq` | 64.0 [61.8–94.9] | 67.2 [64.2–73.4] | 1.00, 1.00 | 1 / 1 |
| read_only | `o1_tag` | 79.3 [76.2–113.3] | 82.3 [78.9–91.0] | 1.24, 1.22 | 1 / 1 |
| read_only | `o1_bare` | 76.7 [75.0–124.9] | 79.5 [76.7–86.3] | 1.20, 1.18 | 1 / 1 |
| read_only | `o1_api` | 183.1 [174.1–359.5] | 188.7 [177.9–202.9] | 2.86, 2.81 | 4 / 4 |
| read_only | `o2` | 63.2 [61.8–93.6] | 66.8 [63.3–70.8] | 0.99, 0.99 | 1 / 1 |
| counter | `sq` | 22.2 [19.4–52.8] | 20.2 [16.6–52.6] | 1.00, 1.00 | 1 / 1 |
| counter | `o1_tag` | 37.0 [34.6–76.4] | 35.9 [31.8–56.5] | 1.67, 1.78 | 1 / 1 |
| counter | `o1_bare` | 32.2 [31.1–41.6] | 30.6 [28.3–53.8] | 1.45, 1.51 | 1 / 1 |
| counter | `o1_api` | 72.5 [70.0–144.6] | 71.1 [65.0–134.8] | 3.27, 3.52 | 2 / 2 |
| counter | `o2` | 21.0 [20.1–24.2] | 20.0 [18.0–28.8] | 0.95, 0.99 | 1 / 1 |
| ucall | `sq` | 53.0 [51.9–54.5] | 54.2 [52.3–60.1] | 1.00, 1.00 | 0 / 0 |
| ucall | `o1_tag` | 65.8 [64.4–68.1] | 68.5 [64.7–72.6] | 1.24, 1.26 | 1 / 1 |
| ucall | `o1_bare` | 62.2 [61.3–65.1] | 63.8 [61.3–77.6] | 1.17, 1.18 | 0 / 0 |
| ucall | `o1_api` | 125.6 [120.4–133.1] | 127.6 [121.9–137.9] | 2.37, 2.35 | 2 / 2 |
| ucall | `o2` | 73.7 [72.2–76.5] | 75.4 [72.7–84.3] | 1.39, 1.39 | 1 / 1 |
| self_send | `sq` | 41.0 [38.8–65.4] | 43.9 [41.0–80.4] | 1.00, 1.00 | 2 / 2 |
| self_send | `o1_tag` | 82.5 [78.0–121.4] | 71.7 [67.4–140.9] | 2.01, 1.63 | 3 / 3 |
| self_send | `o1_bare` | 66.9 [63.3–102.9] | 77.4 [67.7–128.3] | 1.63, 1.76 | 2 / 2 |
| self_send | `o1_api` | 136.3 [109.1–192.6] | 141.9 [114.9–211.5] | 3.32, 3.23 | 4 / 4 |
| self_send | `o2` | 98.4 [92.9–151.7] | 102.2 [97.1–184.5] | 2.40, 2.33 | 3 / 3 |

**default heap (233 words; the process grows it as it runs).** Median ns per iteration, run A / run B, with run A's batch min–max in brackets; GCs is the median number of garbage collections inside one timed call (run A / run B).

| workload | variant | run A median [min–max] | run B median [min–max] | ratio to `sq` (A, B) | GCs |
|---|---|--:|--:|--:|--:|
| wide_live | `sq` | 217.5 [205.1–227.9] | 210.4 [207.4–226.5] | 1.00, 1.00 | 376 / 376 |
| wide_live | `o1_tag` | 137.5 [132.4–146.0] | 142.0 [140.3–151.4] | 0.63, 0.67 | 10003 / 10003 |
| wide_live | `o1_bare` | 130.6 [126.5–138.9] | 136.4 [134.1–176.2] | 0.60, 0.65 | 8335 / 8335 |
| wide_live | `o1_api` | 264.5 [257.3–287.6] | 273.5 [271.0–281.6] | 1.22, 1.30 | 9697 / 9697 |
| wide_live | `o2` | 110.1 [107.6–119.8] | 112.1 [109.4–123.2] | 0.51, 0.53 | 11083 / 11083 |
| wide_rw | `sq` | 71.2 [67.2–93.4] | 70.5 [66.5–71.9] | 1.00, 1.00 | 0 / 0 |
| wide_rw | `o1_tag` | 131.3 [125.4–146.8] | 134.6 [125.6–140.0] | 1.84, 1.91 | 8696 / 8696 |
| wide_rw | `o1_bare` | 116.7 [110.3–183.7] | 117.1 [109.6–120.3] | 1.64, 1.66 | 4348 / 4348 |
| wide_rw | `o1_api` | 304.9 [289.8–449.6] | 311.6 [294.0–343.8] | 4.28, 4.42 | 28571 / 28571 |
| wide_rw | `o2` | 69.1 [65.1–98.3] | 68.9 [65.1–88.9] | 0.97, 0.98 | 0 / 0 |
| wide_big_map | `sq` | 82.3 [78.2–91.6] | 82.0 [80.3–83.9] | 1.00, 1.00 | 1 / 1 |
| wide_big_map | `o1_tag` | 136.8 [132.4–218.3] | 135.3 [131.3–138.4] | 1.66, 1.65 | 5265 / 5265 |
| wide_big_map | `o1_bare` | 125.4 [120.8–145.5] | 123.6 [120.1–126.8] | 1.52, 1.51 | 2566 / 2566 |
| wide_big_map | `o1_api` | 302.7 [288.6–367.0] | 302.2 [294.3–304.9] | 3.68, 3.69 | 16668 / 16668 |
| wide_big_map | `o2` | 82.0 [80.1–90.3] | 82.9 [80.7–84.6] | 1.00, 1.01 | 1 / 1 |
| read_only | `sq` | 92.7 [90.7–119.5] | 91.6 [88.9–97.3] | 1.00, 1.00 | 318 / 318 |
| read_only | `o1_tag` | 95.9 [94.1–98.6] | 96.8 [93.4–99.7] | 1.03, 1.06 | 10000 / 10000 |
| read_only | `o1_bare` | 81.9 [78.3–83.6] | 81.4 [79.5–82.7] | 0.88, 0.89 | 2780 / 2780 |
| read_only | `o1_api` | 236.2 [229.8–276.8] | 240.0 [235.3–246.0] | 2.55, 2.62 | 28571 / 28571 |
| read_only | `o2` | 76.3 [74.1–85.1] | 75.6 [73.4–78.9] | 0.82, 0.83 | 6653 / 6653 |
| counter | `sq` | 56.9 [54.0–78.7] | 56.7 [54.2–94.6] | 1.00, 1.00 | 75 / 75 |
| counter | `o1_tag` | 36.7 [34.9–60.1] | 37.0 [35.4–40.4] | 0.64, 0.65 | 1855 / 1855 |
| counter | `o1_bare` | 34.6 [32.9–52.1] | 34.1 [33.1–58.9] | 0.61, 0.60 | 1580 / 1580 |
| counter | `o1_api` | 90.0 [84.8–130.8] | 88.9 [86.2–106.0] | 1.58, 1.57 | 14286 / 14286 |
| counter | `o2` | 58.4 [55.6–89.6] | 59.0 [57.1–67.7] | 1.03, 1.04 | 75 / 75 |
| ucall | `sq` | 66.3 [63.4–81.1] | 68.7 [65.4–69.9] | 1.00, 1.00 | 3846 / 3846 |
| ucall | `o1_tag` | 85.2 [80.9–93.4] | 87.7 [84.4–90.5] | 1.29, 1.28 | 6667 / 6667 |
| ucall | `o1_bare` | 75.9 [73.7–81.6] | 76.6 [74.0–82.6] | 1.14, 1.11 | 3774 / 3774 |
| ucall | `o1_api` | 146.4 [139.6–167.7] | 148.3 [144.6–154.1] | 2.21, 2.16 | 14286 / 14286 |
| ucall | `o2` | 90.7 [88.0–148.9] | 94.8 [90.8–98.1] | 1.37, 1.38 | 6896 / 6896 |
| self_send | `sq` | 55.4 [54.0–61.0] | 53.6 [51.2–61.0] | 1.00, 1.00 | 9091 / 9091 |
| self_send | `o1_tag` | 105.5 [102.6–119.7] | 91.3 [89.3–100.9] | 1.90, 1.70 | 11766 / 11766 |
| self_send | `o1_bare` | 72.0 [70.6–88.5] | 70.6 [68.4–72.8] | 1.30, 1.32 | 2824 / 2824 |
| self_send | `o1_api` | 124.4 [120.3–132.3] | 123.9 [120.1–128.2] | 2.25, 2.31 | 8891 / 8891 |
| self_send | `o2` | 95.7 [93.0–101.5] | 95.7 [93.5–97.5] | 1.73, 1.79 | 1739 / 1739 |

### Isolated primitives (`prims` mode, 1M-word heap, median of 15, two runs)

| Primitive | Run 1 ns | Run 2 ns |
|---|--:|--:|
| `beamtalk_actor_state:take()` | 5.1 | 5.1 |
| `erlang:put(K, V)`, same term | 14.6 | 14.6 |
| `erlang:put(K, {self(), M})` | 20.9 | 21.4 |
| `erlang:get` + `put`, re-tag `{O, M}` | 14.6 | 15.0 |
| `beamtalk_actor_state:store/1` | 26.6 | 27.2 |
| bare `put`+`get` pair with a `maps:put` (`pair_cell` in `bench_adr0137_gates.escript`; Phase 0: 7.8–9.0) | 24.3 | 24.4 |
| API pair `store/1` + `take()` | 30.2 | 31.0 |

### Loop modes, both heap settings

Median ns per iteration, run A / run B, with run A's batch min–max in brackets (21 batches; one million iterations or 100,000 list elements per call).

| shape / mode | heap | run A [min–max] | run B [min–max] |
|---|---|--:|--:|
| counted loop, 1 local / StateAcc | default | 41.8 [40.8–65.7] | 47.0 [44.2–51.5] |
| counted loop, 1 local / DirectParams | default | 1.1 [1.0–1.5] | 1.1 [1.0–1.2] |
| counted loop, 1 local / native | default | 1.1 [1.0–1.4] | 1.1 [1.0–1.3] |
| local + 1 field loop / StateAcc (status quo fallback) | default | 24.4 [24.2–30.4] | 25.1 [24.1–30.1] |
| local + 1 field loop / Hybrid (fields as loop params) | default | 1.6 [1.6–3.1] | 1.6 [1.6–1.7] |
| local + 1 field loop / opt 1: cell get/put + DirectParams loca | default | 22.4 [22.0–31.3] | 23.1 [22.5–27.6] |
| local + 1 field loop / opt 1: cell get/put, tagged cell | default | 30.0 [29.1–38.8] | 30.2 [29.4–31.2] |
| local + 1 field loop / native | default | 1.6 [1.6–3.3] | 1.6 [1.6–1.8] |
| do: with a local / StateAcc | default | 19.8 [17.6–35.5] | 20.9 [18.6–37.9] |
| do: with a local / TupleAcc | default | 11.9 [10.1–14.2] | 12.8 [10.6–13.9] |
| do: with a local / native | default | 4.0 [3.5–5.6] | 4.0 [3.6–4.5] |
| collect: with a local / StateAcc | default | 71.8 [66.6–103.7] | 69.0 [61.6–99.6] |
| collect: with a local / TupleAcc | default | 45.0 [36.2–51.3] | 43.3 [34.8–53.5] |
| inject:into: / StateAcc | default | 31.8 [28.1–43.4] | 32.0 [27.8–37.4] |
| inject:into: / TupleAcc | default | 12.2 [10.6–32.5] | 12.0 [10.8–14.6] |
| counted loop, 1 local / StateAcc | 1M words | 11.8 [11.1–21.2] | 11.7 [11.4–21.1] |
| counted loop, 1 local / DirectParams | 1M words | 1.1 [1.1–1.2] | 1.1 [1.1–1.3] |
| counted loop, 1 local / native | 1M words | 1.1 [1.0–1.2] | 1.1 [1.0–1.2] |
| local + 1 field loop / StateAcc (status quo fallback) | 1M words | 28.5 [25.0–32.0] | 30.2 [29.1–33.3] |
| local + 1 field loop / Hybrid (fields as loop params) | 1M words | 1.7 [1.6–1.8] | 1.7 [1.6–1.8] |
| local + 1 field loop / opt 1: cell get/put + DirectParams loca | 1M words | 24.6 [23.6–28.6] | 25.8 [24.6–29.1] |
| local + 1 field loop / opt 1: cell get/put, tagged cell | 1M words | 36.1 [34.2–41.5] | 38.1 [36.4–42.6] |
| local + 1 field loop / native | 1M words | 1.7 [1.6–1.8] | 1.7 [1.7–1.8] |
| do: with a local / StateAcc | 1M words | 12.4 [10.8–14.6] | 13.3 [11.5–16.7] |
| do: with a local / TupleAcc | 1M words | 7.5 [5.9–10.3] | 8.0 [6.9–12.3] |
| do: with a local / native | 1M words | 3.5 [3.0–4.3] | 3.6 [3.3–6.2] |
| collect: with a local / StateAcc | 1M words | 37.9 [34.1–62.5] | 38.3 [36.1–63.7] |
| collect: with a local / TupleAcc | 1M words | 19.2 [13.7–22.3] | 19.8 [14.1–26.1] |
| inject:into: / StateAcc | 1M words | 12.8 [10.6–19.4] | 13.3 [11.3–19.5] |
| inject:into: / TupleAcc | 1M words | 5.9 [4.9–8.3] | 5.8 [5.0–8.0] |

### Real compiled output (`self_send_bench`, `beamtalk run SsbMain counters`)

| Row | Run 1 | Run 2 | Run 3 |
|---|--:|--:|--:|
| `actor_counter_loop_untyped` (ns/op) | 20.7 | 20.0 | 21.6 |
| `actor_counter_loop_typed` (ns/op) | 66.8 | 61.0 | 66.9 |
| `actor_counter_send_untyped` (ns/op) | 1987 | 2465 | 2388 |
| `actor_counter_send_typed` (ns/op) | 2182 | 2079 | 1953 |

Run in the opposite order (typed first) the loop rows measured 65.9, 64.2 and
61.5 (typed) and 20.2, 20.4 and 20.2 (untyped).

### Dispatch overhead (`run.sh time 9`, net of the bare loop)

| Row | Operation | ns/op | reductions/op |
|---|---|--:|--:|
| `p7` | actor sync call | 1829.7 | 46.1 |
| `s4` | actor method: `self count` | 1934.3 | 46.1 |
| `e1` | `on: Error do:` without a raise | 50.6 | 3.0 |
| `e2` | `ensure:` without a raise | 2.1 | 4.0 |
| `r1` | `^` in an inlined `ifTrue:` | 22.5 | 9.0 |
| `r2` | `^` in a taken `do:` block | 85.4 | 20.0 |
