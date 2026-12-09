# ADR 0156: A Single Home for Actor State in Compiled Methods

## Status

Proposed (2026-12-09)

This ADR presents three options with measurements and a recommendation. It
does not decide the trade-off. The owner decides how much per-access cost is
acceptable in exchange for removing the reconciliation machinery (see
[What the owner decides](#what-the-owner-decides)). No implementation happens
under BT-5918; `/plan-adr` cuts the implementation issues after acceptance.

Amends nothing yet. If Option 1 or 2 is accepted it amends
[ADR 0137](0137-actor-closures-see-live-state.md) (which chose the current
split) and [ADR 0111](0111-lowered-ir-verifier-for-state-threading.md)
(the verifier whose actor-state rules it retires).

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
| Verifier | `threaded_ir/verify.rs` | 65 `VerifyError` variants, 16 of them exist to catch a missed bracket or a stale cell (below) |
| Fault injection | `core_erlang/fault.rs` | 59 `Fault` variants, 14 of them aimed at those 16 |
| Loop modes | `threaded_ir/ir.rs` `ThreadingMode` | 4 (`DirectParams`, `TupleAcc`, `Hybrid`, `StateAcc` with 14 `StateAccFallbackReason`s, 3 of which are about brackets or `^`) |
| Tests that exist only for the bracket rules | `core_erlang/tests/{synced_calls,synced_call_sites_corpus,guarded_op_loops,stale_read_sites,field_write_sites,nlr_closure_call_corpus,hybrid_field_rebind_corpus,hybrid_loop_nlr_corpus,tuple_acc_state_read_corpus,tier2_merge}.rs` | about 4,100 lines |

The bracket rules also accumulate fixes one shape at a time: BT-4121, BT-4179,
BT-4180, BT-4369, BT-4523, BT-4524, BT-4532, BT-4606, BT-4612, BT-4633,
BT-5210 and BT-5291 are all "a call that may run user code was not recognised
as one" or "a read took the wrong home".

### Constraints

- Method calling convention `dispatch(Selector, Args, Self, State) ->
  {reply, R, NewState}` and the `gen_server` callback contract (ADR 0137 §5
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
| Per-field-access cost of cell-only | Reads ≈ a map lookup. Writes cost one `erlang:put` ≈ 14 ns, plus a tuple. Straight-line 13-access body 1.5x–2.0x; tight field loops 0.5x–1.9x depending on GC; self-send 1.5x–1.7x | [Measurements](#measurements) |
| Are `Hybrid` and `TupleAcc` worth their verifier cost | `TupleAcc` yes (1.6x–2.5x faster than `StateAcc` on folds, and it carries locals, which no option touches). `DirectParams` yes (about 10x–40x). `Hybrid` is 15x–18x faster than the alternatives on the one loop shape it serves; how many real loops select it is **not measured** | [Loop modes](#loop-modes) |
| `on:do:`, `ensure:`, NLR under each option | Cell write persists on an exception; threaded state rolls back. Option 1 needs a snapshot and restore at every actor `on:do:` | [Semantics](#semantics-on-do-ensure-and-non-local-return) |
| Value-type `self` and class methods | No cell. They keep threading; the family framework survives all three options | [Class methods and value types](#class-methods-and-value-type-self) |
| Does the REPL bindings map become a fourth family | It already rides the `State` prefix. The prefix cannot be deleted; rename it to a `Bindings` family | [REPL bindings](#repl-bindings) |
| What each option retires | Option 1: 16 `VerifyError`, 14 `Fault`. Option 2: 7 + 3 made structural, 6 `Fault`. BT-5913/5922 retire 3 more under every option | [Deletion inventory](#deletion-inventory) |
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
`o1_api` (2.3x–4.7x) and which closures must keep because a block can run away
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
costs 1.0x on straight-line code, 1.3x–1.4x on a loop that calls out, 2.3x on a
self-send. *Option 2 with ADR 0137 §2's threaded-self-send exception and the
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

A variant of Option 2 I have not measured: **regions bounded syntactically**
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
(retire the 33 remaining `Lowered::into_doc` sites) delete the carrier-shape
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
  It aborts if any variant ends in a different actor state from `sq`. The status
  quo shape was read off `beamtalk build` output for
  `runtime/perf/self_send_bench` (`SsbUntypedCounterActor loop:`: a recursive
  loop over `StateAcc`, one `maps:get` per read, one `maps:put` per write, an
  `is_number` guard before each arithmetic operator).
- `runtime/perf/bench_loop_modes.escript` (new, kept) times the existing
  hand-written simulations in `runtime/perf/bench_block_threading.erl`
  against each other and against option 1's cell loop.
- The real compiler output was timed with `runtime/perf/self_send_bench`
  (`beamtalk run SsbMain counters`) and
  `benchmarks/dispatch-overhead/run.sh time 9`.

Host: Intel Xeon @ 2.30 GHz, 4 vCPU shared container, OTP 28, load average
0.2 to 0.6 during the runs. Compiler: `beamtalk 0.8.0-edge+817a925` (the
sysroot's runtime beams were used for `beamtalk_actor_state`). `main` is
`09e2474`.

Variants:

| Variant | What it is |
|---|---|
| `sq` | Status quo: threaded `State` map; `store`/`take` bracket around each call that may run user code |
| `o1_api` | Option 1, every access through `beamtalk_actor_state:get/2` and `put/3` (what closures call today, with the home check) |
| `o1_tag` | Option 1, inline `erlang:get`/`erlang:put` on today's `{Owner, Map}` cell |
| `o1_bare` | Option 1, inline, the cell holds the bare map. The floor for any pdict cell |
| `o2` | Option 2: `take()` at region entry, `store()` before a call that may run user code and at region exit, `take()` after |

Workloads (one iteration = one loop turn; the guarded `+` and the
`is_number` guards are identical in every variant):

| Workload | Per iteration |
|---|---|
| `counter` | `[self.count < n] whileTrue: [self.count := self.count + 1]`: 2 reads, 1 write |
| `wide_rw` | ADR 0137 gate 1: 10 reads, 3 writes, intrinsics only; 10-key state |
| `wide_big_map` | the same on a 50-key state (past the flatmap limit) |
| `read_only` | 10 reads, 1 write |
| `ucall` | 2 reads, 2 writes and one call that may run user code (`bench_ucode:send/3`, an external call to `erlang:max/2`) |
| `self_send` | one self-send to a compiled method that bumps a field, a read and a write |

`bench_ucode:send/3` is far cheaper than `beamtalk_message_dispatch:send/3`, so
the relative cost of a bracket in `ucall` is an upper bound.

### Headline results

Median ns per iteration, two independent runs (A / B), 31 batches of 100,000
iterations each, with a 1,000,000-word minimum heap so that no timed call
collects garbage. The ratio is the mean of the two runs' ratios to `sq`. The
full table with batch min–max and the default-heap run is in the
[appendix](#appendix-raw-numbers).

| Workload | `sq` | `o1_tag` | `o1_bare` | `o1_api` | `o2` |
|---|--:|--:|--:|--:|--:|
| `wide_rw` (10R + 3W) | 70 / 66 | 142 / 122 (**1.9x**) | 118 / 101 (**1.6x**) | 349 / 295 (4.7x) | 70 / 68 (1.0x) |
| `wide_big_map` | 90 / 88 | 150 / 130 (1.6x) | 129 / 125 (1.4x) | 364 / 331 (3.9x) | 90 / 86 (1.0x) |
| `read_only` (10R + 1W) | 69 / 63 | 81 / 75 (1.2x) | 84 / 76 (1.2x) | 195 / 181 (2.9x) | 71 / 64 (1.0x) |
| `counter` (2R + 1W) | 27 / 17 | 39 / 32 (1.7x) | 33 / 29 (1.5x) | 72 / 66 (3.3x) | 22 / 18 (0.9x) |
| `ucall` (call + 2R + 2W) | 66 / 58 | 107 / 70 (1.4x) | 64 / 64 (1.0x) | 152 / 128 (2.3x) | 80 / 76 (1.3x) |
| `self_send` | 48 / 41 | 76 / 68 (**1.6x**) | 71 / 66 (**1.5x**) | 156 / 148 (3.4x) | 108 / 100 (**2.3x**) |

What the table says:

1. **An inline cell costs 1.2x–1.9x on straight-line field code; the
   runtime API path costs 2.3x–4.7x.** `o1_api` is the figure that matches
   ADR 0137's rejection of "a cell for every field access" (3.7x–6.9x). The
   difference between `o1_api` and `o1_tag` is the home check
   (`at_home/1`, pid compare, owner compare) that closures need and instance
   methods do not. Option 1 is only viable with the inline form.
2. **Writes dominate; reads are close to free.** Isolated, on this host, with
   a 1M-word heap (median of 15, 3–5 million calls each): `take()` 4.8 ns,
   `erlang:put/2` 13.6 ns, a get-and-retag of the `{Owner, Map}` cell 14.3 ns,
   `beamtalk_actor_state:store/1` 24.8 ns. A `read_only` body (10 reads, 1
   write) costs +12 ns over `sq`; a `wide_rw` body (3 writes) +35 to +72 ns.
3. **Strict-region Option 2 is free on straight-line code and costs 1.3x–1.4x
   on a loop that calls out every iteration**, because a region needs a
   `take()` at its top and a `store()` at its end that the threaded loop does
   not. This is a pessimistic model: carrying the cache across the back edge,
   as `sq` does, removes the cost.
4. **Strict-region Option 2 makes the self-send 2.3x**, because the model
   brackets the self-send and adds a `take`/`store` inside the callee. Option 1
   makes it 1.5x–1.7x (1M-word and default heap). Keeping ADR 0137 §2's
   threaded self-send returns Option 2 to 1.0x at the price of keeping the
   `State` family. `o2` also uses `beamtalk_actor_state:store/1` (24.8 ns, which
   reads the owner first) and stores whether or not a write happened.
5. **The bracket is about three times dearer on this host than ADR 0137 §7
   measured.** `store/1` + `take()` is about 30 ns here against 7.8 ns to
   9.0 ns on the 18-core machine of Phase 0. I did not establish why; candidates are the host, the OTP version and the
   owner-preserving read `store/1` now does before it writes. The extra
   cost sits in process-dictionary operations, which are the numerator of every
   `o1` ratio and absent from `sq`'s intrinsic code, so the ratios may **not**
   carry over: Option 1 may look better or worse on the target hardware. Re-run
   the script there before relying on them (command below).

### Garbage collection moves the answer by more than the mechanism does

At the default heap the same loops behave differently:

| Workload (default heap, runs A / B) | `sq` | `o1_tag` | `o1_bare` | `o2` |
|---|--:|--:|--:|--:|
| `counter` | 58 / 55 | 36 / 35 (**0.6x**) | 28 / 28 (**0.5x**) | 60 / 56 (1.0x) |
| `read_only` | 109 / 113 | 85 / 84 (0.8x) | 78 / 78 (0.7x) | 80 / 80 (0.7x) |
| `wide_rw` | 66 / 67 | 124 / 126 (1.9x) | 110 / 112 (1.7x) | 68 / 69 (1.0x) |
| `self_send` | 40 / 40 | 82 / 82 (2.0x) | 69 / 70 (1.7x) | 95 / 95 (2.4x) |

A tight field loop that threads `State` through its arguments takes about 3x
longer per iteration at the default heap than at a 1M-word heap
(`counter` `sq`: 55–58 ns against 17–27 ns), while the cell variants barely
change. I did not find the cause. It is not an artefact of my harness:
`runtime/perf/self_send_bench` shows the same effect in real compiled output.
`actor_counter_loop_untyped` and `actor_counter_loop_typed` compile to the
same `StateAcc` loop (the typed one without the `+` slow path) and measured
20.2–21.6 ns and 61.5–66.9 ns per iteration in six runs, in either order.
Treat any ratio on a tight field loop as good to a factor of two. `wide_rw`
is steady across both settings (1.6x–1.9x); `self_send` is not (Option 1 is
1.5x–1.6x at 1M words and 1.7x–2.0x at the default heap), and `read_only`
flips from 1.2x to 0.7x.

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
- **`Hybrid` is the one mode whose value depends on this decision.** For a
  loop that writes one field and one local it is 15x–18x faster than the
  `StateAcc` fallback or Option 1's bare-cell loop, and 21x faster than Option
  1's tagged cell (36.1 against 1.7 ns), the form `super_send/5` needs. Option 1 deletes it. Option
  2 keeps it, as the region cache of a loop with no user-code call.
- **How many real loops select `Hybrid` is not measured.** Both loops in
  `self_send_bench` fall back to `StateAcc` because their `<` is a guarded
  operator (`GuardedOperator` fallback). `just verify-threaded-ir` could print
  a mode histogram over the stdlib and bootstrap corpus; that is the one
  measurement I could not make without changing the compiler, and the owner
  should have it before choosing Option 1.

### Context for the absolute numbers

From `benchmarks/dispatch-overhead/run.sh time 9` on this host, net of the
bare loop: an actor sync call (`p7`) 1,830 ns, an actor method (`s4`) 1,934
ns, `on: Error do:` with no raise (`e1`) 51 ns, `ensure:` with no raise
(`e2`) 2 ns. A method that writes three fields pays about +35 ns to +70 ns under
Option 1, about 2%–4% of the call that runs it. The cost is visible only in
code whose time is the field access: tight field loops, and self-send chains.

## Semantics: `on:do:`, `ensure:` and non-local return

The user-visible rule today (ADR 0137 §5, ADR 0146): an error that escapes a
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
| `ensure:` cleanup | Entry stores `State`; every field write inside the protected body writes through (`ensure_write_through`) so the cleanup, which reads the cell, sees them. After an error it sees the entry state plus the body's *lexical* writes, not a raising callee's | No write-through, no entry store. The cleanup sees every write, including a callee's that then raised. This is a behaviour change at the edge, and it is the more faithful one | Entry store only; the body's own writes reach the cell at the region end. A raising callee's writes are *not* visible (its cache dies with the exception), as today |
| `^` (NLR) | A `^` stores the current `State` to the cell before the `$bt_nlr` throw (`NlrThrowWithoutCellStore`); the boundary answers `commit(Self, State)`; the 4-tuple's `State` slot is not the state of record | A `^` stores nothing: the cell is always current. The boundary answers the cell. The actor 4-tuple's `State` slot is not needed at home, but `commit/2` still answers the carried state away from home (an away `super_send/5`) and closures stay on the API path, so the slot and `ActorNlrCommitBypassesCell` remain | A `^` ends a region, so the IR inserts the store before the throw. Same rule as today but placed by the builder |
| Error escapes a callback | Wrapper returns the pre-call state | Unchanged (the wrapper holds the entry `State`) | Unchanged |
| Closure `^` / `view/2` | Cell at home, capture away | Unchanged | Unchanged |
| `sys:get_state`, `code_change`, `hibernate` | Between callbacks the `gen_server` state is the only copy | Unchanged | Unchanged |

The `ensure:` edge, run on `main` with the installed compiler
(`beamtalk 0.8.0-edge+817a925`):

```beamtalk
Actor subclass: Counter
  state: count = 0
  state: seen = 0

  writeThenRaise =>
    self.count := 9
    self error: "boom"

  cleanupSees =>
    [self writeThenRaise] ensure: [self.seen := self.count]

  peek => self.seen
```

`[c cleanupSees] on: Error do: [:e | e message]` answers `"boom"`, and
`c peek` answers **`0`** today: the callee's write to `count` was held only in
its locals when it raised, so the cleanup read the entry state. Under Option 1 it
answers `9`, because the write went to the cell when it was made. Under Option 2
it still answers `0`: the callee's region holds the write in its cache and the
exception leaves the region before the store.

Option 1 also changes, beyond the `ensure:` edge above (found by review, not
yet audited):

- erlc's argument evaluation order becomes observable for field reads
  (see Option 1, operand order);
- a runtime catcher that carries on after an error without `protect/1` would
  now see a failed callee's partial writes, which threaded state discarded.
  Every non-`on:do:` catch site in the runtime needs listing;
- a method entered with no cell installed fails with `badarg`.
ADR 0137 §5 documents the present behaviour as a limit ("Writes made by a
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
home check) lands at 2.3x–4.7x on the same kind of body, so I believe that
figure came from the API path. The inline forms are 1.2x–1.9x.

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

What has not changed: ADR 0137's gate 1 ("a method with ten field reads and
three writes, intrinsics only, at most 1.05x today"). Option 1 fails it at
1.4x–2.0x. Accepting Option 1 means explicitly relaxing that gate.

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
| `FieldReadFromStateAcc` | retired | retired | kept |
| `SyncedCallOnPrivateScratch` | retired | retired | kept |
| `FieldWriteOnPrivateScratch` | retired | retired | kept |
| `NlrThrowInHybridLoop` | retired | retired | kept |
| `TupleAccStateReadNotEntryState` | retired | retired | kept |
| `FastPathOnUnsplittableBracket` | retired | kept | kept |
| `NlrThrowWithoutCellStore` | retired | kept (placed by builder) | kept |
| `ActorNlrCommitBypassesCell` | retired | kept | kept |
| `EnsureForeignCleanupNotStored` | retired | kept | kept |
| `CatchWithoutStateRestore` | narrowed, now the sole rollback | kept | kept |
| `StaleConstructSeed`, `ConstructFamilyDropped`, `EnsureCleanupLostOnNlr`, `NlrThrowWithoutSlot`, `ActorStateInClassMethod` | narrowed (actor half goes, `Self` and locals half stays) | kept | kept |
| `ConstructCarrierInPlace`, `UnthreadedEvaluatedBlock`, `ConstructLocalsNotRebound` | retired by BT-5913/5922 under every option | same | same |
| `StateEffectEscapesExpression` | candidate (an actor self-send whose `NewState` is dropped: an actor-`State` carrier rule) | kept | kept |
| the other 39 variants (locals, `Self` family, fold result lists, keyed folds, REPL, operand order) | kept | kept | kept (BT-5913 estimates about 5 retire; 3 are named) |

The three BT-5913/5922 variants retire under every option, because the carrier work
proceeds regardless, and are not a saving of this decision. Of them,
`ConstructCarrierInPlace` (an actor fold that hands back the next `State`) and
`UnthreadedEvaluatedBlock` (a raw `{Value, State}` tuple) are rules about the
actor-`State` carrier, so Option 1 would have retired them too.

Totals, excluding those three: Option 1 retires 16 and narrows 6, with 1
candidate. Option 2 retires 7 (`UnbracketedGuardedOperator`,
`StaleStateSeedInBracketedLoop`, `FieldWriteInBracketedLoop`,
`StaleReadInBracketedLoop`, `FieldReadFromStateAcc`, `SyncedCallOnPrivateScratch`,
`NlrThrowInHybridLoop`), makes 3 structural and adds at least 1
(`UserCodeCallInCacheRegion`). `TupleAccStateReadNotEntryState` and
`FieldWriteOnPrivateScratch` are uncertain under Option 2: a region cache still
reads an entry state and a private scratch map can still hold a field. Option 3
retires none for the state home. Counts: 65 variants = 16 retired + 6 narrowed + 1 candidate + 3 carrier + 39
others.

### `Fault` variants (`fault.rs`)

| Option | Retired |
|---|---|
| 1 (14) | `NlrCommitCarried`, `NlrThrowWithoutCellStore`, `RelayForeignOnErrorPath`, `NoBrackets`, `LegacyTier2`, `StaleStateInBracketedLoop`, `StatelessFieldWrites`, `EntryStateReads`, `NlrClosuresUnstored`, `HybridAdmitsNlr`, `PrestoreReadsBeforeOperands`, `ComparisonBracketIgnoresRightOperand`, `TupleAccNoEntryCapture`, `InlinedClassScopeBlind` |
| 2 (6) | `LegacyTier2`, `StaleStateInBracketedLoop`, `StatelessFieldWrites`, `EntryStateReads`, `HybridAdmitsNlr`, `TupleAccNoEntryCapture` |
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

The nine thread-local probes the issue mentions: 4 to 5 belong to the
bracket machinery (listed above); `dropped_assignment_probe.rs`,
`control_flow/analysis.rs`, `reach.rs`, `threading_analysis.rs` and the three in `fault.rs`
concern locals and classification and stay under every option.

## How BT-5913 and BT-5922 fit

BT-5913 (in progress; PRs #6180, #6183) makes `generate_expression` value-only
and routes every threading construct through `threaded_expression`. BT-5922
retires the remaining `Lowered::into_doc` sites and deletes
`ConstructCarrierInPlace`, `UnthreadedEvaluatedBlock` and
`ConstructLocalsNotRebound`. Both state "no change to actor state bracketing
or loop modes", so they are orthogonal to this decision.

| Option | Fit |
|---|---|
| 1 | Pure win. A value-only expression type and a typed `ThreadedValue` shrink with the `State` family: fewer carrier shapes exist to name, so the typed carrier has fewer variants. BT-5913/5922 do not need to wait, but the carriers for actor `State` (`{Value, State}` tuples in arms and folds) would never need to be typed at all if they are about to go. Land BT-5913 first for the locals and `Self`, then check what actor-`State` carrier shapes are left |
| 2 | Needed in full. The cache is a `ThreadedValue` family and the region edges are typed IR nodes |
| 3 | The whole of Option 3. BT-5913, BT-5922, the typed `Let`/`Seq` step and whole-method IR are the program |

Recommendation: BT-5913 and BT-5922 proceed regardless; nothing in this ADR
blocks them. If Option 1 is accepted, do not spend effort typing actor-`State`
carriers that Option 1 deletes (the `ThreadedValue` shapes that carry only
`State` and no `Self` or local).

## Recommendation

**Provisional ordering: Option 1 if the owner accepts the cost, Option 3 if gate 1 must hold. Option 2 is not ruled out; the model measured here is a pessimistic strawman for it.** This ordering must be confirmed by the two measurements below before acceptance.

- Option 1 removes the cause, not the symptom. The classifier that decides
  "may run user code" is no longer a correctness input for actor state, so a
  new send form, a new primitive or a reflective path cannot produce a stale
  read. 16 `VerifyError`s, 14 faults, the `Hybrid` mode and about 4,100 lines
  of bracket-only tests go, and the closure cell mode that is already tested
  becomes the one lowering.
- Option 2 keeps the classifier and its soundness obligation (a misclassified
  call is still a stale read) and the `State` family for the cache, and
  retires fewer variants (7 against 16). Measured with strict regions it
  loses on self-sends (2.3x) and on loops that call out (1.3x–1.4x); with the
  threaded self-send and a cache carried across back edges it is the status
  quo's code and about 1.0x. It is the option to take if gate 1 (1.05x) must
  hold *and* the owner wants the region logic in the IR builder rather than at
  call sites. The syntactic-region variant (unmeasured, see Option 2) could
  remove the classifier from its correctness path too, and deserves the same
  measurement before Option 1 is chosen over it.
- Option 3 costs nothing at run time and carries no migration risk. It is the
  right choice if gate 1 stays at 1.05x. The bracket rules then remain the
  largest source of conventions in codegen, with better checkers.

Three measurements should come before acceptance:

1. A `ThreadingMode` histogram over the stdlib and bootstrap corpus, to
   see how many real loops select `Hybrid` (the 15x–18x case Option 1
   deletes).
2. `bench_actor_state_home.escript` on the production hardware, because the
   bracket cost differs by about 3x between this host and ADR 0137's Phase 0
   host, and the cost sits in the operations Option 1 adds.
3. The same workloads through a real, warmed `gen_server` callback, and actor
   throughput at saturation. Every figure here is a 100,000-iteration loop in a
   fresh process at one of two heap sizes, not a long-lived actor, so "straight
   line" means a loop body, and the 2%–4% figure divides by a 1.9 µs call
   that is not the bound for a busy actor.

### What the owner decides

1. Is 1.4x–2.0x on field-heavy actor code acceptable (gate 1 of ADR 0137,
   currently 1.05x)? A method that writes three fields pays about +35 ns to
   +70 ns, which is 2%–4% of a 1.9 µs `gen_server` call but a larger share of
   the CPU time of a busy actor.
2. Is 1.5x–2.0x on a self-send acceptable (+25 ns to +42 ns on a call of about
   40 ns, across both heap settings)? Most of that is two field writes, not the
   call: Option 1 passes and rebinds no `State` and brackets nothing. ADR
   0137's gate 3 was about bracketing the call site.
3. Is it acceptable to lose `Hybrid` (15x–18x on one loop shape) if the
   histogram shows it is rare?
4. Accept the `ensure:`-after-error edge change (cleanup sees a raising
   callee's writes)?

## Prior Art

| System | Where a running method's mutable state lives | Lesson |
|---|---|---|
| **Pharo / Squeak** | Instance variables in the object, read and written in place by every method and block | The Smalltalk model is "one home". Beamtalk threads because the BEAM has no mutable object; the cell is the closest runtime analogue |
| **Newspeak** | Instance state behind a slot, blocks close over `self` | Same: one home, blocks and methods see it equally |
| **Erlang `gen_server`** | State is an argument and a return value; a callback that wants to share it with a spawned fun copies it | Option 3's model. It works because Erlang code is explicit about where state goes. Beamtalk's closures are not |
| **Elixir `Agent`** | State inside the process, accessed by a function passed in and run in the agent | One home, accessed through a function |
| **Elixir process dictionary** | Used for per-process context (Logger metadata, `$ancestors`) | OTP and Elixir both use the pdict for process-scoped context; the cost model here (`get` cheap, `put` ≈ 14 ns) is the known one |
| **Pony** | Behaviours run on the actor's own state; fields are plain mutable memory | One home. No equivalent of a cell is needed because there is no immutable-state encoding to reconcile |
| **Akka (Scala)** | Mutable fields on the actor class (classic), or `Behaviors.receive` returning the next behaviour with new state (typed) | Both styles coexist; the typed style is the threaded-state analogue and is the one people hit stale-capture bugs in |

What carries over: every comparable system has exactly one home for a running
actor's mutable state. Two homes is a Beamtalk-specific consequence of
encoding mutation as immutable maps on the BEAM.

## User Impact

| Persona | Impact |
|---|---|
| **Newcomer** | None under any option. They write `self.count := self.count + 1` and it works. Option 1 removes the class of "my block saw an old value" bugs that the bracket rules guard |
| **Smalltalk developer** | Option 1 matches the Smalltalk model most closely: one home, every access sees the live value. The only observable change is the `ensure:`-after-error edge, towards Smalltalk behaviour |
| **Erlang/Elixir developer** | `sys:get_state/1`, `format_status/1`, hot reload and supervision are unchanged (state is the `gen_server` state between callbacks). The generated Core reads and writes the process dictionary inside a method; OTP treats pdict context as ordinary. `recon` and `observer` are unaffected |
| **Production operator** | Option 1 adds about +35 ns to +70 ns per method that writes three fields. A tight field loop can be 1.9x slower or 2x faster depending on GC. Nothing changes for hot reload (the cell lives only inside a callback) |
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
| Newcomer | "If it isn't broken for me, don't change it" |
| Smalltalk purist | "I want the fastest possible actor; I don't care what the compiler does" |
| BEAM veteran | "Threaded state is the BEAM way, and the generated code is exactly what I'd write by hand" |
| Operator | "No migration, no behavioural drift, no new failure modes in production. The verifier already catches the bugs that mattered" |
| Language designer | "Making invariants structural (typed carrier, whole-method IR) is the right fix. The bracket rules become checkable, and this is the program already underway" |

### Tension points

- Operators and BEAM veterans split: operators weigh the 2%–4% on a method call
  and prefer Option 1 for safety; BEAM veterans weigh the extra `put` in a tight
  loop and prefer threading.
- Language designers split between Option 1 (delete the rule) and Option 3
  (type the rule). Option 3's argument is stronger *if* whole-method IR lands;
  Option 1's is stronger if the rules keep producing fixes (see the root-cause
  caveat in "Did ADR 0137 weigh cell-only?").
- Option 2 has a real case (nothing slower, one place that places boundaries)
  but its measured strict-region model is pessimistic, and its variants are the
  least measured. That, not a weak steelman, is why it is not ranked first.

## Alternatives Considered

### Cell only, via `beamtalk_actor_state:get/put` (the API path)

Rejected on the numbers: 2.3x–4.7x. This is what ADR 0137's "a cell for every
field access" measured. The inline form is the only viable Option 1.

### A bare map in the cell (no owner tag)

The floor for any pdict cell (`o1_bare`: 1.4x–1.7x on `wide_rw`, against
`o1_tag` 1.6x–1.9x). It drops the owner stamp that tells the host's own state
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
  ADR 0137 fail: writes cost ≈ 14 ns each, self-sends +25 ns to +30 ns, tight
  field loops move by a factor of up to 2 either way depending on GC.
- (Option 1) `Hybrid` goes: 15x–18x on one loop shape, frequency unmeasured.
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
| 0 | `ThreadingMode` histogram in `just verify-threaded-ir`; re-run `bench_actor_state_home.escript` on production hardware; decide inline cell form (tagged or bare) | Owner has both numbers |
| 1 | Temporary compile flag: actor instance method bodies lower in cell mode. Add `OnDoCatch` snapshot/restore for every actor `on:do:`. Whole corpus compiles under both settings | Stdlib BUnit, REPL protocol, generated actor-closure corpus (260 + 6 cells) and `just verify-threaded-ir` agree under both |
| 2 | Flip the default; delete `SyncedCall`, the bracket classification (keep `is_no_user_code_send` for late-field assignment) and the bracket-only `VerifyError`s with their `Fault`s and corpora, in the order of the tables above | `just ci`, `just test-corpus` |
| 3 | Delete `Hybrid` and `BEAMTALK_CHECK_NLR_COMMIT`; rework `super_send/5`, `reflect_cell/2`, `adapt/1`; bump `module_abi`; change the meaning of the `threads_actor_state` flag | `just ci`, mixed-mode (old superclass/new subclass and reverse) cells |
| 4 | Rename the REPL prefix to `Bindings`; update `docs/development/actor-state-cell.md`, `docs/agents/expanded.md` § State-Threading Codegen, `docs/development/debugging.md`, ADR 0137 and ADR 0111 amendment notes | Docs |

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
  BT-4612, BT-4633, BT-5210, BT-5291 (the bracket-rule fixes)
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
ERL_FLAGS="+S 1" escript runtime/perf/bench_actor_state_home.escript \
    "$(beamtalk --print-sysroot)/lib/beamtalk/lib/beamtalk_runtime/ebin" 31 100000 1000000   # no GC
ERL_FLAGS="+S 1" escript runtime/perf/bench_actor_state_home.escript \
    "$(beamtalk --print-sysroot)/lib/beamtalk/lib/beamtalk_runtime/ebin" 31 100000           # default heap

# loop modes
erlc -I runtime/apps -o "$TMPDIR" runtime/perf/bench_block_threading.erl
ERL_FLAGS="+S 1" escript runtime/perf/bench_loop_modes.escript "$TMPDIR" 21 1000000

# real compiled output
(cp -R runtime/perf/self_send_bench /tmp/b && cd /tmp/b && beamtalk run SsbMain counters)
benchmarks/dispatch-overhead/run.sh time 9 p7 s4 e1 e2
```

Run A and run B were made back to back on the same host. Each row is the
median of 31 batches of 100,000 iterations; brackets are the batch minimum
and maximum.

**min_heap_size = 1,000,000 words (no garbage collection in the timed call).** Median ns per iteration, run A / run B, with run A's batch min–max in brackets.

| workload | variant | run A median [min–max] | run B median [min–max] | ratio to `sq` (A, B) |
|---|---|--:|--:|--:|
| counter | `sq` | 26.6 [19.7–63.4] | 17.3 [16.4–53.0] | 1.00, 1.00 |
| counter | `o1_api` | 72.5 [68.4–147.8] | 65.5 [63.9–132.9] | 2.73, 3.79 |
| counter | `o1_tag` | 39.4 [34.5–65.1] | 32.1 [31.3–54.1] | 1.48, 1.86 |
| counter | `o1_bare` | 32.8 [31.2–70.5] | 28.8 [28.0–34.2] | 1.23, 1.66 |
| counter | `o2` | 22.1 [21.0–32.4] | 18.0 [17.2–19.9] | 0.83, 1.04 |
| wide_rw | `sq` | 69.8 [65.6–91.4] | 66.0 [64.1–69.0] | 1.00, 1.00 |
| wide_rw | `o1_api` | 349.2 [336.6–375.7] | 294.8 [277.1–328.9] | 5.00, 4.47 |
| wide_rw | `o1_tag` | 142.0 [126.5–162.9] | 121.8 [111.6–134.3] | 2.03, 1.85 |
| wide_rw | `o1_bare` | 117.5 [106.8–131.9] | 100.9 [97.6–109.0] | 1.68, 1.53 |
| wide_rw | `o2` | 69.8 [66.3–88.2] | 68.3 [66.1–71.5] | 1.00, 1.03 |
| wide_big_map | `sq` | 90.3 [86.1–108.5] | 87.8 [85.5–91.5] | 1.00, 1.00 |
| wide_big_map | `o1_api` | 364.0 [346.6–389.4] | 330.8 [315.6–340.2] | 4.03, 3.77 |
| wide_big_map | `o1_tag` | 150.3 [142.0–175.1] | 129.5 [125.9–140.1] | 1.66, 1.47 |
| wide_big_map | `o1_bare` | 129.1 [124.1–147.7] | 125.0 [121.4–127.9] | 1.43, 1.42 |
| wide_big_map | `o2` | 90.0 [86.3–99.7] | 86.4 [83.4–89.1] | 1.00, 0.98 |
| read_only | `sq` | 68.7 [64.8–89.3] | 63.1 [61.0–78.4] | 1.00, 1.00 |
| read_only | `o1_api` | 194.7 [178.1–296.0] | 180.8 [172.4–191.3] | 2.83, 2.87 |
| read_only | `o1_tag` | 81.1 [74.0–101.4] | 75.4 [73.8–81.4] | 1.18, 1.19 |
| read_only | `o1_bare` | 83.5 [76.9–107.6] | 75.9 [74.2–78.9] | 1.22, 1.20 |
| read_only | `o2` | 70.6 [66.2–92.6] | 63.9 [63.1–97.2] | 1.03, 1.01 |
| ucall | `sq` | 66.5 [52.7–80.9] | 57.7 [52.4–97.4] | 1.00, 1.00 |
| ucall | `o1_api` | 152.5 [139.0–181.6] | 128.2 [119.9–182.1] | 2.29, 2.22 |
| ucall | `o1_tag` | 106.8 [78.1–132.8] | 69.7 [64.9–110.2] | 1.61, 1.21 |
| ucall | `o1_bare` | 63.8 [62.9–94.7] | 63.7 [61.8–83.4] | 0.96, 1.10 |
| ucall | `o2` | 80.2 [76.1–119.5] | 75.9 [73.4–120.5] | 1.21, 1.32 |
| self_send | `sq` | 48.1 [43.9–68.9] | 41.1 [38.8–53.0] | 1.00, 1.00 |
| self_send | `o1_api` | 156.2 [116.1–223.3] | 148.2 [109.5–157.2] | 3.25, 3.61 |
| self_send | `o1_tag` | 75.8 [72.0–117.7] | 68.2 [64.7–106.5] | 1.58, 1.66 |
| self_send | `o1_bare` | 71.1 [68.0–119.5] | 66.5 [63.7–75.3] | 1.48, 1.62 |
| self_send | `o2` | 108.0 [101.2–127.5] | 99.9 [95.1–106.9] | 2.25, 2.43 |

**default heap (233 words; the process grows it as it runs).** Median ns per iteration, run A / run B, with run A's batch min–max in brackets.

| workload | variant | run A median [min–max] | run B median [min–max] | ratio to `sq` (A, B) |
|---|---|--:|--:|--:|
| counter | `sq` | 58.4 [56.6–91.0] | 54.9 [53.9–60.5] | 1.00, 1.00 |
| counter | `o1_api` | 84.0 [82.6–123.0] | 83.3 [82.5–85.4] | 1.44, 1.52 |
| counter | `o1_tag` | 35.5 [34.6–55.8] | 35.3 [34.8–36.3] | 0.61, 0.64 |
| counter | `o1_bare` | 28.4 [27.6–46.1] | 27.9 [27.5–30.9] | 0.49, 0.51 |
| counter | `o2` | 60.0 [57.4–91.5] | 56.1 [54.8–61.0] | 1.03, 1.02 |
| wide_rw | `sq` | 65.9 [64.8–68.6] | 67.0 [66.0–88.4] | 1.00, 1.00 |
| wide_rw | `o1_api` | 277.9 [273.8–289.0] | 279.5 [273.2–425.2] | 4.22, 4.17 |
| wide_rw | `o1_tag` | 124.5 [122.6–130.2] | 126.2 [122.7–190.2] | 1.89, 1.88 |
| wide_rw | `o1_bare` | 110.4 [108.9–116.2] | 111.9 [107.6–171.1] | 1.68, 1.67 |
| wide_rw | `o2` | 68.2 [66.5–71.2] | 68.6 [66.5–90.3] | 1.03, 1.02 |
| wide_big_map | `sq` | 88.1 [86.5–90.6] | 87.4 [84.7–98.8] | 1.00, 1.00 |
| wide_big_map | `o1_api` | 319.6 [315.2–334.4] | 311.0 [301.9–326.9] | 3.63, 3.56 |
| wide_big_map | `o1_tag` | 135.0 [132.5–140.8] | 133.0 [130.3–141.6] | 1.53, 1.52 |
| wide_big_map | `o1_bare` | 128.3 [127.5–133.1] | 128.1 [124.0–137.1] | 1.46, 1.47 |
| wide_big_map | `o2` | 85.4 [84.6–87.9] | 85.4 [83.0–93.7] | 0.97, 0.98 |
| read_only | `sq` | 109.0 [106.8–127.4] | 113.0 [110.3–115.1] | 1.00, 1.00 |
| read_only | `o1_api` | 190.7 [187.5–194.7] | 187.7 [184.0–191.0] | 1.75, 1.66 |
| read_only | `o1_tag` | 84.6 [83.1–88.6] | 83.9 [83.1–88.0] | 0.78, 0.74 |
| read_only | `o1_bare` | 78.4 [77.5–81.2] | 77.8 [76.4–78.8] | 0.72, 0.69 |
| read_only | `o2` | 80.4 [79.5–84.0] | 80.4 [77.9–86.1] | 0.74, 0.71 |
| ucall | `sq` | 63.3 [61.6–65.5] | 63.2 [60.9–72.4] | 1.00, 1.00 |
| ucall | `o1_api` | 142.3 [137.3–148.0] | 141.0 [137.2–143.5] | 2.25, 2.23 |
| ucall | `o1_tag` | 81.2 [79.4–85.9] | 80.8 [78.3–86.1] | 1.28, 1.28 |
| ucall | `o1_bare` | 73.5 [70.9–75.5] | 73.1 [70.4–74.8] | 1.16, 1.16 |
| ucall | `o2` | 90.5 [87.7–94.8] | 89.2 [86.2–93.2] | 1.43, 1.41 |
| self_send | `sq` | 40.0 [38.9–41.9] | 39.9 [38.8–41.6] | 1.00, 1.00 |
| self_send | `o1_api` | 147.0 [137.7–154.5] | 142.6 [140.3–147.6] | 3.67, 3.57 |
| self_send | `o1_tag` | 81.6 [79.1–86.3] | 81.7 [80.3–85.3] | 2.04, 2.05 |
| self_send | `o1_bare` | 68.9 [66.9–72.6] | 69.5 [67.7–71.7] | 1.72, 1.74 |
| self_send | `o2` | 95.3 [92.9–101.0] | 95.1 [93.8–98.5] | 2.38, 2.38 |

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
