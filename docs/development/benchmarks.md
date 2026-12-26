# Benchmarks

Performance measurements for Beamtalk, recorded as features land. Each entry
notes the harness, the workspace shape, and the before/after numbers so claims
in ADRs and issues can be checked against real data.

## Where benchmarks live

Two kinds of benchmark, in two repositories ([ADR 0154](../ADR/0154-uat-external-acceptance-gate-for-full-environments.md) § 8):

| Kind | Lives in | Measures | Built from |
|------|----------|----------|------------|
| Micro and dispatch benchmarks | beamtalk: criterion compiler benches (`just bench`), `benchmarks/dispatch-overhead` (`just bench-dispatch`), `benchmarks/vs-elixir` (`just bench-vs-elixir`), `runtime/perf/` escripts, reduction and word counts | One code path or compiler stage: is it fast, and did this PR fix it? | source |
| User-level perf gates | [beamtalk-uat](https://github.com/jamesc/beamtalk-uat): its `perf.test.ts` suite, with its limit in the owner-gated `bench/thresholds.toml` | What a user waits for: cold and warm `build`, `new` to `build` to `test`, REPL startup and eval round trip, release start, actor throughput and latency, cross-node send, registry resolve, LSP hover, completion and definition | the published bundle |

The two do not overlap. uat does not re-measure dispatch paths. beamtalk does not
gate on packaging, release-build flags, startup, install layout or registry
behaviour, which only the installed bundle shows. uat runs the previous stable
release beside the candidate and gates on the median candidate/previous ratio of
5 measured runs (after 2 warmups), at most 1.5x, on `linux-x86_64` and
`macos-arm64`; it is report-only elsewhere and with no previous release to
measure. It does not see a slow drift over several releases, each below 1.5x.
Edge runs skip perf. A nightly breach files a `performance` Bug, and a
release-candidate breach blocks promotion once the test is `blocking`. So does a
`blocking` test with no previous release to measure: the run is `inconclusive`,
not `success`. See
[testing-strategy.md § Acceptance gate (beamtalk-uat)](testing-strategy.md#acceptance-gate-beamtalk-uat).

For where time goes in real programs (the examples, a BUnit slice, exdura and symphony) rather than in
one code path, see [profiling-real-programs.md](profiling-real-programs.md) (BT-3695).

The entries below are the in-repo measurements, recorded as features land.

## SystemNavigation `sendersOf:` — xref index migration (ADR 0087 Phase 3, BT-2299)

> **Historical (BT-6269, BT-6298).** The figures below were measured with the miss-policy partition and the source-scan fallback in the read path. Both are deleted: `beamtalk_xref:sendersOf/1` is now a plain ETS row read, and an unindexed class is a defect caught by `loaded_unindexed_classes/0`, not a read-time fallback. The numbers show what the index cost then, not what a query costs now.

ADR 0087 introduces a runtime-maintained cross-reference index
(`beamtalk_xref`) so navigation queries read from ETS instead of re-parsing
every method source on each call. Phase 3 migrated `SystemNavigation
sendersOf:` to the index, with a source-scan fallback for loaded-but-unindexed
classes. The ADR commits to "sub-millisecond ETS read" vs "a few seconds on a
200-class workspace"; this benchmark confirms the order-of-magnitude win.

### Harness

`runtime/perf/bench_senders_xref.escript`. Run from the `runtime/` directory
after `just build`:

```bash
escript perf/bench_senders_xref.escript
```

It starts the full runtime + compiler, force-loads the compiled stdlib modules
(so their `on_load` hooks register the full 81-class workspace), warms the
path once, then times a single `beamtalk_xref:sendersOf/1` ETS read (plus the
miss-policy partition), averaged over 1000 iterations. The legacy source-scan
arm (walk every loaded class, fetch each method's source, call
`beamtalk_compiler:find_senders_in_source/2`) was deleted with that function
(BT-6396); the "before" figures recorded below were measured while it existed.

It also isolates the **loaded-class-set** computation the miss-policy partition
depends on (BT-2384): `beamtalk_class_registry:all_class_names/0`, a single ETS
scan. The figures below compare its predecessor `loaded_class_entries/0` with the
registry walk before it (`live_class_entries/0`, one `gen_server:call` per loaded
class); classes have had no process since ADR 0167.

### Workspace

The loaded standard library: **81 classes, >1000 methods** (the issue calls for
stdlib + ≥10 classes / ≥1000 methods; the stdlib alone satisfies this).

### Results

Query: `SystemNavigation sendersOf: #asString`

| Path | Iterations | ms/op | Hits |
|---|---|---|---|
| before (source-scan) | 5 | ~193 ms | 31 |
| after (xref ETS read), pre-BT-2384 | 1000 | ~1.0 ms | 27 |
| after (xref ETS read), post-BT-2384 | 1000 | ~0.42 ms | 27 |

**Speedup vs source-scan: ~460x** — comfortably past the 100x target, and now
**sub-millisecond** end-to-end after BT-2384.

Loaded-class set (the miss-partition input), 81-class workspace:

| Path | ms/op |
|---|---|
| registry walk (`live_class_entries/0`, O(classes) `gen_server:call`s) | ~0.40 ms |
| ETS read (`loaded_class_entries/0`, single scan + `is_process_alive/1`) | ~0.012 ms |

**~35x reduction** on the loaded-set step — and, more importantly, it no longer
scales with the workspace size, so the ~800-class workspace no longer
re-introduces the per-call cost the index was meant to remove.

### Notes

- The "after" hit count (27) is lower than "before" (31) in this raw read
  because a few stdlib classes are loaded but not yet baked into the index (a
  Phase 2 codegen gap — see below). In the real `sendersOf:`, the miss-policy
  fallback source-scans exactly those classes and restores the missing hits, so
  the migrated query returns the same set as the legacy one (verified
  byte-for-byte by the REPL-protocol E2E suite). The fallback adds cost only for
  the unindexed minority, not the whole workspace.
- **BT-2384:** the pre-BT-2384 ~1 ms "after" figure was dominated by the
  `beamtalk_class_registry:live_class_entries/0` walk (one `gen_server:call` per
  loaded class) that the miss policy needs to partition
  loaded-vs-stale-vs-missing — not by the ETS lookup itself, which is
  sub-microsecond. BT-2384 replaced that walk with a fast loaded-class ETS index
  (since BT-6238 the owners of the class-metadata rows,
  `beamtalk_class_metadata:owners/0`), so `miss_partition/1` now
  reads the loaded-class set in pure ETS with no per-class messaging. The
  remaining ~0.42 ms is dominated by the fallback source-scan of the handful of
  unindexed classes below, not the loaded-set computation.
- **Follow-up:** a handful of method-bearing stdlib classes (`Printable`,
  `TranscriptStream`, `Subprocess`) are loaded but absent from the index,
  meaning every navigation query currently source-scans them via the fallback
  and logs an `xref_miss` warning. They should be baked into `register_class/0`
  like the rest; tracked as a Phase 2 completeness gap.

## Reload re-check fan-out — xref receiver-type-key decision (ADR 0105 Phase 2, BT-2781)

ADR 0105's re-check orchestration (BT-2778) looks up a changed selector's
callers via `beamtalk_xref:senders_of/1`, which is selector-keyed with no
receiver-class component (ADR 0087's schema). The receiver-type filter that
separates real dependents from same-selector-different-receiver false
positives is not a pre-filter — it is an emergent property of re-checking
each candidate through the compiler (`beamtalk_recheck`'s moduledoc). For a
common selector this means paying a compile per candidate just to discover
it isn't a real dependent, which is why the per-reload numeric caller cap
(`recheck_caller_cap`, default 20) exists. This benchmark measures that
fan-out to decide whether ADR 0087 needs a receiver-type key (ADR 0105
Alternatives) to make the lookup precise instead of selector-wide.

### Harness

`runtime/perf/bench_recheck_fanout.escript`. Run from the `runtime/`
directory after `just build`:

```bash
escript perf/bench_recheck_fanout.escript
```

Two parts:

- **Part A (large-image survey)** — boots the full loaded stdlib workspace
  (mirrors `bench_senders_xref.escript`) and ranks every indexed sent
  selector by its distinct-caller-class count (the unit `beamtalk_recheck`
  actually caps and re-checks — `group_by_owner/1` collapses multiple sites
  in one caller class to a single candidate).
- **Part B (controlled fan-out)** — drives the real
  `beamtalk_recheck:trigger/4` orchestration (real compiler port, real xref,
  real `beamtalk_workspace_meta`) over synthetic candidate sets of 5 / 20 /
  50 / 200, with a fixed 10% real-dependent / 90% false-positive split
  (modelling a heavily overloaded common selector), at both the default cap
  (20) and uncapped. Real and false-positive candidates are interleaved by
  index so alphabetic sort order — what `apply_cap/2` actually keeps under a
  cap — doesn't systematically favour or penalise either group.

### Workspace

The loaded standard library: **103 classes** (grown from 81 at BT-2299's
measurement), **1928 indexed send sites**, **416 distinct sent selectors**.

### Results

**Part A — today's real fan-out.** 325 of 416 selectors (78%) have exactly
one distinct caller class. Ranked by **distinct caller-class count** (not
raw site count — a selector sent many times by few classes is cheaper to
re-check than one sent once each by many classes, since `beamtalk_recheck`
caps and re-checks one candidate *per caller class*, not per site):

| selector | sites | distinct caller classes |
|---|---|---|
| `delegate` | 193 | 23 |
| `ifTrue:ifFalse:` | 114 | 17 |
| `asString` | 35 | 17 |
| `error:` | 39 | 13 |
| `++` | 34 | 13 |

The script also computes this exhaustively rather than by eyeballing the
top-10 (an earlier draft ranked the "top 10" table by site count while
claiming distinct-owner order — caught in review, since the two orderings
disagree): **exactly 1 of 416 selectors** (`delegate`) has a distinct-owner
count exceeding the default cap of 20, and only by 3.

**Part B — controlled fan-out, default cap (20):**

| candidates | checked | dropped | real findings | wall-clock | ms/checked |
|---|---|---|---|---|---|
| 5 | 5 | 0 | 1 of 1 | ~240 ms | ~48 ms |
| 20 | 20 | 0 | 2 of 2 | ~730 ms | ~37 ms |
| 50 | 20 | 30 | 2 of 5 | ~750 ms | ~38 ms |
| 200 | 20 | 180 | 2 of 20 | ~760 ms | ~38 ms |

**Part B — uncapped (full candidate set checked):**

| candidates | checked | real findings | wall-clock | ms/checked |
|---|---|---|---|---|
| 5 | 5 | 1 | ~240 ms | ~47 ms |
| 20 | 20 | 2 | ~790 ms | ~39 ms |
| 50 | 50 | 5 | ~1980 ms | ~40 ms |
| 200 | 200 | 20 | ~7580 ms | ~38 ms |

### Interpretation

- **Per-check cost is flat, ~33-48 ms/candidate**, regardless of fan-out size
  — consistent with the Phase 0 spike's ~18.5 ms warm / ~58 ms cold figures
  (these synthetic candidates are fresh classes, so nearer the cold end).
  There is no quadratic or superlinear blowup as candidate count grows; cost
  scales linearly with candidates checked. **Caveat:** every synthetic
  candidate is a trivial one-method class, so this is a cost *floor* — real
  caller classes (multi-method, larger source) will compile slower per
  candidate. The floor is enough to establish "no superlinear blowup," but
  not to bound absolute worst-case per-check latency in a large real
  codebase.
- **The cap does bound worst-case latency as designed** for this class-size
  floor: wall-clock plateaus at ~700-760 ms once fan-out reaches/exceeds the
  cap, regardless of whether the true candidate pool is 20 or 200. In the
  *healthy* (non-degraded) case this stays comfortably interactive; with
  larger real caller classes the plateau would sit higher (see caveat
  above), but the *shape* — bounded regardless of true fan-out size — holds.
- **The cap silently drops most real findings once fan-out exceeds it by a
  wide margin.** At 50 candidates (2.5x the cap), only 2 of 5 real findings
  (40%) survive; at 200 candidates (10x the cap), only 2 of 20 (10%) survive
  — a **90% loss of genuine stale-caller findings**, because
  `apply_cap/2` keeps the alphabetically-first N candidates without any
  relevance ranking (its own documented limitation). This directly
  undercuts the ADR's headline promise ("only genuinely-affected callers
  surface") once a selector's real fan-out grows well past the cap.
  **Caveat:** the fixture interleaves real/false candidates uniformly by
  index, so this ~proportional loss is an *expected-value* reading; real
  class-name distributions could cluster real dependents earlier or later
  in alphabetic order, giving anywhere from ~0% to 100% loss for the same
  candidate-pool shape — the fixture demonstrates the failure mode exists
  and is severe on average, not a worst-case bound.
- **This is not purely a future risk — it is already happening today, at
  low grade.** `delegate` (23 distinct owners) already exceeds the cap of 20
  in the live stdlib image, so a reload of a class implementing `delegate`
  already silently drops re-checks for up to 3 alphabetically-last callers
  today. It has not been a *visible* problem because `delegate` is an
  internal proxy-forwarding selector (ADR 0104 territory), not one typical
  user code sends directly — but the mechanism is live now, not hypothetical.
- **Today's real stdlib fan-out (Part A) does not yet justify the xref
  receiver-type-key extension** as an urgent fix: only one real selector
  exceeds the cap, and only by 3. But the *shape* of the risk is confirmed
  and quantified by Part B: as the image grows (more classes implementing a
  common protocol selector like `size`/`at:`), the cap's failure mode is not
  a graceful latency degradation — it is a silent, severe drop in finding
  completeness.
- **Synchronous tail-latency (flagged on BT-2778's issue thread) — not
  simulated here.** A wedged/degraded compiler port was not reproduced
  (would require mocking the port's timeout path); the theoretical worst
  case remains `Cap × 30s` (the `beamtalk_compiler_server` call timeout)
  under a fully serialized, wedged port, per the BT-2778 comment. The
  *healthy*-case numbers above (cap=20 always finishes in under 1s) confirm
  this is a tail-only risk, not a typical-case one.
- **Methodology notes:** single-run timings, no explicit warmup — the N=5
  round (first to run) is consistently the slowest per-check (~45-48 ms vs
  ~33-38 ms for later rounds), most plausibly cold-start compiler-port /
  ambient-class-hierarchy effects rather than a true N=5 cost difference.
  Repeated full runs (3x) show the qualitative conclusions (flat per-check
  cost, cap-bounded latency, severe finding-loss past 2.5x the cap) hold
  consistently; the specific ms figures above should be read as
  representative, not as tight bounds. The compiler-server's ambient class
  cache is never cleared between the 8 rounds in one script run, so later
  rounds run against a larger accumulated hierarchy — a possible confound
  for absolute (not relative) timings that a from-scratch-per-round harness
  would eliminate.

### Decision (ADR 0105 Phase 2, BT-2781)

**The xref receiver-type-key extension is not implemented now, but is
warranted as a proactive (non-urgent) follow-up.** Rationale:

1. Current real-world fan-out (Part A) is within the existing cap for
   415 of 416 measured stdlib selectors; the one exception (`delegate`, an
   internal proxy-forwarding selector) exceeds it by only 3 — a small,
   already-occurring, low-visibility gap, not an urgent correctness or
   latency problem.
2. The controlled benchmark (Part B) proves the interim design's known
   limitation (cap keeps an arbitrary, non-relevance-ranked subset) is not
   theoretical: it causes a **quantified 90% loss of real findings** once a
   selector's fan-out reaches 10x the cap — a plausible future state as the
   image grows and common protocol selectors (`size`, `at:`, `do:`) accrue
   more implementors and senders.
3. The receiver-type key would fix *both* problems the cap only partially
   addresses today — it shrinks the candidate set to true dependents before
   the cap is even applied, so it is a completeness win (no more silently
   dropped real findings) as well as a latency win (fewer wasted compiles).
4. Given ADR 0105's own phased approach and that this changes ADR 0087's
   shipped schema/generation lifecycle (non-trivial migration, per ADR 0105
   Alternatives), the recommendation is to track this as a follow-up rather
   than block current phases — see BT-2798 for scope.

No regression: `bench_senders_xref.escript` (ADR 0087 Phase 3, BT-2299)
re-run alongside this benchmark, unaffected (~1400x speedup vs source-scan,
consistent with prior measurement; workspace grew from 81 to 103 classes in
the interim, expected).

### Update — `senders_of/2` implemented and measured (ADR 0115 Phase 5, BT-3220)

The receiver-type-key extension the Decision above recorded as a warranted,
non-urgent follow-up is now shipped: `recv_type` on the xref schema (Phase 2,
BT-3217), `beamtalk_xref:senders_of/2` (Phase 3, BT-3218), and
`beamtalk_recheck` wired to call it (Phase 4, BT-3219). This phase (BT-3220)
extended both harnesses to measure the shipped mechanism directly, against
this section's own methodology and numbers, rather than re-deciding whether
to build it.

**`bench_senders_xref.escript`** (workspace regrown to **109 classes, 2184
indexed send sites, 478 distinct sent selectors** at measurement time) adds a
`senders_of/1` vs `senders_of/2` comparison over the same `#asString`
selector the source-scan-vs-xref comparison above already uses, keyed on a
real loaded class (`Printable`):

| query | sites returned | ms/op (1000 iters) |
|---|---|---|
| `senders_of/1` | 37 | 0.029 |
| `senders_of/2` (`ChangedClass = 'Printable'`) | 6 | 0.050 |

`senders_of/2` costs **~1.7x** `senders_of/1` here — the added
`hierarchy_related_classes/1` walk (ancestor-chain + `direct_subclasses/1`
closure) — while narrowing 37 candidate sites down to 6 relevant ones for
this selector/class pair. Critically, **`senders_of/1` itself is
unaffected**: measured again immediately after `senders_of/2` runs against
the identical selector, its own cost is unchanged (0.029 ms/op before,
0.030 ms/op after — noise-level difference, not a regression), confirming
acceptance criterion 1 (`recv_type` is additive; `senders_of/1`'s code path
is untouched).

**`bench_recheck_fanout.escript`** adds **Part C**, the identical 10%-real/
90%-false-positive synthetic shape as Part B above, but every candidate
site now carries `recv_type` (mirroring what the real compile-time write
path populates for actual compiled code, instead of Part B's deliberately
untyped/legacy rows) — this is BT-2781's synthetic scenario, now run
through the shipped `senders_of/2` filter instead of `senders_of/1`:

**Part C — typed fan-out, default cap (20):**

| candidates | checked | dropped | real findings | wall-clock | ms/checked | total candidates (post-filter) |
|---|---|---|---|---|---|---|
| 5 | 1 | 0 | 1 of 1 | ~25 ms | ~25 ms | 1 |
| 20 | 2 | 0 | 2 of 2 | ~53 ms | ~26 ms | 2 |
| 50 | 5 | 0 | 5 of 5 | ~130 ms | ~26 ms | 5 |
| 200 | 20 | 0 | 20 of 20 | ~520 ms | ~26 ms | 20 |
| 400 | 20 | 20 | 20 of 40 | ~590 ms | ~29 ms | 40 |

Compare directly against Part B's identical-shape, default-cap row at the
same fan-out sizes:

| fan-out | Part B (untyped, pre-existing) findings | Part C (typed, BT-3220) findings | loss eliminated |
|---|---|---|---|
| 50 | 2 of 5 (60% loss) | 5 of 5 (0% loss) | yes |
| 200 | 2 of 20 (**90% loss**) | 20 of 20 (**0% loss**) | yes |

At 200 candidates (10x the cap) — the exact scenario this section's Decision
quantified as a 90% loss — the false-positive share is now excluded from
`total_candidates` by `senders_of/2` itself, **before** `apply_cap/2` ever
runs: `total_candidates` reads 20 (the true real-dependent count), not 200,
so every real dependent is checked and every one is found stale. This
confirms acceptance criterion 2: the fix is a pre-cap filter, not a
re-check-and-discard step — Part B's own numbers (unchanged, still showing
the 90% loss for untyped/legacy candidates) are the direct control for this
comparison, and remain accurate documentation of the residual gap ADR 0115
Constraint 2 leaves for `dynamic`-typed and legacy rows.

The 400-candidate row additionally confirms the cap remains a real backstop
for typed code too, once the *narrowed* pool itself exceeds it: 40 real
candidates (10% of 400) survive `senders_of/2`'s filter, and the cap (20)
then drops half of *those* — a materially different, much smaller-scale
problem than dropping 180 of 200 raw candidates the untyped path faces at
the same fan-out.

**E2E coverage:** `tests/repl-protocol/cases/adr_0115_recv_type_recheck_fanout.btscript`
exercises the identical false-positive/real-dependent shape end to end from
the REPL, via `Behaviour>>precheckCompile:source:` against real compiled
`.bt` classes (not synthetic xref fixtures, unlike the escripts above) —
proving `senders_of/2`'s filtering is reachable from the actual REPL
surface, not just correct at the EUnit level (`docs/development/
testing-strategy.md`'s "REPL command testing — use E2E" guidance).

## Leaf-change re-check fan-out (ADR 0107 Phase A, BT-2856 follow-up, BT-2873)

BT-2856 added `beamtalk_recheck:trigger_leaf_change/1`: when a live
class-body reload gives a previously-leaf class its first subclass, this
re-checks **every** live class's own recorded source against the updated
hierarchy (the same "recompile everything" strategy as `trigger_image/0`,
since no xref index exists yet for `Type`-pattern/`matchExhaustive:` sites —
see the moduledoc). Unlike `trigger_image/0`, this fires *automatically*,
once per distinct base class gaining its first subclass. BT-2873's
adversarial-review follow-up asks whether that automatic fan-out is a real
cost during a bulk load of a project (`:sync`, or a `Workspace load:` per file) with a deep class hierarchy
(finding #1), and whether a single reload introducing multiple new
hierarchies at once pays for redundant independent sweeps (finding #2),
following BT-2781's "measure, then decide" precedent.

### Harness

`runtime/perf/bench_leaf_change_fanout.escript`. Run from the `runtime/`
directory after `just build`:

```bash
escript perf/bench_leaf_change_fanout.escript
```

Two parts:

- **Part A (real hierarchy shape)** — walks the full loaded stdlib class
  hierarchy and counts classes with >= 1 direct subclass: each one underwent
  exactly one leaf -> non-leaf transition the first time its first subclass
  loaded, so this count is the exact number of `trigger_leaf_change/1`
  sweeps a from-scratch bulk load of this workspace already fires today.
  Also checks finding #2 directly: does any stdlib source file declare more
  than one class (real declarations only — `///` doc-comment examples like
  `actor.bt`'s `/// Actor subclass: Counter` are filtered out, since they
  are not real class definitions)?
- **Part B (sweep cost vs. live-class count)** — drives the real
  `beamtalk_recheck:trigger_leaf_change/1` orchestration (real compiler
  port, real `beamtalk_workspace_meta`) over a synthetic set of 5 / 20 / 50 /
  100 / 200 live class sources, to measure the sweep's wall-clock cost as a
  function of workspace size.

### Workspace

The loaded standard library: **104 classes** (1 more than BT-2781's 103 —
stdlib grows over time).

### Results

**Part A — today's real hierarchy shape:**

- **17 of 104 classes (16.3%)** have at least one direct subclass — i.e. a
  from-scratch bulk load of the full stdlib fires **17** independent
  `trigger_leaf_change/1` sweeps today.
- **0 of 104 source files declare more than one class.** Every stdlib file
  follows a strict one-class-per-file convention, so finding #2's scenario
  (a single reload making two or more superclasses newly-non-leaf at once,
  paying for N independent sweeps instead of one) **cannot occur via the
  stdlib's own bulk-load path** — `superclasses_losing_leaf_status/1`'s
  input list is a singleton on every real stdlib reload. It remains
  reachable in principle via other call sites that can install multiple
  classes from one compile unit (e.g. a REPL paste defining two `subclass:`
  statements in one expression, feeding `load_compiled_module/6`), just not
  demonstrated as occurring anywhere in the current codebase.

**Part B — sweep cost vs. live-class count:**

| live classes | checked | wall-clock | ms/checked |
|---|---|---|---|
| 5 | 5 | ~215 ms | ~43 ms |
| 20 | 20 | ~684 ms | ~34 ms |
| 50 | 50 | ~1740 ms | ~35 ms |
| 100 | 100 | ~3620 ms | ~36 ms |
| 200 | 200 | ~7440 ms | ~37 ms |

### Interpretation

- **Per-check cost is flat, ~34-43 ms/candidate**, consistent with
  `trigger/4`'s own measured ~33-48 ms/candidate (BT-2781) — no
  superlinear blowup; `trigger_leaf_change/1` costs scale linearly with the
  live-class count, same shape as `trigger_image/0`.
- **Projected worst-case cost of today's real stdlib bulk load:** 17 sweeps
  at up to ~3.6 s each (the full 104-class workspace size, an upper bound
  since earlier transitions in the load see a smaller live-class set) is up
  to **~61 s of serialized background compiler-port work**; a more
  realistic estimate (transitions roughly spread through the load, so the
  average sweep sees about half the final live-class count) is **~25-30 s**.
  This is not a *blocking* cost — `spawn_leaf_change_recheck/1` already
  keeps every sweep off the reload's own response path, queued through
  `beamtalk_workspace_shape_recheck_worker`'s single-worker serialisation
  (bounding concurrent compiler-port contention from this path to 1, same as
  every other ADR 0105 mechanism) — but it is a real, non-trivial tail of
  background compiler-port contention that other clients' hover/completion/
  save requests queue up behind for tens of seconds after a full bulk load
  "finishes" from the loading client's point of view, and it grows linearly
  with both hierarchy depth (more leaf-change events) and workspace size
  (more expensive per sweep).
- **Finding #2 has zero measured benefit today** (0 of 104 files could ever
  trigger it) but remains cheap, mechanical, and strictly non-regressive to
  fix given the code path already exists for other reload sites capable of
  installing multiple classes at once.

### Decision (BT-2873)

**Cross-reload debouncing/batching for finding #1 (collapsing the 17
separate bulk-load sweeps above into one) is not implemented now.** The
measured cost (tens of seconds of serialized, off-response-path background
work for a full from-scratch stdlib load) is real but bounded, self-healing
(resolves once the bulk load's queued sweeps drain), and — unlike BT-2798's
xref receiver-type-key finding — does not cause any *lost* findings or
incorrect behaviour, only a temporary latency/contention tail. It also only
manifests on a full/deep bulk load (`:sync` of a whole project or a
large chunk of it), not on the ordinary single-class-at-a-time edit loop
interactive development mostly consists of. Implementing genuine
cross-reload debouncing (coalescing multiple queued `{leaf_change, _}`
messages arriving within a short window into one combined sweep) would
require the worker to peek ahead in its own mailbox or add a delay/timer
state machine — meaningfully more complexity than this proactively-filed,
non-urgent finding currently justifies, mirroring BT-2798's own "quantify,
document, defer" resolution for a similarly-shaped bounded cost. Revisit if
real-world bulk loads of deep hierarchies are reported as actually
regressing interactive responsiveness.

**Finding #2's same-reload batching is implemented** (`beamtalk_recheck:
trigger_leaf_change/1` now takes the full list of newly-non-leaf
superclasses from one reload event and runs a single sweep attributing
findings to whichever of them a diagnostic names, instead of
`maybe_trigger_leaf_change_recheck/1`'s previous one-sweep-per-superclass
`lists:foreach`) — free today given the stdlib's one-class-per-file
convention (0 measured benefit), but a correct, low-risk fix for any other
reload path capable of installing multiple classes at once.

No regression: `bench_recheck_fanout.escript` (BT-2781) and
`bench_senders_xref.escript` (BT-2299) unaffected by this change (neither
touches `trigger_leaf_change/1` or its call sites).

## Self-hosting cost: pure-BT enumeration vs native primitives (BT-2692 / BT-2708)

A spike for the de-primitivization direction: how much slower is a pure-BT
collection method (built on `do:`/`inject:into:` and dispatched per element)
than the native `@primitive`? This determines whether the per-class enumeration
overrides (`List`/`Array` re-implementing `Collection`'s `collect:`/`select:`/…)
are worth removing, and what self-hosting the aggregates (BT-2711) would cost.

### Harness

`runtime/perf/bench_collect_selfhost.escript`. Run from `runtime/` after
`just build`:

```bash
escript perf/bench_collect_selfhost.escript
```

Compares, on a `List` receiver (outputs asserted identical):
- `collect:`/`select:` — native `bt@stdlib@list` `@primitive` vs the pure-BT
  `bt@stdlib@collection` versions (`do:`/`inject:`-based).
- `sum` — native `beamtalk_collection:sum/1` (`lists:foldl`) vs the
  `inject:into:` + `+` block a self-hosted `sum` would compile to.

### Results (N = 100 000)

| Op | native µs/op | pure-BT µs/op | ratio |
|----|---|---|---|
| `collect:` | ~1100 | ~10800 | **~10×** |
| `select:`  | ~670  | ~12200 | **~18×** |
| `sum`      | ~363  | ~870   | **~2.4×** (was; see BT-2713 below) |

Ratios hold at N = 1000 (collect ~13×, select ~16×, sum ~2.5×).

### Interpretation

The cost is **per-element BT-level dispatch**, and it splits by operation shape:

- **List-building** (`collect:`/`select:`/`reject:`/`flatMap:`): 10–18×. Each
  element pays a dispatched `addFirst:` to build the result cons, plus a
  `reversed` second pass and `species withAll:`, vs native's single tight
  `lists:map`/`filter`. **Conclusion: keep these `@primitive`** — self-hosting
  them is a major regression.
- **Reducing** (`sum`/`max`/`min`/`count:`): ~2.4× originally. Single fold, no
  list building, so the gap is pure machinery, not arithmetic. The original
  reading blamed "double-fun-indirection" (the arg-swap wrapper around the
  block). That was **wrong** — see BT-2713.

### BT-2713: leaner `inject:into:` — the real cause was the loop's register layout

`beamtalk_collection:inject_into/3` used to wrap the block in a `lists:foldl`
arg-swapper (`fun(Elem, Acc) -> Block(Acc, Elem) end`). Removing that wrapper in
favour of a hand-rolled fold turned out to make **no difference** (~0%): on a
controlled best-of-N micro-benchmark, `lists:foldl`+wrapper and a hand-rolled
fold that calls `Block(Acc, Elem)` directly both clocked ~900 µs/op. The extra
fun call was not the bottleneck.

The real lever (OTP 28 BEAM JIT) is **which argument carries the accumulator in
the recursive loop function**:

| fold loop shape (block still called `Block(Acc, Elem)`) | µs/op | vs native |
|---|---|---|
| `lists:foldl` + arg-swap wrapper (old) | ~940 | ~1.8× |
| hand-rolled, accumulator in the *middle* arg `(List, Acc, Block)` | ~900 | ~1.8× |
| hand-rolled, accumulator as the *last* arg `(List, Block, Acc)` | ~590 | **~1.1×** |
| native `lists:foldl` baseline (`Fun(Elem, Acc)`) | ~510 | 1.0× |

Threading the accumulator as the loop's **last** argument (list first, block in
the middle) lets the JIT keep it in a register the fun-call ABI doesn't disturb,
recovering ~1.6× and landing within ~1.1–1.3× of native — *without* touching the
block call (BT blocks are unavoidably accumulator-first, `Block(Acc, Elem)`).
`inject_into/3` now uses that shape, so every inject-based pure-BT fold is leaner
at once. Re-measured `sum`-via-`inject:` ratio: **~1.1–1.3×** (N = 100 000),
down from ~1.8–2.4×.

### Takeaways

- Per-element collection primitives are **earned** — de-primitivization should
  not target hot per-element paths.
- Reducing/fold-based aggregates are now within ~1.1–1.3× of native after
  BT-2713; self-hosting them (BT-2711) is no longer a ~2.4× tax.
- On the BEAM JIT, a tail-recursive fold's **accumulator-argument position**
  matters more than fun-call count. Accumulator-last is the fast shape; prefer
  it for hot hand-rolled folds.

### Arithmetic operator guard vs bare BIF (BT-2709)

Phase 1 makes `+ - * /` dispatchable messages. A statically-numeric receiver
(numeric literal, `self` in `Integer`/`Float`, a `:: Integer/Float/Number`
param, or a `self.<field>` read) keeps the **bare** `erlang:'+'`; any other
receiver emits a runtime `is_number` guard that picks the BIF for numbers and
`beamtalk_message_dispatch:send/3` for objects. Two cases measure it: `bench_guard/0`
(a tight add-loop — the worst case) and `bench_guard_fold/0` (a `lists:foldl`
accumulator — the realistic shape `sum`/`inject:into:` compile to).

| Case | overhead | ratio |
|------|---|---|
| `bench_guard` — tight add-loop (N = 5M adds) | ~5.5 ns/add | **~2.7–3.0×** (run-dependent) |
| `bench_guard_fold` — foldl accumulator (N = 1M elems) | **~0.5 ns/elem** | **~1.09×** |

#### Interpretation

- The ~3× tight-loop ratio is the **worst case**: in a loop that does nothing but
  add, the guard is a large fraction of the work. What matters in real code is the
  **absolute** ~5 ns/add — and once it's one step in a larger expression the ratio
  collapses: the realistic fold A/B measures only **~1.09× (~0.5 ns/elem)**.
- It applies **only to the guarded path**. The bare fast path — all hot stdlib
  arithmetic and ~95% of user code — is byte-for-byte unchanged and pays nothing
  (asserted by codegen regression tests in `crates/beamtalk-codegen/src/core_erlang/tests/expressions.rs`).
- The guarded path includes synthetic fold accumulators (e.g. the `I + 1` index
  increment compiled for `do:`/`eachWithIndex:`), since codegen can't statically
  prove the accumulator is numeric. **Measured, this is negligible** (~1.09× on a
  bare foldl, and pure-BT collection iteration is already dominated 10–18× by
  per-element *dispatch*, not the add). So returning fold accumulators to the bare
  path (by teaching `receiver_is_statically_numeric` about numeric-seeded
  accumulators) is **not worth pursuing** — recorded here so the decision isn't
  re-litigated.

### Number-on-the-left arithmetic coercion — try/catch vs bare BIF (BT-3265, ADR 0116)

ADR 0116 adds double-dispatch coercion so `5 + aVector`-shaped expressions
(numeric operand on the left, non-numeric operand on the right — a case the
guard above has no answer for) dispatch to a reflected `plusFromNumber:`-style
method instead of crashing with a raw `badarith`. The compile-time skip
(`receiver_is_statically_numeric` applied to the right operand, same rule
already applied to the left) means a `total + delta`-shaped call site — right
operand statically numeric — never enters this mechanism at all: codegen
emits the identical bare BIF it always has, with no `try` whatsoever. Only a
right operand whose type is genuinely unknown at compile time (`5 + aVector`)
gets wrapped in the `try`/`catch`/`is_number`/`send_number_coercion` shape
(§ Dispatch mechanism of the ADR).

This turns the ADR's own de-risking spike (a hand-written, standalone `.core`
module measured ad hoc) into a permanent benchmark against the real codegen
output (BT-3263), in `bench_number_coercion/0` and
`bench_number_coercion_dispatch/0` (`runtime/perf/bench_collect_selfhost.escript`),
mirroring `bench_guard/0`'s own methodology (same tight-loop shape, same
`N`/`Reps`, same `min_us` best-of sampling).

| Case | overhead | ratio |
|------|---|---|
| `bench_number_coercion` — `total + delta` shape (bare BIF, no `try`) vs `bench_guard`'s own `Bare` (N = 5M adds) | noise-level (~0.2%) | **~1.00×** — statistically the same code |
| `bench_number_coercion` — `5 + aVector` shape, happy path (`try`/`catch`/`is_number`, never fails) vs bare (N = 5M adds) | ~8.7–8.8 ns/add | **~7.2×** (run-dependent — see below) |
| `bench_number_coercion_dispatch` — `5 + "not a vector"`, dispatch actually fires (real `send_number_coercion/4`, DNU + hint) (N = 20 000) | — | **~12.1 µs/op** |

#### Interpretation

- **Zero-cost claim, confirmed empirically.** The `total + delta` row is not a
  new code path — it's the same bare `erlang:'+'` loop `bench_guard/0`
  already measures as `Bare`, run again here to give an explicit before/after
  data point for this ADR rather than relying solely on "the codegen test
  asserts no `try` is emitted." Both runs landed within ~0.2% of each other
  (~7046–7083 µs/loop across two full runs) — noise, not a regression. This
  is the structural guarantee (§ Dispatch mechanism's "Trigger condition,
  refined") getting an empirical check: `total + delta` truly pays nothing.
- **The `try`/`catch` happy-path cost is comparable to the already-accepted
  `is_number` guard's, on the same sandbox, same run** — exactly the ADR's
  own conclusion. `bench_guard`'s guard-vs-bare ratio measured in the same
  run as the table above came out to **~6.75×**, next to this mechanism's
  **~7.2×** — the same ballpark, not dramatically worse, consistent with the
  ADR's Implementation § De-risking spike claim that the `try`/`catch`
  wrapper contributes only a small fraction beyond what the `is_number` check
  itself already costs.
- **Run-dependent, confirmed again.** This doc's own `bench_guard` entry
  above records **~2.7–3.0×** from an earlier measurement run; this session's
  re-measurement of that *same, unmodified* benchmark came out to **~6.75×**
  on this sandbox — matching the ADR's own de-risking-spike finding that its
  sandbox reproduced `bench_guard/0` "well outside" the recorded range. The
  **relative** comparison (this mechanism vs. the guard it sits next to, same
  run, same hardware) is the trustworthy reading; neither ratio's absolute
  value is portable off the machine it was measured on. Both figures above
  came from two consecutive full script runs on the same sandbox and agreed
  with each other to within ~1%, so the run-to-run variance is a
  machine/scheduling effect, not measurement noise within a single run.
- **The dispatch-triggering reference point (~12.1 µs/op) is orders of
  magnitude slower than the happy-path `try`, as expected** — it exercises
  the real `beamtalk_message_dispatch:send_number_coercion/4` (`RightClass`
  lookup, DNU class/selector match, hint formatting via `io_lib:format`,
  re-raise), not a stub, using the ADR's own REPL example (`5 + "not a
  vector"`, § REPL example). This cost is paid **only** on the already-
  failing path — never on the happy path the two rows above measure — the
  same "catch cost is exclusive to the failure path" property the ADR's
  § Dispatch mechanism argues for.
- Applies **only to the residual call sites this ADR's compile-time skip
  doesn't remove** — right operand type genuinely unknown at compile time.
  All hot stdlib arithmetic and `total + delta`-shaped user code (the
  overwhelming majority) is byte-for-byte unchanged and pays nothing,
  asserted by codegen regression tests in
  `crates/beamtalk-codegen/src/core_erlang/tests/expressions.rs`
  (`test_number_coercion_bare_bif_unaffected_for_total_plus_delta` and
  siblings).

## Array backing: map (current) vs alternatives — does Vector earn its place? (BT-2696)

BT-2696 proposed a bit-partitioned-trie `Vector` on the premise that core lacked
an indexed sequence. It doesn't: `Array` already provides O(log n) random access
+ persistent `at:put:`, backed by a canonical index→value map (ADR 0090 / BT-2680,
chosen *for* `=:=`/`phash2` correctness after the Erlang `array` module's
copy-on-write cache broke equality). This benchmark asks whether a faster backing
(what a trie resembles) would justify the correctness cost.

### Harness

`runtime/perf/bench_array_backing.escript` — single random `at:`/`at:put:`
(persistent: each op on the original structure, result discarded), comparing the
current `beamtalk_array` map backing against raw `maps`, the Erlang `:array`
module, a raw tuple, and a list.

### Results (N = 100 000, 200k random ops)

| op | `beamtalk_array` | raw map | `:array` | tuple | list |
|----|---|---|---|---|---|
| `at:`    | 135 ns | 76 ns | **45 ns** | 18 ns | O(n) |
| `at:put:`| 377 ns | 311 ns | **154 ns** | O(n) | — |

`at:put:` is flat across N=1k→100k (374→377 ns) — O(log n), no degradation.

### Conclusion

- The current map-backed `Array` is sub-microsecond and **canonical** (correct as
  a Dictionary/Set key). Good enough for a general indexed sequence.
- `:array` (≈ a trie's profile) is ~2–3× faster but is *exactly* the backing
  ADR 0090 rejected for breaking `=:=`. A bit-trie `Vector` inherits that
  tradeoff. **Not worth trading correctness for 2–3× on an already-sub-µs op.**
- **No perf justification for a `Vector` class or a backing swap. BT-2696 closed.**
- Minor optional win: `beamtalk_array:at` adds ~2× over raw `maps:get` (it
  recomputes `maps:size` for the bounds check each call) — trimmable, low priority.

## Selector-aware UTF-8 scan skip — dynamic dispatch on large binaries (BT-3033)

> Historical: BT-4173 replaced the representation (tagged `{beamtalk_string,
> Bin}` Strings vs bare-`binary()` Binaries), so dispatch classifies by
> representation in O(1) and the scan below no longer exists. Kept for the
> archaeology of what it measured.

BT-2999 made `module_for_value/1` classify a bare binary by `is_utf8/1`
(String vs Binary) on every dynamic send, replacing an O(1) `is_binary` guard
with an O(byte_size) validating scan. That cost only bites for **large,
valid-UTF-8** binaries sent to **dynamically**-typed receivers: repeatedly
messaging the same multi-megabyte binary re-scans it every send, so an
N-iteration loop over one large binary is O(N x size). This benchmark
establishes that baseline and measures the fix: for selectors where String
and Binary behave identically (`byteAt:`, `byteSize`, `part:size:`,
`concat:`, `toBytes`, `asStringUnchecked`, `asBase64`, `asBase64Url`,
`asHex` — see `is_string_binary_shared_selector/1`), `send/3` and
`responds_to/2` now skip the scan entirely via `module_for_value/2`.

### Harness

`runtime/perf/bench_string_binary_dispatch.escript`. Run from the `runtime/`
directory after `just build`:

```bash
escript perf/bench_string_binary_dispatch.escript
```

For each binary size, sends `byteAt:` dynamically (`beamtalk_primitive:send/3`,
no static type annotation) in a loop over the *same* receiver, 2000 times:

- **before** — the pre-fix path, simulated inline (`is_utf8/1` then dispatch)
  since `module_for_value/1` itself is unchanged and still used by callers
  without a selector in hand.
- **after** — the real current `send/3` path (`module_for_value/2`, skips the
  scan for `byteAt:`).
- **after, `size`** — a contrasting selector that genuinely differs between
  String and Binary, so it must (and does) keep paying the scan — proving the
  fix is selector-specific, not a blanket skip.

A sanity check asserts all three paths agree with `binary:at/2` on a sample
index before timing starts, so the speedup isn't a correctness regression in
disguise.

### Workspace

Valid-UTF-8 (ASCII) binaries of 1 KB, 64 KB, and 1 MB — the sizes BT-2999's
own measurements used, plus the >=1 MB acceptance-criteria size.

### Results (K = 2000 dynamic sends per size)

| size | before (always scans) | after (`byteAt:`, skips) | speedup | after (`size`, still scans) |
|---|---|---|---|---|
| 1 KB | 0.670 us/op | 0.214 us/op | ~3.1x | 2.954 us/op |
| 64 KB | 28.878 us/op | 0.192 us/op | ~150x | 148.439 us/op |
| 1 MB | 368.910 us/op | 0.224 us/op | **~1650x** | 2389.153 us/op |

**Note:** these numbers were captured before a follow-up fix added a
`beamtalk_extensions:has('String', Selector)` guard to the fast path (a
review-caught correctness gap: an ADR 0066 `String` extension on one of the
9 shared selectors must not fire for a genuinely non-UTF-8 receiver). That
guard is a single `ets:member` check, negligible next to the numbers above —
re-measure if the table is ever regenerated, but no material change is
expected.

### Interpretation

- **`byteAt:`'s cost is now flat (~0.2 us/op) regardless of receiver size** —
  the scan it used to pay is gone, and what's left is ordinary dispatch
  overhead. The N-iteration-over-one-large-binary case the issue was filed
  for goes from ~369 us/send to ~0.22 us/send at 1 MB.
- **`size` is deliberately unaffected** (in fact its per-op cost is *higher*
  than the simulated `is_utf8/1`-only "before" row, since it pays both the
  scan in `module_for_value/1` — `size` is not in the shared-selector set —
  *and* String's own O(size) grapheme count once dispatched). This is
  expected and correct: `size` means different things on String vs Binary,
  so it must keep discriminating.
- Confirms BT-2999's own measurements (~0.4 ns/byte scan cost) at all three
  sizes, and confirms the fix removes exactly that cost for the selectors
  it's safe to remove it for.

### Decision (BT-3033)

**Implemented approach 1/2 from the issue** (selector-aware skip, backed by a
build-time-checked selector set rather than a purely hand-maintained one):
`beamtalk_primitive:is_string_binary_shared_selector/1` lists the `binary.bt`
instance selectors `string.bt` does not redefine, and
`crates/beamtalk-cli/src/commands/build_stdlib/mod.rs`'s
`test_binary_string_shared_selectors_stay_in_sync` recomputes that same set
from the real `.bt` sources on every `cargo test` run, failing if either file
changes the override relationship the hardcoded Erlang list assumes — the
fragility the issue flagged for approach 1 is caught by CI, not left to
manual vigilance. `class_of/1` and every selector not in the shared set are
untouched and still pay the full `is_utf8/1` scan, so dispatch stays exactly
as consistent with `class` as BT-2999 made it.

### Follow-up: route straight to `bt@stdlib@binary` (BT-3049)

BT-3033's initial fast path routed to `'bt@stdlib@string'` for the 9 shared
selectors. Since none of them are locally defined in `string.bt`, that
module's compiled `dispatch/3` re-checks `beamtalk_extensions:lookup/2` for
a `String` extension and then delegates to `'bt@stdlib@binary'` anyway — a
redundant hop the fast path pays on every shared-selector send. Since all 9
selectors are locally defined on `Binary`, and ADR 0066 forbids an `extend`
from overriding a class-body-defined method, `Binary` itself can never have
a competing extension for one of them — so once the `String`-extension
check (already required for correctness, see above) passes, routing
straight to `'bt@stdlib@binary'` is safe and skips that hop entirely.

**Isolated measurement** (`bench_hop/0` in the same escript, 1 MB binary,
200,000 direct `dispatch/3` calls, no `send/3` wrapper — isolates the hop
cost from `module_for_value/2`'s own ~40-200 ns of overhead):

| path | us/op |
|---|---|
| via `'bt@stdlib@string'` (old: extra hop + extension re-check) | 0.214 |
| via `'bt@stdlib@binary'` (new: direct) | 0.036 |

**~6x reduction on the isolated hop** — consistent across repeated runs
(0.21-0.22 vs 0.035-0.04 us/op). In the full `send/3` pipeline (the `after`
rows in the table above), this shows up as a smaller, noisier effect since
`module_for_value/2`'s own checks (selector match, `extensions:has`) and
`send/3`'s dispatch wrapper dominate the ~0.2 us total — the removed hop was
a large fraction of a small number, not a large fraction of the whole path.

**Decision:** implemented — `module_for_value/2`'s shared-selector branch
now returns `'bt@stdlib@binary'` directly (see `beamtalk_primitive.erl`'s
doc comment on `module_for_value/2` for the ADR 0066 argument this relies
on). `test_binary_string_shared_selectors_stay_in_sync` gained a note that
it can't see `extend`-registered overrides (ADR 0066), documenting the
guarantee boundary the issue asked for.

## Class-side self-send cost (BT-3666 / BT-3669 / BT-3675, measured in BT-3676)

> **Historical.** The per-scope token, commit, export and `class_var_scope_*` helpers measured below were deleted by [ADR 0130](../ADR/0130-class-variables-live-in-the-class-process.md) (class variables now live in the class process). The harness section still describes the current method; for the current numbers see [ADR 0130 Phase 0](#adr-0130-phase-0-single-home-class-variables-perf-spike-and-gates-bt-3702), in particular its final gate summary.

### Harness

`runtime/perf/self_send_bench` is a small Beamtalk package whose `SsbMain run`
times 200,000 self-sends per case (after a 1,000-iteration warmup) and prints
`PERF: <case> <ns>ns/op` to stderr:

```bash
cd runtime/perf/self_send_bench
beamtalk run SsbMain run
```

It is not part of `just perf` (`rebar3 eunit --dir=perf` only runs the Erlang
suite in `runtime/perf/beamtalk_perf_tests.erl`). Run it on a quiet machine,
build the compiler and stdlib for the commit under test first, and compare
**interleaved** runs (A, B, A, B, ...) by median; run-to-run spread on one box
is roughly +/-15%.

### Results (ns/op, median of 6 interleaved runs, 4-core VM, otherwise idle)

Baseline is `f12484e06` (the parent of BT-3666, with the bench directory copied
in); "before" is `d8e35f815`; "after" is the BT-3676 change.

| case | profile | baseline | before | after |
|---|---|---|---|---|
| class self-send, open class | debug | 106 | 469 | 338 |
| class self-send, open class | release | 97 | 449 | 291 |
| class self-send, sealed class | debug | 102 | 103 | 106 |
| class self-send, sealed class | release | 101 | 100 | 100 |
| actor self-send, open | debug | 89 | 104 | 107 |
| actor self-send, open | release | 87 | 106 | 101 |
| actor self-send, sealed | debug / release | 67 / 66 | 70 / 81 | 73 / 70 |

"release" is the release-profile Rust CLI; the Erlang runtime is built by
rebar3 either way. Min-max spread of the open class-side case is 272-379 ns
(after, debug) and 249-383 ns (after, release); runs of the same side differ by
up to ~40%, so the baseline-to-before gap (4x) is far outside noise but the
before-to-after gain (about 30-35%) is only moderately so.

### Where the open class-side cost went

An open class's self-send inside a block or loop pays, per iteration: one
`make_ref` (the scope token), `class_var_scope_read`, the
`class_self_direct_ok` guard, `class_var_scope_commit` and
`class_var_scope_export` (BT-3675). Standalone microbenchmarks of each helper
(debug runtime, `erl` shell) put the commit/export process-dictionary
read-modify-write at ~25-100 ns, the `make_ref` at ~30 ns, and the guard's
`ets:whereis/1` at ~50-90 ns plus ~30 ns for its two `persistent_term` reads.
BT-3676 replaces the `ets:whereis/1` with a `persistent_term` readiness flag
(`beamtalk_class_shadow_flags:is_ready/0`).

Skipping the per-send commit when the callee returned the same `ClassVars`
term was also tried (it brought the open class-side case to ~185-198 ns), but
it was dropped: the arm refresh `take`s only its own token and falls back to
the lexical version, so a skipped commit changes what a later refresh sees
(it flipped the pinned `testBlockPassedToClassSideHomInLoopBody` answer), and
doing it safely means changing the refresh's fallback at three codegen sites.
That is the remaining ~190 ns over baseline and needs a follow-up with a
proper design. The actor open self-send increase (~85 to ~105) comes from
BT-3666's late binding and was not profiled.

### `NestedImprovementRatio >= 1.5`

`block/nested_list_op_improvement` in `beamtalk_perf_tests.erl` compares two
hand-written Erlang functions in `bench_block_threading.erl` (a StateAcc map
vs an expanded tuple); it exercises no Beamtalk codegen or class dispatch. It
is flaky near its threshold: over 4 (baseline) and 5 (main) runs the ratio
ranged 1.34x to 1.88x, on both the pre-BT-3666 baseline and current main (the
tuple variant is bimodal, ~730 us or ~930 us).

### BT-3690: re-measurement, profile and what changed

Same method as above (`cd runtime/perf/self_send_bench && beamtalk run SsbMain run`), idle 4-core VM
(`uptime` load 1.6-1.9 is the benchmark's own BEAM; nothing else ran), 7 interleaved rounds per side
and CLI profile, medians in ns/op with the min-max in brackets. The bench gained one case,
`class_self_send_open_in_arm` (`1 to: n do: [:i | i > 0 ifTrue: [self foo]]`), so the arm refresh and
BT-3683's extra read are measured. Baseline is `f12484e06` (parent of BT-3666 with the bench directory
copied in), "main" is `bcb40b028`, "after" is BT-3690. The bench's `_build` is deleted before each
side's first run (`beamtalk run` skips recompilation when only the compiler changed).

| case | profile | baseline | main | after BT-3690 |
|---|---|---|---|---|
| class self-send, open (defining class) | debug | 115 [114-124] | 354 [341-452] | 215 [208-221] |
| class self-send, open (defining class) | release | 119 [111-134] | 373 [326-401] | 216 [210-231] |
| class self-send, open, in an `ifTrue:` arm | debug | 161 [154-167] | 572 [543-679] | 287 [275-358] |
| class self-send, open, in an `ifTrue:` arm | release | 156 [153-178] | 567 [531-707] | 289 [274-303] |
| class self-send, sealed | debug / release | 116 / 115 | 119 / 116 | 118 / 117 |
| class self-send via a subclass receiver (walk) | debug / release | 127 / 128 (statically bound, ignores the override) | 1770 / 1800 | 1559 / 1545 |
| actor self-send, open | debug / release | 99 / 99 | 122 / 123 | 121 / 125 |
| actor self-send, sealed | debug / release | 76 / 83 | 89 / 86 | 85 / 84 |

The "release" CLI changes only the Rust compiler; the generated code and the Erlang runtime are the same
for both, so the two rows of a pair are two samples of the same thing (their spread is the noise floor).

**BT-3683's extra scope read costs nothing measurable.** Debug, 7 interleaved rounds, `bcb40b028` vs its
ancestor `8bb07e752` (before #4130): open send 364 [356-432] vs 369 [350-407], open send in an arm
577 [536-651] vs 586 [540-619].

**15% target: not met.** The defining-class open send is about 1.8x the baseline after the change
(215 vs 117), down from about 3.1x. 41% less time than main for the plain send, 49% less in an arm.

#### Profile of the per-send path

Microbenchmarks in an `erl` shell against the real `beamtalk_class_dispatch` / `beamtalk_class_shadow_flags`
modules (3-5 million iterations, loop overhead subtracted; the numbers are run-dependent by a few ns):

| step of an open-class send in a loop | cost |
|---|---|
| `make_ref()` for the closure region's token | ~12 ns (28 ns with its map store) |
| `class_var_scope_read/3` (pdict get + map lookup) | ~14 ns |
| `class_self_direct_ok/4`: 3 `persistent_term` reads | ~75 ns (a present key ~21 ns, a missing key ~8 ns, a freshly built tuple key +9 ns) |
| `class_var_scope_commit/3` (pdict get, map put, pdict put) | ~46 ns |
| `class_var_scope_export/3` with an entry to move | ~85 ns (with no entry: ~15 ns) |
| token + read + commit + export together | ~150-180 ns |
| same without the commit (plain reply) | ~60 ns |
| one pdict get + put of a one-key map | ~31 ns |

The commit (and the export it feeds) was the largest piece: about 120 ns of the machinery. Changes the
profile supports, all taken:

1. **Commit only a reply that may have changed the class variables** (codegen, ADR 0110 amendment BT-3690).
   Sends with a block literal argument keep the unconditional commit. Measured effect: ~360 to ~220 ns.
2. **One inlined guard function** (`beamtalk_class_shadow_flags:direct_call_ok/2`): the shadow flags first (a
   missing key is the cheap lookup), then readiness, with no intermediate calls. 79 to 58 ns in isolation.

Not taken, with the reason:

- *Merging the flag reads into one key.* The `extension` flag is written under a per-tag lock by arbitrary
  processes and the `runtime_fun` flag by the single class writer (then the class process); one combined key needs a common writer lock
  (the `beamtalk_class_shadow_flags` moduledoc explains why they are separate). Readiness (BT-3676) is pinned
  by `beamtalk_class_shadow_flags_tests`. Floor with three reads: ~55 ns, about a quarter of what is left.
- *Skipping the token or the pre-call read for a callee known not to write or read class variables.* In the
  guard-true branch the callee is statically `class_foo`, but the other branch (a subclass receiver) needs
  both, the token is bound once per scope entry before the branch, and "does not read class variables" is a
  new whole-class fixed point next to `compute_class_var_mutating_selectors`. It would save ~15 ns (read)
  plus the export; not worth a new analysis in a path the lost-write bugs came from.
- *`unique_integer()` instead of `make_ref()` for tokens:* ~8 ns, and it changes the token type everywhere.
- *Per-token process-dictionary keys instead of one map:* slower (246 vs 179 ns).

What remains per send (~100 ns over the baseline): guard ~55, token ~12-26, read ~14, export ~15, extra reply
`case`s. Removing the guard needs a different invalidation scheme (a per-selector "overridden anywhere"
flag, which would also speed up the subclass walk); removing the token needs the scope to be lazy. Both are
design changes, not tuning.

The subclass-receiver walk (`class_self_send_inherited_override`, ~1.5 us) is the cost of reaching an override
(`class_self_send/4` hierarchy walk); it was ~1.7 us before, it improves only through the shared pieces.

#### Actor open self-send

Profile (isolated, `erl` shell with the compiled `ssb_open_actor`): an open actor's `self foo` compiles to
`maps:get('__class_mod__', StateAcc, M)` + a dynamic call of `ClassMod:safe_dispatch('foo', [], StateAcc)`,
whose body calls `beamtalk_actor:make_self(State)` (the actor's real state has no `$beamtalk_class` key, so
`class_of/1` takes the `function_exported` + `Mod:class_name()` path), enters a `try`, calls `dispatch/4` and
returns a `{reply, Result, State}` that the call site unpacks. Measured with the real (untagged) state:
`make_self/1` ~55 ns, so about 45% of the ~125 ns send and the only piece worth a change; `dispatch/4` itself
is ~10 ns. The sealed actor calls the method directly (~84 ns).

A runtime-only change to `make_self` (read `__class_mod__` once, a `class_and_mod/1` helper) measured
61 vs 77 ns when called inline in the microbenchmark but gave no difference through the generated code
(122 vs 121 ns debug, 9 rounds), because the helper call and its tuple cost what the second lookup saved. It was
not kept. The real saving is for the call site to pass the `Self` it already has (a `safe_dispatch/4`, ~50 ns
or ~40% of the open actor send, getting it to about the sealed actor's cost); that was done in BT-3692
(below). The +25% over the baseline (99 vs 122-125) was the BT-3666 late binding and is intentional.

##### BT-3692: `safe_dispatch/4` (caller passes `Self`)

Every actor module now exports `safe_dispatch/4 (Selector, Args, Self, State)`, which holds the try/catch.
`safe_dispatch/3` (used by `handle_call`/`handle_cast`/`handle_info`/`init`, which only have `State`) builds
`Self` and delegates to `/4`. Since BT-4265 it builds `Self` inline from the class and module codegen knows
when `State` is the module's own (its `__class_mod__`, no `$beamtalk_class` tag), and calls `make_self/1` only
for any other state. The open self-send call site passes its in-scope `Self`:

```erlang
let _SDArgs = [Args] in
let _ClassMod = call 'maps':'get'('__class_mod__', State, 'module') in
  case call 'erlang':'function_exported'(_ClassMod, 'safe_dispatch', 4) of
    <'true'>  -> call _ClassMod:'safe_dispatch'('sel', _SDArgs, Self, State)
    <_>       -> call _ClassMod:'safe_dispatch'('sel', _SDArgs, State)
  end
```

The `'false'` arm is for a receiver module compiled by an older compiler (no `/4`), for example a stale package
beam subclassing a recompiled class during a hot reload or release upgrade: it falls back to `/3` instead of
raising `undef`. The `/3` entry stays exported for exactly this reason.

Method: `runtime/perf/self_send_bench`, `beamtalk run SsbMain run`, debug CLI, 7 interleaved rounds
(before, after, before, after, ...), each side compiled once with its own compiler. "before" is `fcacac843`
(origin/main), "after" is this change. ns/op, medians with min-max. **The machine was shared and noisy** (the
"before" open case ranged 158-557 ns within one side), so only the paired ratios mean anything, not the
absolute values (which are also higher than the idle-VM figures above).

| case | before | after | after/before |
|---|---|---|---|
| actor self-send, open | 183 [158-557] | 75 [68-198] | 0.41 |
| actor self-send, inherited override (open) | 166 [135-190] | 69 [65-119] | 0.42 |
| actor self-send, sealed (unchanged code, control) | 132 [111-318] | 130 [123-235] | 0.98 |

The sealed case is untouched by this change and is the control: it is equal on both sides, so the open-case drop
is not a machine-state artifact. After the change the open send is at or below the sealed actor's cost.

#### `NestedImprovementRatio >= 1.5`

Reproduced: in a full `rebar3 eunit --dir=perf` run the ratio was 1.43x (StateAcc median 1557 us, tuple 1092 us),
while a standalone `erl` run of the same two functions gave 1.78x (1975 / 1110 us), and a fresh process in the
suite gave 2.72x (3017 / 1109 us). The tuple variant is stable (~1.1 ms); the StateAcc variant allocates a map
per element and its time follows the GC conditions of the measuring process (a long-lived EUnit process with the
heap of the earlier benchmarks vs a fresh one). The test timed the two variants back to back in that
long-lived process, so the ratio depended on its heap history. It now times them alternately (A, B, A, B, ...)
in one fresh process with a fixed `min_heap_size` (`run_paired_benchmark/4`). Over four full runs after the
change the ratio was 1.83x, 1.89x, 1.90x and 1.86x against the unchanged 1.5x threshold. The threshold is not
changed and the test is not skipped.

## ADR 0130 Phase 0: single-home class variables, perf spike and gates (BT-3702)

Throwaway spike for the four gates in ADR 0130 § Implementation Phase 0. Nothing from the spike is merged: the
PR adds two bench cases and this section. The spike hand-lowers the bench classes to the ADR's convention (no
`ClassVars` argument, reads and writes through a stub `beamtalk_class_vars`, `snapshot/0` + `restore/1` around
the `try`) with the key shapes hardcoded, and times them next to the compiler's current output.

### Harness

- New `SsbMain` cases in `runtime/perf/self_send_bench`: `class_var_10r_3w_loop` (`SsbClassVarClass`, a
  `1 to: n do:` body with ten class-variable reads and three writes, no sends, plus one local write because a
  loop body whose only mutation is a class-variable write is rejected at compile time) and `instance_on_do_loop`
  (`SsbOnDoObject`, a `Value` whose method runs `[i + 1] on: Error do: [:e | 0]` in a loop, outside any class
  invocation, so the new lowering's `snapshot/0` would answer `none`). Values stay small integers.
- The hand-lowered variants cannot be reached through `beamtalk run`, so the gates were measured with an
  `erl` driver that loads the bench's compiled modules, registers the bench classes, and calls today's
  `class_loop:/3` and the spike's `class_loop:/2` in the same process, 200,000 iterations after a 1,000
  iteration warmup, one case after another per round. The spike modules were a hand-edited copy of the
  generated `.core` for the self-send and `on:do:` cases (`snapshot` before the `try`, `restore` as the first
  statement of the non-NLR catch branch, after both `$bt_nlr` arms) and Erlang for the class-variable loop
  (a mirror of the generated Core with the threading removed). The stub follows ADR 0130 §2 and §4: `get`
  derives `{'$bt_class_vars', Tag}` from `ClassSelf`, `put` also checks the `{'$bt_class_vars_ro', Tag}`
  marker, `snapshot/0` is one `get` of `'$bt_class_vars_home'`.
- Baseline is `f12484e06` (the parent of BT-3666, bench sources copied in), built and run in its own worktree.
  "Main" is `96dd867` (current `main`, which is BT-3690's state). 8 rounds per side, interleaved
  (baseline, main, baseline, main, ...), each round one fresh `erl` per side. Medians with min-max.
- **The machine was not idle.** Four cores, load average 5 to 11 from other builds running in parallel during
  the measurements. The interleaving and the medians are there for that, but every figure below carries more
  noise than BT-3690's, and the numbers that pass narrowly should be read as "within noise of the bound". The
  `SsbMain` end-to-end numbers (single runs) are in the last table.

### Results (ns/op, median [min-max], 8 rounds per side)

| case | baseline `f12484e06` | main today | spike (ADR 0130 lowering) |
|---|---|---|---|
| open class-side self-send, top level | 129 [123-151] | 250 [234-314] | 217 [199-274] |
| open class-side self-send, in an `ifTrue:` arm | 180 [169-259] | 295 [285-518] | 254 [242-379] |
| sealed class-side self-send | 133 [124-234] | 132 [122-164] | not lowered (unchanged) |
| class-variable loop, 10 reads + 3 writes | not comparable (see below) | 289 [268-521] | helper calls 670 [607-808], inlined 183 [181-236] |
| instance-side `on:do:` loop (no invocation) | 2348 [2293-3123] | 2365 [2263-2748] | helper `snapshot`/`restore` 2396 [2276-2753], inlined 2485 [2270-2820] |

The baseline's class-variable loop could not be timed through the driver (the driver hands the old convention a
plain map and the baseline's write path answered at ~31 us/op, an artefact of the driver, not a measurement of
the baseline); the `SsbMain` run of the baseline gives 203 ns/op for the same case.

### Gate 1: open self-send, `median_after <= 1.15 * baseline + guard`

`guard` re-measured (loop-subtracted `class_self_direct_ok/4` on a registered open class): 63 to 77 ns across
four runs, 73 ns in the 9-round run used below (BT-3690 profiled about 55 to 75).

| case | bound | spike | verdict |
|---|---|---|---|
| top level | 1.15 x 129 + 73 = 221 | 217 | **passes, by 4 ns, inside the noise** |
| in an `ifTrue:` arm | 1.15 x 180 + 73 = 280 | 254 | **passes** |

What the spike removed from main's 250: the `make_ref()` token, the scope read, the reply `case`s, the commit and
the export (about 35 ns top level, about 40 ns in an arm). What it keeps is the guard (`class_self_direct_ok/4`,
about 73 of the 217), which BT-3700 owns. Without the guard the spike is about 145 ns top level against the
baseline's 129, so BT-3700's own "within 15% of baseline" target is within reach of the guard cut alone. The
gate passes only narrowly at top level because the guard re-measured at the high end of its range; it should
be re-run on an idle machine when Phase 3 lands.

### Gate 2: sealed self-send

132 [122-164] on main against 133 [124-234] on the baseline: no regression beyond noise. Sealed self-sends
never touch class variables, so the lowering leaves them unchanged.

### Gate 3: ten reads and three writes per iteration, `median_after <= 2 * median_today`

| lowering | median | vs today (289) | verdict |
|---|---|---|---|
| helper calls (`beamtalk_class_vars:get/2`, `put/3`) | 670 | 2.3x | **fails** |
| inlined (`erlang:get/1` + `maps:get/2` / `maps:put/3`, key hardcoded) | 183 | 0.63x | **passes** |

Per-operation costs (loop-subtracted, 2,000,000 iterations, median of 9; an upper bound for the inlined form,
because in the unrolled loop the compiler hoists the literal key tuple):

| operation | today (threaded, with shadow `put` and `class_var_scope_commit`) | helper call | inlined |
|---|---|---|---|
| read | 2 ns (a lexical `maps:get`) | 29 ns | 12 ns |
| write | 133 ns | 110 ns | 61 ns |

The helper's read is the cost: ten reads at 29 ns each is about 290 ns of a 670 ns body, against nearly free
lexical reads today, and two remote calls and a key tuple per access (`get` builds `{'$bt_class_vars', Tag}`,
`put` builds two). Writes are cheaper in either form than today's, because today every write pays the
shadow `put` and the commit. The inlined form beats today's in total because the three writes save about 72 ns
each (133 to 61, about 215 ns in all), which outweighs the ten reads costing about 10 ns more each (about 100 ns
in all): about 115 ns net saving predicted from the per-operation figures, 106 ns measured.

**Chosen lowering for class-variable access: inlined.** The helper form fails the 2x gate, the inlined form
passes with room. This is the case ADR 0130 Phase 0 names for the conditional work: the `class_var_keys` leaf in
`beamtalk-codegen`, the `build-stdlib` regeneration of the checked-in `beamtalk_class_vars_keys.hrl`, its
inclusion by `beamtalk_class_vars` and the `check-generated-builtins` extension land with Phase 3.

### Gate 4: `snapshot/0` + restore arm on an instance-side `on:do:`, within 10%

| lowering | median | vs today (2365) | verdict |
|---|---|---|---|
| helper calls (`beamtalk_class_vars:snapshot/0`, `restore/1`) | 2396 | +1.3% | **passes** |
| inlined `get` of `'$bt_class_vars_home'` | 2485 | +5.1% | passes (within noise: the three variants' ranges overlap) |

Isolated cost of the pair outside any invocation (answers `none`, `restore(none)` does nothing), loop-subtracted:
helper 6 ns, inlined 3 ns, so about 0.3% and 0.1% of the 2.4 us loop. The loop itself is dominated by what an
`on:do:` already pays (a closure, `beamtalk_class_registry:whereis_class/1` for the filter, the handler fun),
which is why the percentages are small and the measured medians differ only by noise. **Helper calls are
enough for `snapshot/0` and `restore/1`** (the inlined `get` is not needed for gate 4). Since inlining is adopted
for class-variable access anyway, Phase 3 may inline the pair too; the 3 ns it saves is not a reason to.

### Not measured

- The cost of the invocation boundary itself (`assert_absent/1` + `install/2` on entry, read-back and `erase` in
  `after` of `invoke_class_method/7`), which is Phase 2 and was assumed small next to the `gen_server` round trip.
- The restore arm taken (an error crossing a catch): only the pass-through path was measured here; measured later, on an idle machine, in "BT-3766" below.
- `Result tryDo:` and `protect/1`; the subclass-receiver walk after the change (`class_self_send_inherited_override`,
  not hand-lowered); the actor open self-send (BT-3692); the release profile of the CLI (the generated code is the
  same either way).
- An idle machine: see the note under Harness.

### `SsbMain` end to end (single runs, ns/op)

These are today's compiler output only, one run per side, on the same loaded machine; they are the numbers the
new cases print, kept as a reference for the Phase 3 re-run, not as gate evidence.

| case | baseline | main |
|---|---|---|
| `class_var_10r_3w_loop` | 203 | 282, 294 |
| `instance_on_do_loop` | 2500 | 2434, 2468, 2618 |

### Phase 3 re-measure of gate 4 with the real lowering (BT-3711)

Only gate 4 was re-measured here (the other gates belong to BT-3709's lowering). The compiler now emits
`let Snap = beamtalk_class_vars:snapshot() in` before every `on:do:`'s `try` and `do
beamtalk_class_vars:restore(Snap)` as the first statement of the non-NLR catch arm, as helper calls (gate 4 chose
helpers). Case: `SsbOnDoObject run:` (`runtime/perf/self_send_bench`, `[i + 1] on: Error do: [:e | 0]` in a
`1 to: n do:` loop, outside any class invocation, so `snapshot/0` answers `none`).

Method: the bench package was built with the BT-3711 compiler; its `ssb_on_do_object.core` is the "instrumented"
side, and the "today" side is the same `.core` with exactly the two inserted expressions removed. That is what
`origin/adr-0130` emits for this module: the corpus `.core` diff of the whole stdlib + test corpus against
`origin/adr-0130` is, after removing the snapshot, restore and capture insertions and renumbering temporaries,
empty. Both sides were compiled with `erlc +from_core` under different module names and timed in one `erl`
process (runtime and stdlib applications started), 200,000 iterations after 1,000 warmup, 15 interleaved rounds
(plain, instrumented, plain, ...) per run, three runs. 4-core VM, load average under 1 at the start of each run.

| run | today (plain) | BT-3711 (snapshot + restore arm) | delta |
|---|---|---|---|
| 1 | 2300 [2208-2544] | 2330 [2155-2632] | +1.3% |
| 2 | 2400 [2140-2982] | 2338 [2181-3221] | -2.6% |
| 3 | 2327 [2120-2853] | 2329 [2200-2661] | +0.1% |

Medians in ns/op with min-max. **Gate 4 passes**: within 10% (and within the noise of the run-to-run spread).
Not measured here: the restore arm taken (an error crossing a catch), and the end-to-end `SsbMain` run through
`beamtalk run`.

### Phase 3 re-measure of gates 1 to 4 on the integration branch (BT-3713)

All four gates, with the real lowering, through `runtime/perf/self_send_bench` as in "Harness" above
(`beamtalk run SsbMain run`, 200,000 iterations per case after 1,000 warmup). Three sides, each built from its
own checkout with its own compiler, stdlib and bench package and run in turn (baseline, main, branch, baseline,
...), 9 interleaved rounds, medians with min-max, after one discarded warm-up run per side:

- **baseline**: `f12484e06` (the parent of BT-3666; the bench package copied in from the branch).
- **main**: `3fe282c76`, `origin/main`, the "today" of gates 3 and 4 (threaded class variables, BT-3690).
- **branch**: this PR, `adr-0130` plus BT-3713 (single-home class variables, the real lowering).

Machine: 4 cores, nothing else running (checked with `ps` before and after; no builds, no other agent). The
1-minute load average at the start of each round was 1.31 to 1.57, which is the benchmark's own BEAM
schedulers: the `beamtalk run` of the previous round. The Rust CLI of the baseline and main sides was built with
`CARGO_PROFILE_DEV_DEBUG=0` to save disk, the branch with the default dev profile; the generated code and the
runtime beams do not depend on either. Harness: a throwaway script that alternates the three binaries (not
checked in; the method above is the recipe).

| case (ns/op, median [min-max], n = 9) | baseline `f12484e06` | main `3fe282c76` | branch |
|---|---|---|---|
| class self-send, open class (top level) | 120 [114-157] | 223 [213-318] | 199 [193-230] |
| class self-send, open class in an `ifTrue:` arm | 168 [160-247] | 330 [293-361] | 260 [240-279] |
| class self-send, sealed class | 121 [113-152] | 124 [115-133] | 119 [116-135] |
| class-variable loop, 10 reads + 3 writes | 171 [164-208] | 285 [275-394] | 582 [566-1819] |
| instance-side `on:do:` loop (no invocation) | 2399 [2266-2723] | 2267 [2179-3078] | 2313 [2191-2553] |
| class self-send, inherited override (walk) | 128 [126-170] | 1627 [1539-1925] | 1908 [1745-2434] |
| actor self-send, open | 104 [93-222] | 132 [122-193] | 127 [119-197] |
| actor self-send, sealed | 77 [74-126] | 87 [80-97] | 86 [80-162] |
| actor self-send, inherited override | 87 [83-123] | 118 [112-150] | 117 [112-161] |

#### Gate 1: open self-send, `median_after <= 1.15 * baseline + guard`

`guard`, re-measured on this branch (loop-subtracted `beamtalk_class_dispatch:class_self_direct_ok/4` on a
registered open class, 2,000,000 iterations, 9 rounds): **75 ns** [71-83].

| case | bound | branch | verdict |
|---|---|---|---|
| top level | 1.15 x 120 + 75 = 213 | 199 [193-230] | **passes** (main: 223, which would have failed) |
| in an `ifTrue:` arm | 1.15 x 168 + 75 = 268 | 260 [240-279] | **passes**, by 8 ns (the arm's max, 279, is above the bound) |

The token, scope read, export and commit that main paid per send are gone: the branch is 24 ns (top level) and
70 ns (arm) below main. What is left over the baseline is the guard (75 ns) plus noise; BT-3700 owns it.

#### Gate 2: sealed self-send

119 [116-135] against 121 [113-152] on the baseline and 124 [115-133] on main: **no regression**.

#### Gate 3: ten reads and three writes per iteration, `median_after <= 2 * median_today`

Branch 582 [566-1819] against main 285 [275-394]: **2.04x, the gate fails by 12 ns (2%)**. Seven of the nine
rounds are in 566-644; two rounds hit scheduler or GC outliers (1819, 1042), which the median ignores. The
paired per-round ratio branch/main has median 2.11. The access is already the inlined form the ADR's fallback
asks for (`erlang:get/1` plus `maps:find/2` for a read, `erlang:get/1`, `maps:put/3` and `erlang:put/2` for a
write, helper call only on a miss; ADR 0130 §2, BT-3709), so the fallback is used up. **Handled as the ADR
prescribes: the number is recorded and accepted, not used to reopen the decision.** Why it is above the spike's
183 ns: the spike hardcoded the key as a literal tuple, which the compiler stores once. The real lowering
builds `{'$bt_class_vars', element(2, ClassSelf)}` on every access (13 times per iteration), because the key
depends on the receiver's class tag. A cheap follow-up that is not done here: bind the key once per method (a
`let`) and reuse it for every access in the method, which removes 13 tuple builds and `element/2` calls per
iteration. Until then a class method that touches class variables in a hot loop is about twice as expensive as it
was on main, and about 3.4x the baseline (which had no class-variable threading to pay for at all: its 171 ns is
a lexical `maps:get`).

#### Gate 4: `snapshot/0` + restore arm around an instance-side `on:do:`, within 10%

Branch 2313 [2191-2553] against main 2267 [2179-3078]: **+2.0%, passes**. (The real lowering, end to end
through `beamtalk run`; the BT-3711 measurement, which timed the instrumented and plain `.core` of the same
module in one process, gave +1.3%, -2.6%, +0.1%.)

#### Other observations (not gates)

- `class_self_send_inherited_override`, the late-bound hierarchy walk (`class_self_send/4`), is 1908 ns on the
  branch, 1627 on main and 128 on the baseline: roughly 13x the baseline already on main, and 17% above main
  now. No gate covers it (ADR 0130 leaves the late-binding guard and the walk to BT-3700); recorded here so the
  17% is not lost.
- Actor self-sends are unchanged by this ADR and within noise of main.

#### Final gate summary (ADR 0130 Phase 4, BT-3714)

The numbers above are the final ones; nothing was re-run for the docs sweep.

| gate | bound | result (median) | verdict |
|---|---|---|---|
| 1. open self-send, top level | 213 ns | 199 ns | passes |
| 1. open self-send, in an `ifTrue:` arm | 268 ns | 260 ns | passes (by 8 ns) |
| 2. sealed self-send | no regression | 119 ns vs 121 ns baseline | passes |
| 3. 10 reads + 3 writes per iteration | `2 * 285 = 570` ns | **582 ns** | **fails by 12 ns (2%); accepted** |
| 4. `snapshot/0` + restore around `on:do:` | within 10% of main | +2.0% | passes |

Gate 3 was accepted rather than used to reopen the single-home decision, as the ADR prescribes. The follow-up is [BT-3719](https://linear.app/beamtalk/issue/BT-3719): bind the class-variable key once per method instead of at each inlined access, then re-run gate 3 (target at or under 570 ns) and re-measure the late-bound hierarchy walk (`class_self_send_inherited_override`, 1908 ns, +17% over main), recovering or explaining it. Until then a class method that touches class variables in a hot loop costs about twice what it did on `main` before ADR 0130. (BT-3851 re-ran gate 3 on one machine after BT-3719: 1.60x and 1.75x, met; see below.)

#### Key bound once per method (BT-3719)

The compiler now binds the class key once per class-method body, at the first inlined access, as
`let _CVKeyN = {'$bt_class_vars', call 'erlang':'element'(2, ClassSelf)} in <body>`, and every inlined read and
write in the body (loop bodies and blocks included) reuses `_CVKeyN`. A method with no class-variable access binds
nothing. It is one lowering point shared by compiled class methods, `ClassBuilder` funs and class-side extension
funs (`class_method_body_doc`), emitted through `class_var_keys::key_binding_doc` (`Document` + `leaf::*`).
No state-threading scope is involved (class variables are written in place), so there is no `ThreadedIr` node to
change; `just verify-threaded-ir` passes (the class-variable corpus has since been deleted, BT-5151).

Method: `SsbMain run` through `beamtalk run`, two compilers built from the same checkout (before = `origin/main`
`fbeac1c39`, after = this change), the bench package rebuilt from scratch with each, 7 interleaved rounds
(before, after, before, ...), medians with min-max, ns/op. This was a shared, loaded 4-core VM, so the absolute
numbers are about 1.8x those of the BT-3713 table above (before: 1026 here against 582 there); only the
paired before/after ratio is meaningful.

| case (ns/op, median [min-max], n = 7) | before | after | ratio |
|---|---|---|---|
| class-variable loop, 10 reads + 3 writes | 1026 [917-1149] | 723 [710-819] | 0.70 |
| class self-send, inherited override (walk) | 2497 [2142-2677] | 2448 [2197-2685] | 0.98 (noise) |

**Gate 3.** The loop is 30% cheaper (every round of "after" is below every round of "before" but one). Applied to
the BT-3713 figure, 582 ns x 0.70 is about 410 ns, under the 570 ns budget (2 x 285 ns on main); the ratio is
the measured quantity, the 410 ns is a projection, not a re-run on the idle machine of the BT-3713 table.
The remaining gap to the spike's 183 ns is the `element/2` plus tuple build per method entry and the
`erlang:get/1` per access, which a per-access `ClassSelf`-derived key cannot avoid.

**Late-bound hierarchy walk.** Not recovered by this change, and not expected to be: `class_self_send_inherited_override`
touches no class variable, so the key binding does not appear in it (0.98, inside the run-to-run spread of
2142-2677). The +17% over main recorded under BT-3713 comes from the runtime path around the walk
(`class_self_send/4` plus the single-home invocation boundary), not from the inlined access lowering. It is
accepted here, and its owner is BT-3700 (late-binding guard and walk), as ADR 0130 already assigns.

### Gate 3 re-based on one machine (BT-3851)

BT-3789 measured gate 3 at 884 ns against the 570 ns budget, but on a different container and `main` from BT-3713,
so it could not say whether the loop had regressed or the machine was slower. This run puts every compiler on
one machine in one session.

Method: five compilers, each built in its own checkout (`git worktree`, debug CLI with
`CARGO_PROFILE_DEV_DEBUG=0`, its own runtime and stdlib), each compiling a fresh copy of the same trimmed
`SsbMain` package (the gate 3 case plus the sealed self-send as a control) and running it with
`beamtalk run SsbMain run`, 200,000 iterations after 1,000 warm-up. Each round runs every side in turn, 7 rounds,
one discarded warm-up run per side, medians with min-max, ns/op. The whole run was done twice.

- **(a)** `f12484e06`, the parent of BT-3666 (the bench's pre-BT-3666 baseline).
- **(p)** `ef67f1791`, the parent of the ADR 0130 merge: `main` before ADR 0130 (threaded class variables). This
  is the gate's "today". BT-3713's 285 ns was this side (it measured `3fe282c76`, an earlier commit with the same
  lowering); `f12484e06` was 171 ns there, so the budget is 2 x (p), not 2 x (a).
- **(b)** `232185347`, the ADR 0130 merge (BT-3701, which includes BT-3713): the first single-home lowering.
- **(k)** `a9ebdd4f3`, BT-3719 (key bound once per method).
- **(c)** `02e1e23cb`, current `main`.

The loop is BT-3713's shape, with the local `acc` write (now `SsbClassVarThreadedLoopClass`, case
`class_var_10r_3w_loop_threaded`): it is the only shape that compiles on (a) and (p). The shape without `acc`
(`SsbClassVarClass`, which BT-3766 changed `SsbMain` to time) was run on (b), (k) and (c) as well.

Machine: 4 cores, nothing else running (`ps`: the agent session at about 3% CPU). 1-minute load average 1.4 to
1.9 during run 1 (it started at 1.86, the tail of the builds) and 0.9 to 1.3 during run 2; the benchmark's own BEAM
keeps about one core busy.

| case (ns/op, median [min-max], n = 7) | run | (a) `f12484e06` | (p) pre-ADR `main` | (b) ADR 0130 | (k) BT-3719 | (c) `main` |
|---|---|---|---|---|---|---|
| class-variable loop, 10 reads + 3 writes (`acc`) | 1 | 186 [176-271] | 304 [261-375] | 594 [536-811] | 506 [465-861] | 485 [463-788] |
| | 2 | 181 [174-266] | 277 [250-406] | 620 [559-822] | 496 [435-909] | 484 [439-619] |
| same, without `acc` (`to:do:` not inlined) | 1 | n/a | n/a | 794 [640-837] | 707 [569-892] | 622 [578-1015] |
| | 2 | n/a | n/a | 721 [647-782] | 585 [563-809] | 652 [568-814] |
| control: sealed class self-send | 1 | 119 [114-133] | 116 [113-146] | 110 [109-123] | 115 [109-136] | 130 [112-139] |
| | 2 | 115 [110-141] | 121 [112-149] | 116 [108-147] | 119 [111-150] | 118 [110-133] |

Ratios of the loop medians (paired per-round ratio median in brackets):

| ratio | run 1 | run 2 |
|---|---|---|
| (c)/(p), the gate | **1.60** [1.67] | **1.75** [1.76] |
| (c)/(a) | 2.61 [2.63] | 2.67 [2.67] |
| (b)/(p), gate 3 as BT-3713 had it | 1.95 [2.12] | 2.24 [2.12] |
| (k)/(b), BT-3719's change | 0.85 [0.91] | 0.80 [0.76] |
| (c)/(k), since BT-3719 | 0.96 [1.01] | 0.98 [0.97] |
| without `acc` / with `acc`, on (c) | [1.19] | [1.31] |

**Gate 3 is met on current `main`**: 485 and 484 ns against budgets of 608 and 554 ns (2 x (p)), 1.60x and 1.75x
pre-ADR `main`. Nothing has regressed since BT-3719: (c)/(k) is 0.96 and 0.98. BT-3719 saved 15-20% (not the 30% its
loaded-machine run showed), which is what brought the loop from about 2.1x to about 1.7x. Against the pre-BT-3666
baseline (a) the loop costs 2.6x, but (a) never threaded class variables and is not the gate's reference.

**The BT-3789 discrepancy was two things, neither a regression.** First, the machine: BT-3789's container was slower
than BT-3713's (its instance-side `on:do:` loop, which ADR 0130 does not change, was 2770 ns against 2313 ns) and
than this one (its sealed self-send control was 136-139 ns against 115-130 ns here). Second, the bench shape: BT-3766 dropped the `acc` write from `SsbClassVarClass`, and without it the
`to:do:` body no longer needs threading, so codegen falls through to `Integer>>to:do:` (a block fun call per
iteration, plus a class-variable `capture/2` at block creation) instead of an inlined `letrec`. That costs
1.2-1.3x in this run, so BT-3789's 884 ns was a slower machine timing a different loop. The no-`acc` shape has no
pre-ADR counterpart (it did not compile before ADR 0130), so it cannot be gated; future gate 3 re-runs use
`class_var_10r_3w_loop_threaded`. No profile was taken, since the gate is met, and no lowering change is proposed.

Limitations: the per-round spread is wide (the post-ADR sides have single rounds at 1.5-1.8x their median), so the
two runs are given separately rather than pooled; the bench package is a trimmed `SsbMain`, not the checked-in
one, so that all five compilers build the same source.

## BT-3766: class-variable access helpers and class self-send tag derivation

Two runtime costs removed, plus the two measurements BT-3719 left open.

- `beamtalk_class_vars` access helpers (`get`, `get_late`, `put`, `clear`, `has`, `capture`) now check the receiver
  with the record match only (`class_tag/1`) and key by the metaclass tag. The class name (`tag_to_name/1`:
  `atom_to_binary`, slicing, `binary_to_existing_atom`) is derived only inside the error paths, a read-only mirror
  read, and the declared-set check of a read that misses. Error text is unchanged.
- `beamtalk_class_dispatch:class_self_send/3`, `class_self_dispatch/3` and `class_self_dispatch_local/3` derive the
  metaclass tag once and pass it to `check_class_self_extension/5` (it was three `list_to_atom` per send). The 4-arity
  `ReceiverTag` forms keep two derivations because the receiver tag can differ from the class's own tag there
  (ClassBuilder `super` path, subclass receiver).
- `ssb_class_var_class.bt` no longer carries the local `acc` write or its stale comment (the loop body now touches
  only class variables).
- New `SsbMain` cases `class_on_do_raise_loop` (`SsbOnDoRaiseClass`, class-side `on:do:` whose protected block always
  raises, run inside a class invocation, so every iteration takes the restore arm with a live snapshot) and
  `instance_on_do_raise_loop` (`SsbOnDoRaiseObject`, same loop outside any invocation, so `restore/1` gets `none`).
  2,000 iterations each, since a raise costs about 1000x a send.

### Method and load (idle re-run, BT-3789)

Method as in "Harness" above: `beamtalk run SsbMain run` (debug CLI), 7 interleaved rounds (before, after, before,
...), medians with min-max, ns/op. "before" is `beamtalk_class_vars` and `beamtalk_class_dispatch` from
`b2d685e3b` (the parent of the BT-3766 commit `aaad58022`), compiled with `erlc` from that commit's sources;
"after" is the same two modules at `f34eb49b7` (current `main`, which contains BT-3766), copied into the same
runtime `ebin` between runs. The compiler, stdlib and bench package are identical on both sides (the bench
reported "All 15 files unchanged" on every run). One warm-up run per side was discarded.

**Load: idle 4-core container, nothing else running; no build or test overlapped the measured rounds.** `uptime`
load average (1/5/15 min) immediately before the first run: 0.09 / 0.97 / 0.93 (the 5- and 15-minute figures are
the tail of the preceding build). After the 7 rounds: 0.96 / 1.04 / 0.97. The 1-minute figure rises to about 1.0
during the runs because the benchmark's own BEAM keeps one core busy, as in the earlier idle runs above. This
replaces the earlier figures, which were taken at load 10-12 and are no longer reported.

| case (ns/op, median [min-max], n = 7) | before | after | ratio |
|---|---|---|---|
| gate 3: class-variable loop, 10 reads + 3 writes | 845 [788-1078] | 884 [850-1505] | 1.05 |
| gate 1: class self-send, open | 182 [164-269] | 167 [157-284] | 0.91 |
| class self-send, open, in `ifTrue:` arm | 239 [204-366] | 218 [211-301] | 0.91 |
| class self-send, sealed | 139 [128-194] | 136 [127-211] | 0.98 |
| class self-send, inherited override (walk) | 2219 [2162-2523] | 1695 [1496-2021] | 0.76 |
| class self-send, inherited plain | 2989 [2662-3192] | 2014 [1868-2324] | 0.67 |
| gate 4, instance `on:do:` no raise | 2776 [2575-3027] | 2770 [2682-3095] | 1.00 |
| gate 4, restore arm taken: class-side raise loop | 119637 [99062-145192] | 113434 [101965-174091] | 0.95 |
| gate 4, raise loop outside a class invocation (`restore/1` gets `none`) | 117499 [101863-165411] | 113975 [99123-153365] | 0.97 |

**Gate 3: not met.** The class-variable loop costs 884 ns after (845 ns before) against the 570 ns budget
(2 x 285 ns), so it is 55% over budget on an idle machine. BT-3766 itself changes nothing measurable here (1.05, the
after side's range 850-1505 is wider but its median is within the before range): the compiler inlines class variable
accesses as `erlang:get(_CVKeyN)` (BT-3719), so the loop never calls the helpers whose class-name derivation this
change removes. The change helps the paths that do call them (FFI class methods, `capture/2`, block writes that are
not inlined), which no `SsbMain` case exercises, so no speed-up is claimed. The BT-3719 projection of about 410 ns
(582 ns x 0.70) is **not confirmed** by this run: the loop is at 845-884 ns, well above both the projection and the
budget. The figures are not directly comparable with the BT-3713 582 ns baseline (different run, container and
`main`), and this run did not isolate why they differ. BT-3851 did, in one session: nothing regressed, gate 3 is met
on current `main` (1.60x and 1.75x pre-ADR `main`), and the 884 ns is a slower machine timing a loop shape that
BT-3766's bench change made non-inlined; see [Gate 3 re-based on one machine
(BT-3851)](#gate-3-re-based-on-one-machine-bt-3851).

The inherited-lookup rows (0.76 and 0.67) change by more than their spread. They are reported as measured, but
BT-3766 only removes tag derivations from the dispatch path, and the "before" modules are those of `b2d685e3b`
while the rest of the runtime is current `main`, so treat them as an observation, not an attributed gain.

**Gate 4, restore arm taken.** The class-side loop that runs `restore/1` with a live snapshot costs 113434 ns per
iteration after (119637 before), against 113975 ns after (117499 before) for the same raise loop with a `none`
snapshot: ratio 1.00 after, 1.02 before. The restore arm is not visible against the cost of the raise itself, which
dominates by about 1000x, and the min-max ranges (about 100000-175000 ns) overlap completely. The idle run bounds
the restore cost only to within that spread (roughly +/-10% of a raise, i.e. under about 10 us per restore), not to
a tight figure.

## BT-3700: one derived flag for the class-side self-send guard

`class_self_direct_ok/4` for a defining-class receiver used to cost three `persistent_term` reads (the
`extension` flag, the `runtime_fun` flag, readiness), two of them tuple keys. It now reads one key: a derived
"direct call is safe" flag keyed by the bare class-object tag atom (`'Foo class'`), installed lazily by the
first send that finds the class ready and unshadowed, and erased by `beamtalk_class_shadow_flags:set/2`
(either kind) under a per-tag lock before the shadow becomes visible. Design and the single-writer argument:
`beamtalk_class_shadow_flags` moduledoc.

### Method

`runtime/perf/self_send_bench`, `beamtalk run SsbMain run` (debug CLI), 7 rounds interleaved (old, new, old,
new, ...), medians in ns/op with min-max. The Rust compiler and generated code are identical on both sides;
the only difference is the two changed runtime beams (`beamtalk_class_shadow_flags`,
`beamtalk_class_dispatch`), swapped in place between runs, so the pairs differ in nothing else. The machine is
shared; only the paired ratios mean anything. Bench gained `class_self_send_inherited_plain` (a subclass that
overrides nothing).

| case | before (origin/main) | after BT-3700 |
|---|---|---|
| class self-send, open (defining class) | 227 [217-290] | 163 [150-182] |
| class self-send, open, in an `ifTrue:` arm | 292 [274-374] | 233 [204-322] |
| class self-send, sealed | 133 [128-186] | 139 [133-149] |
| subclass receiver, override present (walk) | 2191 [2050-2422] | 2231 [2169-2424] |
| subclass receiver, no override (walk) | 2798 [2543-2936] | 2723 [2629-3333] |

The guard in isolation (`erl` loop over `class_self_direct_ok/4`, loop overhead of ~8 ns not subtracted, same
shared machine): about 120-200 ns before, 42-53 ns after (a bare `persistent_term:get/2` of the same key is
37-48 ns in that shell, so the floor of any `persistent_term` scheme is the read itself). A tuple key costs
~47 ns against ~17 ns for an atom key in a quiet shell, which is why the derived key is the bare tag atom.

### Not done: the subclass-receiver short-circuit

The issue's second half (skip the hierarchy walk for a subclass receiver when nothing between it and the
defining class overrides the selector) is not implemented. An experiment (resolution cached in the process
dictionary, no invalidation, extension check and hierarchy walk skipped entirely) took the subclass-receiver
send from ~2.2 us to ~1.1-1.3 us. The rest is `apply_class_method_in_context/6` (runtime-fun lookup,
`try`/classification, `ClassSelf` build, `receiver_tag/1` atom concatenation) and the unwrap, so
"within 2x of the direct call" (~270 ns) needs a new call shape for the inherited case, not a flag, and a
resolution cache would need a hierarchy-wide epoch bumped by every class-metadata write. That is a separate
design; the numbers above are its starting point.

## BT-3925: guarding untyped Actor `state:` fields

Question: an untyped Actor `state:` field with a numeric default (`state: count = 0`) was trusted as
numeric when every in-class write was numeric, so `self.count + 1` / `self.count < n` compiled to the bare
BIF. `spawnWith:` (and subclasses, extensions, `fieldAt:put:`) can store an object there, which then hit a
raw `badarith` instead of the object's `+`. What does guarding every untyped field cost?

### Method

`runtime/perf/self_send_bench`, `beamtalk run SsbMain counters` (debug CLI): `SsbUntypedCounterActor`
(`state: count = 0`) and `SsbTypedCounterActor` (`state: count :: Integer = 0`), each with
`loop: n => [self.count < n] whileTrue: [self.count := self.count + 1]` (2,000,000 iterations inside one
actor call) and `increment` (200,000 actor sends). "bare" is the compiler before BT-3925 (untyped counter
trusted); "guarded" is the same compiler with Actor trust switched to never (`is_number` guard on `+`,
`beamtalk_primitive:is_object` guard on `<`). 9 interleaved rounds (bare, guarded, bare, ...), ns/op,
median [min-max]. Shared 4-core VM under heavy load (load average ~22), so only medians of interleaved
rounds mean anything.

These numbers predate BT-3924, which landed in the same PR and replaced the comparison guard's external
`beamtalk_primitive:is_object` call with an inline `is_number(L) or is_binary(L)` test. Current codegen
therefore does not match the measured "guarded" build exactly. The guard is now cheaper (no cross-module
call), so the conclusion that guarding costs nothing measurable still holds.

| case | bare (before) | guarded (BT-3925) |
|---|---|---|
| untyped `loop:` | 140 [92-191] | 42 [32-80] |
| `:: Integer` `loop:` (identical code both sides) | 199 [107-379] | 127 [113-183] |
| untyped `increment` send | 13498 [11679-16948] | 12853 [10444-15392] |
| `:: Integer` `increment` send | 12345 [10920-14676] | 13249 [10006-17792] |

To take the gen_server and the machine noise out, the generated Core Erlang of both packages was renamed,
loaded into one VM, and `dispatch('loop:', [2000000], nil, #{count => 0})` called directly, 15 rounds
per module, two passes (sequential, then round-robin): bare untyped 78 / 87 ns, bare typed 80 / 100 ns,
guarded untyped 35 / 36 ns, guarded typed (same code as bare typed) 157 / 83 ns.

### Findings

- The guarded untyped loop is not slower than the bare one; it measured faster in every round of both
  harnesses. The BEAM assembly of the guarded loop is strictly more work (an `is_number` test before the
  `+`, an external `is_object` call before the `<`), so the speed-up is not the guard itself and is not
  claimed as one; what matters is that the guard costs nothing measurable here.
- A message send (~12-13 us here) dwarfs either form, so `increment` shows no difference.
- The guard wraps only the operator. Compiling `self.count < n ifTrue: [self.count := self.count + 1]`
  (alone and inside an inlined `1 to: n do:`) both ways gives the same inline state-threading `case` and
  `letrec` loop; the only change is the `case is_number(...)` / `case is_object(...)` around each
  operator. No optimisation depends on the bare path.

Decision: untyped fields (`state:`, `field:`, `classState:`, sealed or not) are always guarded; a
`:: Integer` / `:: Float` / `:: Number` annotation is the way to get the bare BIF.

## BT-4025: `Telemetry` facade emit cost

`Telemetry execute:measurements:metadata:` (ADR 0069 amendment) was a `@primitive` that lowered to a
direct call into `beamtalk_telemetry:execute/3` (since BT-4055 it is `self delegate`; see the next section), which validates the arguments and calls
`telemetry:execute/3`. The issue's target was "within about 1 µs of a raw `telemetry:execute/3`".
The comparison point is the BT-4019 spike's spelling, `(Erlang telemetry) execute:with:with:`, which
compiles to `beamtalk_erlang_proxy:direct_call/3` and re-reads `module_info(exports)` on every call
(BT-4021).

### Harness

`runtime/perf/bench_telemetry_facade.escript`, run after `just build`:

```bash
ERL_FLAGS="+S 1" escript runtime/perf/bench_telemetry_facade.escript 31 200000
```

It boots `beamtalk_stdlib`, times four rows per batch, interleaved, and reports the median of 31
batches of 200,000 calls. Each call emits `[bench, bt4025, event]` with a one-key measurements map and
a one-key metadata map.

| Row | What it calls |
|---|---|
| raw | `telemetry:execute/3` |
| runtime | `beamtalk_telemetry:execute/3` (the `@primitive` target) |
| facade | `bt@stdlib@telemetry:'class_execute:measurements:metadata:'/4`, which a compiled static `Telemetry execute: ...` send direct-calls (sealed, stateless, `class sealed`; ADR 0129) |
| ffi | `beamtalk_erlang_proxy:direct_call(telemetry, execute, [...])` |

### Results

Apple M5 Max, OTP 28, `+S 1`, 2026-10-21. The machine was shared with other agents' builds (load
average 23 to 72), so treat the absolute numbers as rough; the ratios held across three runs.

| Row | ns/call, 0 handlers | vs raw | ns/call, 1 no-op handler | vs raw |
|---|---|---|---|---|
| raw | 56 | — | 85 | — |
| runtime | 135 | +79 | 187 | +102 |
| facade | 153 | +97 | 176 | +91 |
| ffi | 14,049 | +13,993 | 14,950 | +14,866 |

The facade costs about 60–100 ns over a raw emit: the event-name and measurement-key checks, the
`function_exported/3` guard and one extra call. That is well inside the 1 µs target and about 90
times cheaper than the FFI spelling. An earlier, quieter run gave +60 ns (runtime) and +81 ns
(facade) with no handlers.

**Note:** the `ffi` row was measured before BT-4021 (#4487), which removed the per-call
`module_info(exports)` read from `direct_call/3` (see the next section); an inline FFI emit now costs
roughly 30–60 ns more than a raw call, so the facade's advantage over the FFI spelling is now small.
The facade is still preferred: it is typed, validates its arguments, and needs no package-level
`telemetry` native dependency.

## BT-4055: `Telemetry` on `native:` delegation

BT-4055 replaced the facade's `@primitive` bodies and their per-class compiler table with
`native: beamtalk_telemetry` and `=> self delegate` (ADR 0101). The `facade` row now goes through
`beamtalk_erlang_proxy:native_call/4` (the shared path every `native:` class uses) rather than a
direct call into `beamtalk_telemetry:execute/3`. The issue's bar was "no more than about 1 µs over a
raw `telemetry:execute/3`"; past that, the fix belonged in `native_call`, not in a table.

Same harness and command as BT-4025 above. Apple M5 Max, OTP 28, `+S 1`, 2026-10-21, on a heavily
shared machine (load average about 140–160), so the absolute numbers are rough:

| Row | ns/call, 0 handlers | vs raw | ns/call, 1 no-op handler | vs raw |
|---|---|---|---|---|
| raw | 58 | — | 119 | — |
| runtime | 141 | +83 | 306 | +187 |
| facade (`native_call`) | 267 | +210 | 533 | +414 |
| ffi | 145 | +87 | 236 | +117 |

`native_call` adds about 125 ns (0 handlers) to 230 ns (1 handler) over calling
`beamtalk_telemetry:execute/3` directly: the class-variable snapshot, the `try` frame and the
result-coercion check (`beamtalk_telemetry` opts out of `ok`/`error` → `Result` coercion through
`beamtalk_ffi_raw_results/0`, so a span block's value comes back unchanged). That leaves the facade
about 0.2–0.4 µs over a raw emit, inside the 1 µs bar, so `native_call` was left as is. The `ffi` row
is now cheaper than the facade because `direct_call/3` reaches stock `telemetry`, which skips the
Beamtalk-module checks; the facade still validates its arguments and needs no package-level
`telemetry` dependency.

## BT-4021: inline FFI `direct_call/3` without the per-call export check

Question: every inline FFI send (`Erlang erlang monotonic_time`, `(Erlang gen_tcp) send: s with: d`, ...)
lowers to `beamtalk_erlang_proxy:direct_call(M, F, Args)`, which read `M:module_info(exports)` and did a
`lists:member/2` before every apply. The Catalina Phase 0 spike (BT-4019, spike 6) measured ~7-15 µs per
inline FFI call from that check, more than a whole loopback round trip. What does the call cost once the
export list is read only after an `error:undef` on the target?

### Method

`runtime/perf/beamtalk_perf_tests.erl`, `bench_ffi_direct_call/0` (`just perf`, lines `PERF: ffi/*`):
batches of 100 calls timed with `timer:tc(..., nanosecond)`, 1000 samples after 20,000 warm-up calls, ns
per call. The table comes from a standalone escript using the same method, run twice against the built
runtime with the pre-BT-4021 `beamtalk_erlang_proxy` (compiled from `origin/main`) on the code path
("before") and twice without it ("after"), so both columns share one VM build and machine state. macOS,
Apple Silicon, OTP 28, medians.

| call | before (ns) | after (ns) |
|---|---|---|
| `erlang:monotonic_time()` (plain call) | 32-34 | 34-35 |
| `direct_call(erlang, monotonic_time, [])` | 14,472-14,752 | 60 |
| `direct_call(lists, reverse, [[a]])` | 12,705-12,792 | 29-30 |
| `direct_call(gen_tcp, module_info, [module])` | 12,100-12,135 | 37-43 |
| `gen_tcp:module_info(exports)` (the removed per-call work) | 11,912-11,982 | 11,830-12,049 |

`just perf` after the change: `ffi/plain_monotonic_time` 28 ns, `ffi/direct_call_monotonic_time` 62 ns,
`ffi/direct_call_vs_plain` 2.2x.

### Findings

- The export check was the whole cost: `direct_call` was the price of one `module_info(exports)` plus
  noise. Without it an inline FFI call costs ~30-60 ns, about 2x a plain remote call; what remains is the
  `try` frame, the class-variable snapshot (ADR 0130) and ok/error → `Result` coercion (ADR 0076).
- Nothing is cached, so hot reload and purge need no invalidation: each call applies against whatever
  code is loaded. `direct_call_tracks_hot_reload_and_purge_test` reloads a module with a function added,
  then removed, then purges it, and checks each call.
- Error messages are built lazily from the same `module_info(exports)` read, after an `undef` whose top
  stack frame is the FFI target, so unknown-function, wrong-arity and module-not-loaded errors are
  unchanged. An `undef` raised inside the callee (another MFA on top) is now wrapped as the canonical
  `runtime_error` ("Undefined function: m:f/n") instead of being misreported as the FFI target missing.
- One intended behaviour change: with no export gate in front of the apply, a module exporting
  `'$handle_undefined_function'/2` now handles unknown FFI calls the way it would for a plain Erlang
  caller (the pre-check used to reject them).

## BT-4103: trace dispatch aggregate cost (class-keyed always-on)

BT-4103 re-keyed the always-on aggregates by `{Class, Selector}` (one sticky row per pair, updated in
the caller) and moved per-actor detail behind `Tracing enable` (a capped table, swept for dead pids,
no monitors). This re-measures the "~150 ns/call" claim from ADR 0069 and the churn cost that made
the trace store the BT-4051 accept-rate blocker.

Harness: `runtime/perf/bench_trace_dispatch.escript`, run after `just build`:

```
ERL_FLAGS="+S 1" escript runtime/perf/bench_trace_dispatch.escript
```

Rows: `hit_dis`/`hit_en` time `record_dispatch/6` on an existing key with tracing disabled/enabled
(median of 31 batches × 200,000 calls); `churn_dis`/`churn_en` time it with a never-before-seen pid
per call — a wave of new short-lived actors (median of 9 batches × 20,000 calls, pids pre-made
outside the timed region); `handler` times `handle_dispatch_stop/4` end to end (since BT-4113 the
escript times its replacement, `record_dispatch_stop/2`, the same body). Apple arm64, OTP 28,
`+S 1`, 2026-10-22:

| Row | Before (BT-4066 design) | After (BT-4103) |
|---|---|---|
| `hit_dis` (steady-state always-on) | 98.9 | 88.6 |
| `handler` (full telemetry handler) | 114.3 | 114.4 |
| `churn_dis` (new actor, disabled) | 2311.2 | 95.3 |
| `hit_en` (steady-state, enabled) | 95.2 | 153.3 |
| `churn_en` (new actor, enabled) | 3809.4 | 715.5 |

All figures ns/call, medians. Stable across three after-runs on separate invocations
(`handler` varied 114–119, `churn_en` 695–768 — run noise; the rest within ±2 ns).

### Findings

- The always-on churn pathology is gone: a dispatch from a never-before-seen actor costs the same as
  steady-state (~96 ns vs ~2.3 µs before, ~24×), because it hits the existing `{Class, Selector}` row
  instead of allocating a per-pid row, inserting a pid→class row and casting `track_pid`. Steady-state
  dispatch is slightly cheaper too (no per-dispatch pid→class ETS write).
- The "~150 ns/call" claim now reads ~114 ns for the full handler, ~89 ns for the aggregate write
  itself. `Tracing`'s doc comment and the language-features guide say ~120 ns.
- Enabled mode costs more per dispatch than before (~153 ns steady-state: two aggregate writes, class
  plus pid) — opt-in debugging overhead. Enabled churn is still ~5× cheaper than before (~715 ns vs
  3.8 µs): the class write hits and only the pid row allocates, with no cast and no monitor/DOWN
  traffic in the background.
- Memory, not just time, is flat: 1M short-lived actors through the always-on path leave every
  aggregate table and the atomics array exactly at baseline (pinned by
  `million_actor_churn_stays_flat_test_`).

## Beamtalk vs Elixir: per-operation overhead on the same BEAM

`benchmarks/vs-elixir/` runs about 40 paired operations (Value getters and
updates, class-side calls, dynamic and inherited sends, blocks and collection
iteration, actor call/cast, `on:do:`, `Result`, collections, arithmetic,
`isKindOf:`) against the equivalent Elixir in one node, and reports
reductions, heap words and ns per operation, plus what each Beamtalk row
compiles to and the functions it calls. Run it with `just bench-vs-elixir`.
Method, results (main at `dc216bf52`), the analysis and the effect of BT-4065
and BT-4071 are in [`benchmarks/vs-elixir/README.md`](../../benchmarks/vs-elixir/README.md).

The rows that measured a static call site shadowed by a class-side extension (3i and 3j, BT-4431) were removed with cross-file extension methods (ADR 0152), along with their `vb_shadowed_math*.bt` fixtures. Rows 3f, 3g and 3h (class variables, `VbStatefulMath` / `VbLateStateMath`) and dispatch-overhead row c4 (`VdStatefulMath`) measured class variables only and were removed with `classState:` (ADR 0153, BT-5150); their baseline numbers are in the BT-5145 baseline. The old result files under `benchmarks/vs-elixir/results/` keep those rows as history.

## BT-4416: `equals:` on a primitive receiver

`a equals: b` compiles to `beamtalk_message_dispatch:send/3`. For a primitive
receiver it used to walk the whole dispatch chain (for a `Binary`:
`bt@stdlib@binary` → `collection` → `value` → `object`, an extension-registry
probe at each level) to reach `Object>>equals:`, which is `=:=`.
`send/3` now routes a primitive receiver to
`beamtalk_equality:primitive_equals/2`: a raw hit answers `true` (the
reflexivity contract), and a raw miss answers `false` when no class on the
receiver's chain overrides `equals:` (compiled or extension). That check is
memoised in `beamtalk_class_derived_cache` and, for the hot path, in the
calling process's dictionary tagged with the cache generation, so an
extension registered later is seen by the next send.

### Harness

`runtime/perf/bench_equals_fast_path.escript`. Run from `runtime/` after
`just build`:

```bash
escript perf/bench_equals_fast_path.escript
```

"before" calls the stdlib module's `dispatch/3` directly (the chain the old
`send/3` ran, minus its own receiver classification, so it slightly
understates the old cost); "after" is the real `send/3`.

### Results (200k calls, µs per call)

| Receiver | before | after | raw `=:=` |
|---|---|---|---|
| `Binary`, miss | 0.360 | 0.081 | 0.009 |
| `Binary`, hit | 0.364 | 0.020 | 0.009 |
| `Integer`, miss | 0.344 | 0.075 | 0.008 |
| `Symbol`, miss | 0.155 | 0.106 | 0.011 |

The remaining miss cost is mostly the generation read
(`persistent_term:get` + `atomics:get`) that keeps the memo honest when an
override is installed later.

## BT-4415: guard-style `^` as a direct return

A `^` inside an inlined conditional at a method's top level
(`x > 0 ifTrue: [^1]`) used to make the whole method a non-local-return
frame: `make_ref/0`, a `try` around the body, and a `throw` for the `^`. The
cost was paid on every call, taken or not. Codegen now compiles such a method
as the expression form (`x > 0 ifTrue: [1] ifFalse: [...]`) when every block
`^` in it is a guard (`core_erlang/guard_returns.rs`). When the receiver
might not be a Boolean (`x > 0` dispatches `>` on a non-number), the `case`
reads `case X of true -> true; false -> false; Other ->
beamtalk_guard_return:if_true(Other) end`. That keeps the BT-4244 send for a
non-Boolean and costs a Boolean nothing measurable.

### Harness

A sealed, stateless class with `class sealed guard: x :: Integer => x > 0
ifTrue: [^1]. 2`, the hand-written `expr: x :: Integer => x > 0 ifTrue: [1]
ifFalse: [2]`, and loops of the shape `n timesRepeat: [last := self guard:
1]`, called from Erlang as `'class_run:'(ClassRef, 5000000)`, median of 5.
"before" is the same source compiled with the rewrite switched off. Both
sides include the class-side self-send (~0.04 µs), which dominates.

### Results (µs per iteration, two interleaved runs)

| Row | before | after |
|---|---|---|
| empty loop | 0.002 | 0.002 |
| `guard: 1` (`^` taken) | 0.115 – 0.123 | 0.042 – 0.051 |
| `guard: 0` (falls through) | 0.051 – 0.057 | 0.040 – 0.044 |
| `expr: 1` (expression form) | 0.042 | 0.040 – 0.042 |

A guard now costs what the expression form costs. A taken `^` saved about
0.07 µs (the throw and its catch); a guard that falls through saved
about 0.01 µs (the `make_ref` and the `try` set-up).

### BT-4452: effectful guards on a typed comparison

BT-4415 left a guard whose `^` value has effects
(`x > 0 ifTrue: [^self one]`) on the NLR frame unless its receiver was `true`,
`false` or an `==`-family comparison. A `<`/`>`/`<=`/`>=` comparison whose
left operand is a literal or a trusted `:: Integer`-family parameter is
compiled to the bare Erlang BIF, so it is a Boolean by construction too, and
every guard shape on it now compiles as a direct return.

Same harness as above, with `class sealed guard: x :: Integer => x > 0
ifTrue: [^self one]. 2` and `expr: x :: Integer => x > 0 ifTrue: [self one]
ifFalse: [2]` (`one` a sealed class method answering `1`). "before" is the
same source compiled with the typed-comparison rule switched off (the method
keeps its `make_ref`).

| Row (µs per iteration, two interleaved runs) | before | after |
|---|---|---|
| empty loop | 0.002 | 0.002 – 0.003 |
| `guard: 1` (`^ self one` taken) | 0.142 – 0.143 | 0.061 |
| `guard: 0` (falls through) | 0.058 – 0.062 | 0.041 – 0.042 |
| `expr: 1` (expression form) | 0.060 – 0.066 | 0.062 – 0.067 |

As for BT-4415, the guard now costs what the expression form costs.

### BT-4823: a comparison on a declared receiver keeps a kind guard

A comparison on an `:: Integer`-style parameter or field is no longer a bare
BIF, because a declared type is not enforced at run time and Erlang's `<`
never raises: `nil > 10` answered `true`. It now carries one inline kind test
(`is_number`, `is_integer` or `is_binary`) and dispatches a receiver that fails
it. A receiver the compiler proves (a literal, `self` in a builtin class) stays
bare.

`just bench-vs-elixir` rows 11d–11g (typed `>`/`<`, a `whileTrue:` on a typed
limit, `max:`): reductions and heap words are identical before and after, and
the ns differences are inside the run-to-run spread. Typed actor loops
(`[limit > i] whileTrue:` and `[self.cap > i] whileTrue:` over `state:`) lower
to the same `StateAcc` shape as before and measured 58.3 → 57.9 and
75.3 → 77.1 ns per iteration.

The BT-4452 guard clause (`x > 0 ifTrue: [^self one]`, `x :: Integer`) needs
care: a guarded comparison is not a Boolean by construction, so the rewrite
decides its condition through `beamtalk_guard_return` instead. Same harness as
BT-4452 (sealed class method, 2M calls, median of 9, three interleaved runs,
ns per call):

| Case | base | BT-4823 |
|---|--:|--:|
| `guard: 1` (`^self one` taken) | 74.0 / 62.1 / 61.6 | 62.1 / 76.6 / 61.2 |
| `guard: 0` (falls through) | 41.2 / 41.4 / 38.7 | 40.1 / 43.2 / 41.8 |
| `expr: 1` (expression form) | 67.7 / 62.7 / 62.6 | 63.7 / 64.2 / 64.6 |

The compiled method has no `make_ref` (the frame stays gone). A two-branch
guard or a tail conditional on a declared comparison is not covered by the
helper and keeps its frame again.

### BT-7107: a guard on a condition typed `Boolean`

A guard whose `^` value has effects kept its frame when the condition was a
self-send (`(self test: n) ifTrue: [^self other: n]`) or a comparison on a
local (`m := n - 1. m >= 0 ifTrue: [^self local: m]`), in every method kind.
Each level of such a recursion left a `try` on the stack, and a throw costs more
the deeper the stack is, so the whole was quadratic. The condition is now
decided through `beamtalk_guard_return` when the type checker types it
`Boolean`, and `^self local: m` is a tail call.

`Loops new local: n` on a sealed `Value`, built with `--optimize`, median of 3,
each in a fresh process:

| n | before | after |
|--:|--:|--:|
| 10,000 | 133 ms | 0.020 ms |
| 20,000 | 529 ms | 0.040 ms |
| 40,000 | 2117 ms | 0.079 ms |

### BT-5210: the right operand of a numeric comparison is tested (ADR 0116 addendum)

ADR 0116 § Addendum (BT-5176), Phase 2b: an inlined `<`, `<=`, `>`, `>=`
whose left operand may be a number now tests its right operand with
`is_number` unless the compiler proves it numeric (a number or character
literal, `self` in `Integer`/`Float`/`Character`), and sends a non-number its
reflected hook through `send_number_comparison/4`. A declared right operand is
tested. Measured against the Phase 0 baseline rows with a like-for-like repo
build of `main` and of the change, three interleaved runs per side; the full
tables are in `benchmarks/vs-elixir/results/bench-bt5176-after.md`.

| Row | base ns | after ns | red / words |
|---|---|---|---|
| 11d `a > 0` (proven right) | 7.7–8.7 | 8.0–8.8 | 0 / 0, same code |
| 11e `a < 10` (proven right) | 7.5–8.4 | 7.7–8.0 | 0 / 0, same code |
| 11f `[a > i] whileTrue:` | 246–267 | 254–273 | 19 / 7 both |
| 11g `a max: 3` | 19.3–23.5 | 17.0 | 4 / 0 both |
| 11h `5 < b` | 0.5–1.1 | 7.7–7.8 | 0 / 0 both |
| 11i `a < b` untyped | 10.6–11.0 | 7.7–8.0 | 0 / 0 both |
| 11j `a :: Integer < b` | 7.6–8.2 | 7.7–8.3 | 0 / 0 both |
| 11k `5 + b` (reference) | 8.8–10.2 | 8.9–9.5 | 0 / 0 both |
| 11l actor `[0 < self.count] whileTrue:` | 3692–4912 | 3583–3667 | 112–113 → 102 |

The gate holds: rows with a proven right operand compile to the same code;
the rows whose guard already had a dispatching arm (11f, 11g, 11i, 11j) keep
their reductions and words with ns inside the spread. 11h (`5 < b`) is the
expected cost of the change and has its own bound: it was a bare BIF at the
noise floor and is now ~7.7 ns, because its new `case` has an arm that makes a
call (the hook), which gives the site a stack frame even when `b` is a number
and the hook never runs (§ The failing arm; owner decision 1 in § Decisions on the open questions of ADR 0116). It stays
cheaper than `5 + b` (8.9–9.5 ns). 11l was already a `StateAcc` loop; its
condition now brackets the comparison with a BT-4279 fast path
(`is_number(Count)` skips the store) and it measured faster.

### BT-5211: the primitive bodies test their argument too (ADR 0116 addendum)

Phase 2c gives the `@primitive` `<` `<=` `>` `>=` bodies of `Integer`,
`Float` and `Character` the same right-operand test as the inlined path, so
it only changes dynamic sends (`perform:`, a send the compiler cannot
inline). None of the Phase 0 rows reaches a primitive body, so the gate is
"no change beyond noise". Measured like for like: `main` at `0be6f90`
(Phase 2b, built in a separate worktree) against this change, both repo dev
builds, `BEAMTALK=<compiler> just bench-vs-elixir bench 7 11d,...,11l`,
three runs per side, alternating base / after, on a 4-vCPU cloud container
(OTP 28).

| Row | base ns (1 / 2 / 3) | after ns (1 / 2 / 3) | red / words, both sides |
|---|---|---|---|
| 11d `a > 0` | 6.49 / 6.41 / 6.74 | 6.52 / 6.48 / 6.92 | 0 / 0 |
| 11e `a < 10` | 6.92 / 6.43 / 6.61 | 6.43 / 6.85 / 6.63 | 0 / 0 |
| 11f `[a > i] whileTrue:` | 223 / 187 / 235 | 207 / 224 / 226 | 19 / 7 |
| 11g `a max: 3` | 14.3 / 14.1 / 16.0 | 14.3 / 14.3 / 14.3 | 4 / 0 |
| 11h `5 < b` | 6.54 / 6.20 / 6.51 | 6.19 / 6.59 / 7.02 | 0 / 0 |
| 11i `a < b` untyped | 6.28 / 6.57 / 6.61 | 6.28 / 6.38 / 7.75 | 0 / 0 |
| 11j `a :: Integer < b` | 6.39 / 6.63 / 6.70 | 8.65 / 6.53 / 6.64 | 0 / 0 |
| 11k `5 + b` (reference) | 7.57 / 7.32 / 7.96 | 7.48 / 7.92 / 7.72 | 0 / 0 |
| 11l actor loop | 3660 / 3140 / 3297 | 3303 / 3351 / 3115 | 103 / 191–195 |

The gate holds: reductions and words are identical on both sides (11l's
words vary run to run, as in the BT-5210 runs), and every ns figure is
inside the other side's spread apart from single outliers in both
directions (after 11j run 1, 11i run 3; base 11f run 2).

### BT-5213: `String` and `Symbol` receivers test their argument (ADR 0116 addendum follow-up)

A `String` or `Symbol` on the left of `<`, `<=`, `>`, `>=` now orders only
against its own kind and raises a `type_error` for anything else. The test is
the class's routing guard (`is_record(R, beamtalk_string, 2)` for a `String`,
`is_atom(R)` and not `nil`/`true`/`false` for a `Symbol`), and the failing arm
is a frame-free `erlang:error/1`. It runs inline for a proven `String`
receiver (a literal, `self` in `String`) and in the `@primitive` bodies of
`String` and `Symbol`, which every other receiver dispatches to. New rows
11m (`"m" < b`), 11n (`a < b`, two untyped Strings, dispatch to `String>><`)
and 11o (`#m < b`, dispatch to `Symbol>><`) were added and measured on both
sides: `main` at `52539ed` against this change, repo dev builds, three runs
per side. Full tables:
`benchmarks/vs-elixir/results/bench-bt5213.md`.

| Row | base ns (1 / 2 / 3) | after ns (1 / 2 / 3) | red / words, both sides |
|---|---|---|---|
| 11d `a > 0` | 7.95 / 8.50 / 8.02 | 7.96 / 8.00 / 7.93 | 0 / 0 |
| 11e `a < 10` | 7.79 / 8.34 / 7.95 | 7.95 / 7.98 / 7.54 | 0 / 0 |
| 11h `5 < b` | 7.89 / 7.55 / 7.99 | 7.69 / 7.99 / 7.85 | 0 / 0 |
| 11i `a < b` untyped | 7.97 / 7.97 / 7.98 | 8.20 / 8.20 / 8.06 | 0 / 0 |
| 11k `5 + b` (reference) | 9.49 / 9.53 / 8.90 | 9.09 / 9.20 / 9.11 | 0 / 0 |
| 11m `"m" < b` | 16.4 / 15.2 / 15.1 | 15.2 / 15.3 / 15.0 | 0 / 0 |
| 11n `a < b` Strings | 104 / 100 / 106 | 102 / 97.9 / 101 | 12 / 2 |
| 11o `#m < b` | 98.7 / 98.3 / 99.5 | 108 / 96.6 / 102 | 9 / 2 |

The gate holds: reductions and words are identical on every row, and every
ns figure is inside the other side's spread apart from one outlier (after
11o run 1). 11m, the row the inlined test lands on, is unchanged because the
failing arm is `erlang:error/1`: a first version that raised through a
runtime helper call measured 17.6 / 17.6 / 18.0 ns there, the cost of the
stack frame a returning call gives the site (ADR 0116 § The failing arm).
11n and 11o go through dispatch (~100 ns) either way; the extra guard in the
primitive body is lost in it.

### BT-5261: comparison guards test the `String` tag, not `is_binary`

The inlined comparison guard took `is_binary` as its `String` test, but since
BT-4170 a `String` is the tagged `{beamtalk_string, Bin}` term, so no
`String` passed it. The unknown-receiver guard is now `is_number` alone: a
raw `Binary` dispatches and raises `does_not_understand`. A declared
`String` receiver is now tested with the `String` tag and runs inline, with
the BT-5213 argument test. New row 11p (`a :: String < b :: String`)
measures that path on both sides. The setup is the same as for BT-5213:
`main` at `8088582` against this change, repo dev builds, three runs per
side, alternating. Full tables:
`benchmarks/vs-elixir/results/bench-bt5261.md`.

| Row | base ns (1 / 2 / 3) | after ns (1 / 2 / 3) | red / words (base → after) |
|---|---|---|---|
| 11i `a < b` untyped | 9.28 / 7.78 / 7.18 | 8.04 / 7.96 / 7.51 | 0 / 0 → 0 / 0 |
| 11n `a < b` Strings | 117 / 90.7 / 92.8 | 110 / 108 / 99.5 | 12 / 2 → 12 / 2 |
| 11p `a :: String < b :: String` | 106 / 98.1 / 96.7 | 8.01 / 7.97 / 7.73 | 12 / 2 → 0 / 0 |

The gate holds. 11i and 11n keep their reductions and words: 11i loses only
the `is_binary` arm, which a number never reaches, and 11n's tagged Strings
dispatched before and still do. Their ns stays within the spread both sides
show (11n runs 90–117 ns either way). Rows 11d, 11e, 11h, 11k, 11m and 11o
compile to the same code and measured the same. 11p is the gain: a declared
`String` comparison went from a dispatch to `String>><` (~100 ns,
12 reductions) to an inline test (~8 ns, 0 reductions).

## ADR 0153 baseline: class variables, before removal (BT-5145)

The "before" run for removing `classState:` (epic BT-5144). It records what the class-variable snapshot before every compiled `on:do:`, `protect/1` in `Result tryDo:` and the class-variable input to the per-send class guard cost, so the "after" run (BT-5164, and the ADR 0153 Phase 3 gate) has something to compare against.

Full tables, the exact commands and the conditions are in [`benchmarks/vs-elixir/results/bench-bt5145-baseline.md`](../../benchmarks/vs-elixir/results/bench-bt5145-baseline.md). Measured at `main` `b464155` with the dev compiler on a 4-core cloud container (OTP 28, Elixir 1.20.1); reductions and words are exact, time is noisy.

| Row | Operation | BT red | BT words | BT ns |
|---|---|--:|--:|--:|
| vs-elixir 3a-3c | class send, guarded direct call | 3.0 | 0 | 20-26 |
| vs-elixir 3d | class in a variable | 24.1 | 42 | 608 |
| vs-elixir 3f | class with `classState:` (control; removed by BT-5150) | 140 | 167 | 6518 |
| vs-elixir 8a | `on: Error do:` without a raise | 5.0 | 0 | 67.7 |
| vs-elixir 8b | `on: Error do:` with a raise | 99.1 | 167 | 2210 |
| dispatch e1 | `on: Error do:` without a raise | 5.0 | n/a | 65.5 |
| dispatch e2 | `ensure:` without a raise | 4.0 | n/a | 2.0 |
| `beamtalk_result:tryDo/1`, block answers | direct timing, no benchmark row exists | n/a | n/a | 23.0 (bare `try`: 8.4) |

The inventory that drives the removal is `class-state-removal-inventory.md`, a one-off file deleted by the last issue of the epic (BT-5163).

## ADR 0153 after: class variables and cross-file extensions removed, and the guard read (BT-5164)

The "after" run for the BT-5145 baseline above, measured with three runs interleaved against the baseline commit (`b464155e`) on the same host and build profile, versus `main` at `1e3755e`. Full tables and per-run numbers: [`benchmarks/vs-elixir/results/bench-bt5164-after.md`](../../benchmarks/vs-elixir/results/bench-bt5164-after.md). Reductions and words are exact; time on this 4-core cloud host is noisy (run to run ±10-30%), so read the time columns as ratios within one run; the time deltas on rows 3a-3c, 8a, 8b and e1 are inside that noise and only the reductions are firm.

| Row | Operation | base red | main red | base ns | main ns |
|---|---|--:|--:|--:|--:|
| 3a-3c | class send, guarded direct call | 3.0 | 3.0 | 22 / 22 / 24 | 27 / 21 / 34 |
| 3d | class in a variable | 24.1 | **31.0** | 660 | 746 |
| 3e | inherited class method | 31.1 | 28.3 | 939 | **1516** |
| 8a | `on: Error do:` without a raise | 5.0 | **3.0** | 65.3 | 64.6 |
| 8b | `on: Error do:` with a raise | 99.2 | 95.2 | 2546 | 2462 |
| e1 | dispatch `on: Error do:` | 5.0 | **3.0** | 67.9 | 74.6 |
| `beamtalk_result:tryDo/1` over a bare `try` (noisy) | | n/a | n/a | 15.2 | 9.9 |

- **What the removals saved.** The class-variable snapshot cost `on:do:` 2 reductions (5 → 3) and `Result tryDo:` at most a few ns on its success path (0.5-6 ns over three runs, not distinguishable from noise); `on:do:` time did not move beyond noise. The class-send rows 3a-3c have equal reductions (3.0) and their time is inconclusive (3c slower on main in all three runs of one harness, faster in the other); the guard is the same read.
- **The guard read is still there and still dominant.** One `persistent_term:get` per class send (`'<Class> static calls'` or `'<Class> class'`), about 16-17 ns at the floor (BT-4987 said 15 ns, also a floor) of a 19-21 ns send: roughly 75-90%. Replacing it with `atomics:get` (21 ns) or `ets:lookup` (27 ns) would be slower. Removing it would leave a send of very roughly 3-5 ns (an estimate from two noisy figures), like Elixir's remote call. Conclusion (a): it can go in principle, but safely only with two owner decisions (a runtime fun shadowing a compiled selector; a `ClassSelf` that carries a pid), tracked in BT-5268 (spike, `needs-spec`). No guard code was changed.
- **Regression found.** A class held in a variable (3d, 3e, c5) now reads the raw `runtime_fun` and ready flags per send instead of the derived flag: 3 reads instead of 2, 24 → 31 reductions on 3d, and 3e is +60% in time in all three runs (more than one extra read explains). Tracked in BT-5267, fixed below.
- Rows 3f-3j and c4 no longer exist (they measured class variables and cross-file extensions); the old numbers stay in the baseline above and in the files under `benchmarks/vs-elixir/results/`.

## Class-in-a-variable send back to two reads (BT-5267)

The fix for the regression found in BT-5164. Three runs, interleaved: base `b464155e` (the BT-5145 baseline), `main` at `b66c683`, and the change. Full tables and per-run numbers: [`benchmarks/vs-elixir/results/bench-bt5267.md`](../../benchmarks/vs-elixir/results/bench-bt5267.md). Reductions, words and the read list are exact; time is noisy.

| Row | Operation | base red | main red | change red | base words | main words | change words | base ns | main ns | change ns |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|
| 3d | class in a variable | 24.1 | 31.0 | **24.0** | 42 | 46 | **41** | 620 | 711 | 584 |
| 3e | inherited class method | 31.1 | 28.3 | **21.1** | 36 | 40 | **35** | 851 | 1429 | 876 |
| 3e untraced (`VS_BENCH_NO_TRACE=1`) | | | | | | | | 477 | 388 | 356 |
| c5 | dispatch, class in a variable | 24.0 | 31.1 | **24.0** | n/a | n/a | n/a | 307 | 331 | 318 |
| 3a-3c, c1-c3 | guarded direct calls (control) | 3.0 | 3.0 | 3.0 | 0 | 0 | 0 | 19-26 | 20-28 | 19-24 |

- **Reads.** `bench-dispatch keys c5` shows two `persistent_term` reads again: the owner memo's generation and the defining class's derived flag (`beamtalk_class_shadow_flags:body_route/2`, which owns the "ready and no `runtime_fun`" rule; `direct_call_ok/2` wraps it). Main read the generation and the two raw flags. A test pins the list (`beamtalk_class_in_caller_tests`, `class_in_variable_test_`).
- **3e's time.** The vs-elixir harness traces garbage collection while it times a row, and on these rows that tracing is most of the time. Untraced, main's 3e was already faster than base's (388 vs 477 ns); traced, it rose to 1429 ns. The cause was allocation: `is_shadowed/1` built a `{beamtalk_class_shadow, runtime_fun, Class}` key tuple on every send (+4 words). The fix drops it, and the owner memo's key loses its leading tag (`{ClassPid, Selector}`, 2 words less per send). Traced 3e is back to 876 ns.
- **Unchanged semantics.** A runtime fun still runs in the caller (BT-5161). A shadowed defining class takes the fun-store route after the derived flag misses: generation, derived flag, readiness, `runtime_fun` flag, then the fun store (one more read than main on that path, which also does an ETS lookup). Runtime-fun shadowing on an ancestor, `removeSelector:` and a hot reload each take effect between two sends of a class held in a variable (tests in `class_in_variable_test_`).


## `(1 to: n) do:` with a writing block (BT-6595)

A writing block over an Interval (`(1 to: 100) do: [:i | sum := sum + i]`) is an inlined fold over `beamtalk_collection:to_list/1` of the Interval. `to_list/1` had no Interval clause, so it listed the Interval through the generic branch: a dispatched `Interval>>do:` (`runToBy:step:do:`, a dispatched compare and add per step) posting each element through the caller's mailbox, about 150-230 ns an element. It now lists an Interval with `beamtalk_interval:from/3`, the walk `Interval>>asList` already uses. The compiled code is unchanged. Rows 11q (`(1 to: 100) do:` summing) and 11r (the same sum as a `whileTrue:` loop) were added; 11a (`1 to: 100 do:`) is the control. Seven rounds, before and after interleaved on one host. Full tables: [`benchmarks/vs-elixir/results/bench-bt6595.md`](../../benchmarks/vs-elixir/results/bench-bt6595.md).

| Row | Operation | before ns | after ns | before red | after red | before words | after words |
|---|---|--:|--:|--:|--:|--:|--:|
| 11q | `(1 to: 100) do:` summing | 14890 | **1792** | 1529 | **415** | 1488 | **255** |
| 11r | `[i <= 100] whileTrue:` summing | 999 | 994 | 305 | 305 | 8 | 8 |
| 11a | `1 to: 100 do:` summing (control) | 204 | 203 | 103 | 103 | 7 | 7 |

`(1 to: 100) do:` went from 15x to 1.8x the `whileTrue:` loop. What is left is the `to:` send that builds the Interval, the list (two words an element) and the `lists:foldl` closure call per element. BT-6689 removed those too: see the next section.

## `(a to: b) do:` as a counted loop (BT-6689)

`(a to: b) do: [...]` and `(a to: b by: s) do: [...]` with a literal block that writes now compile to the counted loop of `a to: b do: [...]`: no `to:` send, no `Interval`, no list and no closure call per element. Seven rounds, before and after on one host. Full tables: [`benchmarks/vs-elixir/results/bench-bt6689.md`](../../benchmarks/vs-elixir/results/bench-bt6689.md).

| Row | Operation | before ns | after ns | before red | after red | before words | after words |
|---|---|--:|--:|--:|--:|--:|--:|
| 11q | `(1 to: 100) do:` summing | 2006 | **269** | 412 | **103** | 255 | **7** |
| 11a | `1 to: 100 do:` summing (control) | 240 | 242 | 102 | 102 | 7 | 7 |

- **The entry test.** One `persistent_term` read (`beamtalk_inlined_method`: has `Integer>>to:`, `Integer>>to:by:`, `Interval>>do:` or a method under them been hot-loaded with other source?) and an `is_integer` test per bound that is not a literal. When it fails, the `to:` send runs as written and a second loop walks `to_list/1` of its answer.
- **Two loops, not one.** A single loop whose counter is either an integer or the rest of a list measured 1212 ns: the BEAM compiler cannot prove the element is an integer, so every `+` keeps its `try`. The body is therefore emitted twice. An interval nested in the second loop has only the second form, so *n* nested intervals emit the innermost body *n* + 1 times.
- **Not covered.** A block that writes nothing still goes through the `Interval` (as `to:do:` still sends; the next section makes that cheaper), and so does an Interval held in a variable. A value-type body that writes a field stays a fold.

## A non-writing `(1 to: n) do:`, and folds over Set and Bag (BT-6656)

Two loops that still sent a message per element. Full tables: [`benchmarks/vs-elixir/results/bench-bt6656.md`](../../benchmarks/vs-elixir/results/bench-bt6656.md).

| Row | Operation | before ns | after ns | before red | after red | before words | after words |
|---|---|--:|--:|--:|--:|--:|--:|
| 6i | a writing `do:` over a Set of 100 | 11456 | **891** | 868 | **314** | 1027 | **204** |
| 6j | a writing `do:` over a Bag of 100 (50 distinct) | 15111 | **2552** | 1643 | **881** | 1536 | **608** |
| 11s | `(1 to: 100) do:`, the block writes nothing | 7267 | **2265** | 992 | **596** | 685 | **103** |
| 6b | a writing `do:` over a List of 100 (control) | 657 | 739 | 302 | 302 | 0.00 | 0.00 |
| 6c | a non-writing `do:` over a List of 100 (control) | 818 | 902 | 303 | 303 | 0.00 | 0.00 |
| 11q | `(1 to: 100) do:` summing (control) | 355 | 404 | 103 | 103 | 7.00 | 7.00 |

- **`Interval>>do:`.** `Number>>runToBy:step:do:` was a recursion, so each element cost a dispatched send and a check of both signs of the step. It is a `whileTrue:` loop per sign now: a comparison and an addition without a send while the values are built-in numbers, and a call of the block. `to:do:` and `to:by:do:` with a block that is not a literal use it too.
- **A writing `do:` over a Set or a Bag.** The inlined fold lists its receiver with `beamtalk_collection:to_list/1`, which had no clause for either, so `do:` posted every element through the caller's mailbox. A Set answers its stored elements (`beamtalk_set:as_list/1`) and a Bag walks its counts.
- **Hot code loading.** The two walks stand in for `Set>>do:`, and for `Bag>>do:` with the `Dictionary>>doWithKey:` and `Integer>>timesRepeat:` it uses. Once one of these is replaced with other source, the general path runs the new method (`beamtalk_inlined_method`).
