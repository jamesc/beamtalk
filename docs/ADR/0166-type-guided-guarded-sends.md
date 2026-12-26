# ADR 0166: Type-Guided Guarded Sends: Widen Coverage, Keep the Shape, Collapse the Class-Side Guard

## Status
Accepted (2026-12-21). An independent `/review-adr` changed the lint's design (provenance in the type checker instead of codegen's reasons) and R2 (no new restriction, a warning at install time); the survey that gated R2 has since kept R1 (2026-12-24, BT-6616, [Decision 5](#survey-result-r1-stays-2026-12-24-bt-6616)); the maintainer's decisions are recorded under [Maintainer decisions](#maintainer-decisions-2026-12-21). Implemented by the epic BT-6605: guarded element sends (Decision 1, pinned by `typed_element_sends.rs`, BT-6613), the `untyped-element-send` lint (3a), the one-read class self-send (4, under R1), the install-time warning for a runtime fun over a compiled class selector (5), the removed-class-method handler (6a) and the class-side model test (7). R2 is not taken. The numbers come from throwaway prototypes that are not in the repository; the method, the raw numbers and the prototype code are in the companion file, [ADR 0166 Evidence](0166-guarded-sends-evidence.md).

## Context

### The problem

Six of the ten Benchmarks Game ports ([`benchmarks-game`](https://github.com/jamesc/beamtalk-examples/tree/main/benchmarks-game), BT-6575) run 10–21x slower than the Game's Erlang programs (the README's table, built with the dev profile; BT-6601 moves `bench.py` to `--optimize`). Profiling them with `tprof` found three dispatch costs in the hot loops (BT-6582):

1. **Class-side self-sends check the shadow flags on every call.** In binary-trees, `self bottomUp: depth - 1` and `self check: x` (6.4 million calls) spend about 45% of the run in `beamtalk_class_dispatch:class_self_direct_ok/4`, `beamtalk_class_shadow_flags:shadow_free/2`, `direct_call_ok/2`, `body_route/2` and `persistent_term:get/2`. Spectral-norm and mandelbrot show the same shape.
2. **Sends on untyped receivers go through the dynamic path.** `Tuple at:`, `List first`/`rest` and `Dictionary at:put:` on a block parameter or an `at:` result go through `beamtalk_message_dispatch:send/3` → `beamtalk_primitive:send/3` → `<class>:dispatch/3` (fasta, k-nucleotide, fannkuch-redux).
3. **Value getters on untyped receivers.** In n-body, `o x` and `o mass` inside `bodies do: [:o | …]` cost `beamtalk_primitive:send/3`, `beamtalk_class_derived_cache:generation/0`, `persistent_term:get/2` and `atomics:get/2`: about 25% of the run.

The owner's decision on BT-6582 (2026-12-21) is to pursue **guarded direct sends driven by inferred types** and to park an adaptive, profile-guided tier as research. The sketch was:

```erlang
case Receiver of #{class := 'Body'} -> 'bt@Body':x(Receiver); _ -> <generic send> end
```

This ADR settles which receivers qualify, the guard shape, the rule for ADR 0084 runtime methods that shadow a compiled selector, hot reload and redefinition, code size, item 1, and how to measure the result.

### What already exists

Most of the sketch is already built. ADR 0025's 2026-10-29 amendment ("types may choose code, never results"), with BT-4069, BT-4291, BT-4294, BT-4486 and BT-4595, compiles a send whose receiver has a trusted static class to a guarded direct call. `CoreErlangGenerator::typed_send_target` (`crates/beamtalk-codegen/src/core_erlang/dispatch_codegen/typed_guarded.rs`) makes the decision in one place:

| Receiver's static type | Guard | Target |
|---|---|---|
| A `Value` or `Object` class (sealed or open, not abstract, one package, has a module) | `is_map(R)`, then `maps:get('$beamtalk_class', R, undefined)` equals the class | `Mod:dispatch(Sel, Args, R)` |
| A built-in with one route in the routing fixture (`List`, `Tuple`, `Dictionary`, `Integer`, …) | The fixture's representation test (`is_list`, the tuple test, …) | That module's `dispatch/3` |
| A protocol with 2–4 conformers, or a union of 2–4 members | One arm per class | Each class's `dispatch/3` |
| Anything else (`Dynamic`, no recorded type, an actor, an `Exception`, `Object`, …) | None | The dynamic send |

On a guard miss every arm falls back to a byte-identical dynamic send. The type checker already flows element types: with `ps :: List(VdPoint)`, the block parameter in `ps do: [:o | o x]`, `ps first`, and the `inject:into:` and `collect:` block parameters are all typed `VdPoint`, and `o x` compiles to the guarded `dispatch/3` call. Compiling with `BEAMTALK_CODEGEN_DIAGNOSTICS=1` prints every send that stays dynamic and why (the dynamic-site report, BT-4292).

So the gaps in items 2 and 3 are not a missing mechanism. **The ports declare `bodies :: List` and `table :: List`, without an element type, so the receivers have no type and the existing mechanism never fires.** n-body has 35 dynamic sites in `nbody.bt` and `body.bt`. With `List(Body)` in six annotations, one is left: `asStringUnchecked` in `main:`, a `String` selector the routing fixture keeps dynamic.

### What the sends cost, untraced

The issue asked for numbers without tracing, since `tprof` inflates cheap functions. A micro-benchmark (the BT-4983 dispatch-overhead harness and a hand-written Erlang module with the same shapes; OTP 28 with the JIT, a 4-vCPU virtualised Xeon, median of 9 interleaved rounds of 10⁶ sends; [evidence](0166-guarded-sends-evidence.md#micro-benchmark)) gives:

| Send | ns/op |
|---|--:|
| Value getter `p x`, dynamic send (today, untyped) | 85.7 |
| ... today's typed guard (`is_map` + `maps:get`) → `dispatch/3` | 8.7 |
| ... map-pattern guard → `dispatch/3` | 8.8 |
| ... map-pattern guard → `Mod:x/1` (the sketch) | 8.4 |
| ... unguarded `Mod:x/1` (floor) | 4.0 |
| `List first`, dynamic send (today, untyped) | 24.1 |
| ... today's typed guard (`is_list`) → `dispatch/3` | 7.6 |
| ... `is_list` → `bt@stdlib@list:first/1` | 7.0 |
| Class-side self-send `self double: 21`, today's guard chain | 23.6 |
| ... one inline name match and one `persistent_term` read | 10.8 |
| ... unguarded (floor) | 2.5 |
| Actor sync call `c count` (harness row p7) | 1,555 |

Within the 85.7 ns of an untyped Value send, `beamtalk_class_derived_cache:generation/0` alone costs about 41 ns: a `persistent_term:get/2` of the atomics reference and an `atomics:get/2`, which cost 11 ns and 18 ns each in isolation on this machine.

End to end, in process (VM start-up excluded), best of 3, with the package built `--optimize`:

| Program | Change | Before | After | |
|---|---|--:|--:|--:|
| n-body 200,000 | Annotate `List(Body)` (6 annotations; no compiler change) | 3.72 s | 1.69 s | −55% |
| n-body 200,000 | ... then call `Mod:x/1` instead of `dispatch/3` (hand-patched `.core`) | 1.72 s | 1.71 s | −1% (noise) |
| fasta 250,000 | Annotate `table :: List(Tuple)` | 1.11 s | 0.91 s | −18% |
| binary-trees 16 | Class self-send guard as one inline read (hand-patched `.core`) | 0.79 s | 0.53 s | −33% |
| binary-trees 16 | ... no guard at all (floor) | 0.79 s | 0.36 s | −54% |
| spectral-norm 500 | Class self-send guard as one inline read | 0.69 s | 0.58 s | −15% |
| spectral-norm 500 | ... no guard at all (floor) | 0.69 s | 0.53 s | −23% |

The n-body, fasta and binary-trees variants give the same `report:` result as the unpatched build.

Three things follow:

- **Coverage is the lever, not the guard.** A typed send already costs 8.7 ns against 85.7 ns. Changing the guard or calling the method directly instead of `dispatch/3` moves it by less than 1 ns, and moves n-body by 1%.
- **Item 1 is real without tracing.** The four-call chain costs 23.6 ns per class self-send against 10.8 ns for one inline read, and 33% of binary-trees.
- **Actors gain nothing.** A guard would skip `classify_receiver` (a few ns) on a 1.5 µs `gen_server:call`.

### A real program: Buccaneer

`jamesc/beamtalk-buccaneer` (66 files) has 327 dynamic sites in the dynamic-site report:

| Reason | Sites |
|---|--:|
| Receiver is an actor (`gen_server:call`) | 105 |
| `Boolean` receiver (`ifTrue:ifFalse:` and the like with non-literal blocks; `true` and `false` are different modules) | 86 |
| No type: unannotated parameter or return, `Dynamic`, no recorded type | 66 |
| `Exception` family (dispatched by the exception path) | 28 |
| Unions with an untyped member, `Object`, protocol, FFI `Dynamic` | 42 |

These are static counts. The per-request profile (`benchmarks/vs-elixir/results/profile-real-workloads.md`, PR #6647) counts about 110 class-side guard calls per HTTP/1 GET (26 `class_self_direct_ok/4` calls, so 26 guarded class self-sends) and about 344 per h2 stream (84), and only 3 and 16.5 untyped sends. A load-tested profile of Buccaneer was not run for this ADR (see [Measurement plan](#measurement-plan)). On those counts the class-side fix saves about 0.33 µs per HTTP/1 request and 1.08 µs per h2 stream, and type coverage about 0.2 µs and 1.2 µs.

### History

- **BT-3690** (closed 2026-12-10): "the compiled class-side self-send guard ran 0 times in the five examples". Reopen only if a program with class-side self-sends in a hot loop appears. Binary-trees, spectral-norm and mandelbrot are that program.
- **BT-5268** (parked 2026-11-26, closed 2026-12-18): a *read-free* static class send. The gain was real (19–32 ns → 9 ns), but every design hit one of two walls: a class reference that carries a name breaks class identity (50 failing tests), and the runtime cannot regenerate a class module without the compiler, which ADR 0125 §1.5 leaves out of releases on purpose. The options were a runtime-generated front module (A), a prebuilt front module with the pid patched into its literal table (A′+), name-carrying class references (B, XL), or parking (C). The owner parked it: "the complexity isn't worth about 10 ns on class-method sends". That reasoning still holds for read-free static sends, and nothing here reopens it. Collapsing the self-send chain to one read (Decision 4) needs none of that machinery.

### Constraints

- **The guard is the contract** (ADR 0025 amendment §1). A static type may choose a target and never proves one. A miss runs the byte-identical dynamic send.
- **Everything is live** (principle 1). Any class can be changed at run time, `sealed` included, so nothing can be treated as final.
- **BEAM code cannot be patched in place.** There are no inline caches. BeamAsm is a template JIT: it does not profile, speculate or inline across modules.
- **Releases cannot compile** (ADR 0125 §1.5).
- **Hot code loading always works, in every mode, releases included** (maintainer, 2026-12-21). Reloading or upgrading any class module (adding or removing methods, adding a subclass override, adding classes) stays correct without a restart. Decision 6 shows each case.
- **No duplicated rule** across Rust and Erlang without a conformance test (AGENTS.md).

## Decision

### 1. Keep the guarded-send shape and the one decision point

A typed send stays what ADR 0025's amendment made it: a representation or class-tag guard around `Mod:dispatch(Sel, Args, R)`, with the dynamic send on a miss. `CoreErlangGenerator::typed_send_target` stays the one place that decides.

- **Do not call the method function directly** (`Mod:x/1`) in place of `dispatch/3`. It saves under 1 ns (0.3 ns for a getter, 0.6 ns for `List first`; 1% of n-body). Three more reasons:
  - The measurement covers unary selectors only (a getter and `List first`). A keyword send saves the argument list `dispatch/3` takes apart as well; it was not measured, and would need its own row before anyone revisits this.
  - A direct call is only possible for a selector the exact class itself defines. For an inherited selector the target would be the ancestor's function.
  - For an inherited selector the failure is silent: after a reload adds an override to the receiver's class, a stale site keeps running the ancestor's method. No undefined-function handler (Decision 6a) catches that, because nothing is undefined. `dispatch/3` sees the override at once.
- **Do not change the guard to a map pattern.** `is_map` + `maps:get` and `#{'$beamtalk_class' := C}` measured the same (8.7 and 8.8 ns). The routing fixture's guards stay the source of truth.

### 2. Which inferred types qualify: unchanged

The rule `typed_send_target` applies today stays, and this ADR adds no new class of receiver:

| Receiver type | Guarded? | Why |
|---|---|---|
| A trusted `Known` class (`Declared`, `Inferred`, `Substituted`, `Aliased` provenance), exact, not abstract, with a module | Yes | Today's rule |
| A built-in with one route in the routing fixture | Yes, except the fixture's special selectors | Today's rule |
| A union or protocol with 2–4 guardable members | Yes, one arm each | Today's rule (BT-4486, BT-4595). Past 4 arms the guard costs more than it saves |
| `Dynamic`, no recorded type, a free type variable (`E`) | No | No guess is made. See [Alternatives](#guess-the-class-from-the-selector) |
| An actor | No | The guard would save a few ns on a 1.5 µs `gen_server:call` |
| A class or metaclass object held in a variable | No | Static class sends already have their own keyed guard (ADR 0142 §2) |
| `-spec`-extracted (`Extracted`) single type | No | Untrusted provenance; unions accept it because the guard decides |

A subclass instance carries its own class tag, misses the exact-class guard and takes the dynamic send, so overrides keep working without any hierarchy check.

### 3. Widen coverage by surfacing where a type is missing

Coverage comes from annotations that name element types. This ADR adds no new inference of element types: a parameter declared `bodies :: List` has no body to infer from, and a declared return type is the contract its callers see. It adds one new piece of *provenance*, for the lint (below).

Today the dynamic-site report says why a send is dynamic but not where the missing type came from: `o mass` at `body.bt:26` reports `Dynamic (unannotated parameter)` and `b := rest first` in `nbody.bt` reports `untyped`, though both come from a bare `List` annotation.

**Sizing once the generation read is fixed (measured).** Maintainer decision 4's runtime issue replaced the generation read on the dynamic Value send path: per-process memos are now tagged with a small integer in `persistent_term` (one `persistent_term:get/2`; replacing an immediate costs no global GC), advanced under a lock on every class write, instead of a `persistent_term:get/2` of an `atomics` ref plus an `atomics:get/2` (`beamtalk_class_derived_cache`, "The memo generation"). Measured on the same 4-vCPU container as the table above, OTP 28, the package built `--optimize`, timed in process (VM start-up excluded), best of 3 in two interleaved rounds:

| Measurement | Before the fix | After the fix |
|---|--:|--:|
| `just bench-dispatch time 9`, p3: untyped Value getter `o x` | 92.8 ns | 57.8 ns |
| ... p1: typed sealed Value getter `p x` (unchanged path) | 8.9 ns | 8.8 ns |
| n-body 200,000, `bodies :: List` (today's source) | 3.70 s | 3.08 s (−17%) |
| n-body 200,000, `List(Body)` (7 annotations in `nbody.bt` and `body.bt`) | 1.70 s | 1.71 s |

So an annotation now saves about 49 ns per Value send instead of about 84 ns (still 6.5x the typed send), and `List(Body)` takes n-body from 3.08 s to 1.71 s: −45%, against −54% on the old dynamic path. The estimate this section made before the fix (3.72 s → about 2.6 s from the fix alone) was too optimistic: it assumed the whole 41 ns of the isolated read would leave every send. The fix removes 35 ns from p3, and about 28 ns per send in n-body (0.62 s over about 22 million dynamic Value sends: n-body makes about 130 dynamic sends per step, about 110 of them, by the source, to a `Body`). Coverage stays the lever: after the fix the untyped program is still 1.8x the annotated one.

The saving is paid for on the write side. A class write (`invalidate/0`) now waits for the memo generation's `persistent_term:put/2` under its lock: about 10 µs on an idle node as before, but 250 to 400 µs when every scheduler is busy, because the put returns only after a thread-progress point on every scheduler and the lock's helper process must be scheduled. Loading the runtime and the stdlib takes as long as before. Warm-tier promotions (global GCs that the put would queue behind) do not start within 100 ms of an invalidation, so the writes of a reload burst do not alternate with them; one still starts if none has for a second, so writes that keep coming do not switch the warm tier off. The figures are in `beamtalk_class_derived_cache`'s moduledoc. **The trade, accepted by the maintainer (2026-12-21):** about 0.25 to 0.4 ms per class write under load, in exchange for about 35 ns off each untyped Value send.

**The same generation for the rest of the derived cache (measured).** The cache's own ETS tier, its warm tier and the in-caller class-send memo (`fetch_cold`) still read the old counter (a `persistent_term:get/2` of the `atomics` ref, then `atomics:get/2`). They now read the memo generation too, so each is one BIF, and every tier is tagged with it. A newer generation is a *smaller* number, so the warm tier's "held entry is as new" check is `=<`. Nothing on a hit reads an `atomics` slot any more; the budget, claim and quiet-window slots are read only while a stale or missing warm entry is being promoted. `invalidate/0` still bumps the retired counter (slot 1), because a caller module not yet upgraded in place inlines the old warm-tier hit rule that compares against it; drop it in a later release. Same container, `--optimize`, old and new runtime beams alternated (dispatch rows: 4 alternating runs of `bench-dispatch time 9`, median of the runs; binary-trees: depth 18, 5 alternating runs, wall time with about 1.4 s of VM start-up):

| Measurement | Before | After |
|---|--:|--:|
| c5: class method, class in a variable (`fetch_cold`) | 243.7 ns | 225.6 ns (−7.5%) |
| c1, c2, c3, x1 (no derived-cache read on the path) | 15.7, 20.6, 18.3, 13.0 ns | 15.7, 20.6, 18.3, 12.9 ns (unchanged) |
| binary-trees 18 | 4.62 s | 4.06 s (−12%, but see below: code layout, not this change) |

c4 is not a row in `bench-dispatch`. The write side is unchanged: `invalidate/0` makes the one memo-generation put it already made, and now advances it before the ETS flush.

**binary-trees does not run this code; its before/after numbers measure code layout (BT-6661).** On an 18-core Apple M5 Max, the Benchmarks Game harness (depth 20, start-up subtracted, best of 5, two alternated rounds) measured the same change as about 17% *slower* on binary-trees (all cores 1.02 s → 1.20 s, one core 9.45 s → 10.69 s), where the 4-vCPU container above had measured it 12% *faster*. Neither number is the change:

- **Same calls in both builds.** `tprof` call counts over a whole depth-14 run (`+S 1`) are identical with and without this change, apart from the renamed `fetch_ets` and `promote` (126 and 1 calls, all at start-up). The hot loop is `class_bottomUp:`, `class_check:`, `Tuple at:` and two `persistent_term:get/2` per self-send (the Decision 4 shadow-flag read). It makes no derived-cache call and reads no `atomics` slot, before or after. Microstate accounting puts the time in the emulator (about 12.5 s of a depth-20 one-core run); GC is about 0.5 s in both builds, with the same number of collections.
- **The time follows the layout, not the build.** Loading one unrelated module of N trivial functions at boot, before anything else (`ERL_AFLAGS="-s padN start"`), moves where the JIT puts every module loaded after it. On *one* build, that alone moves binary-trees depth 18 on one scheduler from 3.30 s to 4.63 s (+40%), and each pad size gives the same time when repeated. This change makes the runtime modules a different size, so it moves the layout the same way. Over 19 pad sizes (depth 18, `+S 1`, 4-vCPU container): before 3.23 s best, about 3.26 s median; after 3.23 s best, about 3.30 s median. Each build has a few slow layouts (3.5 to 4.9 s), at different pad sizes. Unpadded, depth 20 on one scheduler happened to be 20.6 s before and 11.5 s after; with a 37-function pad, 11.5 s before and 12.8 s after.
- **c5 keeps its gain.** Same container, `bench-dispatch time 9`, three alternated rounds: c5 240 to 245 ns before, 218 to 229 ns after (28 → 27 reductions per call, the one `atomics:get/2` removed). c1, which reads no derived cache either, moved too (17.9 → 15.6 ns), which is the same layout effect.

So the change stays as it is, and the hot-reload rules above are unchanged. One run per build cannot compare two builds on binary-trees: compare the best (or the median) over several layouts, or compare call counts.

**3a. A lint for sends on the elements of a bare generic.** `beamtalk lint` reports a send whose receiver is untyped only because a parameter, return, field or local declaration names a generic class with no type arguments, such as `List` or `Dictionary`. It names the annotation to change:

```
warning[untyped-element-send]: 'mass' on an element of `bodies :: List` is a dynamic send
  --> src/body.bt:26:31
   |
15 |   pulledBy: bodies :: List dt: dt :: Float -> Body =>
   |                       ---- the element type is not declared
...
26 |         nvx := nvx - (dx * o mass * mag)
   |                               ^^^^^^ dynamic send
   = help: declare `bodies :: List(Body)` (with the element class) so sends on its elements can compile to guarded direct calls
```

- It is a lint, not a compiler warning: on by default in `beamtalk lint` at lint severity, never reported by `beamtalk build`. Like every lint, an unsuppressed finding makes `beamtalk lint` exit non-zero, with or without `--warnings-as-errors` (`commands/lint.rs`). Annotations stay optional (ADR 0025); see [Migration Path](#migration-path) for the existing bare generics.
- It cannot reuse the dynamic-site report: `StaysDynamic` is `pub(in crate::core_erlang)` in `beamtalk-codegen`, and the lint pipeline (`beamtalk-package`'s `lint_pipeline.rs`, then `beamtalk-lint`) does not depend on codegen. Instead the type checker in `beamtalk-core` records new provenance: for a block parameter of an iteration (`do:`, `collect:`, `select:`, `inject:into:` and the other collection blocks), a `first`/`last`/`at:`/`detect:` result, and a local assigned from one of those, whose type is an unsubstituted type parameter (`E`, or `Dynamic` from an erased argument, but never an explicit `Dynamic` argument such as `List(Dynamic)`), it records the bare-generic declaration the type came from. The lint reads that provenance. It does not call `typed_send_target`, so it cannot know whether the send would be guarded once annotated (a heterogeneous or abstract element type would still be dynamic).
- It fires on any bare generic whose elements are sent messages, including heterogeneous, abstract-typed and actor collections, where the annotation gains nothing. That is the price of not depending on codegen.
- **The opt-out is an explicit `Dynamic` element type, with no new syntax** (maintainer decisions 7 and 11). `List(Dynamic)` (likewise `Dictionary(K, Dynamic)`, `Set(Dynamic)`) says "any element, sent dynamically" on purpose. The element type is then declared, not an unsubstituted parameter, so the lint does not fire:

  ```
  // a heterogeneous queue: the annotation says so, and the lint stays quiet
  drain: jobs :: List(Dynamic) =>
    jobs do: [:j | j run]
  ```

  `List(Dynamic)` is valid today and gives no diagnostic. `List(Object)` was rejected: a send to an `Object`-typed element that `Object` does not define gets a `Dnu` hint (`Object does not understand 'mass'`), one per send.
- It runs in the shared `beamtalk-package` lint pipeline, so the CLI and MCP `lint` give the same answer. `docs/development/surface-parity.md` gets a row.
- It reports each annotation once, with the count of sends it affects, so one bare `List` does not produce thirty findings.

**3b. Annotate the Benchmarks Game ports.** `List(Body)` in n-body and `List(Tuple)` in fasta are what a Beamtalk programmer should write. The README's timing table is re-run afterwards.

### 4. Class-side self-sends: one inline read (a separate small fix)

A compiled class-side self-send today compiles to:

```erlang
case call 'beamtalk_class_dispatch':'class_self_direct_ok'(
        call 'erlang':'element'(2, ClassSelf), 'BinaryTrees class', 'BinaryTrees', 'bottomUp:') of
  <'true'> when 'true' -> call 'bt@…@binary_trees':'class_bottomUp:'(ClassSelf, Arg)
  <_> when 'true' -> call 'beamtalk_class_dispatch':'class_self_send'(ClassSelf, 'bottomUp:', [Arg])
end
```

`class_self_direct_ok/4` calls `shadow_free/2`, which calls `direct_call_ok/2`, which calls `body_route/2`, which reads one `persistent_term` key: four calls (two of them remote) around one read. It will compile to the read itself:

```erlang
case call 'erlang':'element'(2, ClassSelf) of
  <'BinaryTrees'> when 'true' ->
      case call 'persistent_term':'get'('BinaryTrees class', 'false') of
        <'true'> when 'true' -> call 'bt@…@binary_trees':'class_bottomUp:'(ClassSelf, Arg)
        <_> when 'true' -> <today's class_self_direct_ok/4 case, unchanged>
      end
  <_> when 'true' -> call 'beamtalk_class_dispatch':'class_self_send'(ClassSelf, 'bottomUp:', [Arg])
end
```

- **Same answer.** The derived key is `true` exactly when `body_route/2` answers `compiled`. When it is absent, the miss arm calls today's `class_self_direct_ok/4`, which installs the key under the tag lock, so the key's lifecycle (raise before visible, erase on reload, `removeSelector:` and row removal) is unchanged.
- **No duplicated rule.** The derived key's name is the metaclass tag, which codegen already emits. The `TestCase` test-execution selector check stays in Erlang: for the class `TestCase` alone, codegen emits today's call unchanged instead of copying the selector list.
- **The read's meaning is pinned by a test.** A conformance test asserts that for every class state the runtime's tests build (ready or not, shadowed or not, after a reload, after `removeSelector:`), `persistent_term:get(Tag, false) =:= true` implies `class_self_direct_ok/4` answers `true`. `beamtalk_class_shadow_flags` gains an exported `derived_key/1` (today the key is the bare metaclass tag) that the test and the module both use, so the key's name has one owner.
- **Measured:** 23.6 → 10.8 ns per send; binary-trees −33%, spectral-norm −15%.
- **Generated code now depends on the derived key's meaning.** Any future condition that must bar the direct call has to be a raw input of `derive/1` (raised before the change is visible), never a new check in `class_self_direct_ok/4`, or compiled code that only reads the key would miss it. ADR 0125's upgrade compatibility covers this key: a relup that changes its meaning must ship code that reads the new meaning.
- **Own-class literal sends** (`Base foo` inside a `Base` class method, BT-4317) are emitted by the same function and pass the class's own name as the receiver tag, so the name match is always true. They get the read without the name match, and their miss arm stays `class_self_dispatch_local/4` as today.
- **It is independent of Decisions 1–3** and can land first.

Static class sends (`Foo bar`) already read one key (BT-4442) and are not changed.

### 5. Runtime methods shadowing a compiled class selector: keep the flag now, decide read-free separately

Instance-side typed sends need no shadowing rule. They call `dispatch/3`, the target the dynamic path reaches, so whatever `dispatch/3` does (extensions, superclass delegation, `doesNotUnderstand:`) is preserved. The rule only matters on the class side, where an ADR 0084 runtime class-method fun can shadow a compiled `class_<sel>` export.

**Decided: keep the `runtime_fun` flag (R1, Decision 4's one read) now.** It is correct today and needs no new mechanism.

**Decided: go read-free (R2) only if a survey finds no package relying on a `ClassBuilder` fun that shadows a compiled class selector.** **And decided: when a reload adds a compiled method with the same selector as a runtime fun, the compiled method wins, and R2 adds no new language restriction** (maintainer decision 8). The floor (no guard) would take binary-trees from 0.53 s to 0.36 s, another −32% on top of Decision 4. The options:

| | What | Read per send | Cost |
|---|---|---|---|
| **R1** | Keep the flag, as one inline read (Decision 4) | 1 | None beyond Decision 4 |
| **R2** | A compiled class selector is never shadowed by a runtime fun: the class self-send guard is then only the inline name match. No `ClassBuilder` registration is refused (no new restriction) | 0 | The survey has to show that no package installs a fun over a selector the class's compiled module already exports. The reload rule does not cover that order (see below). Readiness (`not_ready` before `mark_ready/0`) has to be shown not to matter for an exact-class compiled self-send |
| **R3** | Shadowing a compiled selector loads a forwarding stub (BT-5268's front module) | 0 | Rejected: needs the compiler in releases or a dependency on the BEAM literal-table format (BT-5268 A, A′+) |

**The reload order is today's behaviour.** ADR 0084's "disk wins" already makes the compiled method win when a reload arrives after a fun: a pure compiled reload purges the class's runtime funs and closes the gate (`beamtalk_object_class:apply_class_info/2`, then `beamtalk_class_metadata:publish_with/5` step 5). R2 writes that down; it changes nothing on reload.

**The other order is what the survey settles.** A `ClassBuilder` registration that installs a fun for a selector the class's *current* compiled module exports would, read-free, be reached by dynamic sends but not by compiled self-sends. With no new restriction, R2 is sound only if no package does that. A survey and a model-test report cover this repository at one point in time; they do not cover packages outside it or code written later. So under R2 such an install is **accepted and divergent**: dynamic sends (`Class sel`, `perform:`) run the fun, and the class's own compiled self-sends keep running the compiled method, until the next reload purges the fun.

**Decided: warn at install time** (maintainer decision 12). When a `ClassBuilder` registration (or any other installer of a runtime class-method fun) installs a fun for a selector that the class's current compiled module exports, the runtime logs a warning (`?LOG_WARNING`, domain `[beamtalk, runtime]`) naming the class, the selector and the module, and still installs the fun. Nothing is refused, so this is no new restriction. It costs one `erlang:function_exported/3` check per install, never per send. `beamtalk-language-features.md` documents the divergence next to ADR 0084: a runtime fun over a compiled class selector is not seen by that class's own compiled self-sends. Rejected: accepting the divergence silently. If the survey finds such an install, R1 stays and the warning is still useful.

Since BT-6239 removed `put_class_method`, the only installer of a class-method fun is a `ClassBuilder` registration. No class in `stdlib/src` registers one; the callers are in `stdlib/test`. Whether any of them, or any package, shadows a selector of a compiled class is what R2's survey (an implementation step) has to establish.

`derive/1` reads readiness and the `runtime_fun` flag only. A reload or a class-side `removeSelector:` erases the derived key and the next send re-derives `true`. So today's guard does not protect a stale call site against a reload either, and R2 changes nothing there.

#### Survey result: R1 stays (2026-12-24, BT-6616)

**R2 is not taken.** The maintainer's rule for the survey was that hot code loading and what a user can do at the prompt stay correct, so R2 is out if a user can install such a fun at all, whether or not a package does today. A user can, with one expression at the prompt or in any program:

```text
Object classBuilder name: #Greeter; superclass: Object; classMethods: #{#greet => [:_self | #runtimeFun]}; register
```

- **What happens today (R1).** `tests/repl-protocol/cases/runtime_fun_over_compiled.btscript` runs this from inside a compiled class method that sends `self greet` before and after it: the first send answers the compiled method, the second the fun. Every send agrees on the fun until the class is defined from source again.
- **What R2 would do.** The second `self greet` would still run the compiled method while `Greeter greet` ran the fun: the pair would be `#(#compiled, #compiled)`.
- **What the repository does.** No class in `stdlib/src` registers a class-method fun. Every `classMethods:` caller found in `stdlib/test` and `tests/repl-protocol` names a class that was itself made by a builder, except the case above. EUnit tests install one over a compiled selector on purpose (`beamtalk_class_builder_tests`, `beamtalk_class_dispatch_tests`).
- **What was not surveyed.** The package repositories were not read. That does not change the result, which rests on what a user can do.

The install-time warning (maintainer decision 12) stays, but its text and the language reference described R2: they said that compiled self-sends keep running the compiled method. Under R1 they run the fun, and both now say so. The paragraphs above on R2's divergence describe the option that was not taken.

### 6. Hot code loading: every case stays correct

Hot loading a module (a dev reload, a `beamtalk` workspace edit, a relup in a release) must stay correct with no restart. Each case, for the two kinds of compiled send this ADR touches:

| Event | Instance-side typed send (`Mod:dispatch/3` behind a tag guard) | Class-side self-send (Decision 4) |
|---|---|---|
| A method is redefined | `dispatch/3` is a remote call, so the next send reaches the new code through the export table | `Mod:'class_<sel>'` is a remote call: same |
| A method is added | The new `dispatch/3` has the arm. A site compiled before the method existed is still a guarded `dispatch/3` call (the target handles every selector) or a dynamic send | Sites compiled before it are dynamic sends; the new code's sites are direct |
| A method is removed | The new `dispatch/3` falls through to the inherited method or raises `does_not_understand` (`dispatch/3`'s last arm). This is why the target stays `dispatch/3` and not `Mod:x/1` | **Needs a fix in this ADR (Decision 6a).** The new module no longer exports `class_<sel>`, and a process still running the old version calls it remotely |
| A subclass that overrides the selector is loaded | Its instances carry its own tag and miss the exact-class guard | `element(2, ClassSelf)` is the subclass's name and misses |
| A new class is loaded | Nothing compiled refers to it; dynamic sends find it | Same |
| A runtime class-method fun is installed (ADR 0084) | Not applicable: instance sends go through `dispatch/3`, the dynamic path's own target | The flag is raised and the derived key erased before the fun is visible, so the read misses (Decision 5) |
| A class moves to another module (REPL only) or is removed | Since BT-7099 the site checks that the class is still in the module it was compiled against (see below), and otherwise sends through the runtime. Before that, stale sites reached the old module until recompiled (ADR 0025 amendment §2's caveat) | The class-side guard's derived key is erased, so the read misses |

**The check for a class that moved (BT-7099).** A class that `ClassBuilder` makes or redefines has no module, and one that is renamed or loaded again after a rename can be in another. Its old module stays loaded and would answer with the old code. So a typed send to a class outside the standard library, a call to the superclass's module (`super`, `new/0`, `init/1`, `has_method/1`, the secret fields, the hibernation time) and a `spawn` first read one `persistent_term` with an atom key, `$bt_superclass_module:<Class>`. The key is absent for a class that never moved, and the read then answers its default, the compiled module. There is no check for a class of the standard library, which can't be redefined, nor for the unit's own class. The cost was accepted by the maintainer, because a send that silently runs old code is wrong: 3 to 5 ns per typed send, measured in [the evidence](0166-guarded-sends-evidence.md#the-check-for-a-class-that-moved-bt-7099). It is not a regression to remove. Since BT-7120 a site asks the class's guard first (6b), a module with one function that answers `false` until the class moves, and reads the key only after that. The runtime replaces that module by one that answers `true` before it writes the key. So the check itself is unchanged, and each site that uses a class that moved makes it as before.

**Reads in place (BT-7120).** Behind the test for a `List` or a `Tuple`, `first`, `rest`, `isEmpty`, `size` and `at:` are read in the caller instead of through the class's `dispatch/3`. An empty list or an index out of range still makes the call, which raises the method's error. The runtime refuses to load a stdlib module that changes one of these methods, as for each method that compiled code runs in place (BT-7071).

**6b. Facts about other classes (BT-7120, BT-7125; amendment accepted by the maintainer on 2026-12-25).** Four look-ups in compiled code only confirm what the compiler knew. While the class they are about has not changed, the code now leaves them out:

| Fact | What the code does with it |
|---|---|
| `{module, Class}`: the class is still in the module it was in | Calls that module, without reading the key of the check above |
| `{chain, Class, Chain}`: the superclasses of a class named by a `match:` arm | Takes the arm that the compiler chose, without reading the chain |
| `{class_side, Class, Selector, Module, Function}`: what a class-side send runs | Calls that function, without reading the class's static call keys |
| `{getter, Class, Selector}`: the method only answers the slot of its name, and the compiler generated it | Reads the slot, without the call of `dispatch/3` |

*The guard of a class.* `bt_class_guard@<Class>` is a module with one function, `changed/0`. The runtime makes it in memory from a template that is compiled with the runtime, so a release needs no compiler and there is no file that could put an older answer back. A class gets one when the first module that relies on it loads. All classes of a loaded package get theirs then in one batch, because a module costs more to load the more there are. A class whose name is too long for a module's name has none, and is looked up each time.

*Recording.* A module gives its facts to `beamtalk_class_assumptions` in its `-on_load`, after its classes are registered and before its code is current. A module that relies on a fact it doesn't record is a compile error. Code without a class registration (the prompt, scripts) has no `-on_load` to do that in, and keeps every look-up.

*Comparing.* Only the class registrar writes classes, and it is also the one that records. So a fact is recorded either before a change, which then finds it, or after it, and is compared with the result. One comparison runs in another process, when the runtime becomes ready. So a module that records first gets the guards, then makes its facts visible, and compares them last: whoever finds a fact also finds its guard. A fact that doesn't hold makes the guard of its class answer `true`, until the node stops. The sites that use this class then make the look-ups they made before, and all others keep theirs out. The change waits for this: nothing of it can be seen before the guard says `true`. A change that reaches several classes, such as another superclass for a class with subclasses, does this for each of them before it writes that class.

This is every write that a look-up reads for one of the four facts, with the guard change that comes before it:

| Write | Where | The guard change before it |
|---|---|---|
| Key "the class moved, is renamed or removed" (`persistent_term`) | `beamtalk_superclass_module:put_value/2` | The line before it, for the class |
| Chain of a class, set or erased (`persistent_term`) | `beamtalk_superclass_chain:set_below/2`, `clear_below/2`, `sync/1` | The line before each, for that class |
| Class funs, method records, the flag for funs, the class's row (`ets`, `persistent_term`) | `beamtalk_class_metadata:publish_with/4` | `class_side_changes/2`, its first step: for the class, and those below it that inherit the method. It reads the row that is about to be written, also for a method that no longer runs in the caller. For a new class or another superclass, module or getter: `beamtalk_superclass_chain:note_publish/2`, `getters_change/2` and `beamtalk_superclass_module:note_publish/3`, before `publish_with/4` |
| The class's row goes, with its funs and flags | `beamtalk_class_metadata:delete/1` | `class_side_changes(Name, gone)` and `beamtalk_superclass_chain:clear/1` for those below it, then `note_gone/2` for the class: its first three steps |
| Another name for the superclass in the row of a subclass | `beamtalk_class_metadata:reparent/3` | `beamtalk_superclass_chain:clear/1`. The class side stays the same: the renamed class answers as before |
| Class-side keys and the memo of owners erased | `beamtalk_class_shadow_flags:invalidate/1` | None is needed: this only makes the next send look again. The facts are compared once more here |
| "The runtime is ready" (`persistent_term`) | `beamtalk_class_shadow_flags:mark_ready/0` | None: the facts are compared right after it. Until then no class answers for its class side, so there is nothing to compare with |

`beamtalk_class_guard_model_tests` checks the order. Whoever changes a guard waits for a lock. The model holds it, and each time somebody waits, every fact whose guard still says `false` must still hold.

*One change for each guard.* Loading the second version makes the first one old, which stops nobody. A third version would purge the first, and kill a process that the scheduler stopped at the entry of `changed/0`. So a guard never goes back to `false`, and a second change of the same class loads nothing.

| Event | What happens |
|---|---|
| New method bodies in a class | Nothing. The calls are remote and reach the new code |
| A class loads with another superclass | Its guard changes, and that of each class below it, if a loaded module relies on their superclasses |
| A class method appears, goes or is overridden, a runtime fun is installed over one, a getter is written by hand | The guard changes of each class for which a loaded module relies on it |
| A class moves, is renamed or removed | Its guard changes |
| A module loads that was compiled against another version of a class | The guard of that class changes when the module records |
| A class isn't loaded yet | Nothing, also when its superclass is loaded already: a call runs the method that the source names, and the facts are compared when the class loads. If its module isn't on the node, its guard changes |
| A class that a loaded module relies on loads without its superclass | Its guard changes |
| A class is refused at load, by the registrar or before it (`beamtalk_class_builder:register/1`: a superclass from another package, or one whose rename doesn't end in time) | Its guard changes. A `ClassBuilder` definition that is refused changes nothing, with one exception: when its `meta:` has another `module_abi`, the guard changes too, though the class stays as it was. That costs only speed |
| The registrar restarts | All facts are compared again |
| A guard can't be changed, because somebody else loaded it and a process still runs the version before | The registrar ends, and the next one compares all facts. If the guard still can't be changed, the runtime stops |
| The table of the facts is lost | Every guard changes |
| The registrar doesn't answer a module that records | The guards of the classes in its facts change |

*A missing module.* A direct call of a module that can't be loaded raises `undef`. The runtime turns it into the `class_not_found` that a send which looks the class up raises, with the same hint.

*Another node.* Each node has its own guards, for its own classes. A value whose class isn't loaded here can come from another node. `match:` then takes the arm that the compiler chose, as on a node that has the class. With the look-up, such a value can miss the arm for its superclass and take a later one.

*A release.* Releases are upgraded by a restart (ADR 0125), so the guards start afresh. An `.appup` written by hand can list every module of the runtime. The guards are in no application, and loading `beamtalk_class_guard` again changes none of them.

*One guard for the node* was built first. It is as fast while nothing changes, and simpler. But then one renamed class slows down every site of the node until it restarts, below the speed without a guard. One guard for each package has the same effect on whoever edits a package. Reading a `persistent_term` for the class once a single guard has changed keeps a third of the gain or less.

*Cost.* One step of `module_abi`, to 8. A package of 200 classes takes 10 % longer to load (38 ms) and one of 2,000 classes 16 %, the runtime and standard library start about 15 ms later, and each class takes 4 to 5 KB more. A site whose class has changed asks the guard and then makes its look-up. With one class changed, the program that was measured keeps most of the gain. With all of its classes changed, one of its two engines is 7 % slower than on `main`. The numbers are in [the evidence](0166-guarded-sends-evidence.md#facts-about-other-classes-bt-7120).

**6a. A removed class method must not raise `undef`.** (The design is here; the work is its own implementation issue, starting with a test that fails on `main`: maintainer decision 9.) Today the derived key does not protect against this: `derive/1` reads readiness and the `runtime_fun` flag only, so after the reload's erase the next send re-derives `true` and calls the export that is gone. The window is small (old code still running a class method across a reload that removed a selector it self-sends) but it is a real gap, found by reading the code. `tests/repl-protocol/cases/class_self_send_removed_reload.btscript` reproduces it: on `main` before the fix the old code's `self foo` raised `undef`. Every compiled class module gets a `'$handle_undefined_function'/2` export: a call to an undefined `class_<sel>` with `[ClassSelf | Args]` (the arity the selector takes) becomes the class-side send it stood for, `beamtalk_class_dispatch:undefined_class_function/4`, which walks the class-method chain from the module's own class with the receiver kept as `self` (as an own-class reference's fallback, `class_self_dispatch_local/4`, does) and finds the inherited method or raises `does_not_understand`. For a self-send's direct call the receiver is that class anyway. The walk must not start at the receiver: every class module exports the handler, so it also catches the runtime's own call into the module after resolving a method there for a subclass receiver (an inherited method, or a subclass's class-side `super`), and a walk from the receiver would find the subclass's override again and, for `super`, re-run the method that sent it. Any other undefined function raises `undef` as before. It costs nothing on the hit path; the error handler calls it only after a miss.

- **It cannot loop.** If resolution comes back to the same missing `Mod:Fun`, the handler raises `does_not_understand` instead of calling it again.
- **Hashed names stay `undef`.** A class method whose selector is too long for an atom compiles to `class_kw_<hash>` (`selector_mangler.rs`, `safe_class_method_selector`), which cannot be mapped back to a selector, so a call to a missing one still raises `undef`.
- **Test first.** The reload test (a loop running a class method across a reload that removes a selector it self-sends) is written first and must fail on `main` before the handler lands. That is also the reproduction.

### 7. Interaction with the derived cache, the shadow flags and ADR 0162's model tests

- **The derived cache** (`beamtalk_class_derived_cache`) is what the *dynamic* path pays for. Typed sends never read it. Decision 3 lowers how often it is read; it does not change it. The generation guards the class-to-module memo; typed sends pin the module at compile time instead (ADR 0025 amendment §2).
- **The shadow flags** keep their protocol. Decision 4 moves one read inline and keeps the miss path; R2 would make the flag unnecessary for compiled self-sends; `body_route/2`'s other caller (the in-caller class send in `beamtalk_class_dispatch`) and the static call keys would keep it.
- **ADR 0162's class-registry model** is where the class-side rule should be proved. (Reload and redefinition are ADR 0025 amendment §2's subject and Decision 6's, not ADR 0162's.) Add the property: "for every interleaving of register, reload, `ClassBuilder` install, class-side `removeSelector:`, row removal and kill, when the derived key reads `true`, the walk (`class_self_dispatch_local/4`) resolves to the class's own compiled method". Under R2, add: "after a reload, no runtime fun remains for a selector the new module exports" (the compiled-wins rule), and have the model's generator report any `ClassBuilder` install over a compiled selector, which R2's survey assumes does not happen. A failure is replayed and classified as AGENTS.md requires.

### 8. Code size

- **Typed sends:** n-body's `.beam` grows 7.2% (31.9 KB → 34.2 KB) and `body.beam` 1.7% for the 34 sends that became guarded: about 85 bytes per site, mostly the duplicated dynamic-send fallback. That is what the shipped mechanism already costs per typed site.
- **Decision 4:** +2.4% (binary-trees) and +1.4% (spectral-norm), about 40 bytes per self-send. Moving the miss arm into one local function per selector would reduce it if needed.

### 9. Option evaluated: a closed-world release mode (not recommended)

The maintainer asked for this to be evaluated as an option, not as the basis of the ADR: an opt-in release mode that assumes no run-time method changes after boot, so that sends can drop checks. Under the hard requirement above it can only mean **"no ad-hoc runtime method installs outside module loads"**: no `>>`, no extensions, no ADR 0084 `ClassBuilder` class-method funs over a compiled class. Hot loading of whole modules (relup, workspace reload) keeps working through the export table in every mode.

What it would buy, measured:

| What closed-world would allow | Allowed under the hard requirement? | Gain |
|---|---|---|
| Drop the shadow check from instance-side typed sends | Nothing to drop: they never read shadow state, because `dispatch/3` is the dynamic path's own target | 0 |
| Drop the exact-class guard where the type is known | **No.** A hot-loaded subclass would run the parent's method, and annotations are not proofs (ADR 0025), so a wrong value would run the wrong method silently | n-body 200k 1.69 s → 1.45 s (−14%, hand-patched `.core`), but unsound |
| Drop the `runtime_fun` read from class-side self-sends | Yes: with no installs, nothing can shadow a compiled class method | binary-trees 0.53 s → 0.36 s (−32%), spectral-norm 0.58 s → 0.53 s (−9%) on top of Decision 4 |

The only measurable gain is the third row, and it is exactly R2 (Decision 5). R2 gets it in every mode, with no refusal: compiled wins on reload (as today), and the survey shows nothing installs a fun over a compiled selector. A release-only mode would get it only in releases, and at a cost:

- **The same source would compile to different code, and a refused install would behave differently, in a release than in the REPL, `beamtalk run` and `beamtalk test`.** AGENTS.md ("No image mechanics") rules out anything whose meaning differs between those. Tests would not run the code that ships.
- **ADR 0125 already makes releases mostly static.** There is no compiler and there are no sources, so `>>`, `compile:source:` and `Class >> sel` are already refused there. What closed-world adds on top is refusing `ClassBuilder` class-method funs, the one install a release can still do.
- **What it would have to refuse:** a `ClassBuilder` `register` with class methods over a compiled class would raise a structured `#beamtalk_error{}` naming the selector and the mode, never a silent no-op. R2 refuses nothing (maintainer decision 8).

**Recommendation: drop the closed-world mode.** Its only gain is available through R2 with one meaning everywhere. If the owner rejects R2 because runtime-fun shadowing is wanted in development, then a release-only R2 is the closed-world mode, with the costs above.

### Measurement plan

Each implementation issue reports, on its PR, the same numbers before and after:

1. **Micro:** `just bench-dispatch time 9` rows p1–p6, c1–c3, and a new row **x1** (a class-side self-send in an open class), added to `benchmarks/dispatch-overhead` with Decision 4.
2. **Benchmarks Game:** [`benchmarks-game`](https://github.com/jamesc/beamtalk-examples/tree/main/benchmarks-game) `just bench` for n-body, fasta, k-nucleotide, binary-trees and spectral-norm, plus mandelbrot for Decision 4. Built with `--optimize` (required when this was written: default builds compiled with `no_ssa_opt` until BT-7052, BT-6099, BT-6601), and timed in-process as well, since VM start-up (0.9 s) is a large share of the smaller inputs.
3. **Coverage:** the dynamic-site report's count per reason for the ports and for Buccaneer, before and after.
4. **Buccaneer:** `bench/run.sh bench_profile --impl buccaneer --row get_c10|h2_get_10x10 --type call_count` (as in `profile-real-workloads.md`), and request latency from `bench/run.sh` on the same machine before and after Decision 4. This needs Buccaneer's bench client and a second VM; it was not run for this ADR.

### Maintainer decisions (2026-12-21)

1. **Runtime-fun shadowing (Decision 5):** land R1 now. Take R2 only if a survey finds no package relying on a `ClassBuilder` fun that shadows a compiled class selector. (Outcome: R1 stays, BT-6616.)
2. **The lint (Decision 3a):** on by default in `beamtalk lint` at lint severity, never in `beamtalk build`.
3. **The selector guess ([Alternatives](#guess-the-class-from-the-selector)):** deferred until a static count (the dynamic-site report extended to untyped sends whose selector has one implementor in scope, on the ports and Buccaneer) shows how often it would hit.
4. **The dynamic path's generation read** (about 41 of 86 ns of every untyped Value send): filed as its own runtime issue, ahead of the selector-guess count.
5. **Reload and redefinition** are referenced to ADR 0025's 2026-10-29 amendment. ADR 0162 appears only as the place its model tests prove the class-side rule (Decision 7).

The closed-world release mode (Decision 9) was not adopted; the recommendation to drop it stands.

Decided after the independent `/review-adr`:

6. **The lint is on by default** in `beamtalk lint`, and the PR that turns it on clears every existing finding ([Migration Path](#migration-path)).
7. **The opt-out is an explicit element type,** with no new syntax (Decision 3a). Its spelling is decision 11.
8. **R2's rule:** when a reload adds a compiled method with the same selector as a runtime fun, the compiled method wins, as ADR 0084 already does on reload. No new language restriction (Decision 5).
9. **Decision 6a is its own implementation issue,** starting with a reload test that fails on `main`. The ADR keeps §6a as its design.
10. **Decision 3's sizing is restated** against the dynamic path after the generation fix (Decision 3).

Decided at acceptance:

11. **The opt-out spelling is `List(Dynamic)`** (likewise `Dictionary(K, Dynamic)`). `List(Object)` was rejected because it gives a `Dnu` hint on every element send.
12. **R2's install-order divergence gets a warning at install time:** installing a runtime class-method fun over a selector the class's current compiled module exports logs a warning and still installs the fun (Decision 5). No new restriction.

## Prior Art

- **Self, Strongtalk, V8, HotSpot:** polymorphic inline caches patch the call site with the classes it has seen, and an optimising tier inlines behind class guards, deoptimising when an assumption breaks. BEAM code cannot be patched, so a call site cannot learn. That is the parked adaptive tier.
- **Pharo (Cog, Sista):** Cog's call sites are inline caches in machine code; Sista adds speculative inlining with guards and deoptimisation. Same constraint as above.
- **Strongtalk's type system** was deliberately never used for code generation: optional types did not choose code. Beamtalk's ADR 0025 amendment is a middle ground. Types choose a guarded target, and the guard, not the type, keeps the meaning.
- **Erlang and Elixir:** remote calls are late-bound through the export table, which is why hot reload reaches typed call sites for free. Erlang has no dispatch to skip. Since OTP 25 the compiler uses types it proves to drop run-time checks, but it does not speculate.
- **mypy and pyright:** `disallow_any_generics` and `reportMissingTypeArgument` flag a bare generic (`list` for `list[int]`). They are the model for the lint: opt-out checks on a gradual type system, there for precision rather than speed.
- **Gleam:** fully static: every call is direct. That is the floor rows above, and what Beamtalk cannot have while classes stay live.

Adopted: guards from static facts with a generic fallback, the export table for reload. Rejected: call-site learning (cannot be built on BEAM without the parked tier).

## User Impact

- **Newcomer:** nothing changes unless they run `beamtalk lint`, which tells them that `List(Body)` makes the loop faster and why. Untyped code keeps working as before.
- **Smalltalk developer:** message sends keep their meaning: overrides, `doesNotUnderstand:` and live redefinition behave the same. R2 adds no restriction: a reload's compiled method already wins over a runtime fun (ADR 0084), and R2 is gated on a survey showing nothing installs a fun over a compiled selector.
- **Erlang/BEAM developer:** the generated code stays readable: a `case` on the receiver and a remote call. Typed sends remain visible in `.core` and in `observer`/`recon` as calls to `Mod:dispatch/3`.
- **Production operator:** hot code loading keeps working in every mode, releases included, and a removed class method no longer risks an `undef` in code still running (Decision 6a). There is no second release mode to choose (Decision 9). Programs with class-side self-sends in hot loops get faster (Buccaneer saves an estimated 0.33 µs per HTTP/1 request). No new runtime machinery, no compiler in releases.
- **Tooling developer:** the lint is one more `beamtalk lint` rule through the shared pipeline, so the CLI and the MCP `lint` give the same answer. (The LSP does not run lint passes.) The new provenance in the type map is available to any tool that reads it.

## Steelman Analysis

### "Do what the owner sketched: call `Mod:x/1` directly behind a map-pattern guard"
- **BEAM veteran:** "It is the shape an Erlang programmer would write, and it is the floor: a typed send should cost what a function call costs."
- **Language designer:** "It removes a layer (`dispatch/3`) from every typed send, which also makes stack traces shorter."
- Answer: the measured gain is 0.3–0.6 ns and 1% on n-body, and the removed-method case would raise `undef` instead of finding the inherited method. The layer is cheap because `dispatch/3` is one jump table.

### "Guess the class from the selector, so no annotation is needed" (see Alternatives)
- **Newcomer:** "I should not have to type `List(Body)` to get a fast n-body. If only `Body` defines `mass`, the compiler can guess it."
- **Smalltalk purist:** "This is what class hierarchy analysis in Smalltalk JITs did: types are an implementation detail."
- Answer: the strongest of the rejected options, deferred rather than rejected (maintainer decision 3).

### "Go read-free now (R2)"
- **Production operator:** "Another 32% on binary-trees. Shadowing a compiled class method with a builder fun is a development trick, not something production code does."
- **Smalltalk purist (against):** "Any method can be replaced at run time; forbidding one kind of replacement is a step away from a live system."
- That tension is why R2 forbids nothing (maintainer decision 8) and is gated on a survey (maintainer decision 1).

### Tension points
- Newcomers and the language designer want speed without annotations (the selector guess); operators and the BEAM veteran want predictable code with no guessing. Decision 3 picks predictability now.
- Operators want R2's speed; Smalltalk purists want every method replaceable.

## Alternatives Considered

### Call the method function directly instead of `dispatch/3`
Rejected (Decision 1): under 1 ns, and an `undef` on a stale site after a method is removed.

### Infer element types through bare generic annotations
Treat `bodies :: List` as "List of whatever the callers pass" and infer across call sites. Rejected for now: that is interprocedural inference across a package and the REPL, and a declared type is the contract its callers see. A lint and an annotation get the same result for n-body without it.

### Guess the class from the selector
When an untyped receiver gets a selector that exactly one class in scope defines (`mass` → `Body`), emit that class's tag guard anyway. The guard keeps it sound: a wrong guess costs a failed match (about 1 ns) and then the dynamic send.

- For: no annotation needed. n-body's `mass`, `vx`, `vy` and `vz` have one implementor each in the package.
- Against: the implementor set is open (the REPL, other packages, stdlib selectors with many implementors, such as `x`, `size`, `at:`). Every untyped send with a unique-looking selector grows by about 85 bytes whether it hits or not. The hit rate is unknown until measured on real code.
- Deferred, not rejected (maintainer decision 3).
- Counted (BT-6615, [evidence](0166-guarded-sends-evidence.md#untyped-sends-whose-selector-has-one-implementor-bt-6615-maintainer-decision-3)): a selector has one implementor in scope at 35 of 52 untyped sites of the unannotated ports, 0 of 5 of today's ports and 29 of 85 of Buccaneer.

### Guard actor sends
Rejected: about 1% of a 1.5 µs `gen_server:call`.

### An adaptive, profile-guided tier
Parked by the owner (BT-6582): tracing to find hot sites, recompiling them specialised, and hot-loading them. It cannot run in releases (ADR 0125) and is research-sized. Revisit if real profiles still show dispatch after this ADR.

### Read-free class sends through a front module (BT-5268 A, A′+, B)
Not reopened. R2 is the cheaper route to read-free class *self*-sends; static class sends keep their one read.

## Consequences

### Positive
- The biggest measured wins need no new mechanism: annotations (n-body −55%, fasta −18%) and one inline read (binary-trees −33%, spectral-norm −15%).
- The dispatch shape, the decision point and the reload story stay as ADR 0025's amendment made them; nothing new to reason about during a reload.
- Programmers get told where a type would help, through the lint, instead of having to read `.core` or a profile.

### Negative
- Turning the lint on fails `beamtalk lint` in any package with a flagged bare generic until it is annotated or suppressed.
- The residual gap stays large: typed n-body is still about 9x the Game's Erlang program (1.69 s for 200,000 steps in process, about 8.5 s for 1,000,000 by linear extrapolation, against Erlang's 0.93 s). Dispatch is not the only cost.
- Untyped code stays slow: a dynamic Value send is still about 86 ns. Speed depends on annotations the programmer has to write.
- A lint is only as good as the reach of `beamtalk lint`; people who never run it see nothing.
- Decision 4 adds about 40 bytes per class self-send and puts the derived key's name in generated code (pinned by a test).

### Neutral
- The parked adaptive tier and BT-5268's read-free static sends are unchanged.
- `derived_cache:generation/0` takes about 41 ns of each untyped Value send. That is a runtime question for a separate issue, outside this ADR.

## Implementation

In order of value for risk:

1. **Collapse the class self-send guard to one inline read** (S; codegen in `dispatch_codegen/class_reference.rs`, `generate_class_method_self_send`, which also emits own-class literal sends; an exported `derived_key/1` in `beamtalk_class_shadow_flags`, the conformance test, harness row x1). No semantic change.
2. **`'$handle_undefined_function'/2` in every class module** for a removed class method (S; its own issue, maintainer decision 9; Decision 6a's design). The first commit is the reload-under-a-running-loop test, failing on `main`. Independent of the others.
3. **Annotate the Benchmarks Game ports** (S; `List(Body)`, `List(Tuple)`; re-run the README table).
4. **The `untyped-element-send` lint** (M; new bare-generic provenance in `beamtalk-core`'s type checker, a `beamtalk-lint` pass that reads it, the shared pipeline, the surface-parity row, and the Migration Path sweep in the same PR).
5. **The class-side rule in the registry model** (M): extend the existing registry model (`beamtalk_class_registry_model_tests.erl`, BT-6425) with class-fun install, class-side `removeSelector:`, reload and a class-side send reader, and add Decision 7's property. Done (BT-6614) as a model of its own, `beamtalk_class_side_model_tests.erl`: its classes are real modules that change their methods and superclass, which the registry model's fixed ones cannot. It also covers static class sends to own and inherited methods and `isKindOf:`. A class has no process any more (ADR 0167), so there is no kill.
6. **The install-time warning** (S; maintainer decision 12): installing a runtime class-method fun over a selector the class's current compiled module exports logs a warning and still installs the fun. Tested with an EUnit case that captures the log event (a `ClassBuilder` registration over a compiled class selector warns once and the fun is installed; one over a selector the module does not export does not warn), plus the `beamtalk-language-features.md` note. Independent of R2: it is useful under R1 too.
7. **R2, gated on its survey** (closed: the survey kept R1, see [Decision 5](#survey-result-r1-stays-2026-12-24-bt-6616)): survey of `ClassBuilder` class methods over compiled classes, read-free self-sends, and the R2 property (M). No structured error: R2 adds no restriction (maintainer decision 8).

Separate issues, not part of this ADR's decision:

- The cost of `beamtalk_class_derived_cache:generation/0` on the dynamic path (about 41 of 86 ns).
- `String` sends the routing fixture leaves dynamic (`part:size:`, `asStringUnchecked`; in k-nucleotide, fasta and reverse-complement).
- `Boolean` conditionals with non-literal blocks: 86 of Buccaneer's 327 dynamic sites.

## Migration Path

The PR that turns the lint on also clears every finding it raises in `stdlib/src`, `stdlib/test`, `examples` and Buccaneer, by annotating the element type or suppressing the finding. A grep (an upper bound) finds about 102 bare-generic annotations in 38 files of `stdlib/src` and about 151 in `examples`. `just lint-beamtalk` stays green on that PR.

- **Annotate** where the elements have one class or a small union (`List(Body)`, `Dictionary(String, Integer)`).
- **Opt out** where the annotation gains nothing (heterogeneous, abstract-typed or actor elements) by naming the element type `Dynamic`: `List(Dynamic)`, `Dictionary(String, Dynamic)` (maintainer decision 11). There is no suppression comment and no package-level switch.
- Packages outside this repository see new findings on their first `beamtalk lint` after upgrading, and clear them the same way.

## References
- Related issues: BT-6582 (this decision), BT-6575 (the Benchmarks Game ports), BT-5268 (read-free class sends, parked), BT-3690 (class self-send cost, closed), BT-6570 (super sends), BT-4069, BT-4291, BT-4292, BT-4294, BT-4486, BT-4595 (guarded typed sends), BT-4442 (static call keys), BT-3700 (derived shadow flag), BT-6239 (Erlang install API removed)
- Related ADRs: [ADR 0025](0025-gradual-typing-and-protocols.md) (2026-10-29 amendment: the guard is the contract), [ADR 0084](0084-class-side-runtime-method-fun-dispatch.md) (runtime class-method funs), [ADR 0125](0125-otp-releases-and-upgrade-compatibility.md) (no compiler in releases), [ADR 0142](0142-class-process-owns-only-class-state.md) (static class sends), [ADR 0157](0157-one-owner-for-live-image-edits-and-request-jobs.md) (live edits), [ADR 0162](0162-model-based-and-fault-injection-tests-for-the-concurrent-cores.md) (model tests)
- Evidence: [ADR 0166 Evidence](0166-guarded-sends-evidence.md)
- Documentation: `benchmarks/dispatch-overhead/README.md`, `benchmarks/vs-elixir/results/profile-real-workloads.md`, [`benchmarks-game/README.md`](https://github.com/jamesc/beamtalk-examples/tree/main/benchmarks-game/README.md)
