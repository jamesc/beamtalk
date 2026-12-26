# ADR 0166 Evidence: Untraced Costs of Guarded, Dynamic and Class-Side Sends

This file holds the measurements behind [ADR 0166](0166-type-guided-guarded-sends.md). It is a snapshot of `main` at `9b85635` on 2026-12-21 and is not kept up to date. None of the prototype code is in the repository.

## Setup

- Beamtalk `0.10.0-edge+37b2e17`, OTP 28 with the JIT (`emu_flavor` `jit`), a 4-vCPU virtualised Intel Xeon, Linux 6.18. A shared cloud container: compare rows within one run, not across machines.
- Every Beamtalk package built with `beamtalk build --optimize` (the dispatch numbers need the optimised BEAM profile, BT-6099).
- Compiler options: the packages' own `.beam` files come from `beamtalk build --optimize`, whose `compile_info` options are `[debug_info, from_core, clint]`. Every hand-patched `.core` row (and its unpatched "recompiled" base) was recompiled with plain `erlc file.core` (options `[from_core]`), and `gd_bench.erl` with plain `erlc` (no options). Patched and base rows in one comparison always share the same `erlc` options.
- No tracing in any timed run. Call counts come from a separate `call_count` run (`just bench-dispatch count`).

## Micro-benchmark

A throwaway copy of `benchmarks/dispatch-overhead` with:

- two Beamtalk additions: `VdOpenMath class selfLoop:` (a loop of `self double: 21` in an open class) and harness row **x1** that calls it;
- a hand-written Erlang module, `gd_bench` (below), that runs each send shape in a tail-recursive loop of 10⁶ iterations in a fresh process after a 20,000-iteration warm-up, 9 interleaved rounds (odd rounds forward, even rounds reversed), median, net of an empty loop of the same shape (0.76 ns).

`gd_bench:run(["1000000","9"])`:

| Variant | ns/op (median, net) | min..max |
|---|--:|--:|
| V0 Value getter `p x`, dynamic send (today, untyped) | 85.7 | 84.7..90.3 |
| V1 Value getter, `is_map` + `maps:get` guard → `dispatch/3` (today, typed) | 8.7 | 8.6..9.1 |
| V2 Value getter, map-pattern guard → `dispatch/3` | 8.8 | 8.6..9.3 |
| V3 Value getter, map-pattern guard → `Mod:x/1` | 8.4 | 8.3..8.5 |
| V4 Value getter, unguarded `Mod:x/1` (floor) | 4.0 | 3.9..4.4 |
| L0 `List first`, dynamic send (today, untyped) | 24.1 | 23.8..28.9 |
| L1 `List first`, `is_list` guard → `dispatch/3` (today, typed) | 7.6 | 7.6..7.7 |
| L2 `List first`, `is_list` guard → `bt@stdlib@list:first/1` | 7.0 | 6.9..7.1 |
| C0 class self-send, `class_self_direct_ok/4` chain (today) | 23.6 | 23.5..23.9 |
| C1 class self-send, inline name match + one `persistent_term` read | 10.8 | 10.7..11.3 |
| C2 class self-send, unguarded (floor) | 2.5 | 2.3..2.8 |

Breaking V0 down (7 rounds):

| Variant | ns/op |
|---|--:|
| G1 `beamtalk_primitive:send/3` called directly | 85.4 |
| G2 `beamtalk_class_derived_cache:generation/0` alone | 41.1 |
| G3 `erlang:get/1` of the per-class memo key alone | 1.5 |

`just bench-dispatch cost` on the same machine: `persistent_term_get` 10.9 ns, `atomics_get` 18.0 ns, `function_exported` 6.7 ns, `ets_lookup` 23.9 ns. A `persistent_term:get/2` with a bare-atom key returning `true` (the derived shadow flag's shape) measured 3.3 ns in a separate loop.

The compiled rows, `run.sh time 9 p1 p2 p3 p4 p5 p6 c3 x1` and `run.sh time 7 p7 c1 c2 c3`:

| Row | Operation | ns/op net | reductions/op |
|---|---|--:|--:|
| p1 | typed sealed Value getter `p x` | 8.8 | 3.0 |
| p2 | typed open Value getter | 9.0 | 3.0 |
| p3 | untyped receiver getter `o x` | 91.4 | 9.0 |
| p4 | typed `Tuple at:` | 10.7 | 3.0 |
| p5 | untyped `Tuple at:` | 32.7 | 7.0 |
| p6 | untyped `Dictionary at:` | 41.9 | 13.0 |
| p7 | actor sync call `c count` | 1,554.7 | 33.3 |
| c1 | `class sealed` on a sealed class | 15.7 | 3.0 |
| c2 | class method on a sealed class | 19.0 | 3.0 |
| c3 | class method on an open class | 16.2 | 3.0 |
| x1 | class-side self-send in an open class | 24.3 | 9.0 |

`run.sh count p3 x1` (calls per send):

```
p3 untyped receiver getter: o x                      x1 class-side self-send: self double: 21
  persistent_term:get/2                                persistent_term:get/2
  bt@dispatch_overhead@vd_point:x/1                    bt@dispatch_overhead@vd_open_math:'class_double:'/2
  bt@dispatch_overhead@vd_point:dispatch/3             beamtalk_class_shadow_flags:shadow_free/2
  beamtalk_primitive:send/3                            beamtalk_class_shadow_flags:direct_call_ok/2
  beamtalk_message_dispatch:send/3                     beamtalk_class_shadow_flags:body_route/2
  beamtalk_class_derived_cache:generation/0            beamtalk_class_dispatch:class_self_direct_ok/4
  atomics:get/2
```

## The check for a class that moved (BT-7099)

`run.sh time 7 p1 p2 p4 s1 s2 s3 s5 --layouts 10`, twice each, in turn, on one 4-core cloud machine; median of 20 layouts (lowest). `run.sh count` shows one more `persistent_term:get/2` in each row but p4.

| Row | Operation | Before, ns/op | After, ns/op |
|---|---|--:|--:|
| p1 | typed sealed Value getter `p x` | 9.1 (8.9) | 12.8 (12.2) |
| p2 | typed open Value getter | 9.1 (8.8) | 13.0 (12.4) |
| p4 | typed `Tuple at:` (a stdlib class, no check) | 10.4 (10.2) | 10.3 (10.2) |
| s1 | sealed Value: `self x + self x` | 19.6 (18.8) | 24.5 (23.2) |
| s2 | sealed Value: `self helper` | 11.2 (11.0) | 15.7 (15.0) |
| s3 | open Value: `self helper` | 11.1 (10.5) | 15.6 (15.0) |
| s5 | open Value: a method that does `super helper` | 83.6 (80.6) | 89.6 (84.4) |

In s1 to s3 the check is in the typed send that calls the method; the `self` sends in it have none. A layout in which the key shares its hash bucket with others costs more: up to 20 ns more in the worst of the 20.

### With one function for all classes (BT-7120)

An earlier stage, before each class had a guard of its own. One function for the node is asked first, and the key is read only on a node on which a class has moved. Same programs and machine as "Reads in place" below, which is what "Before" already has; medians of 13 code layouts, ns per Lox call.

| Program | Before | After |
|---|--:|--:|
| Bytecode VM | 930 | 868 |
| Tree-walker | 1445 | 1220 |

The other programs of that section don't change beyond the noise. On a node on which a class has moved, the VM took 1004 and the tree-walker 1429, against 1012 and 1428 without both changes (2 layouts, an earlier build).

## Reads in place (BT-7120)

`first`, `rest`, `isEmpty` and `size` of a `List`, `at:` and `size` of a `Tuple`, read in the caller behind the class test instead of through the class's `dispatch/3`. Whole builds of beamtalk-examples' programs against `main` at 4e0d8a0, on one 4-core cloud machine; medians of 2 to 13 code layouts (`scripts/perf/lox-breakdown/run.py`, all runs in its `results/g2.txt`). The machine was noisy, so a difference of 3 % or less is not one.

| Program | Before | After | |
|---|--:|--:|--:|
| Lox, bytecode VM (ns per call) | 1005 | 930 | -7 % |
| Lox, tree-walker (ns per call) | 1401 | 1445 | within the spread of the layouts (1348 to 1574) |
| fasta (µs) | 9720 | 6265 | -36 % |
| binary trees (µs) | 2133 | 1613 | about -25 % |
| mal, nbody, spectral norm, fannkuch | | | none |

## Facts about other classes (BT-7120)

Decision 6b, with a guard for each class: the module of a class, the superclasses behind a `match:` arm, the function behind a class-side send and a generated getter, taken without a look-up while the class has not changed. "Reads in place" is the section above and has none of it. Same method as there; medians of 7 code layouts, ns per Lox call. "Changed" is what the runtime does when a fact breaks, done to that class before the run.

| Build | Bytecode VM | Tree-walker |
|---|--:|--:|
| `main` at 4e0d8a0 | 1020 | 1427 |
| Reads in place | 923 (-10 %) | 1385 (-3 %, within the spread of the layouts) |
| and the facts | **713 (-30 %)** | **821 (-42 %)** |
| A little-used class has changed (`LoxCell`) | 722 (-29 %) | 837 (-41 %) |
| The most used class of each engine has changed | 762 (-25 %) | 973 (-32 %) |
| All 61 classes of the program have changed | 970 (-5 %) | 1525 (+7 %) |

Asking for the look-up arm before the direct one makes a site no faster once its class has changed (976 against 975 and 1524 against 1518), and 2 % slower before that.

`just bench-dispatch time`, against reads in place: the rows that differ by more than 5 % and 1 ns. No row got slower by that much. The lowest of 8 values, 4 layouts in 2 runs. ns per operation.

| Row | Operation | Before | After |
|---|---|--:|--:|
| p1 | typed sealed Value getter `p x` | 12.2 | 8.3 |
| p2 | typed open Value getter `p x` | 12.2 | 8.3 |
| c1 | `class sealed` method on a sealed class | 15.6 | 7.5 |
| c2 | class method on a sealed class | 19.4 | 7.4 |
| c3 | class method on an open class | 15.7 | 7.3 |
| m2 | `match:` with five class arms, the second | 25.0 | 12.2 |
| m3 | `match:` with five class arms, the fifth | 24.7 | 11.8 |
| s1 | sealed Value: `self x + self x` | 22.4 | 20.1 |
| s2 | sealed Value: `self helper` | 15.2 | 12.3 |
| s3 | open Value: `self helper` | 14.7 | 12.4 |
| x2 | a class method that does `super double:` | 103.6 | 94.3 |

What loading and changing classes costs, against reads in place, on fresh nodes in turn. In the packages each class relies on up to four others.

| | Before | After |
|---|--:|--:|
| Start of the runtime and the standard library (ms) | 267 | 282 |
| Load of a package of 200 classes (ms) | 374 | 412 (+10 %) |
| Load of a package of 2,000 classes (ms) | 8248 | 9599 (+16 %) |
| Memory for 200 / 2,000 classes (MB) | 11.1 / 128.2 | 12.1 / 136.4 |
| Reload of a class (ms) | 4.0 | 4.2 |
| `ClassBuilder`: define / redefine / remove (µs) | 43 / 811 / 52 | 47 / 838 / 58 |

Three real packages, medians of 11 fresh nodes. The start is the same code in each, so its difference, 11 to 21 ms here, is noise around the 15 ms above.

| Package | Classes | Load before (ms) | After | Memory before (MB) | After |
|---|--:|--:|--:|--:|--:|
| Benchmarks game | 15 | 37 | 40 | 5.1 | 6.5 |
| MAL | 28 | 62 | 69 | 6.2 | 7.3 |
| Lox | 67 | 142 | 153 | 10.1 | 10.6 |

The guards themselves are 0.2 of the 1.4 s that 2,000 classes take longer. The rest is each class's own load, which costs more with more modules on the node, and there are now twice as many. If each guard is loaded on its own instead of all of a package in one batch, 200 classes take 492 ms and 2,000 take 13.2 s.

### One guard per class instead of one per node

A prototype that came before the build above, against one guard for the node. The "two steps" build keeps the one guard and, once it has switched, reads a `persistent_term` for the class before it makes the look-up. ns per Lox call against reads in place, medians of 9 code layouts (first row) and 5 (the others).

| What has changed on the node | Guard | Bytecode VM | Tree-walker |
|---|---|--:|--:|
| Nothing | one per node / per class / two steps | -22 % / -21 % / -22 % | -44 % / -43 % / -43 % |
| One little-used class (`LoxCell`) | one per node | +7 % | +6 % |
| | per class | **-22 %** | **-42 %** |
| | two steps | -6 % | -15 % |
| The most used class of each engine | per class | -18 % | -31 % |
| | two steps | 0 % | -6 % |
| All classes of the package (what one guard per package, or the standard library apart, comes to) | per class | +5 % | +3 % |
| | two steps | +22 % | +31 % |

Guard modules of 272 bytes, made from a template by replacing the module's name:

| | 200 classes | 2,000 classes |
|---|--:|--:|
| Load, one at a time (ms) | 36 to 58 | 640 to 710 |
| Load in one batch (ms) | 3 to 4 | 33 to 38 |
| Code memory (batch / one at a time) | 0.3 / 0.4 MB | 2.9 / 3.9 MB |

Swapping one guard takes 0.7 to 0.8 ms, 1.1 ms with 8 busy callers, and 200 guards in one batch 27 ms. The first swap can't stop a caller, because the version before it is only made old. A second swap purges that version. 8,000 such swaps under 8 callers killed none, but a process that was suspended at the entry of the guard was killed; `code:soft_purge/1` refuses there. So a guard may be swapped once, and not back.

## The type checker already flows element types

Compiling these into the harness package and reading the `.core`:

```beamtalk
class elemTypedDo: n :: Integer ps: ps :: List(VdPoint) -> Integer =>
  last := 0
  n timesRepeat: [ps do: [:o | last := o x]]
  last
```

`o x` in `do:`, `ps first x`, and `o x` in `inject:into:` and `collect:` blocks all compile to the guarded `call 'bt@dispatch_overhead@vd_point':'dispatch'('x', [], R)`. The same methods with `ps :: List` compile `o x` to `beamtalk_message_dispatch:send`.

## Benchmarks Game, end to end

In process: a module boots the runtime as the dispatch harness does, resolves the class object and times `Class report: N` in a fresh process, best of 3 (VM start-up excluded). k-nucleotide was not timed.

| Program | Variant | Runs (ms) | Best |
|---|---|---|--:|
| n-body 200,000 | base | 3753, 3722, 3731 / 3838, 3818, 3809 | 3.72 s |
| n-body 200,000 | `List(Body)` in `nbody.bt` and `body.bt` (6 annotations) | 1712, 1690, 1696 / 1823, 1737, 1721 | 1.69 s |
| n-body 200,000 | typed, `.core` recompiled unchanged | 1750, 1728, 1743 / 1762, 1722, 1721 | 1.72 s |
| n-body 200,000 | typed, 27 `dispatch/3` calls patched to `Mod:sel/N` | 1745, 1714, 1724 / 1740, 1706, 1722 | 1.71 s |
| fasta 250,000 | base | 1150, 1152, 1153 / 1158, 1113, 1121 | 1.11 s |
| fasta 250,000 | `table :: List(Tuple)` | 968, 908, 922 / 930, 911, 920 | 0.91 s |
| binary-trees 16 | base, `.core` recompiled unchanged | 810, 793, 792 / 822, 808, 806 | 0.79 s |
| binary-trees 16 | class self-send guard as one inline read | 549, 536, 559 / 546, 530, 527 | 0.53 s |
| binary-trees 16 | class self-send guard removed (floor) | 375, 362, 361 / 385, 373, 371 | 0.36 s |
| spectral-norm 500 | base, `.core` recompiled unchanged | 718, 689, 685 / 712, 688, 691 | 0.69 s |
| spectral-norm 500 | one inline read | 605, 582, 584 / 628, 600, 599 | 0.58 s |
| spectral-norm 500 | guard removed (floor) | 563, 535, 534 / 552, 529, 530 | 0.53 s |

| n-body 200,000 | typed and direct, then every `Body` tag guard folded away (`is_map` → `'true'`, the tag read → `'Body'`: 106 rewrites, which `erlc` folds to the unguarded call). Unsound; measures what a closed-world mode with no guard would buy | 1481, 1453, 1452 / 1475, 1462, 1464 | 1.45 s |
| n-body 200,000 | typed and direct (the matching base for the row above) | 1728, 1699, 1703 / 1714, 1688, 1694 | 1.69 s |

The ADR's before/after pairs use the matching rows (for example 1.72 → 1.71 s for direct calls, both recompiled from `.core` with the same `erlc`).

Every variant's `report:` result, the unguarded n-body included, has the same `erlang:md5(term_to_binary(_))` as the base build: n-body at 1,000, binary-trees at 10, fasta at 1,000.

The class self-send patch rewrote all 31 `class_self_direct_ok/4` calls in `binary_trees`, `spectral_norm` and `mandelbrot` with:

```python
pat = re.compile(r"call 'beamtalk_class_dispatch':'class_self_direct_ok'\(call 'erlang':'element'\(2, ClassSelf\), "
                 r"'([A-Za-z]+) class', '([A-Za-z]+)', '([^']+)'\)")
def one_read(m):
    name, tag = m.group(2), m.group(1) + " class"
    return (f"case call 'erlang':'element'(2, ClassSelf) of <'{name}'> when 'true' -> "
            f"case call 'persistent_term':'get'('{tag}', 'false') of <'true'> when 'true' -> 'true' "
            f"<_> when 'true' -> {m.group(0)} end <_> when 'true' -> 'false' end")
# floor: replace the whole call with 'true'
```

This keeps today's surrounding `case … of 'true' -> direct; _ -> class_self_send` and only replaces its condition, so it measures the read without the four calls. The ADR's Decision 4 emits the same condition with the arms folded in.

### Code size (`.beam` bytes)

| Module | Before | After | |
|---|--:|--:|--:|
| `nbody` (typed) | 31,896 | 34,192 | +7.2% |
| `body` (typed) | 25,232 | 25,672 | +1.7% |
| `binary_trees` (one read) | 19,820 | 20,288 | +2.4% |
| `spectral_norm` (one read) | 18,864 | 19,136 | +1.4% |
| `binary_trees` (no guard) | 19,820 | 18,628 | −6.0% |

## Dynamic sites

`BEAMTALK_CODEGEN_DIAGNOSTICS=1 beamtalk build --force --optimize`.

**Benchmarks Game, base:** 63 dynamic sends in the package; 35 in `nbody.bt` and `body.bt`. With `List(Body)`, the only one left there is `asStringUnchecked` in `NBody class main:`. With `List(Tuple)`, fasta's three `at:` sites in `choose:` become guarded.

**Buccaneer** (`jamesc/beamtalk-buccaneer` at `f2eac73`, 66 files): 327 dynamic sends.

| Reason | Sites |
|---|--:|
| actor receiver | 105 |
| `Boolean` (`ifTrue:ifFalse:` 48, `ifTrue:` 17, `or:` 6, `ifFalse:` 6, `and:` 5, `not` 4) | 86 |
| no recorded type | 38 |
| `Dynamic` receiver or unannotated return | 21 |
| `Exception` family | 28 |
| `Object` (root) | 12 |
| explicitly declared `Dynamic` | 7 |
| unions, protocols, FFI `Dynamic`, other | 30 |

The actor sends are dominated by `h2Protocol` (19), `socket` (12), `h2Store:` (10) and `h2SendBytes:socket:` (10). A load-tested profile was not run.

### After the annotations (BT-6610, BT-6613)

`BEAMTALK_CODEGEN_DIAGNOSTICS=1 beamtalk build --force --optimize` (`0.10.0-edge+d157944`) over [`benchmarks-game/`](https://github.com/jamesc/beamtalk-examples/tree/main/benchmarks-game) in `jamesc/beamtalk-examples`, at the commit before the annotations (`6ea8fdc`) and at `main` with them (`0953525`, beamtalk-examples#4):

| Reason | Before | After |
|---|--:|--:|
| `untyped` (`Dynamic`, no recorded type, free type variable `E`) | 52 | 0 |
| `builtin` (`String` `asStringUnchecked` 7, `String` `part:size:` 3, `Boolean` `and:` 1) | 11 | 11 |
| **Total** | **63** | **11** |

The 52 untyped sites were sends to the elements of `List`, `Tuple` and `Dictionary` values (`mass`, `x`/`y`/`z`, `vx`/`vy`/`vz`, `at:`, `size`, `printString`, `sqrt`, `drift:`, `pulledBy:dt:`, `allMatches:`, `replaceAllRegex:with:`). All 11 remaining sites are builtin selectors the routing fixture leaves dynamic, as the ADR's "separate issues" list says. The "52 to 11" in BT-6610 counts the untyped sites against the remaining total; the whole package went 63 to 11.

Timings from BT-6610 (`--optimize`, `just bench`): n-body 27.57 s to 12.12 s, fasta 6.70 s to 5.09 s. Those include VM start-up; the in-process rows above exclude it.

**Buccaneer** (`jamesc/beamtalk-buccaneer` at `f2eac73`), counted again with the same command: 327 sites, unchanged (it has no annotation change yet). By the report's `reason` field: actor 105, `Boolean` 87, untyped 83, `Exception` family 28, root `Object` 12, union 10, supervisor 1, protocol 1. The `builtin` row is 86 `Boolean` sites and one `String` selector. This grouping is by the report's `reason` tag, so it does not line up row for row with the table above.

The codegen tests that pin the guarded shape for `List(Body)` are in `crates/beamtalk-codegen/src/core_erlang/tests/typed_element_sends.rs`: a `do:`, `inject:into:` and `collect:` block parameter, and the results of `first`, `inject:into:` and `collect:`, each compile to `call 'bt@body':'dispatch'('x', …)` behind the class-tag guard (no `Mod:x/1`, no map pattern), and the same sends over a bare `List` stay `beamtalk_message_dispatch:send`.

### Untyped sends whose selector has one implementor (BT-6615, maintainer decision 3)

Counted 2026-12-23 with a compiler built from `jamesc/beamtalk` at `5903a4a` plus the BT-6615 report change, which only adds text to the report's hints (no code is generated differently). Command: `BEAMTALK_CODEGEN_DIAGNOSTICS=1 beamtalk build --force --optimize`; the figures are from the `implementors: N` detail on each `untyped` hint. "In scope" is the class hierarchy the build compiles against (the package, its dependencies and the stdlib): a class that defines the selector itself counts once per side, the accessors of a `Value` field count, an inherited method and a protocol do not. Extension methods are not counted; none of these sources has one. These are static sites, not how often each runs.

| Package | Commit | Dynamic sites | `untyped` | one implementor | none | two or more |
|---|---|--:|--:|--:|--:|--:|
| `benchmarks-game` before the annotations | `beamtalk-examples@6ea8fdc` | 63 | 52 | 35 | 0 | 17 |
| `benchmarks-game` today | `beamtalk-examples@9ab964c` | 9 | 5 | 0 | 0 | 5 |
| Buccaneer | `beamtalk-buccaneer@f2eac73` (`src/` is the same at `d896975`) | 327 | 85 | 29 | 4 | 52 |

- **Unannotated n-body is the case the guess fits.** 33 of the 35 are `Body` selectors (`mass` 10; `x`, `y`, `z` 4 each; `vx`, `vy`, `vz` 3 each; `drift:`, `pulledBy:dt:` 1 each); the other two are `String` methods. The annotations have since closed all 52 untyped sites.
- **Buccaneer is different.** 29 of 85 untyped sites (34%, 9% of all 327 dynamic sites). By the implementor: 14 are built-in receivers (`Binary` 8, `Boolean` 3, `String` 3), 9 are fields and `with…:` updates of the package's own `Value` classes, 2 `Result error`, 2 `ReplyTo` (an `Object`), 2 class-side.
- The four with no implementor (`init`, `handleIn:` twice, `handleControl:`) are protocol methods on receivers declared `Dynamic`.

One implementor is not proof of the receiver's class, so any use of this would still need the guard.

## The prototype module

```erlang
%% Throwaway prototype for the BT-6582 ADR: hand-written guard shapes, untraced.
-module(gd_bench).
-export([run/1]).
-define(PT, 'bt@dispatch_overhead@vd_point').
-define(OM, 'bt@dispatch_overhead@vd_open_math').
-define(BT, 'bt@dispatch_overhead@vd_bench').

%% ---- Value getter: p x on a VdPoint ----
v_dynamic(0, L, _) -> L;
v_dynamic(N, _, P) -> v_dynamic(N - 1, beamtalk_message_dispatch:send(P, x, []), P).

v_today(0, L, _) -> L;
v_today(N, _, P) ->
    R = case is_map(P) of
            true ->
                case maps:get('$beamtalk_class', P, undefined) of
                    'VdPoint' -> ?PT:dispatch(x, [], P);
                    _ -> beamtalk_message_dispatch:send(P, x, [])
                end;
            false -> beamtalk_message_dispatch:send(P, x, [])
        end,
    v_today(N - 1, R, P).

v_pat_dispatch(0, L, _) -> L;
v_pat_dispatch(N, _, P) ->
    R = case P of
            #{'$beamtalk_class' := 'VdPoint'} -> ?PT:dispatch(x, [], P);
            _ -> beamtalk_message_dispatch:send(P, x, [])
        end,
    v_pat_dispatch(N - 1, R, P).

v_pat_direct(0, L, _) -> L;
v_pat_direct(N, _, P) ->
    R = case P of
            #{'$beamtalk_class' := 'VdPoint'} -> ?PT:x(P);
            _ -> beamtalk_message_dispatch:send(P, x, [])
        end,
    v_pat_direct(N - 1, R, P).

v_direct(0, L, _) -> L;
v_direct(N, _, P) -> v_direct(N - 1, ?PT:x(P), P).

%% ---- List first on [1..10] ----
l_dynamic(0, L, _) -> L;
l_dynamic(N, _, X) -> l_dynamic(N - 1, beamtalk_message_dispatch:send(X, first, []), X).

l_today(0, L, _) -> L;
l_today(N, _, X) ->
    R = case is_list(X) of
            true -> 'bt@stdlib@list':dispatch(first, [], X);
            false -> beamtalk_message_dispatch:send(X, first, [])
        end,
    l_today(N - 1, R, X).

l_direct(0, L, _) -> L;
l_direct(N, _, X) ->
    R = case is_list(X) of
            true -> 'bt@stdlib@list':first(X);
            false -> beamtalk_message_dispatch:send(X, first, [])
        end,
    l_direct(N - 1, R, X).

%% ---- Class-side self-send: self double: 21 inside VdOpenMath ----
c_today(0, L, _) -> L;
c_today(N, _, CS) ->
    R = case beamtalk_class_dispatch:class_self_direct_ok(element(2, CS), 'VdOpenMath class', 'VdOpenMath', 'double:') of
            true -> ?OM:'class_double:'(CS, 21);
            _ -> beamtalk_class_dispatch:class_self_send(CS, 'double:', [21])
        end,
    c_today(N - 1, R, CS).

c_one_read(0, L, _) -> L;
c_one_read(N, _, CS) ->
    R = case element(2, CS) of
            'VdOpenMath' ->
                case persistent_term:get('VdOpenMath class', false) of
                    true -> ?OM:'class_double:'(CS, 21);
                    _ -> c_slow(CS)
                end;
            _ -> c_slow(CS)
        end,
    c_one_read(N - 1, R, CS).

c_slow(CS) ->
    case beamtalk_class_dispatch:class_self_direct_ok(element(2, CS), 'VdOpenMath class', 'VdOpenMath', 'double:') of
        true -> ?OM:'class_double:'(CS, 21);
        _ -> beamtalk_class_dispatch:class_self_send(CS, 'double:', [21])
    end.

c_direct(0, L, _) -> L;
c_direct(N, _, CS) -> c_direct(N - 1, ?OM:'class_double:'(CS, 21), CS).

g_prim(0, L, _) -> L;
g_prim(N, _, P) -> g_prim(N - 1, beamtalk_primitive:send(P, x, []), P).
g_gen(0, L, _) -> L;
g_gen(N, _, P) -> g_gen(N - 1, beamtalk_class_derived_cache:generation(), P).
g_pdict(0, L, _) -> L;
g_pdict(N, _, P) -> g_pdict(N - 1, get({beamtalk_primitive, value_dispatch, 'VdPoint'}), P).
g_isactor(0, L, _) -> L;
g_isactor(N, _, P) -> g_isactor(N - 1, beamtalk_message_dispatch:is_actor(P), P).

empty(0, L, _) -> L;
empty(N, _, X) -> empty(N - 1, X, X).

variants(P, L, CS) ->
    [{"empty loop", fun empty/3, P},
     {"V0 Value getter, dynamic send (today, untyped)", fun v_dynamic/3, P},
     {"V1 Value getter, is_map+maps:get guard -> dispatch/3 (today, typed)", fun v_today/3, P},
     {"V2 Value getter, map-pattern guard -> dispatch/3", fun v_pat_dispatch/3, P},
     {"V3 Value getter, map-pattern guard -> Mod:x/1", fun v_pat_direct/3, P},
     {"V4 Value getter, unguarded Mod:x/1 (floor)", fun v_direct/3, P},
     {"L0 List first, dynamic send (today, untyped)", fun l_dynamic/3, L},
     {"L1 List first, is_list guard -> dispatch/3 (today, typed)", fun l_today/3, L},
     {"L2 List first, is_list guard -> list:first/1", fun l_direct/3, L},
     {"G1 beamtalk_primitive:send/3 directly", fun g_prim/3, P},
     {"G2 derived_cache:generation/0 alone", fun g_gen/3, P},
     {"G3 erlang:get(tuple key) alone (in worker pdict)", fun g_pdict/3, P},
     {"C0 class self-send, class_self_direct_ok chain (today)", fun c_today/3, CS},
     {"C1 class self-send, inline name match + one persistent_term read", fun c_one_read/3, CS},
     {"C2 class self-send, unguarded (floor)", fun c_direct/3, CS}].

run([NStr, RoundsStr]) ->
    N = list_to_integer(NStr), Rounds = list_to_integer(RoundsStr),
    vd_bench:boot(),
    VB = beamtalk_class_registry:resolve_class_object('VdBench'),
    P = ?BT:class_point(VB),
    L = ?BT:class_list10(VB),
    CS = beamtalk_class_registry:resolve_class_object('VdOpenMath'),
    Vs = variants(P, L, CS),
    Samples = [[{Name, measure(F, X, N)} || {Name, F, X} <- order(Vs, I)] || I <- lists:seq(1, Rounds)],
    All = lists:append(Samples),
    Med = fun(Name) -> median([T || {Nm, T} <- All, Nm =:= Name]) end,
    E = Med("empty loop"),
    io:format("N=~p rounds=~p empty loop ~.2f ns/iter (subtracted)~n", [N, Rounds, E]),
    io:format("| variant | ns/op (median, net) | min..max net |~n|---|--:|--:|~n"),
    [begin
         Ts = [T - E || {Nm, T} <- All, Nm =:= Name],
         io:format("| ~s | ~.1f | ~.1f..~.1f |~n", [Name, Med(Name) - E, lists:min(Ts), lists:max(Ts)])
     end || {Name, _, _} <- Vs, Name =/= "empty loop"],
    ok.

order(Vs, I) when I rem 2 =:= 0 -> lists:reverse(Vs);
order(Vs, _) -> Vs.

median(L) -> S = lists:sort(L), lists:nth((length(S) + 1) div 2, S).

measure(F, X, N) ->
    Parent = self(),
    {Pid, Ref} = spawn_monitor(fun() ->
        _ = F(20000, ok, X),
        garbage_collect(),
        T0 = erlang:monotonic_time(nanosecond),
        _ = F(N, ok, X),
        T1 = erlang:monotonic_time(nanosecond),
        Parent ! {self(), (T1 - T0) / N}
    end),
    receive {Pid, T} -> receive {'DOWN', Ref, _, _, _} -> ok end, T;
            {'DOWN', Ref, _, _, Why} -> error({died, Why}) end.
```
