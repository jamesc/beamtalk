# Boot benchmark

Cold boot of the Beamtalk runtime, one fresh node per run (ADR 0167, stage 2 gate).

```bash
just bench-boot            # 9 runs
just bench-boot 5          # 5 runs
BOOT_BENCH_LOAD=examples/conduit/_build/dev/ebin:examples/conduit/_build/deps/catalina/ebin just bench-boot
```

Each run prints `start_ms` (wall time of `application:ensure_all_started(beamtalk_runtime)`, which registers every stdlib class), `classes`, `processes`, `registrar_ms` (the part of `start_ms` that `beamtalk_class_registrar` spent on requests; `-1` for a build from before it), `load_ms` and `loaded_modules` (activating the `bt@*.beam` modules in `BOOT_BENCH_LOAD` with `beamtalk_module_activation:activate_modules/2`, as a release and an escript do). The last line gives the medians.

`BEAMTALK` selects the build, as for `bench-vs-elixir`.

## A one-line escript

```bash
just bench-escript-start      # 9 pairs of runs
```

What a user waits for: `beamtalk build --escript` of the one-line program in `hello/`, run in turn with an Erlang escript that prints the same line. It prints one small report per pair, in the form of `vs-elixir`'s. The nightly compares the ratio of the two with the median of the last seven stored nights, as its row `start` (see [Nightly subset](../vs-elixir/README.md#nightly-subset-bt-4844)). beamtalk-uat measures the start of an installed release against fixed limits; this row shows which day a start became slower.

Medians of 15 runs, taking turns, 4-vCPU cloud container, OTP 28.5, main at `793d6ed0b` (BT-7054):

| | Start | File |
|---|--:|--:|
| Every module loaded when it is first called | 867 ms | 8.0 MB |
| The start's Erlang modules loaded together, no debug information | 765 ms | 3.2 MB |
| The Erlang escript | 329 ms | |

Most of what is left is loading the 138 classes one by one, as in the table below: `code:atomic_load/1` refuses a module that has an `on_load`.

## Where the time goes

Profiled on a 4-vCPU Intel Xeon at 2.3 GHz (cloud container, noisy), OTP 28.5, debug build. This machine is about three times slower than the Apple Silicon one below: compare numbers only within one table.

Before and after BT-6701's two fixes, fresh nodes, the two builds alternating, 11 runs each. `load_ms` is Conduit and its five dependencies (132 class modules):

| Measure | Before, best / median | After, best / median |
|---|--:|--:|
| `start_ms` | 520 / 563 ms | 299 / 390 ms |
| `load_ms` | 1,344 / 1,605 ms | 595 / 639 ms |

- **Every class was registered twice.** Loading the module ran its `on_load` registration, and activation then called `register_class/0` again, which was a full reload of the class.
- **Every first registration swept the whole cross-reference index** for older rows that a new class cannot have. The next call waited for that scan, so the cost per class grew with the number of classes loaded. This is why a package class cost more than a stdlib class.

What is left, from a call trace (`erlang:trace/3` with return times; one run; tracing adds roughly a third to a half, so read the shares):

| Phase | Runtime start, 137 class and protocol modules | Conduit, 132 modules |
|---|--:|--:|
| Whole phase | 589 ms | 781 ms |
| Find and read the `.beam` files | 57 ms | 60 ms |
| `erlang:prepare_loading/2` | 120 ms | 162 ms |
| `erlang:finish_loading/1` | 127 ms | 134 ms |
| `erlang:finish_after_on_load/2` | 78 ms | 94 ms |
| Class registration (`beamtalk_class_builder:register/1`) | 121 ms | 210 ms |
| &nbsp;&nbsp;of which the cross-reference index | 34 ms | 139 ms |
| &nbsp;&nbsp;of which the metadata row | 31 ms | 25 ms |
| &nbsp;&nbsp;of which the acknowledgement | 21 ms | 17 ms |
| &nbsp;&nbsp;of which `persistent_term` writes (inside the rows above) | up to 17 ms | up to 10 ms |
| Ordering the modules | under 1 ms | not split out |
| Everything else (code server round trips, waiting, other processes, tracing) | about 86 ms | about 121 ms |

The runtime start column's code-loading rows cover all 186 modules loaded, 137 of them class and protocol modules. Loading code costs more than registering classes. It runs one module at a time, because `code:atomic_load/1` refuses a module that has an `on_load`.

The cross-reference index cost Conduit more because its `senders` and `references` tables were `bag`s keyed by selector and class name. An insert compared the row with every row under the same key, and `Integer` alone has 1,403. They are now `duplicate_bag`s, and the writer drops a class's repeated rows (BT-6922). Best / median, with the two builds alternating on the same machine:

| | `bag` | `duplicate_bag` |
|---|--:|--:|
| Runtime start (15 boots) | 268 / 369 ms | 273 / 330 ms |
| Activate Conduit and its dependencies (15 boots) | 490 / 593 ms | 371 / 471 ms |
| Index every class of the stdlib and Conduit (5 runs) | 91 / 99 ms | 22 / 24 ms |

The profile above was taken before this change.

### What a batch could save

Conduit's 132 class modules, recompiled from their `.core` files, 9 alternating runs, best / median:

| Design | Load | Register | Total |
|---|--:|--:|--:|
| `on_load` registers each class (today) | | | 559 / 842 ms |
| `on_load` does nothing, one load per module, then register each class | 313 / 439 ms | 133 / 241 ms | 455 / 671 ms |
| No `on_load`, one load per module, then register each class | 225 / 321 ms | 137 / 197 ms | 363 / 584 ms |
| No `on_load`, one `code:atomic_load/1`, then register each class | 97 / 116 ms | 124 / 187 ms | 244 / 329 ms |

## After removing the class processes

The gate of ADR 0167's stage 2: `ad7388a88`, where each class had a process, against main at `cbd8cdcc1`. The two builds in turn, 30 fresh nodes each, 4-vCPU cloud container, OTP 28, best / median. Both activate Conduit and its five dependencies (132 class modules):

| Measure | `ad7388a88` | `cbd8cdcc1` |
|---|--:|--:|
| `start_ms` | 452 / 507 ms | 309 / 353 ms |
| `load_ms`, Conduit | 1,144 / 1,317 ms | 395 / 457 ms |

The limit was 10% slower; both are faster (-30% and -65%). Part of this is BT-6701's two fixes and BT-6922, described above. `start_ms` ends before the packages load, so it is the bare start too: three earlier runs of 9 of the new build without `BOOT_BENCH_LOAD` gave medians of 360, 379 and 386 ms. A started node has 72 processes, against 211.

## Baseline before the fixes

Main at `ad7388a88`, `dist/` build, OTP 28, Apple Silicon, 5 runs each:

| Measure | Median |
|---|--:|
| `start_ms` (136 stdlib classes, 217 processes) | 190 ms |
| time in the 136 class-process inits (ADR 0167 §1 replaced them by the registrar) | 24 ms |
| `load_ms`, Conduit and its five dependencies (132 class modules), loading each module only | 279 ms |

The class-process inits are about 13% of boot: most of the start time is elsewhere, as the profile above shows. `load_ms` here loaded each module without activating it, so it is not comparable with later runs: it missed the second registration.
