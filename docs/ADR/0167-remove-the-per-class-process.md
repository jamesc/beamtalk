# ADR 0167: Remove the Per-Class Process

## Status
Implemented, all three stages (2026-12-27) — Epic BT-6705. Accepted 2026-12-21. See [Implementation Tracking](#implementation-tracking).

> **Amended (2026-12-27, stage 3), §4: every constructor runs in the caller.** The owners, the allow-list and the published proof are deleted (BT-7200, BT-7201). A class-side `new`, `new:`, `startLink` or `startLink:` runs in the process that sends it, like every other class method, without a time limit, and what it creates ends with that process. The lint (BT-7199), the development check and the CI sweep (BT-7202) cover all constructors. Around a `startLink` or `startLink:` the check also looks at the tables that the caller owns before it runs, because the process that it starts often makes one of its own. The owner decided this on 2026-12-26 (BT-6716). §4 below describes the rule before that.

> **Amended by [ADR 0170](0170-constructors-by-ordinary-look-up.md) (2026-12-24), §4.** The special case for `new` / `new:` (the `instantiate` kind) is gone: they need the owner by the same rule as `startLink`, when the constructor found is not proven safe. The owner, the proof and stage 3 are unchanged.

Reopens [ADR 0158](0158-class-row-as-single-store-for-class-facts.md) D3, D4 and D5, which deferred removing the per-class process, a pid-free class identity and moving `new` / `new:` out of the class process. The owner reopened them on 2026-12-21: removing the process helps a lot of performance work, and we lose almost nothing. This ADR supersedes those three decisions; D1 (atomic row writes) and D2 (tagged class tuples) stand.

## Context

### Where things stand

Every class has a `gen_server` (`beamtalk_object_class`). Over the last three months its job has shrunk to almost nothing:

- **ADR 0142** moved class methods into the caller.
- **ADR 0153** removed class variables, so a class has no state of its own.
- **ADR 0158 D1** made the ETS class row the store every reader uses. The read clauses have since gone: `beamtalk_object_class` has 10 `handle_call` clauses left, five writes (`rename_class`, `remove_class_method`, `update_class`, `set_doc`, `set_method_doc`), `spawn`, two `new` clauses, `class_name` and `class_method_call` (a class method on a process-bound selector).

What the process still provides (ADR 0158, "What the process is still needed for"):

1. **The single writer** for class metadata at define, reload, rename and edit time.
2. **An owner for resources a class-side `new` / `new:` creates** (an ETS table, a linked process, a port). `AtomicCounter new: #hits` depends on it.
3. **The pid in the class object**, `{'$beamtalk_class', Name, Pid}` (D2), which is the class's identity.
4. Routing for `spawn`, `spawnWith:` and the `TestCase` run selectors, none of which needs anything from the process (ADR 0158 §3).

### What it costs

ADR 0158 counted the code that exists because a class is a process: the recovery path (`beamtalk_class_dispatch_recovery`, 211 lines), the class monitor (`beamtalk_class_monitor`, 362 lines), a pid→name table keeping up to 8 dead incarnations per class, owner-stamped rows, 17 self-call guards, session-context mirroring, and about 70 sites in 28 files that match on the pid. `beamtalk_object_class.erl` is 2,044 lines.

The pid is also a cost on every use of a class, which the full vs-elixir run on main at `ad7388a88` shows (`benchmarks/vs-elixir/results/bench-main-ad7388a88.md`; profiles with `just bench-vs-elixir profile`):

| Row | Operation | BT ns | Elixir ns | Per-use work traced to identity |
|---|---|--:|--:|---|
| 14b | class reference `last := VbPoint` | 9.5 | 0.7 | one `persistent_term:get` of the class object, which embeds the pid and is republished whenever the pid changes (BT-4756); Elixir's module name is a literal |
| 3e | inherited class method, open subclass | 92 | 1.4 | `whereis`, `is_process_alive`, `beamtalk_class_object:new/2`, derived-cache `fetch_cold`/`promote` |
| 12b | `p isKindOf: VbPoint` | 75 | 0.8 | `whereis`, `class_alive/3`, 3 `persistent_term` reads |
| 3d | class method, class in a variable | 79 | 6.3 | `local_class_pid`, `is_process_alive`, `beamtalk_class_object:new/2`, derived-cache `fetch_cold`/`promote` |

The static call keys and the class-method owner memo are keyed on the pid (`beamtalk_class_shadow_flags.erl`), and a held class reference stops being `==` to a fresh one after a crash restart. Metaclass objects were named only by the pid until D2.

### Why ADR 0158's reopen trigger never fires

D3 said: reopen when a class process mailbox is measurably a bottleneck on real packages. Two measurements say it would never fire, and that it measures the wrong thing:

- **Contention is mild.** Row 16c (`VbCounter spawn` + `stop`, which still calls into the class process) under Benchee, 4 s per level, 18 schedulers, same build:

  | Parallel callers | BT median | Elixir median | ratio | BT total/s | Elixir total/s |
  |--:|--:|--:|--:|--:|--:|
  | 1 | 3.29 µs | 1.67 µs | 2.0 | 293 K | 584 K |
  | 4 | 4.42 µs | 2.38 µs | 1.9 | 810 K | 1.35 M |
  | 8 | 6.50 µs | 3.04 µs | 2.1 | 1.07 M | 2.00 M |
  | 16 | 12.79 µs | 5.50 µs | 2.3 | 1.13 M | 2.45 M |

  Beamtalk's total grows 5% from 8 to 16 callers against Elixir's 22%: the start of a queue, at over a million starts a second for one class.

  **Correction (2026-12-22, BT-6706).** Row 16c does not call into the class process, so this table says nothing about contention there. `VbCounter spawn` names the class literally and compiles to a direct call to the module's `spawn` in the caller. Only a dynamic spawn (`cls spawn`, `perform: #spawn`) went through the class process, and there the queue was real. Starts and stops per second of one class, median of three 1.5 s runs, 4 cores, OTP 28.5, before and after §3 moved it to the caller:

  | Parallel callers | dynamic, before | dynamic, after | literal, after |
  |--:|--:|--:|--:|
  | 1 | 38 K | 50 K | 58 K |
  | 4 | 51 K | 167 K | 188 K |
  | 8 | 53 K | 166 K | 186 K |
  | 16 | 50 K | 143 K | 183 K |

  16c did not move (1.80x Elixir before, 1.77x after, 16 callers). Row 16e, the same as 16c with the class in a variable, now measures the dynamic spawn. The decision is not affected: it rests on simplicity and identity.
- **The real cost is per use, not per message.** The identity checks above are paid on every class reference and many class sends, never show up in a mailbox, and are spread across the runtime.

So the case for removal is simplicity and identity, and D3 did not weigh it.

### Constraints

- **`on_load` registration takes no lock** (BT-5850). ADR 0158 §2 showed that a per-class lock cannot serialise the main writer, so writes go through one synchronous registrar.
- **No image mechanics** (`docs/beamtalk-principles.md` §4): no hidden owner whose meaning differs between REPL, `beamtalk run`, tests and releases.
- **The wire stays by name.** Class objects already cross nodes as `{'$beamtalk_class_ref', Name}` and metaclass objects as `{'$beamtalk_metaclass_ref', Name}` (D2). Nothing about the wire changes.
- **Hot reload keeps working**: a reload is an update of the row, and a held class reference sees the new methods.

## Decision

Remove the per-class process. Four parts.

### 1. One registrar writes class metadata

ADR 0158 §2's design is adopted as written: one synchronous registrar `gen_server` for all classes, started under the runtime supervisor.

- Every writer calls it and waits for the reply: `on_load` registration, ClassBuilder registration, `update_class`, `remove_class_method`, `rename`, `set_doc`, `set_method_doc`, removal.
- Register-or-update is one operation inside the registrar; a reload is the update branch.
- **The registrar never calls into the module being loaded.** The loading process builds the row from `__beamtalk_meta/0` and passes it in, so an `on_load` waiting on the registrar cannot deadlock it.
- Lock order: the workspace edit executor (ADR 0157) outside, the registrar inside it, the shadow-flag tag lock innermost. The registrar never submits a workspace edit, so it cannot wait on the executor.
- Tables keep their existing heir, so rows outlive a registrar crash; only writes in flight fail.
- **Boot stays quick.** Today 136 class-process inits take 24 ms of a 190 ms runtime start (`just bench-boot`, below). Three rules keep the registrar's share at or below that:
  - The registrar only writes: the loading process builds the row and every derived term, so a registration holds the mailbox for a few ETS inserts.
  - The create branch only adds `persistent_term` keys. Erasing or replacing a key makes every process on the node pay for it at its next garbage collection, so erases and replacements belong to the update branch (reload, edit) and never run at boot.
  - A package registers its classes in one call, in hierarchy order (`register_batch/1`): the stdlib at runtime start and each package at load make one registrar call each, not one per class. The per-class call remains for hot reload and edits. *(Not built: see the note below.)*

**Note (2026-12-22, BT-5940).** The registrar is `beamtalk_class_registrar`; its module doc holds the lock order. Two points the text above leaves open:

- A class exists for a reader once its row is there. A write that the registrar did not finish, because it was killed, is finished or undone by the next registrar: the cross-reference entries are written before the row and dropped after it, so a name with entries and no row is an interrupted define or removal, and the next registrar clears it (BT-6714, 2026-12-24).
- **There is no `register_batch/1`.** It was a means to keep boot quick, and boot meets the gate without it. A prototype was measured first (one helper process per module, each `on_load` hands its class over and waits, one registrar call in hierarchy order, one cache flush at the end), 15 alternating runs per variant on a 4-vCPU cloud machine, best / median:

  | | Runtime start | 102 package modules |
  |---|--:|--:|
  | One call per class, one module at a time (chosen) | 339 / 364 ms | 284 / 300 ms |
  | Batch | 292 / 331 ms | 246 / 278 ms |
  | No batch, four modules loaded at a time, each registers itself | 314 / 335 ms | 254 / 273 ms |

  The batch saves 7-9% at the median, and loading in parallel without it saves as much. For that it would have to be safe against overlapping batches, a batch that dies while an `on_load` waits for it, and the process limit. Revisit it if `on_load` is removed from class modules (`code:atomic_load/1` needs that; `benchmarks/boot/README.md`), or if registration grows to a much larger share of boot. Parallel loading, level by level so that a superclass is registered first, is the simpler thing to try before that.

### 2. A class object carries its name, not a pid

A class object becomes `{'$beamtalk_class', Name}` and a metaclass object `{'$beamtalk_metaclass', Name}`. This is candidate T of ADR 0158 §5, with D2's tags. The owner preferred an opaque id when this was deferred (D4); review showed that a runtime id keeps a read on every class reference and that the rename promise it was meant to buy does not follow from structural equality (an id carried in a tuple whose name slot changes is still a different tuple). A compile-time id would fix both but needs an id persisted across builds, to keep a promise the runtime does not keep today. So the name alone:

| Event | Held reference |
|---|---|
| Hot reload of the same class | `==` to a fresh `Foo`; sees the new methods |
| Crash of anything that held class state | not applicable: there is no class process; the row lives in ETS under its heir |
| Rename `Foo` → `Bar` | a send raises `class_not_found` for `Foo`. **Same as today** for an ordinary class: rename starts a new class process and stops the old one (`beamtalk_class_refactor.erl:1248`), so a held reference is already dead. Changes only for ClassBuilder classes, which keep their pid across a rename today |
| Class removed | a send raises `class_not_found` (structured, as a dead class does today) |
| Removed, then a new `Foo` defined | `==` to the new `Foo`; a send goes to the new class |

**Confirmed by the owner (2026-12-23):** after `Foo renameTo: #Bar`, `Foo` fails right away. A send to the old name raises `class_not_found`, for the word `Foo` in code and for a held class object alike, because the two are the same term. A send that had found the class before the rename is on its way to it and is answered. The error says that `Foo` was renamed to `Bar` while the rename record knows it. The runtime functions behind reads and edits (`beamtalk_class_object:current_name/1`, BT-6479) still follow the record; a message to the old name fails before it reaches them. A class given as an argument (`x isKindOf: Foo`, `Bar inheritsFrom: Foo`, `supervisor which: Foo`, `announcer when: Foo do: […]`, an FFI argument) fails the same way since BT-6713; before, some of these followed the record and some answered `false`. The record is still followed by a read that was under way when the class was renamed, and by the tools that edit classes.

**What the runtime half costs until the process is gone (BT-6712, measured 2026-12-23).** The class object no longer brings the pid, so a send to a class in a variable looks the process up by name: `bench-dispatch` row c5 goes from 239.5 to 294.2 ns (reductions 27.1 to 30.0), and `bench-vs-elixir` row 3e from 25 to 31.1 reductions. BT-6714 removes both, with the process. The stage 2 gate (BT-6715) checks that both are back at or below the first figure.

**What the codegen half gives (BT-6713, measured 2026-12-23).** `bench-vs-elixir`, before and after, medians of three alternating runs, net of the loop:

| Row | Before | After |
|---|---|---|
| 14b class reference | 27.3 ns, 1 reduction | 0.2 ns, 0 reductions |
| 3e inherited class method | 558 ns, 31.1 reductions, 41 words | 392 ns, 32.0 reductions, 37 words |
| 3a sealed class method | 21.6 ns, 3 reductions | 22.1 ns, 3 reductions |
| 3d class in a variable | 452 ns, 30 reductions | 428 ns, 30 reductions |
| 12b `isKindOf:` | 238 ns, 14.1 reductions | 219 ns, 14.1 reductions |

Row 3e does not get its 25 reductions back here, as this ADR first expected: the send hands the runtime the name and saves the look-up from pid to name, and what is left is there because the class has a process (the registered name, its `whereis`, `is_process_alive`). Codegen still emits a `whereis` where it asks whether a class is there: a class name typed at the REPL prompt, the filter of `on:do:`, the inline `isKindOf:` tests and `class` of a typed receiver. Those move to the class row in BT-6714.

- **A class reference is a literal.** Codegen emits `{'$beamtalk_class', 'Foo'}` in place of today's `persistent_term` read (`class_send.rs`, `util.rs`), so row 14b becomes a literal, like Elixir's module name. This is the read-free class send ADR 0166 records as parked (BT-5268, 19-32 ns to 9 ns on class-method sends): it was parked because a name-carrying reference broke pid-based identity, which this decision removes.
- **Equality and hashing are structural**, so they are the name. Raw-term paths (FFI, `erpc` results, raw messages) carry the name, which means the same thing on every node, so the BT-5274 patch-up (`local_class_pid/3`, `ensure_local_class_object`) is deleted. The wire terms `{'$beamtalk_class_ref', Name}` and `{'$beamtalk_metaclass_ref', Name}` do not change.
- Dispatch reads the module from the row by `Name`, as the static call keys already do. Every cache keyed on the class pid (static call keys, the class-method owner memo, the pg group `beamtalk_classes`, `class_name_for_pid`) re-keys on the name.
- **The flat class namespace stays** (ADR 0031, ADR 0070). If classes become package-qualified later, the name slot carries the qualified name; that is a change to the name, not to this shape.
- The codegen tuple emission and its conformance fixture (`util.rs`) change in the same PR as the runtime, as D2 did. Mixed versions follow D2's rule, no `?BT_WIRE_VERSION` bump: send new, and accept old where a call's result enters (see the note); the wire terms are already by name, so only raw-term paths see the new shape.
  *Note (BT-6713, 2026-12-23):* the runtime accepts only `{Tag, Name}`. The old tuple with a pid is rewritten in one place, where the result of a raw FFI or `rpc`/`erpc` call enters (`beamtalk_erlang_proxy:coerce_ffi_result/3`, and `beamtalk_result:from_tagged_tuple/1` for a result inside `{ok, _}`). That rewrite goes in the first release that no longer supports a 0.9.0 peer.
  *Note (BT-6714, 2026-12-24):* a class passed to an Erlang function is the class object, `{'$beamtalk_class', Name}`, always. Before, a call that failed with `badarg` was tried again with the pid of the class process in its place, so a link or a process flag on a class worked; now such a call raises its `badarg`. `monitor`, `gen_server` and `sys` calls read the pair as a process name and a node, and report `noconnection` or `nodedown`. With no class of that name it raises `class_not_found`. Erlang code sends to a class through `beamtalk_native_api`; to hear of a reload or a removal, Beamtalk code subscribes to `ClassLoaded` and `ClassRemoved` on `SystemAnnouncer current` (ADR 0093).
  *Note (BT-6714, 2026-12-23):* a class exists exactly when it has a row (`beamtalk_class_registry:class_exists/1`). A read or a send asks the row and never a process, so it does not wait for a rename or a restart in flight: a send that overlaps a rename answers as before it or raises `class_not_found` for the old name. It still waits for a module that is loading, and a `spawn` or a constructor for a removal in flight. An edit that a constructor makes while another edit waits for that constructor does not queue behind it (ADR 0157, "Re-entrant edits").
  *Note (BT-7069, 2026-12-24):* `class_exists/1` reads a `persistent_term` flag per class first, and the row only when the flag is not set. The registrar sets the flag after it wrote the row and clears it before it drops the row, so a set flag implies a row and the row stays the only truth.

### 3. `spawn`, `spawnWith:` and the `TestCase` run selectors run in the caller

As ADR 0158 §3 proposed: they need only the name, module and abstract flag from the row. `spawn` already starts actors unlinked. A `native:` actor whose facade `spawn` calls `BackingModule:start_link/1` on the dynamic path would now link to the caller instead of the class process; it is started unlinked instead, as plain `spawn` is, so an actor started from a short-lived process does not die with it. These seven selectors (`spawn`, `spawnWith:`, `runAll`, `runAll:`, `run:`, `run:replay:`, `run:method:`) leave `PROCESS_BOUND_CLASS_SELECTORS` (`class_info.rs`, 14 entries today). The `TestCase` run selectors keep their bound: today it is the 300 s `gen_server:call` timeout (`beamtalk_class_dispatch.erl`), and in the caller it becomes a monitor plus `receive ... after` on the spawned test execution (`spawn_test_execution/6` already answers its caller). A user-defined class-side `startLink` / `startLink:` follows §4, like `new` / `new:`. `supervise`, `spawnAs:` and `spawnWith:as:` already start in the caller and only lose their entry.

**Correction (2026-12-22).** The last sentence holds for supervisor classes only. On an actor class, `spawnAs:` and `spawnWith:as:` ran in the class process, so a send while that process was busy waited for it. They now start the actor in the caller as `spawn` does, with the same handling of a class that is loading, reloaded or removed. `spawnAs:scope:` and `spawnWith:as:scope:` were never process-bound. All three entries have left `PROCESS_BOUND_CLASS_SELECTORS`; `new`, `new:`, `startLink` and `startLink:` remain for §4.

**Note (BT-6714, 2026-12-23): every other class method runs in the caller too, on every route.** ADR 0153 §5 had already put class methods there, but a send whose owner the runtime could not look up (a class without a published list of process-bound selectors, a runtime that is still starting, a class that is still loading) was a call to the class process, and so was a send to the metaclass. Now the sender waits for the class and its module and runs the method itself. Users can notice two effects on those routes:

- **A class method has no time limit.** The call to the class process gave up after 60 s with a `timeout` error. A class method that never ends now never answers, like any other method. A timeout given with the send (`perform:withArguments:timeout:`, `class_send/4`) bounds the wait for a class that is loading, not the method.
- **A class method runs once.** A send that met a killed class process was made again on the restarted one, so a method could run twice, the first time in part. Killing the class process no longer interrupts a class method.

### 4. `new` / `new:` run in the caller when provably safe, otherwise in that class's owner

A user-written class-side `new` or `new:` may create a resource tied to the process that runs it. Today the class process owns it. The `class-method-process-resource` lint cannot be the only safeguard, because it checks a method's own body against a curated table of FFI calls and does not see through helpers: a constructor that calls a helper that opens a port would pass it, and the port would die with whichever caller ran first.

So the decision is made by an allow-list, and a miss costs speed, not correctness:

- **Caller path.** A class-side `new` / `new:` (and a user-defined class-side `startLink` / `startLink:`) runs in the caller when the compiler can show that everything it does is on a known resource-free list: Value construction, `withAll:`-style forwards to the class's own in-caller class methods (followed through those methods only, as BT-4475 does, so a verdict never depends on another class's body), primitives, `self delegate` only to a listed backing module (not in general: `AtomicCounter new:` is a delegate and runs `ets:new` with `named_table`, and a user `native:` delegate can do anything), and FFI calls on a curated **safe** list (`make_ref`, `newAnnouncer:`, which builds a map around a `make_ref`, pure `lists`/`maps` functions, …). This replaces today's deny-list test (`plain_ffi_forward` accepts any FFI call that is *not* in the process-sensitive table, `hierarchy_queries.rs`) and extends the BT-4464/BT-4475 shapes; `explicit_class_new_builds_in_caller` and `explicit_class_constructor_shape` are its starting point.
- **Owner path.** Anything the compiler cannot show safe runs in **that class's constructor owner**, a process started for the class the first time one of its owner-path constructors runs (ADR 0158 hybrid G). Owners are started under one `simple_one_for_one` supervisor and found by class name; an owner is not part of class identity, and a class whose constructors all take the caller path never gets one.
  - It runs the constructor and replies; what the constructor creates belongs to it and lives until the class is removed or the node stops, as with the class process today.
  - One owner per class keeps today's isolation: a slow constructor delays only its own class, two classes' constructors cannot deadlock on each other unless their classes call each other in a cycle (as today), and a crash affects one class's resources.
  - It runs each constructor inside a `try`: an error goes back to the caller and never crashes the owner.
  - A constructor already running in the owner that reaches another owner-path constructor of the same class runs it directly (one `self()` check), so nesting cannot deadlock.
  - Calls carry the existing `instantiation_call_timeout` for `new` / `new:`; `startLink` / `startLink:` keep the 60 s of a class method, since a supervisor or a connection may start slowly.
  - It mirrors the caller's session context and `beamtalk_dispatch_caller_pid` while a constructor runs, as the class process does today (`beamtalk_class_session`, `beamtalk_object_class.erl`), so `Console` output, `Session current` and `File` handle ownership (`beamtalk_file:resolve_owner/0`) behave as now. That machinery moves to the owner; it is not deleted.
  - It traps exits, so a process a constructor `start_link`s cannot take it down; an `'EXIT'` from such a process is logged and dropped.
  - Tables a constructor creates get the runtime's dedicated heir process, `beamtalk_ets_heir` (BT-3787; not a supervisor, which cannot take an `'ETS-TRANSFER'`), set by the owner with `ets:setopts/2` after the constructor returns, so a crash of the owner does not lose them.
  - Removing a class stops its owner, and with it what the owner holds, as removing a class stops its class process today.
  - Each owner counts its calls (`beamtalk_constructor_owner:stats/0` over all owners), so stage 3 has data.
- **Dev/test check.** In development and test builds (not `--optimize`), a constructor taking the caller path is wrapped: before and after, it reads `process_info(self(), [links, monitors])` and `erlang:system_info(ets_count)`. If links or monitors grew, or the table count grew and a scan finds a new table the caller owns, it logs a warning naming the class and selector: the allow-list was wrong. Measured cost: about 100 ns per `process_info` and 160 ns per `ets_count` read, so about 0.5 µs per wrapped call; the owned-table scan (about 77 µs on a node with 319 tables) runs only when the count grew. Timers are not detectable cheaply and are left to the allow-list. Two limits: `ets_count` is node-wide, so on a busy node the scan runs more often than needed, and `links` can grow because another process linked to the caller; the warning names the new link or table so a false positive is visible.
- **CI sweep.** A test runs every caller-path class-side constructor in the stdlib and in the example packages, each in a fresh process, and diffs what that process owns (links, monitors, ports, ETS tables) before and after. Any growth fails the test, naming the class and selector. It costs nothing at run time and has no false positives; the dev/test check above covers user code, which the sweep cannot see.
- **`AtomicCounter`** moves its named tables to one runtime-owned table before `new:` leaves the class process, so it takes the caller path.

```beamtalk
// Unchanged for users:
c := AtomicCounter new: #hits     // => an AtomicCounter
c increment                       // => 1
r := Reference new                // => a Reference   (caller path: make_ref is on the safe list)
s := Set new: #(1, 2)             // => a Set         (caller path: forwards to withAll:)
Shape new                         // => ERROR: Shape is abstract
```

```beamtalk
// A user constructor the compiler cannot show safe takes the owner path, and
// what it creates outlives the caller exactly as it does today.
Object subclass: PortHolder
  class new => (Erlang my_native) openPort   // runs in PortHolder's owner
```

### Staging

| Stage | Lands | Gate |
|---|---|---|
| 1 | §3 (`spawn`, `spawnWith:`, `TestCase` selectors in the caller); `AtomicCounter` on a runtime-owned table; the per-class owners and the allow-list for `new` / `new:` (§4), with the dev/test check, the CI sweep and the owners' counters | existing suites; **new**: every selector leaving the list is callable with the class process suspended (`sys:suspend`); a test per §4 path |
| 2 | §1 registrar; §2 class identity; delete the per-class process, recovery, monitor, pid table, owner stamping and self-call guards; re-key pid-keyed caches | ADR 0158 §4's stage (iii) safety net: `just test-repl-protocol`, `just test-corpus`, distribution suites, hot-reload tests; the ADR 0162 class-registry model rewritten for the registrar and the constructor owners (its `define` and kill targets assume class processes), in place of an ad-hoc concurrent-writers test; full `just bench-vs-elixir` before and after; `just bench-boot` no more than 10% slower than main in median `start_ms`, bare and with `BOOT_BENCH_LOAD` set to Conduit and its dependencies (baseline at `ad7388a88`: 190 ms start, 279 ms for Conduit's 132 class modules; `benchmarks/boot/README.md`) |
| 3 | If the owners' counters show no use outside the stdlib across the test suites, the examples and the packages (Catalina, Buccaneer, exdura, symphony): delete the owner path and the allow-list, run `new` / `new:` in the caller like every class method, and extend the `class-method-process-resource` lint to them | a separate owner decision with the counter data; until then stage 1's design holds |

## Review Decisions (2026-12-21)

`/review-adr` raised three questions; the owner took the recommendations:

1. **Identity: name only (§2).** A runtime opaque id kept a read on every class reference and did not deliver the rename promise; a compile-time id needed a persisted id per class to keep a promise the runtime does not keep today (rename already stops the old class process). Name only makes a class reference a literal.
2. **Constructor fallback: one owner per class, started on first use (§4).** A single shared owner added cross-class head-of-line blocking, cross-class deadlock and a node-wide blast radius that today's design does not have. Per-class owners keep today's behaviour and isolation for about the same code.
3. **Both the dev/test check and a CI sweep (§4).** The sweep proves the stdlib and packages deterministically; the runtime check covers user code.

## Prior Art

- **Pharo / Squeak.** A class is an ordinary heap object; `Foo new` allocates and nothing owns anything. A class keeps its identity when it is recompiled or reshaped: the class builder migrates instances and redirects references to the new class with `becomeForward:`, so every held reference sees the new class. Our name-keyed class object gets the reload half of that without `become:`, which the BEAM does not have; Pharo's rename keeps identity too, which ours does not (nor does today's runtime).
- **Ruby / Python.** Classes are ordinary objects with no thread or process of their own; reopening a Ruby class or reloading a Python module keeps (Ruby) or replaces (Python, `importlib.reload`) the class object. Python's replacement is the familiar stale-reference trap; a reference resolved by name at each send avoids it for reloads.
- **Newspeak.** Classes are values produced by evaluating class declarations; there is no global mutable class owner. Supports taking class state out of the class (ADR 0153).
- **Erlang / Elixir.** A module is not a process. Code loading is serialised by the code server, one process for the node, which is the precedent for one registrar. A resource belongs to the process that creates it; a long-lived one goes into a process in the supervision tree. Our caller path is that rule; the per-class owner is the compatibility fallback for code written against the old one. An Erlang module is also named by an atom, the precedent for name-only class identity.
- **Akka / Orleans.** Grains and actors have identities independent of their current activation; a reference resolves to whichever activation is live. Same split as name-keyed identity: identity in a stable key, the implementation resolved at use.

## User Impact

- **Newcomer:** nothing visible. Classes answer the same messages; errors are the same structured errors.
- **Smalltalk developer:** classes and metaclasses stay objects that answer `name`, `superclass`, `methods`, `new`. A held class reference is equal to a fresh one after a reload or a crash, as in Pharo; today it is not after a crash restart. Unlike Pharo, a reference held across a rename stops working (as it does today).
- **Erlang/Elixir developer:** observer no longer shows one process per class. A class reference is an atom-named term, as a module is. Resource ownership follows the BEAM rule for everything except constructors on the owner path, which behave as today, now in a process that exists only for classes that need one.
- **Operator:** fewer processes, no class restart storms, no lazy recovery. The registrar is a new single point of failure for class writes; rows survive its crash through their heir, and only writes in flight fail. Constructor owners exist only for classes that need them and fail per class, as class processes do today.
- **Tooling:** a class object is its name, so the LSP and MCP can treat it as a plain key; it no longer changes on a crash restart.

## Steelman Analysis

### Keep the per-class process (ADR 0158 D3 as written)
- **Operator:** "Crash isolation is per class today: one class's constructor bug kills only its resources."
- **Smalltalk purist:** "A class that is a live process feels like the live image: you can see it and message it."
- **Language designer:** "It works, it is tested, and 0158 already took the cheap wins."

### Pure caller + lint for `new` / `new:` from the start
- **BEAM veteran:** "One rule for every class method, the Erlang rule. No hidden owner, which is exactly what the no-image-mechanics principle bans."
- **Language designer:** "No special case and about 500 fewer lines than the fallback."

### One shared constructor owner
- **Language designer:** "One process, one place to look, and no per-class process registry left at all."
- **Operator:** "A fixed number of processes, whatever the number of classes."

### An opaque class id (ADR 0158 candidate O)
- **Smalltalk purist:** "Identity should survive a rename, as it does in Pharo."
- **Language designer:** "A qualified namespace later is easier when identity is not the name."

### Tension points
- The pure caller rule is the cleanest design, but its safety rests on a lint with a known blind spot (helpers). The allow-list with a fallback trades about 500 lines for making that blind spot a slowdown instead of a lost resource, and stage 3 removes the fallback if the data says it is unused.
- An opaque id is the purist's choice, but it costs a read on every class reference, which is most of what this ADR sets out to remove, to keep a rename promise the runtime does not make today.
- A shared owner is fewer processes; per-class owners keep today's failure isolation. Isolation won, because the shared owner's failure modes are new and the process count only matters for classes that need an owner at all.

## Alternatives Considered

### Keep the per-class process
Rejected: the evidence above shows its cost is per use and per line of code, not in the mailbox, and that what it still provides can be had without it.

### Pure caller + lint for `new` / `new:` now
Deferred to stage 3: correct for all code in the repository today (the only resource-creating class-side constructor in the stdlib and the five example dependencies is `AtomicCounter new:`), but a lint miss in user code silently loses a resource.

### One shared constructor owner
Rejected in review: a slow constructor would delay every class's owner-path constructors, two classes' constructors could deadlock on each other through an actor, and one crash would affect every class's resources. None of these happens today.

### An opaque class id (runtime or compile-time)
Rejected in review. A runtime id keeps a read on every class reference, and the rename promise does not follow from structural equality unless equality is made custom. A compile-time id makes references literals and could survive a rename, but needs an id persisted per class across builds, to keep a promise today's runtime does not keep.

### A per-class lock instead of a registrar
Rejected by ADR 0158 §2: it cannot cover `on_load` registration (BT-5850).

## Consequences

### Positive
- Deletes the per-class process, its recovery, monitor, pid table, owner stamping and 17 self-call guards: roughly 2,600 lines of runtime code and about 70 pid-matching sites (session mirroring moves to the constructor owner).
- Removes per-use identity work from class references, inherited class sends and `isKindOf:`, the source of the gaps in rows 14b, 3e, 12b and 3d; a class reference becomes a literal.
- Class identity is stable across crashes and reloads, and the same on every node; the BT-5274 raw-term patch-up is deleted.
- `spawn` and the `TestCase` selectors no longer queue on a class process.
- Two ADR 0157 hazards go away: an edit issued from inside a class process (its re-entrancy case 1, which hangs today) can no longer happen, and the workspace index build no longer makes two `gen_server:call`s to every class process on each method save.

### Negative
- The registrar is a new node-wide single point of failure for class writes in flight, and every `on_load` waits in its mailbox.
- Owner-path constructors keep a process per class, so the per-class process registry survives for the classes that need one.
- A ClassBuilder class's held reference no longer survives a rename (ordinary classes already do not).
- The flat class namespace stays the identity until names are qualified.
- The allow-list must be maintained; a missing safe call sends a constructor to the owner (slower, still correct).
- A large change across runtime, codegen and distribution code: class pids are also used in 13 `beamtalk_workspace` and 3 `beamtalk_stdlib` source files, and 90 runtime test files reference `beamtalk_test_class`. BT-5268's prototype of name-carrying class references broke 50 tests (ADR 0166).
- Who owns what a constructor creates can depend on what the compiler can see: the in-caller check fails closed on an incomplete surface or a cross-file parent (`constructor_chain_allows_in_caller`, `hierarchy_queries.rs`), so the same constructor may take the owner path in one build and the caller path in another. Both paths behave the same for a constructor that creates nothing, which is the case the allow-list admits; the difference is only visible for constructors the allow-list misjudges.

### Neutral
- The wire format does not change.
- `new` / `new:` kept a special case until stage 3.
- Removing a class stopped its constructor owner until stage 3.

## Implementation

Epic to be planned with `/plan-adr`; BT-5940 (parked "Remove the per-class process") becomes the stage 2 issue.

- **Compiler** (`beamtalk-core`): allow-list classifier replacing `plain_ffi_forward`'s deny-list test; `PROCESS_BOUND_CLASS_SELECTORS` loses seven selectors in stage 1.
- **Codegen** (`beamtalk-codegen`): class and metaclass references emitted as literals `{'$beamtalk_class', Name}` (`class_send.rs`, `util.rs`); conformance fixture.
- **Runtime**: `beamtalk_class_registrar` (new), `beamtalk_constructor_owner` and its supervisor (new; takes over `beamtalk_class_session`), `beamtalk_class_dispatch` routing, `beamtalk_class_shadow_flags` and derived-cache re-keying, deletion of `beamtalk_object_class`, `beamtalk_class_dispatch_recovery`, `beamtalk_class_monitor`, the pid table and the BT-5274 raw-term patch-up.
- **Tests**: the CI constructor sweep (§4); the ADR 0162 class-registry model.
- **Stdlib**: `AtomicCounter` on a runtime-owned table.
- **Docs**: `docs/beamtalk-language-features.md` § Where a class method runs and the process-bound list.

## Implementation Tracking

**Epic:** BT-6705
**Status:** Implemented, stages 1 and 2 on 2026-12-25, stage 3 on 2026-12-27, for 0.12.

**Stage 3 (decided 2026-12-26).** The owners' counters showed no use outside this repository's own test fixtures and a few stdlib constructors that only raise: none in the examples, Catalina, Buccaneer, exdura or symphony. So every constructor runs in its caller, and the owners, the allow-list and the proof are deleted. The lint came first (BT-7199, in 0.11): it reports constructors that create a resource, following helpers of the same package, so that code outside this repository is warned before it changes with 0.12. There is no opt-in annotation: nothing measured needs one, and an Actor already does that job. The data is in a comment on BT-6716.

| Issue | Stage | What | Blocked by |
|---|---|---|---|
| BT-6706 | 1 | `spawn`, `spawnWith:`, TestCase run selectors in the caller | - |
| BT-6707 | 1 | AtomicCounter on a runtime-owned table | - |
| BT-6708 | 1 | Allow-list classifier for class-side constructors | BT-6707 |
| BT-6709 | 1 | Per-class constructor owners | BT-6708 |
| BT-6710 | 1 | Dev/test resource check and CI constructor sweep | BT-6708 |
| BT-5940 | 2 | Class registrar | - |
| BT-6711 | 2 | ADR 0162 class-registry model rewrite | BT-5940, BT-6709 |
| BT-6712 | 2 | Name-only identity, runtime half | BT-5940, BT-6711 |
| BT-6713 | 2 | Name-only identity, codegen half | BT-6712 |
| BT-6714 | 2 | Delete the per-class process | BT-6713, BT-6709, BT-6706 |
| BT-6715 | 2 | Gate: benchmarks (rows c5 and 3e: §2), REPL end-to-end tests, docs | BT-6714 |
| BT-6716 | 3 | Decision on dropping owners: yes, lint first | BT-6709, BT-6710 |
| BT-7199 | 3 | Lint for constructors, following helpers (in 0.11) | - |
| BT-7200 | 3 | Every constructor in the caller, owners deleted | BT-7199 and a release that contains it |
| BT-7201 | 3 | Delete the allow-list and the published proof | BT-7200 |
| BT-7202 | 3 | Development check and CI sweep cover every constructor | BT-7200 |
| BT-7203 | 3 | Documents | BT-7200 |

Related outside the epic: BT-6690 (row 3e cache bug), BT-6701 (boot profile, before BT-5940).

**The stage 2 gate (BT-6715, measured 2026-12-25).** Main at `cbd8cdcc1` against `ad7388a88`, in turn on one machine; every row is in [`bench-main-cbd8cdcc1.md`](../../benchmarks/vs-elixir/results/bench-main-cbd8cdcc1.md), the start in [`benchmarks/boot/README.md`](../../benchmarks/boot/README.md). Medians:

| | Before | After |
|---|--:|--:|
| 14b class reference | 21 ns, 1 reduction | 0.1 ns, 0 reductions |
| 3e inherited class method | 362 ns, 25.1 reductions | 21.5 ns, 3 reductions |
| 12b `isKindOf:` | 202 ns, 14.1 reductions | 56 ns, 9 reductions |
| 3d class in a variable | 255 ns, 27 reductions | 229 ns, 20.1 reductions |
| `bench-dispatch` c5 | 27.0 reductions | 20.1 reductions |
| 16c actor `spawn` and `stop` | 7.6 µs | 7.5 µs |
| Runtime start | 507 ms | 353 ms |
| Conduit and its dependencies | 1,317 ms | 457 ms |

Rows c5 and 3e are below the first figures of §2 (27.1 and 25 reductions), and the start is inside its limit of 10%. These are differences between two states of main, so they include other work of those days; 3e owes most of its gain to BT-6690.

**One cost was accepted: the class check on typed sends.** A typed send to a class outside the standard library reads one `persistent_term` to see that the class is still in the module it was compiled against (BT-7099, [ADR 0166](0166-type-guided-guarded-sends.md)). It costs about 3 to 5 ns per check: a getter (row 1a) takes 12.6 ns at best, before 9.6. A method inherited from a superclass is checked twice (row 5a: 20.0 ns at best, before 10.5). Without the check, a class that had moved to another module was answered by its old code. This is not a regression to remove.

## Migration Path

No source changes. A class-side constructor that relies on the class process owning what it creates keeps working through its class's owner. One behaviour moves: today a class-side `new` that is a plain forward to an FFI call outside the process-sensitive table runs in the caller (`plain_ffi_forward`); under the allow-list, an FFI call not on the safe list sends it to the owner, so what it creates now outlives the caller, as it would have before BT-4464. The safe list should start with every FFI call such constructors make in the stdlib and the example packages, so none of them moves. With stage 3 such constructors get the lint warning (BT-7199) and move their resource into an Actor; the [upgrade guide](../beamtalk-upgrading.md#constructors-run-in-their-caller) has the steps.

## References
- Related issues: BT-5940, BT-6701, BT-5850, BT-4464, BT-4475, BT-5275, BT-6687
- Related ADRs: ADR 0158 (reopened here), ADR 0031 and ADR 0070 (flat class namespace), ADR 0142, ADR 0153, ADR 0157 (workspace edit executor), ADR 0166 (guarded sends; BT-5268, the parked read-free static class send), ADR 0126 (distribution), ADR 0036 (metaclass tower)
- Benchmarks: `benchmarks/vs-elixir/results/bench-main-ad7388a88.md`, `benchmarks/boot` (`just bench-boot`; BT-6701 profiles the rest of boot), `just bench-vs-elixir-benchee` with `BENCHEE_ROWS=16c,16e`, once per `BENCHEE_PARALLEL` of 1, 4, 8 and 16 (16e is the dynamic spawn, see the correction above)
- Principles: `docs/beamtalk-principles.md` §4
