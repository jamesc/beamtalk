# ADR 0167: Remove the Per-Class Process

## Status
Proposed (2026-12-21)

Reopens [ADR 0158](0158-class-row-as-single-store-for-class-facts.md) D3, D4 and D5, which deferred removing the per-class process, a pid-free class identity and moving `new` / `new:` out of the class process. The owner reopened them on 2026-12-21: removing the process helps a lot of performance work, and we lose almost nothing. If accepted, this ADR supersedes those three decisions; D1 (atomic row writes) and D2 (tagged class tuples) stand.

## Context

### Where things stand

Every class has a `gen_server` (`beamtalk_object_class`). Over the last three months its job has shrunk to almost nothing:

- **ADR 0142** moved class methods into the caller.
- **ADR 0153** removed class variables, so a class has no state of its own.
- **ADR 0158 D1** made the ETS class row the store every reader uses; 20 of the process's 33 `handle_call` clauses are reads already answered from ETS.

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
| 14b | class reference `last := VbPoint` | 9.5 | 0.7 | `whereis` of the registered name + `module_name_safe` |
| 3e | inherited class method, open subclass | 92 | 1.4 | `whereis`, `is_process_alive`, `beamtalk_class_object:new/2`, derived-cache `fetch_cold`/`promote` |
| 12b | `p isKindOf: VbPoint` | 75 | 0.8 | `whereis`, `class_alive/3`, 3 `persistent_term` reads |
| 3d | class method, class in a variable | 79 | 6.3 | `class_send` → `local_class_alive` |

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
- Lock order: registrar outside, shadow-flag tag lock inside.
- Tables keep their existing heir, so rows outlive a registrar crash; only writes in flight fail.

### 2. A class object carries an opaque id, not a pid

A class object becomes `{'$beamtalk_class', Name, ClassId}` and a metaclass object `{'$beamtalk_metaclass', Name, ClassId}`, where `ClassId` is a unique integer (`erlang:unique_integer([positive])` at first registration) stored in the class row. This is candidate O of ADR 0158 §5, the owner's stated preference (D4).

| Event | `ClassId` | Held reference |
|---|---|---|
| Hot reload of the same class | unchanged | `==` to a fresh `Foo`; sees the new methods |
| Rename `Foo` → `Bar` | unchanged; the registrar keeps an alias row `Foo` → id until the next full rebuild of the workspace | resolves to `Bar`; `==` to a fresh `Bar` |
| Class removed | row gone | a send raises `class_not_found` (structured, as a dead class does today) |
| Removed, then a new `Foo` defined | new id | not `==` to the new `Foo`; a send resolves by name to the new class |

- Equality and hashing are structural on the tuple, so `Foo == Foo` holds across reloads, renames and crashes. Ids are per node and per run: nothing persists a class object (ADR 0158, 2026-12-15 amendment), and decoding a class reference from another node resolves the name on the receiving node and installs that node's id.
- Dispatch reads the module from the row by `Name`, as the static call keys already do. The id is for identity only; no hot path reads it.
- Every cache keyed on the class pid (static call keys, the class-method owner memo, the pg group `beamtalk_classes`, `class_name_for_pid`) re-keys on the name.
- The codegen tuple emission and its conformance fixture (`util.rs`) change in the same PR as the runtime, as D2 did.

### 3. `spawn`, `spawnWith:` and the `TestCase` run selectors run in the caller

As ADR 0158 §3 proposed: they need only the name, module and abstract flag from the row. `spawn` already starts actors unlinked. A `native:` actor whose facade `spawn` calls `BackingModule:start_link/1` on the dynamic path would now link to the caller instead of the class process; it is started unlinked instead, as plain `spawn` is, so an actor started from a short-lived process does not die with it. These six selectors leave `PROCESS_BOUND_CLASS_SELECTORS` (`class_info.rs`).

### 4. `new` / `new:` run in the caller when provably safe, otherwise in one shared owner

A user-written class-side `new` or `new:` may create a resource tied to the process that runs it. Today the class process owns it. The `class-method-process-resource` lint cannot be the only safeguard, because it checks a method's own body against a curated table of FFI calls and does not see through helpers: a constructor that calls a helper that opens a port would pass it, and the port would die with whichever caller ran first.

So the decision is made by an allow-list, and a miss costs speed, not correctness:

- **Caller path.** A class-side `new` / `new:` runs in the caller when the compiler can show that everything it does is on a known resource-free list: Value construction, `withAll:`-style forwards to in-caller class methods, `self delegate`, primitives, and FFI calls on a curated **safe** list (`make_ref`, `newAnnouncer:`, pure `lists`/`maps` functions, …), followed through statically resolved Beamtalk sends in the same package. This replaces today's deny-list test (`plain_ffi_forward` accepts any FFI call that is *not* in the process-sensitive table, `hierarchy_queries.rs`) and extends the BT-4464/BT-4475 shapes; `explicit_class_new_builds_in_caller` and `explicit_class_constructor_shape` are its starting point.
- **Owner path.** Anything the compiler cannot show safe runs in **one shared owner process** (`beamtalk_constructor_owner`), started under the runtime supervisor:
  - It runs the constructor and replies; what the constructor creates belongs to it and lives until the node stops, as with the class process today.
  - It runs each constructor inside a `try`: an error goes back to the caller and never crashes the owner.
  - ETS tables it creates get the runtime supervisor as heir, so a crash of the owner does not lose them.
  - A constructor already running in the owner that reaches another owner-path constructor runs it directly (one `self()` check), so nesting cannot deadlock.
  - Calls carry the existing `instantiation_call_timeout`.
  - It counts its calls per class (`beamtalk_constructor_owner:stats/0`), so the next stage has data.
- **Dev/test check.** In development and test builds (not `--optimize`), a constructor taking the caller path is wrapped: before and after, it reads `process_info(self(), [links, monitors])` and `erlang:system_info(ets_count)`. If links or monitors grew, or the table count grew and a scan finds a new table the caller owns, it logs a warning naming the class and selector: the allow-list was wrong. Measured cost: about 100 ns per `process_info` and 160 ns per `ets_count` read, so about 0.5 µs per wrapped call; the owned-table scan (about 77 µs on a node with 319 tables) runs only when the count grew. Timers are not detectable cheaply and are left to the allow-list.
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
Object subclass: Cache
  class new => Cache basicNew setUp: (Erlang my_native openTable)
```

### Staging

| Stage | Lands | Gate |
|---|---|---|
| 1 | §3 (`spawn`, `spawnWith:`, `TestCase` selectors in the caller); `AtomicCounter` on a runtime-owned table; the shared owner and the allow-list for `new` / `new:` (§4), with the dev/test check and the owner's counters | existing suites; **new**: every selector leaving the list is callable with the class process suspended (`sys:suspend`); a test per §4 path |
| 2 | §1 registrar; §2 opaque id; delete the per-class process, recovery, monitor, pid table, owner stamping, self-call guards, session mirroring; re-key pid-keyed caches | ADR 0158 §4's stage (iii) safety net: concurrent-writers test, `just test-repl-protocol`, `just test-corpus`, distribution suites, hot-reload tests; full `just bench-vs-elixir` before and after |
| 3 | If the owner's counters show no use outside the stdlib across the test suites, the examples and the packages (Catalina, Buccaneer, exdura, symphony): delete the owner path and the allow-list, run `new` / `new:` in the caller like every class method, and extend the `class-method-process-resource` lint to them | a separate owner decision with the counter data; until then stage 1's design holds |

## Prior Art

- **Pharo / Squeak.** A class is an ordinary heap object; `Foo new` allocates and nothing owns anything. Identity is object identity, stable across recompiles because the class object is updated in place. Our opaque id plays that role: the reference stays the same object across reloads.
- **Newspeak.** Classes are values produced by evaluating class declarations; there is no global mutable class owner. Supports taking class state out of the class (ADR 0153).
- **Erlang / Elixir.** A module is not a process. Code loading is serialised by the code server, one process for the node, which is the precedent for one registrar. A resource belongs to the process that creates it; a long-lived one goes into a process in the supervision tree. Our caller path is that rule; the shared owner is the compatibility fallback for code written against the old one.
- **Akka / Orleans.** Grains and actors have identities independent of their current activation; a reference resolves to whichever activation is live. Same split as the opaque id: identity in a stable key, location resolved at use.

## User Impact

- **Newcomer:** nothing visible. Classes answer the same messages; errors are the same structured errors.
- **Smalltalk developer:** classes and metaclasses stay objects that answer `name`, `superclass`, `methods`, `new`. A held class reference is equal to a fresh one after a reload or a crash, as in Pharo; today it is not after a crash restart.
- **Erlang/Elixir developer:** observer no longer shows one process per class. Resource ownership follows the BEAM rule for everything except constructors on the owner path, which behave as today.
- **Operator:** fewer processes, no class restart storms, no lazy recovery. One registrar and one constructor owner are new single points of failure; rows and owner-created ETS tables survive their crash through heirs, and only writes or owner-path constructors in flight fail.
- **Tooling:** class identity no longer changes on crash restart, so the LSP and MCP can cache class objects by id.

## Steelman Analysis

### Keep the per-class process (ADR 0158 D3 as written)
- **Operator:** "Crash isolation is per class today: one class's constructor bug kills only its resources."
- **Smalltalk purist:** "A class that is a live process feels like the live image: you can see it and message it."
- **Language designer:** "It works, it is tested, and 0158 already took the cheap wins."

### Pure caller + lint for `new` / `new:` from the start
- **BEAM veteran:** "One rule for every class method, the Erlang rule. No hidden owner, which is exactly what the no-image-mechanics principle bans."
- **Language designer:** "No special case and about 500 fewer lines than the fallback."

### A pool of owners keyed by class hash
- **Operator:** "No single queue for owner-path constructors, and a crash affects only one shard."

### Name-only identity (ADR 0158 candidate T)
- **Language designer:** "No id to allocate or carry; equality is the name, every cache already keys on the name."

### Tension points
- The pure caller rule is the cleanest design, but its safety rests on a lint with a known blind spot (helpers). The allow-list with a fallback trades about 500 lines for making that blind spot a slowdown instead of a lost resource, and stage 3 removes the fallback if the data says it is unused.
- Name-only identity is simpler, but makes a held reference stale on rename and makes the flat namespace permanent; the id costs one integer per class.

## Alternatives Considered

### Keep the per-class process
Rejected: the evidence above shows its cost is per use and per line of code, not in the mailbox, and that what it still provides can be had without it.

### Pure caller + lint for `new` / `new:` now
Deferred to stage 3: correct for all code in the repository today (the only resource-creating class-side constructor in the stdlib and the five example dependencies is `AtomicCounter new:`), but a lint miss in user code silently loses a resource.

### A pool of constructor owners
Rejected for now: more code for a path expected to be nearly unused. The owner's counters will show whether the single queue matters.

### Name-only identity
Rejected: stale references on rename, and the namespace could never become package-qualified without another identity change.

### A per-class lock instead of a registrar
Rejected by ADR 0158 §2: it cannot cover `on_load` registration (BT-5850).

## Consequences

### Positive
- Deletes the per-class process, its recovery, monitor, pid table, owner stamping, 17 self-call guards and session mirroring: roughly 3,000 lines of runtime code and about 70 pid-matching sites.
- Removes per-use identity work from class references, inherited class sends and `isKindOf:`, the source of the gaps in rows 14b, 3e, 12b and 3d.
- Class identity is stable across crashes and renames; held references keep working.
- `spawn` and the `TestCase` selectors no longer queue on a class process.

### Negative
- Two new node-wide processes (registrar, constructor owner), each a single point of failure for its writes or calls in flight.
- Owner-path constructors are serialised node-wide.
- The allow-list must be maintained; a missing safe call sends a constructor to the owner (slower, still correct).
- A large change across runtime, codegen and distribution code.

### Neutral
- The wire format does not change.
- `new` / `new:` keep a special case until stage 3.

## Implementation

Epic to be planned with `/plan-adr`; BT-5940 (parked "Remove the per-class process") becomes the stage 2 issue.

- **Compiler** (`beamtalk-core`): allow-list classifier replacing `plain_ffi_forward`'s deny-list test; `PROCESS_BOUND_CLASS_SELECTORS` loses six selectors in stage 1.
- **Codegen** (`beamtalk-codegen`): class and metaclass tuple emission with the id; conformance fixture.
- **Runtime**: `beamtalk_class_registrar` (new), `beamtalk_constructor_owner` (new), `beamtalk_class_dispatch` routing, `beamtalk_class_shadow_flags` and derived-cache re-keying, deletion of `beamtalk_object_class`, `beamtalk_class_dispatch_recovery`, `beamtalk_class_monitor` and the pid table.
- **Stdlib**: `AtomicCounter` on a runtime-owned table.
- **Docs**: `docs/beamtalk-language-features.md` § Where a class method runs and the process-bound list.

## Migration Path

No user code changes. A class-side constructor that relies on the class process owning what it creates keeps working through the owner path. If stage 3 is accepted, such constructors get the lint warning and move their resource into an Actor.

## References
- Related issues: BT-5940, BT-5850, BT-4464, BT-4475, BT-5275, BT-6687
- Related ADRs: ADR 0158 (reopened here), ADR 0142, ADR 0153, ADR 0126 (distribution), ADR 0036 (metaclass tower)
- Benchmarks: `benchmarks/vs-elixir/results/bench-main-ad7388a88.md`, `just bench-vs-elixir-benchee` with `BENCHEE_ROWS=16c BENCHEE_PARALLEL=1,4,8,16`
- Principles: `docs/beamtalk-principles.md` §4
