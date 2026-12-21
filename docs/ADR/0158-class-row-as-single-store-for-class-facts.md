# ADR 0158: The ETS Class Row as the Single Store for Class Facts, and the Future of the Per-Class Process

> **Amended (2026-12-15), the "accept old" window of D2 is closed (BT-6238).** The legacy in-memory class and metaclass shapes (`{beamtalk_object, 'Foo class', Mod, Pid}` and the `'Metaclass'`-tagged tuple) are no longer accepted: `beamtalk_class_object:from_legacy/1` and `legacy_shape/1` are deleted, and `classify_receiver/1`, `beamtalk_wire:localise_class_object/1` and the wire encoder handle only the current shapes. Such a tuple is now an ordinary actor-shaped record. The window closed after v0.8.0, on the owner's decision (no old nodes are running). Nothing persisted can hold the old shapes: the workspace changelog is JSONL, the shape, signature and findings stores are in-memory ETS, and the runtime writes no `term_to_binary`, DETS or `disk_log` data. The cost accepted: nodes from before BT-5939 can no longer exchange class objects with current nodes. The rest of D2, the tags, the by-name wire terms and the unchanged `?BT_WIRE_VERSION`, stands.

> **Amended (2026-12-15), the class row carries the xref inputs (BT-6346).** The class publishes `method_xref` and `state_var_xref`: exactly what `beamtalk_class_publish` forwards to `beamtalk_xref:register_class/2` and `register_state_vars/2` (`publish_class/5`, `xref_inputs/1`). They live in their own owner-stamped table keyed by class (`beamtalk_class_xref_inputs`), next to the per-method record tables and written ahead of the row, not as row fields: they are the largest thing a class publishes, and every whole-row read (`row/1`, the folds, the `new` and class-dispatch fast paths) would copy them. `beamtalk_xref` is a derived index with no heir; `init/1` replays the rows of every loaded class, so a crash of the index loses nothing and no read-time scan refills it (D11 and D12 of `docs/development/system-navigation-native-wrappers.md`). That table is the only copy of these inputs: the class process never held them, and the index is rebuilt from them rather than keeping a second store. The one later writer is `beamtalk_class_metadata:drop_xref_method/3`, which removes a purged class-side method, so the index and its source lose the same method (`beamtalk_class_publish:purge_xref_method/3`). A rename publishes `[]` for both, because the index keeps no rows under the new name. The cost is the memory of that table, measured in the BT-6346 PR. A class whose process is dead and waits for its auto-restart is not replayed (it is not in `loaded_class_entries/0`); its rows return when it restarts.

> **Superseded in part (2026-12-21): D3, D4 and D5 are superseded by [ADR 0167](0167-remove-the-per-class-process.md) (Accepted).** The per-class process is removed, class identity is the name, and `new` / `new:` run in the caller when provably safe, otherwise in a per-class constructor owner. D1 and D2 stand.

## Status
Accepted (stages (ii)-writes and (iv) only; process removal deferred) (2026-12-09)

The owner decided on 2026-12-09 to accept only the parts of this ADR that stand on their own: atomic whole-row class-row writes, and a tagged class-object tuple that keeps the pid. Removal of the per-class process (stage (iii)), class identity without a pid, and moving `new` / `new:` out of the class process are **deferred**, not rejected. Stage (i), the read-clause deletion half of stage (ii), and stage (v) are not accepted by this decision and need their own go-ahead. See [Owner decisions](#owner-decisions-2026-12-09), which governs wherever the proposal text below says otherwise.

## Context

### The problem

A class at runtime is a `gen_server` (`beamtalk_object_class`) whose state is `#class_state{}`, 23 fields (`beamtalk_object_class.erl:104-152`) *(read)*. The same facts are kept in four other places:

| Store | Role |
|---|---|
| `#class_state{}` in the class process | nominal truth |
| the class process's dictionary | mirror for self-calls (`beamtalk_class_name`, `_module`, `_is_abstract`, `_field_defaults`, `_instance_methods`; `beamtalk_object_class.erl:921-925`) |
| ETS `beamtalk_class_metadata` row, plus per-method record, runtime-fun and subclass-index tables | the mirror every other reader uses |
| ETS reverse indexes (`beamtalk_class_pids`, `beamtalk_loaded_classes`, backing-module index) | lookups |
| derived cache, per-process memos, `persistent_term` shadow flags and static-call maps | three caches with three invalidation schemes |

Readers go "ETS first, `gen_server:call` fallback" (`beamtalk_object_class_read.erl`). BT-5908 (beamtalk#6172) made the row atomic **for registration and reload**: `beamtalk_class_metadata:publish/3` builds the whole row and writes it in one `ets:insert`, and its two callers are `init/1` and the reload path (`beamtalk_object_class.erl:926` and `:2127`). That is the precondition for this ADR: a row that is complete on every insert can be the truth, and a row written in ten steps could only ever be a mirror. It does not cover every write. `rename_class` (`:1213-1240`: `insert/5` with the reflection fields `undefined`, then eight writes), `set_doc` (`:1137`), `set_method_doc`, `put_method`, `put_class_method` and `remove_class_method` still go through `publish_reflection/1` and `ets:update_element`, field by field. Making those whole-row is stage (ii) work, not something already done.

ADR 0153 §5 says the class process "stays, as the owner of the class object: registration, metadata, reload, the method tables. Whether the process-bound selectors can leave it is a separate question, not decided here." This is that question.

### What the process costs today

Counted from the code, not from the issue text. Counts are of what I counted, with the method stated, and an independent recount differs slightly (self-call guard lines 17 code + 11 comment here against 23 non-comment by a looser grep; 73 against 71 across `beamtalk_runtime/src`; 41 against 38 test files using `beamtalk_test_class`; 36 against 39 `is_class_name` / `is_class_object` sites; about 70 pid pattern sites in 28 files against 95 in 30). The orders of magnitude, not the units, carry the argument:

- **Self-call guards.** The issue says 64 `=:= self()` / `calling_self` guards. That does not reproduce. Across `beamtalk_object_class*.erl`, `beamtalk_class_*.erl` and `beamtalk_dispatch.erl` there are 17 guards in code (23 lines by a looser grep) plus about 11 in comments. Over all of `beamtalk_runtime/src`, including actors and supervisors, there are 73 matching lines. Each guard avoids a `gen_server:call` to oneself (`beamtalk_object_class.erl:354,366,407,1745`; `beamtalk_class_dispatch.erl:206-212,389,1294`; `beamtalk_class_dispatch_self.erl:166`) *(read)*. The number is smaller than the issue says. The reason for them is real.
- **Crash recovery machinery.** `beamtalk_class_dispatch_recovery` (217 lines), `beamtalk_class_monitor` (336 lines, restart budget 3 per 30 s), the `beamtalk_class_pids` pid→name table that keeps up to 8 dead incarnations per class, owner-stamped rows with `delete_if_owner`, and `beamtalk_class_sup` (`simple_one_for_one`, `temporary`, intensity 0) *(read)*. Together with `restart_class` they exist so that a class object holding a dead pid can find its class again.
- **Stale references.** A class object is `#beamtalk_object{class = 'Foo class', class_mod, pid}` (`beamtalk.hrl:58`). It embeds the pid. After a restart, a held reference holds a dead pid and recovers lazily on the next send. It is not `==` to a freshly fetched `Foo`, and its `hash` (`erlang:phash2` over the whole tuple, `beamtalk_object_ops.erl:157-158`) differs *(read; the inequality is inferred from structural equality)*.
- **Selector resolution in twelve places.** The issue says eight. A survey finds twelve or more distinct selector→implementation resolvers (table in [§6](#6-one-resolver)), several documented as "twin" or "mirrors" (`beamtalk_dispatch.erl:458`, `beamtalk_class_dispatch.erl:1956`, `beamtalk_hierarchy_docs.erl:74`).
- **Cost per new fact.** A new class fact needs a `#class_state{}` field, a row field, a publish step and an invalidation.

### What the process is still needed for

`beamtalk_object_class` has 33 `handle_call` clauses, one `handle_cast` and an empty `handle_info` *(read)*:

| Kind | Count | Clauses |
|---|--:|---|
| **Read**, servable from the row and the method-record tables today | 20 | `methods`, `superclass`, `class_name`, `module_name`, `get_module`, `method`, `class_method`, `get_method_return_type`, `get_class_method_return_type`, `instance_variables`, `field_defaults`, `is_sealed`, `shape_version`, `is_typed`, `is_internal`, `is_abstract`, `get_local_class_methods`, `get_instance_methods`, `get_doc`, `initialize` (constant `{ok, nil}`) |
| **Write**, read-modify-write of `#class_state{}`, already publishing to ETS | 8 | `rename_class`, `put_method`, `put_class_method`, `remove_class_method`, `update_class`, `set_doc`, `set_method_doc`, `is_constructible` |
| **Execute** user or instantiation code | 5 | `spawn`, `new` (abstract), `new`, `class_method_call` (two shapes) |

`beamtalk_object_class_read.erl` already answers most of the 20 reads from ETS and calls the process only on a miss. So the process is a read path in name only. What it still provides is: a single writer, the run-in-class-process route for the process-bound selectors, and the pid that is the class object's identity.

Two fields of `#class_state{}` are not in the row: `shadowed_class_methods` (the BT-4438 stash `remove_class_method` uses to restore a selector a runtime fun replaced, read only at `beamtalk_object_class.erl:1864-1985`) and `is_constructible`, a lazy cache that `ensure_is_constructible` recomputes from the module (`beamtalk_class_instantiation.erl:874-899`). The first would have to move into a row or side table. The second is recomputable.

### Why the process-bound list is shorter than ADR 0153 says

ADR 0153 §5 gives three reasons for the process-bound selectors. Reading the code, two of the three are out of date and the third is half-true *(read)*:

| Selectors | ADR 0153 §5 reason | What the code shows |
|---|---|---|
| `new`, `new:` | "`basicNew` / `basicNewWith` read the class name and module from the class process's dictionary" | **That reason is out of date; a different one is real.** The compiled `basicNew` / `basicNewWith` bodies pass a closure-captured class name and module to `class_self_new` (`intrinsic_bodies.rs:405-446`). The pdict is read only on a class's send to itself and in `generic_field_defaults` (`beamtalk_class_instantiation.erl:530`), which falls back to the row. What keeps `new` off the caller today is `call_new` (`beamtalk_object_class.erl:1468-1539`): `constructor_shadowed`, `has_class_new_in_chain` (a superclass walk by `gen_server:call`, with a `SuperPid =:= self()` guard at 1745), `inherits_user_class_new` and the `is_constructible` cache. All of these can be answered from the row. **The real reason is resource ownership:** a user-written `class new` or `new:` that creates something tied to the calling process (`ets new:`, `spawn_link`, `gen_udp open:`, a link or monitor) must make it in a process that outlives the caller. The class process is that owner, and `AtomicCounter new:` depends on it (`docs/beamtalk-language-features.md:1460-1465`, ADR 0142's BT-4464 amendment, ADR 0153:147). The `class-method-process-resource` lint deliberately does not inspect process-bound selectors. The caller already builds directly where the body is a plain FFI forward outside the curated table (`lookup_direct_constructor`, `beamtalk_class_dispatch.erl:214-247`) |
| `startLink`, `startLink:` | "same" | **These are not class selectors.** No stdlib `.bt` file defines a class-side `startLink`. `startLink:` appears only as an FFI call, `(Erlang beamtalk_supervisor) startLink: self`, inside `supervise` (`stdlib/src/supervisor.bt:124`, `stdlib/src/dynamic_supervisor.bt:69`), and `supervise` already starts in the caller (ADR 0135 §1, `beamtalk_class_dispatch.erl:146-161`). The entry on the list keeps a user-defined class-side `startLink` in the class process |
| `spawn`, `spawnWith:` | "dedicated clauses" | True: `beamtalk_class_dispatch.erl:248-255` calls `gen_server:call(P, {spawn, Args})`, handled at `beamtalk_object_class.erl:995`. But `do_handle_spawn` (`beamtalk_class_instantiation.erl:117-185`) needs only the name, module and `is_abstract`, all in the row. `safe_spawn` is unlinked by default (`beamtalk_actor.erl:~505-540`), so no link to the class process is created. Supervisor and DynamicSupervisor classes already start in the caller (`beamtalk_class_dispatch.erl:151-161`) |
| `supervise`, `spawnAs:`, `spawnWith:as:` | already started in the caller (ADR 0135 §1; `beamtalk_class_dispatch.erl:146-153`) | Nothing to change: they are on the list but do not run in the class process |
| `runAll`, `runAll:`, `run:`, `run:method:` | "need the gen_server's `noreply`" | `beamtalk_test_case:spawn_test_execution/6` (`runtime/apps/beamtalk_stdlib/src/beamtalk_test_case.erl:1446`) already spawns a fresh process and answers the original caller with `gen_server:reply`. The run itself is not in the class process. Only the reply plumbing is |

So the issue's suspicion that the reasons "look incidental" is correct for `spawn`, `spawnWith:` and the `TestCase` selectors, and for the bookkeeping behind `new`. It is **not** correct for `new` and `new:` as a whole: they keep a real reason, resource ownership, that the issue and ADR 0153 §5 do not name. The blockers are listed in [§3](#3-how-new-new-and-spawn-run-in-the-caller).

### Constraints

- Hot reload and ClassBuilder must keep working (ADR 0084, ADR 0142).
- Class objects (`Foo class`-tagged) already cross the wire by name, but **metaclass objects do not**: they cross with the class pid (BT-5275, parked by the owner on 2026-11-26), and raw-term paths (FFI, `erpc` results, raw messages) ship the in-memory tuple. Any identity change that touches the tuple is therefore a format change on those paths. See [§5](#5-class-object-identity).
- The `ThreadedIr`, banned-pattern and "no duplicate implementations" rules in `AGENTS.md` apply to anything built from this.
- A class's static call sites read `persistent_term` inline from generated Core Erlang (ADR 0142). Whatever replaces them must not slow that read.

## Decision

### Owner decisions (2026-12-09)

These are the decisions. The numbered sections below are the analysis and design they draw on; where a section proposes something these decisions do not accept, it is **not decided**.

**D1. Accepted: every class-row write is atomic (stage (ii), writes only).** `rename_class`, `set_doc`, `set_method_doc`, `put_method`, `put_class_method`, `remove_class_method`, and any other per-field or multi-step writer found when the work is done (`update_class` and the lazy `is_constructible` write are checked and either converted or recorded as already whole-row) publish a whole row in one `ets:insert`, built from `reflection_view(State)` plus the module's `__beamtalk_meta/0`, as BT-5908 did for `init/1` and reload (see [§1](#1-the-row-is-the-only-store-it-is-written-by-one-whole-row-insert)). No `publish_reflection/1` + `ets:update_element` field-by-field path remains. This stays inside the per-class process: the process is still the single writer, so no registrar or lock is added. Deleting the `#class_state{}` read clauses, the pdict mirror and moving `shadowed_class_methods` / `is_constructible` are **not** part of D1 (they were the other half of stage (ii)); the writes become atomic first, and that is enough to make the row never torn. Safety net: the BT-5908 concurrent-publish test extended to each writer, with readers asserting whole-row consistency, and `beamtalk_class_publish_pin_tests`.

**D2. Accepted: class and metaclass objects get an explicit tuple tag, keeping the pid (candidate T+, [§8](#8-a-class-objects-own-tuple-tag), stage (iv)).** A class object is `{'$beamtalk_class', Name, Pid}` and a metaclass object is `{'$beamtalk_metaclass', Name, Pid}`. This removes the `" class"` suffix string check (`classify_receiver/1` becomes a tuple-tag match; `is_class_name` / `is_class_object` and the hand-rolled suffix checks go) and names metaclass objects, so metaclass objects cross the wire **by name** like class objects. That fixes the metaclass part of BT-5275. Wire and mixed-version rule:

- Class objects keep the existing wire term `{'$beamtalk_class_ref', Name}`: nothing changes for any peer.
- Metaclass objects are encoded as the new wire term `{'$beamtalk_metaclass_ref', Name}` and resolved against the receiving node's registry on decode, with `class_not_found` if the receiving node lacks the class, exactly as class refs are.
- **Accept old, send new** (the BT-5265 precedent). Decoders and `classify_receiver` accept the legacy in-memory shapes (`{beamtalk_object, 'Foo class', Mod, Pid}` and the `'Metaclass'`-tagged tuple) for at least one release, so an old peer's raw-term traffic still classifies. Senders emit only the new shapes.
- `?BT_WIRE_VERSION` is **not** bumped: the check accepts exactly one version, so a bump would make old and new nodes refuse every envelope from each other. The cost is accepted and documented: a peer on a release without this change decodes `{'$beamtalk_metaclass_ref', Name}` as a plain tuple, which degrades a metaclass object it receives (today it receives a pid that resolves to nothing useful on that node). The CHANGELOG and the BT-5275 limit note in language features are updated to say so.
- Raw-term paths (FFI, `erpc` results, raw messages) ship the in-memory tuple, so they carry the new tag. `local_class_pid/3` and `ensure_local_class_object` (BT-5274) are extended to patch the pid slot of the new tuples and to patch metaclass objects, which they skip today; they are not deleted, since the pid is still there.
- The codegen tuple emission and its conformance fixture (`util.rs:89,521`) change in the same PR as the runtime; the fixture, not a comment, enforces that Rust and Erlang agree on the tag.
- New test: a two-node test that a metaclass object arrives as the receiving node's metaclass; plus a legacy-shape acceptance test.

**D3. Deferred: removal of the per-class process (stage (iii)).** Not done until real code shows the class process is a bottleneck. What would reopen it: measured class-side send, `new` and `spawn` rates on the hot paths of real packages, starting with `beamtalk-exdura` and `beamtalk-symphony`, showing the per-class `gen_server` mailbox (not the work the call does) as a significant share of time or as queue growth, for instance a class process mailbox length that grows under load, or class-side sends on a hot path costing more than an in-caller call by a margin the package owners care about. The `benchmarks/dispatch-overhead` harness gains a class-side `gen_server:call` row so there is a baseline when that happens. Without such a measurement the questions in [Questions for the owner](#questions-for-the-owner) stay closed.

**D4. Deferred with D3: class identity without a pid.** If it is reopened, the owner's preference is an **opaque class id** (candidate O, [§5](#5-class-object-identity)), not the bare name, so that renames and stale references resolve. D2's tag is compatible with it: the pid slot is the one that would change.

**D5. Resource ownership of `new` / `new:`: they stay in the class process for now.** `AtomicCounter new:` and every constructor that creates a process-tied resource keep working as documented. BT-4475's caller-side path for an explicit class-side `new:` continues unchanged. Hybrid G and the shared resource-owner process stay as the candidates if D3 is reopened.

**D6. Benchmarks.** The fixed original `benchmarks/derived-cache/bench_fetch.escript` is kept; there is no duplicate copy (done in this PR).

The rest of this section is the original proposal, kept as the record the decisions were made from.

### Proposal (not decided except as D1-D6 say)

This section is the **proposal**. Items marked **(owner)** are resolved by D1-D6 above or are deferred with D3.

### 1. The row is the only store. It is written by one whole-row insert

Answer to the first question: **yes**, with three changes so that nothing is read from `#class_state{}`. The row is built from `reflection_view(State)` plus the module's `__beamtalk_meta/0`, not from `ClassInfo` alone (`beamtalk_class_publish.erl`, `beamtalk_object_class.erl:926,2127`). Every write path ends in one such insert (the stage (ii) work noted in the Context):

- `shadowed_class_methods` is deleted with `put_class_method`. It is written only by `call_put_class_method` (`beamtalk_object_class.erl:1342`), which has no production caller *(inferred from grep)*, so in production the stash is always empty. If the implementing issue finds a production writer, the stash becomes a field on the per-method record of the runtime fun that replaced the selector, because it is keyed by selector and must change atomically with that record.
- `is_constructible` moves into `beamtalk_class_derived_cache` under a `{constructible, Class}` key. It is **not** computed at publish time: publish runs during `on_load`, and `ensure_is_constructible`'s own docstring says it cannot be computed during `init` (it asks the module, which is still loading; §2 names that call as a deadlock hazard).
- The process-dictionary mirror is deleted. Self-call guards that read it fall away with stage (iii). Until then they read the row.

Per-method records and runtime funs cannot ride in the same insert (BT-5908 orders them around it: new entries before the row, stale entries after). That ordering is the one exception to "one insert", and it stays. No reader today needs a version to detect a torn row-plus-records view, so this ADR does not add one. If stage (ii) finds one, it adds a version then.

### 2. Writers go through a synchronous registrar, not a process per class **(owner: only if the process is removed)**

If the process stays (Option B below), nothing changes: its mailbox is the writer lock. If it goes (Option C), something has to serialise class writes, and the code says a lock cannot do it for the main writer:

- **`on_load` registration must be lock-free (BT-5850, `beamtalk_class_builder.erl:161-170`).** The workspace loader already holds the class's lock when it loads, so taking it again deadlocks, and "a lock taken from an arbitrary loading process risks deadlock against an edit that is itself waiting on that load". A second hazard comes from the same fact: a lock holder that calls into the module while its `on_load` is still running blocks on the code server, while the `on_load` waits for the lock. `ensure_is_constructible` recomputes from the module, so it is such a caller.
- So a per-class `beamtalk_fifo_lock:with_lock/3` (`beamtalk_fifo_lock.erl:101`; node-local, bounded wait, **not re-entrant**: a nested take of one key raises `{recursive_lock, Key}`) can serialise the *edit* writers (`rename`, `remove_class_method`, `set_doc`, removal) but **not** `on_load`. A lock-only design would leave the busiest writer outside it: a reload (a legitimate second registration, today `{already_started, _}` then `update_class`, serialised by the mailbox) would interleave with an edit's multi-table publish.
- The workspace class edit lock (`beamtalk_workspace_class_lock`: FIFO, re-entrant, ordered keys) is a **workspace** feature, reached through `beamtalk_workspace_callback:with_class_edit_lock`. With no workspace registered, `Fun()` just runs. It orders edits by people and tools and stays a layer above whatever the runtime uses.

**The design that survives is one synchronous registrar `gen_server`** (one for all classes, or one per package):

- Every writer calls it and waits for the reply: `on_load` registration, ClassBuilder registration, `update_class`, `remove_class_method`, `rename`, `set_doc`, `set_method_doc`, removal, `restart_class`. A cast is not enough. Today `start` returns after `init/1` has published, and callers rely on that, so the registrar replies only after the whole-row publish.
- **Register-or-update is one operation.** The registrar decides create versus update under its mailbox, replacing today's `{already_started, _}` race (`beamtalk_class_builder.erl:258-269`). So a hot reload is not a duplicate that "loses at the claim": it is the update branch. No separate claims table is needed, and readers never see a half-filled row, because the registrar writes the row once, whole, in its own process.
- **The registrar never calls into the module being loaded.** The loading process builds everything from the module's `__beamtalk_meta/0` and sends it as an argument. The registrar does not call `Module:...`, does not call `ensure_is_constructible`, and does not wait on anything an `on_load` holds. This is a requirement, not a detail: a call into a module whose `on_load` is blocked on the registrar deadlocks.
- Read-modify-write paths (`call_put_method`, `call_put_class_method`, `do_remove_class_method`, `set_method_doc` rebuild all records from a snapshot) run inside the registrar and re-read the row there.
- Shadow-flag writes already take a per-tag FIFO lock (`beamtalk_class_shadow_flags.erl:461,473`). The order is fixed as *registrar outside, shadow-flag tag lock inside*, and stated in the module docs.
- Table ownership is not a new problem: the metadata tables already have an heir owned by the app master (`beamtalk_class_metadata.erl:40-46`), so rows outlive any class process today and would outlive none.

The writer set is small and known: the list above, with `beamtalk_class_builder.erl:267`, `beamtalk_bootstrap_stub.erl:73`, `beamtalk_class_refactor.erl:221,1085` as the call sites. `put_method` and `put_class_method` have no production caller outside the module *(inferred from grep)*, so they can become test helpers or go.

The cost is one `gen_server` hop on every class write and one mailbox shared by unrelated classes. Class writes are rare (loads, edits, reloads), so this is small. The registrar is also a single point of failure that the per-class processes are not: if it crashes, writes fail until it restarts, and a write in flight is lost. Reads are unaffected, because the rows live in ETS under the heir.

**(owner)** only whether to remove the process at all. If yes, the registrar is not a free choice among equals: the per-class lock cannot cover `on_load`.

### 3. How `new`, `new:` and `spawn` run in the caller

Answer to the third and fourth questions. They split into things the row can answer and one thing it cannot.

**What the row can answer.** For `spawn`, `spawnWith:`, the abstract check and the `TestCase` run selectors, a caller needs only:

| Need | Source |
|---|---|
| abstract check (`abstract_class_error`) | `lookup_is_abstract/1`, already exists |
| name and module | row |
| `constructor_shadowed`, `inherits_user_class_new` | row facts that already exist: `defines_user_class_new0/1`, `constant_class_methods` and `caller_safe_primitives` (BT-4409/BT-4479, BT-4363, BT-4493; not BT-5908) |
| `has_class_new_in_chain` | one resolver call ([§6](#6-one-resolver)) instead of a `gen_server` walk |
| `is_constructible` | derived cache or publish-time, per [§1](#1-the-row-is-the-only-store-it-is-written-by-one-whole-row-insert) |
| `spawn` | `beamtalk_class_instantiation:handle_spawn/4`, called directly. The spawned actor is unlinked by default, so no link to the class process is lost |
| `TestCase` `runAll` etc. | `spawn_test_execution/6` with the caller as the reply target; the `noreply` disappears |

These are safe to move, with one visible difference: for a `native:` actor on the dynamic path the facade `spawn` calls `BackingModule:start_link/1`, so the **link moves from the class process to the caller** (the static path already links the caller). An actor started this way from a short-lived process now dies with it. Everything else is identical for the user; only the process that executes it changes.

**An explicit class-side `new:` already runs in the caller in one case** (BT-4475): when codegen leaves `new:` off the class's published process-bound selectors (`ClassInfo::in_caller_new1`, `explicit_class_constructor_shape`; `beamtalk_class_dispatch.erl:228-247`, `send_in_caller_or`), the send runs the class method in the caller behind the usual guard, and everything else keeps the `gen_server` path. So the question below is not "may a constructor ever run in the caller" but "what is the rule for the ones that may create resources"; the existing shape test is the seed of owner option 2.

**What the row cannot answer: who owns what a constructor creates.** A class-side `new` or `new:` written by a user can create a resource tied to the process that runs it: an ETS table, a linked process, a port, a monitor, a timer. Today the class process runs such a constructor, so the resource belongs to the class and lives as long as it does (`AtomicCounter new: #x` creates a table that stays after the REPL evaluation that asked for it ends). Run in the caller, the resource dies with the caller. The documented rule keeps these constructors in the class process on purpose (`docs/beamtalk-language-features.md:1460-1465`; ADR 0142 BT-4464 amendment; ADR 0153:147), and the `class-method-process-resource` lint does not inspect process-bound selectors (language features, v1 limits). So moving `new` and `new:` wholesale into the caller is **not** a bookkeeping change. It is a change to a documented language rule, and it changes the compile error shown for blocks passed to `new:` (language features, line 3912). That is the owner's decision, not this ADR's.

Options for the owner, if the class process goes (stage iii), because stage (iii) removes the long-lived owner altogether:

1. Keep `new` and `new:` on the process-bound list and keep one owning process, either per class that declares a resource-creating constructor (the hybrid, [Alternative G](#g-hybrid-keep-a-process-only-where-a-constructor-owns-resources)) or one shared "resource owner" process for all classes.
2. Move them to the caller and extend the lint to cover `new` / `new:`, so a resource-creating constructor is a compile-time warning that points at an `Actor`, as for every other class method. `AtomicCounter` would be reworked to hold its table in an actor.
3. Keep them as they are and never do stage (iii).

Other blockers, to be dealt with in the stage that moves the selector:

- `beamtalk_dispatch_caller_pid` is set only in the class process.
- `instantiation_call_timeout` and the 5-minute test timeout are `gen_server:call` timeouts. An in-caller run has no bound unless the caller adds one.
- `ClassSelf.pid` still identifies the class to static call keys, the pg group `beamtalk_classes` and `class_name_for_pid`. These move under [§5](#5-class-object-identity), not under this stage.

The process-bound list in `class_info.rs:489-503` has 13 selectors: `new`, `new:`, `startLink`, `startLink:`, `spawn`, `spawnWith:`, `supervise`, `spawnAs:`, `spawnWith:as:`, `runAll`, `runAll:`, `run:`, `run:method:`. *(ADR 0153 cites lines 507-539, which no longer match.)* Of these, `supervise`, `spawnAs:` and `spawnWith:as:` already start in the caller and are on the list only to keep their routing; `spawn`, `spawnWith:` and the four `TestCase` selectors can leave the list under this ADR's proposal without touching the resource-ownership rule; `new`, `new:`, `startLink`, `startLink:` stay until the owner answers the question above.

```beamtalk
// What a held class reference does today, after a crash restart of Counter's
// class process (the case stage (iii) with name-keyed identity would change).
// REPL, illustrative: the stale reference answers, via lazy recovery, but is
// no longer equal to a freshly fetched one.
held := Counter.               // => Counter
// ... Counter's class process crashes and is restarted ...
held spawn.                    // => a Counter   (recovery: noproc -> restart_class -> retry)
held == Counter.               // => false        (old pid in the tuple; true under N, O and T)
```

```beamtalk
// Unchanged for users in every option:
c := Counter spawn.            // => a Counter
SampleTestCase runAll.         // => a TestResult
Shape new.                     // => Error: Shape is abstract (instantiation_error), same as today
```

### 4. Staging

The issue proposes (i) `new`/`spawn` in the caller, (ii) delete `#class_state{}` reads, (iii) drop the process. I agree with the order and add what each lands on its own and what protects it.

| Stage | Lands | Independent? | Safety net (existing unless marked new) |
|---|---|---|---|
| (i) `spawn`, `spawnWith:` and the `TestCase` run selectors in the caller; shrink `PROCESS_BOUND_CLASS_SELECTORS` by those six; answer the abstract, constructible and chain checks of `new` from the row. **`new` / `new:` stay process-bound** | removes calls into the process from the paths that do not own resources; fixes the ADR 0153 §5 table | yes, and invisible to users | `stdlib/test/*` BUnit suites, `just test-stdlib`, `beamtalk_class_instantiation` EUnit, ADR 0142 in-caller tests; **new**: a test that every selector removed from the list is also callable with the class process suspended (`sys:suspend`), proving the call never reaches it; and a `dispatch-overhead` row for a class-side `gen_server:call`, which the harness does not have today |
| (ii) read-only clauses answered from the row; `#class_state{}` reads deleted; `shadowed_class_methods` and `is_constructible` moved; pdict mirror deleted | process is a writer only | yes, after (i) | `beamtalk_class_metadata_tests`, `beamtalk_object_class_tests`, `beamtalk_class_publish_pin_tests` (its fixtures are pinned to the write order), `beamtalk_hot_reload_tests`; **new**: a property test that, for every class in the stdlib, each of the 20 read clauses returns the same value from the row as from `#class_state{}`, run before the clauses are deleted |
| (iii) drop the per-class process: registrar or lock for writers, `on_load` writes the row (lock-free, [§2](#2-writers-go-through-a-synchronous-registrar-not-a-process-per-class-owner-only-if-the-process-is-removed)), delete recovery, monitor, pid table, owner-stamping, session-context mirroring (`beamtalk_class_session`), the 17 guards | the large deletion | needs the owner's decisions on identity ([§5](#5-class-object-identity)), on resource ownership ([§3](#3-how-new-new-and-spawn-run-in-the-caller)) and on whether to do it at all | all of the above plus `just test-repl-protocol`, `just test-corpus`, the distribution suites (`beamtalk_dist_*`), **new**: a concurrent-writers test (N processes republishing, adding and removing methods on one class, readers asserting whole-row consistency, as BT-5908 did for `publish/3`) |
| (iv) class objects get their own tuple tag (T+, keeps the pid) | removes the `" class"`-suffix read on every send; names metaclass objects (BT-5275) | **no**: independent of (iii), but a format change on raw-term paths **(owner)** | codegen conformance fixture (`util.rs:89,521`); `beamtalk_dist_class_ref_entry_tests`; **new**: a two-node test that a metaclass object arrives as the receiving node's metaclass |
| (v) one resolver; the cache change | see [§6](#6-one-resolver) and [§7](#7-caches) | mostly independent of (iii) | dispatch-overhead and derived-cache benchmarks, below |

Stages (i) and (ii), *as scoped above*, shrink the process to a writer and its resource-owning constructors, and leave class identity and the constructor rule alone, so they carry no wire, identity or language-rule risk. They are worth doing even if the owner decides to keep the process, because they delete code that exists only to route around it.

### 5. Class object identity

Answer to the fifth question. This is the decision most likely to need the owner.

**Today.** A class object is `{beamtalk_object, 'Foo class', FooMod, ClassPid}`. Receiver kind is decided by `beamtalk_message_dispatch:classify_receiver/1` (`beamtalk_message_dispatch.erl:~347-377`): not a `#beamtalk_object{}` → primitive; class field `'Metaclass'` → metaclass; `is_class_name(ClassField)`, which is an atom-suffix check done by a guard with `binary_part` (`beamtalk_class_registry.erl:~750-768`), → class; otherwise actor or dead. About 36 call sites use `is_class_name` / `is_class_object` and about 12 more hand-roll the suffix. The pid slot is read at about 70 pattern sites in 28 files.

**Distribution is pid-free for class objects, and not for metaclass objects.** ADR 0126 §5.1/§5.5 and `beamtalk_wire.erl:~364` encode a class object as `{'$beamtalk_class_ref', ClassName}` and resolve it against the *receiving* node's registry on decode, raising `class_not_found` if the receiving node does not have it. The reason, given there, is that shipping a remote class pid would silently run blocks on the peer (spike BT-3579). But `encode_beamtalk_object/2` decides "class object" with `beamtalk_class_registry:is_class_object/1`, which tests the `" class"` suffix of the tag. A metaclass object is tagged `'Metaclass'`, so it takes the actor branch and keeps its pid: `beamtalk_wire:encode({beamtalk_object, 'Metaclass', beamtalk_metaclass_bt, Pid})` returns `{ok, {beamtalk_object, 'Metaclass', beamtalk_metaclass_bt, Pid}}` *(measured at this head)*. `localise_class_object/1` has the same suffix test, so the BT-5274 patch-up for raw paths skips metaclass objects too. **This is the known and parked BT-5275**: the owner parked it on 2026-11-26 because the fix needs the class name in the in-memory metaclass representation (about 25 runtime and codegen files) and degrades 0.6.0 receivers, and recorded the limit in the CHANGELOG and language features. It is the same representation change this section is about, which is why this ADR does not file a second bug for it.

So the wire statement is: **class objects are pid-free on the wire; metaclass objects are not; and every raw-term path (FFI, `erpc` results, raw messages) ships the in-memory tuple whatever the codec does.** Consequences for the choice below:

- Any of N, O or T changes what those raw paths carry, so each is a format change for them, not only an in-memory change.
- A metaclass object is named only by its pid today, so removing the pid forces a new wire shape for metaclass objects. That shape is BT-5275's option 1 (name in the metaclass tag) or an equivalent, and it brings the mixed-version question BT-5275 recorded: a peer on 0.6.0 matches only `{'$beamtalk_class_ref', Name}` and would walk a new term as a plain tuple; bumping `?BT_WIRE_VERSION` makes the two versions refuse every envelope from each other (the check accepts exactly one version). The BT-5265 precedent (accept old forms, send the new form, the older peer degrades) is the likely answer, and it is a policy call for the owner.
- What a pid-free identity would delete is the compensating code for the raw paths: `local_class_pid/3` and `ensure_local_class_object` (`beamtalk_message_dispatch.erl:~379`, `beamtalk_wire.erl:~120-150`, BT-5274). It would also close BT-5275 as a side effect, if the metaclass shape carries the name.

The REPL and MCP JSON render class objects by name (`beamtalk_repl_json.erl:249-255`).

**If the process goes, what is a class object?** There are three candidates:

| Identity | Shape | Receiver kind | Rename | Held reference after reload |
|---|---|---|---|---|
| **P. pid (today)** | `{beamtalk_object, 'Foo class', Mod, Pid}` | atom suffix | ordinary class: a **new pid** is installed and the old one stopped; ClassBuilder class: pid kept | reload of the same name keeps the pid; a crash restart leaves a stale pid with lazy recovery |
| **N. name in the existing record** | `{beamtalk_object, 'Foo class', Mod, 'Foo'}` | atom suffix (unchanged) | held ref goes stale: tag atom changes | always valid by name |
| **O. opaque id** | `{beamtalk_object, 'Foo class', Mod, ClassId}`, `ClassId` a ref or unique integer; name→id in the row | atom suffix, or an own tag as in T | id survives rename if the row keeps it | always valid; two same-named classes from different packages are distinguishable |
| **T. own tuple tag** | `{'$beamtalk_class', 'Foo'}` and a metaclass counterpart | first tuple element | held ref goes stale on rename | always valid by name |

Findings that constrain the choice *(read unless marked)*:

- **Metaclass objects are named only through the pid.** `Foo class` is `#beamtalk_object{class = 'Metaclass', class_mod = beamtalk_metaclass_bt, pid = <Foo's pid>}`; `Foo class class` is the same tuple (ADR 0036). There is no name in the tuple. Any pid-free identity has to put the name in. That is a hard requirement for N and T.
- **Equality and hash.** `Foo == Foo` is structural equality on the tuple. A **reload** of the same name keeps the pid (`beamtalk_class_refactor.erl:1063-1066`, update in place), so equality already holds across reload. Only a **crash restart** gives a new pid and makes an old reference unequal to a fresh one *(inferred)*. A name-based identity fixes the crash case, and the gain is that narrow. A `Dictionary` keyed by a class object is today pid-sensitive and not stable across restart or node.
- **Rename.** For an ordinary (project) class, rename installs a **new pid** under the new name and stops the old one with `gen_server:stop(OldPid)` (`beamtalk_class_refactor.erl:1110-1117`), so a held reference to the old name is already dead today. Only ClassBuilder classes keep their pid (`rename_class_pids/2`, `beamtalk_class_registry.erl:968`). Under N or T a held reference to the old name goes stale for both kinds. So the change is real for ClassBuilder classes and nil for ordinary ones. It is still a behaviour to specify.
- **Packages.** Class atoms are a flat namespace today (ADR 0031, ADR 0070): the registry has `{Package, ClassName}` rows only in the warning tables (`beamtalk_class_registry.erl:349,403`). Two same-named classes from different packages cannot coexist. A name-keyed identity makes that limit permanent unless the key becomes qualified. I did not find a collision test *(inferred)*.
- **Static-call maps and the owner memo key on the pid** (`beamtalk_class_shadow_flags.erl:88-93,174-181`; `class_method_owner(ClassPid, …)`) and would need re-keying by name.
- **Actors and classes share one record**, so changing the shape touches `is_actor`, `classify_receiver` and codegen's tuple emission.

**Recommendation on the shape, if the owner allows identity to change: T over N, with O considered.** O is the only candidate that handles rename and package collisions, at the cost of an id that carries no meaning on the wire (the wire still sends the name).

T over N: N keeps the suffix check, which is the thing the issue wants gone, and adds a field that means "pid" for actors and "name" for classes in the same position. T removes the atom-suffix read from every send and makes `classify_receiver` a tuple-tag match. T is also the larger change (about 70 pid pattern sites and the codegen tuple emission). N can be a stepping stone to T, because it changes only the contents of the pid slot.

**(owner)** whether any of P→N→T or O is acceptable, and what rename and package collisions should mean for a held reference.

### 6. One resolver

Answer to the eighth question. Twelve or more distinct selector→implementation resolvers exist *(read; `walk_or_warn` / `walk_ancestors` in `beamtalk_hierarchy` is already shared, so the duplication is in the per-node probe and the return shape)*:

| Resolver | Where | Side | Returns | Caches a miss |
|---|---|---|---|---|
| `find_class_side_method/3` | `beamtalk_class_dispatch.erl:890` | class | `{method,Class,Mod}` / `not_found` | no |
| `find_class_method_from_class/2` | `beamtalk_class_dispatch.erl:1886` | class | `{ok,Class,Mod}` / `not_found` | no |
| `class_method_owner/2` | `beamtalk_class_dispatch.erl:473` | class | 8-tuple `{owner,…}` / `decline` | yes |
| `has_local_class_method/2` | `beamtalk_class_dispatch.erl:~1962` | class | boolean | no |
| `resolve_owner/2` | `beamtalk_dispatch.erl:431` | instance | `{owner,Class,Mod}` / `miss` | hits only |
| `compute_step`, `class_chain_step/6`, `walk_in_class_chain/5` | `beamtalk_dispatch.erl:458,533` | instance | the invoked result or a DNU error | no |
| `inherited_target/2` | `beamtalk_dispatch.erl:242` | instance | `{compiled\|value,Owner,Mod}` / `slow` | yes, except unregistered |
| `instance_method_info/2` | `beamtalk_method_resolver.erl:119` | instance | `{ok,Info}` / `not_found` / `unpublished` | `not_found` only |
| `resolve_with_hierarchy/2`, `resolve_class_side/2` | `beamtalk_method_resolver.erl:181,211` | both, pid-based | CompiledMethod map / `nil` | no |
| `published_compiled_method/3` | `beamtalk_object_class_read.erl:~263` | both | map / `nil` | no |
| `find_inherited_class_method` | `beamtalk_object_class.erl:1687` | class | map / `nil` | no |
| `find_defining_class[_method]` | `beamtalk_hierarchy_docs.erl:66,78` | both | class atom | no |
| default-method owner walk | `beamtalk_default_method.erl:~80-110` | instance | owner / `none` / `unpublished` | no |
| `ancestor_defining` | `beamtalk_selector_refactor.erl:353` | both | `{ok,Anc}` / `none` | no |

`resolve(Class, Side, Selector) -> {Owner, Module, Convention} | miss` is feasible. The differences it has to absorb are: the probe (published selector lists, per-method records, or `has_method_local` with the reflection arms of compiled `dispatch/4`); the convention (`dispatch/4` for actors, value `dispatch/3`, a `class_<sel>` function, or an ADR 0084 runtime fun); the cycle policy (`walk_or_warn` logs, `walk_ancestors` does not); and a third outcome, `unpublished` (the class exists but its row is not yet there), which the pid-based resolvers need to avoid a self-call and which disappears with the process. Callers that want metadata would take `Owner` and read the record. The shape that would make the resolver the single place a "twin" comment could point at is a function over the row, with the walker passed once.

It would cache misses uniformly in the derived cache, which today caches a miss in only three of the twelve.

This can land before, after or without the process removal (stage v), and it is the stage with the largest deduplication payoff per line.

### 7. Caches

Answer to the seventh question. There are three schemes *(read)*:

1. **`beamtalk_class_derived_cache`.** One public `read_concurrency` ETS set of `{Key, Gen, Value}`; `Gen` is read from an `atomics` counter whose ref is put in `persistent_term` once and never replaced (`:294`). Any `beamtalk_class_metadata` write calls `invalidate/0` (`:179`), which bumps the counter and clears the table. A **generation scheme already exists here**.
2. **Per-process memo.** `{beamtalk_primitive, tagged_class_dispatch, Class}` → `{Gen, Resolved}` in the process dictionary (`beamtalk_primitive.erl`, around `:1126`; key at `:59`), valid only while `Gen` equals the current generation. The issue's description of per-process memos in `beamtalk_class_dispatch` / `beamtalk_dispatch` did not hold: there are none there.
   A second generation-tagged per-process memo exists: `beamtalk_default_method:is_default/2` (`beamtalk_default_method.erl:57-72`, reads `beamtalk_class_derived_cache:generation()` before computing).
3. **`persistent_term` shadow flags and static-call maps** (`beamtalk_class_shadow_flags.erl`). Per-class and per-descendant invalidation, not global. It deliberately does not use the generation (`shadow_flags:77`, ADR 0142:214), because its hit path is one `persistent_term:get` plus a map match inline in generated code.

**Which `persistent_term` writes replace or erase an existing key** (each one triggers a global scan of every process heap) *(read)*:

| Write | Where | When |
|---|---|---|
| `erase` of a present key | `erase_if_present` (`beamtalk_class_shadow_flags.erl:359`), reached from `clear/2` (`:489`) | every class reload, class-side method write or class removal, for the class and each descendant |
| `put` onto an existing static-call map | `install_static_call_locked`, `:758-764` | every time a new static call target warms in a class that already has a map, so **also in steady state** |
| `put` replacing the raw flag | `set/3`, `:326` | only if the value differs (a rebuilt class's pid) |
| `put` of a new key | `:641`, `class_dispatch:2007` (selector memo), `beamtalk_default_method.erl:134,163` (override flags, written once per watched selector), `class_object_tag/1` | no scan |

**Measured** (OTP 28, 4 logical CPUs shared with other work, so absolute numbers are noisy by 10-30%; scripts in `benchmarks/class-row-store/`, commands in [Measurements](#measurements)). ns/op net of the empty loop, median of 5, one reader unless stated; "4 readers" is 4 processes on `+S 4:4`:

| Operation | ns/op | Note |
|---|--:|---|
| static class-side call, end to end (`dispatch-overhead` row c1) | 15.7 | one `persistent_term:get`, a map match and a direct call |
| `persistent_term:get` + map match (the static path's read) | 6.7 | same at 4 readers |
| process-dictionary memo hit, **no generation check** | 3.1 | |
| process-dictionary memo hit **with the generation read** (`persistent_term:get` + `atomics:get`) | 41.8 (4 readers 41.6) | an independent run measured 29.6; both are 4-6x the static read |
| `atomics:get` | 23.8 | |
| `ets:lookup_element`, atom field, `#class_metadata{}`-shaped row (1383 words) | 95-109 | `named_table` + `read_concurrency`, as the derived cache and class row use |
| `ets:lookup_element`, one 40-entry map field of that row | 938 | copies the map |
| `ets:lookup`, whole row | 1780 | |
| `ets:insert`, whole row | 3490 (1 writer) | 4 writers on one key: 61 µs/op, contention |
| `ets:lookup_element`, 1 field of a 170-word 25-field row | 106 | the earlier, smaller benchmark row; the field cost does not depend on row size |
| same, plain table / `read_concurrency` only | 35 / 76 | table options are up to 3x; single-process, so it shows `read_concurrency`'s cost and not its benefit |
| derived cache `fetch`, hit | 178-202 (three runs, 172-200) | flat from 1 to 4000 other keys; a hit copies the `{Key,Gen,Value}` tuple |
| dynamic class-side call, class in a variable (row c5) | 270-279 (26 reductions) | derived cache `fetch` + `body_route` read + message-dispatch chain |
| `gen_server:call`, trivial local server | 974-1073 (1 reader) | 4 readers queue on the one server: 8.4-9.4 µs per call |
| `persistent_term:put` replacing a value | 22-30 µs for the putting process | see below |

**Replacing a `persistent_term` value** (holders are processes with ~19 KB heaps; "kept" holders re-fetch the key on every ping and keep the term, so each replacement orphans a term all of them reference):

| holders | kind | put call | ping round trip, no put | ping round trip right after a put | extra GCs after put |
|--:|---|--:|--:|--:|--:|
| 100 | not fetched | 22 µs | 154 µs | 180 µs | 4 |
| 100 | fetched and kept | 26 µs | 174 µs | 175 µs | 3 |
| 1000 | not fetched | 30 µs | 1521 µs | 1586 µs | 6 |
| 1000 | fetched and kept | 30 µs | 1457 µs | 1588 µs | 6 |

**A ping round trip to 1000 holders takes about 1.5 ms with or without a put (1.46-1.52 ms above), so that figure is not a scan time and must not be read as one.** What the table shows is that the putting process waits about 30 µs and that a ping after the put is not measurably slower. What it does not show is the cost the replacement is documented to impose (ADR 0142:309-315): a major GC of every process that references the old term, run by the system after the put. The node-wide GC count rose by only 3-6 in these runs, and an independent trace saw no major GC started by the time the ping returned, so I could not reproduce that cost here either. The cost of replacement on a node with many live processes is therefore **not measured**; what is measured is that it is not paid by the replacing process or by the next message to a holder.

What this says:

- **Scalar fields read from the row are about 10x a trivial `gen_server:call`** (95-109 ns against 974-1073 ns, uncontended). **That ratio holds only for scalar fields.** A 40-entry map field costs 938 ns and a whole-row `lookup` 1780 ns, both about the cost of the call. So the row API must expose scalar `lookup_element` reads, and a reader that needs the method map should read the per-method records it needs, not the whole map or row. The real `handle_call` adds its own work on top of the 974 ns, so the process path is slower than the trivial figure. No class-side `gen_server:call` row exists in `dispatch-overhead`; the nearest proxy is the actor round trip (row p7, 1921 ns). Readers are not what the process costs today. It costs on the write path and in code size.
- **Collapsing the static-call path into the derived cache is a regression.** A static hit is 6.7 ns for the read (15.7 ns end to end); a `fetch` hit is about 180-200 ns. Scheme 3 must not be folded into scheme 1 as it stands.
- **The per-process, generation-tagged memo I first proposed for the static targets does not work either.** The 3 ns figure is a memo hit with no generation check. A hit that is valid must read the generation (`persistent_term:get` of the atomics ref and `atomics:get`, `beamtalk_class_derived_cache:generation/0`), which measured 42 ns here (30 ns independently): about 6x the 6.7 ns static read it would replace, and so against this ADR's own constraint that a replacement must not slow that read. **There is no measured design yet for removing the steady-state replacing put (`install_static_call_locked`).** Ways worth measuring in stage (v): a generation-free per-class map put once and never replaced (new targets in a new key, not the same key), or erasing only on reload; each trades the replace for more keys.
- The derived cache's own cost is mostly table options (`named_table` + `read_concurrency` is 3x a plain table for a single-field read, single-process), which stage (v) can tune.
- **Not measured:** how often a steady-state warm happens in a real session; the cost of a replace or erase to the holders' GC (above); and a class-side `gen_server:call` end to end. Stage (v) should measure them before deciding.

Answer to the seventh question: **partly, and it is not done.** Schemes 1 and 2 (and `beamtalk_default_method`'s memo) are already one generation scheme. Scheme 3 cannot join the generation scheme without a 6x slower read, and I have no measured replacement design for its steady-state replacing put. "No `persistent_term` value is ever replaced or erased" is not reachable, because reload and removal must erase a class's keys. What this ADR claims is: *scheme 3 stays; the steady-state replace is a known cost with a measured read-path constraint and no design yet.*

### 8. A class object's own tuple tag

Answer to the ninth question. **It does not depend on removing the process.** A tagged tuple can keep the pid for now: `{'$beamtalk_class', Name, Pid}` for a class and `{'$beamtalk_metaclass', Name, Pid}` for a metaclass (candidate **T+**). That already:

- removes the `" class"`-suffix read from every actor send (`classify_receiver/1` becomes a tuple-tag match) and the possibility of confusing a user atom that ends in " class" with a class tag;
- **names metaclass objects**, which is the missing piece of BT-5275 (the wire can then encode a metaclass object by name too, with the version-skew question BT-5275 recorded);
- leaves every `pid` reader working until stage (iii) removes the pid.

What it costs: the same format change for old peers on the raw-term paths, about 48 suffix-checking sites (36 `is_class_name`/`is_class_object` call sites plus about 12 hand-rolled), and the codegen tuple emission and its conformance fixture (`util.rs:89,521`). The `" class"` atom today is memoised in `persistent_term` (`class_object_tag/1`, `beamtalk_class_registry.erl:~725`), so the saving is the `binary_part` guard on the hot path, not an allocation. I did not measure it separately. The case for T+ is deleting the suffix convention and fixing the metaclass name gap, not speed.

So stage (iv) is independent of stage (iii) if it keeps the pid, and T (no pid) is the later step. **(owner)** because it is an in-memory and raw-path format change either way.

### Measurements

Run on 4 logical CPUs, OTP 28, a shared container (load average 1-2). "4 readers" is 4 processes on `+S 4:4`; an 8-reader column was dropped because 8 processes on 4 schedulers add descheduling to wall time (an independent run differed 2-3.5x).

```bash
cd runtime && rebar3 compile
benchmarks/dispatch-overhead/run.sh cost                    # leaf costs
benchmarks/dispatch-overhead/run.sh time 9                  # median of 9 interleaved rounds, three runs
benchmarks/dispatch-overhead/run.sh time 9 c1 c2 c3 c5 p3   # twice more
benchmarks/class-row-store/run.sh                           # ETS / persistent_term / gen_server / replacement / derived-cache fetch
```

Caveats, in plain terms:

- `dispatch-overhead/run.sh` ran against the installed runtime (`beamtalk 0.8.0-edge+e75d1ad`), not this working tree. An independent run reproduced c1/c5/p7 at 15.6/268.5/1946.5 ns.
- `benchmarks/derived-cache/bench_fetch.escript` used to **fail in shallow clones**: its `map` variant loads git rev `7f38838`. It now skips that variant when the rev is absent and runs the current module (`ets`), which is where the `fetch` numbers come from. `run.sh` calls it with `TMPDIR` set to a scratch directory, because the script compiles a renamed copy of the module into `$TMPDIR`.
- `ets_options.escript` is single-process: it shows what `read_concurrency` and `named_table` cost one reader and cannot show `read_concurrency`'s benefit, which is contention-free reads from many schedulers.
- The `persistent_term` replacement rows use ~19 KB heaps, not 10 KB. "Extra GCs" is the node-wide GC count, which is noisy.
- The class-side `gen_server:call` fallback has no row in `dispatch-overhead`. Adding one is part of stage (i)'s safety net.

## Prior Art

| System | How a class or module is identified and stored | What it says for us |
|---|---|---|
| **Erlang/OTP** | A module is an atom. Code lives in the code server's tables, not in a process per module. Loading is `code:load_binary`; callers hold the atom, so a reload never stales a reference. `code_change` and two versions in flight is the hot-reload story | The closest fit: identity by name, state in tables. We are asking for that, with a registrar or lock where OTP uses the code server |
| **Elixir** | A module is an atom; protocols consolidate into a table; no per-module process | Same. Elixir's protocol consolidation recompiles a module rather than updating a table; it shares the "rebuild whole, read without locks" shape but is not a table design |
| **Gleam** | Compile-time only. No runtime class store | Nothing to take |
| **Pharo / Squeak** | A class is an object in the image; identity is the object, so a class held in a variable *is* the class. Redefinition mutates the class in place (`become:`) so held references see the change | The behaviour we would like for held class references, and the reason for a stable identity. The mechanism (`become:`) assumes one image and is the thing `AGENTS.md` says to leave out. A name-keyed row gives the same observable result without it |
| **Newspeak** | Classes are values created by module instantiation; no global table | Supports the "no image mechanics" rule. Not a store design for us |
| **Akka / Pony / Dart** | A class or type is not an actor | Nothing to take. Neither makes a class a process |

The one place Beamtalk differs from Erlang is that a Beamtalk class is a first-class object with reflective, mutable method tables. A table row with a writer lock is what Erlang's code server is for modules, and Pharo's class dictionary is for the image.

## User Impact

- **Newcomer.** No change. `Counter spawn` and `Foo new` read the same. There is no visible change from stages (i) and (ii). If stage (iii) is chosen **(owner)**, the visible improvement is that a class held in a variable keeps working after a crash restart of that class (today the pid goes stale and recovers lazily). Reload of the same name already keeps the pid.
- **Smalltalk developer.** Closer to Pharo's behaviour for held class references, achieved by name. If stage (iii) is chosen, a held reference to a renamed ClassBuilder class goes stale under N and T (Pharo keeps it live). Ordinary classes already behave this way, because rename installs a new pid. It should be raised in the rename documentation, or kept working by an alias entry in the row.
- **Erlang/Elixir developer** (stage iii only). `observer` would stop showing one process per class. `sys:get_state` on a class process stops working, and `ets:lookup(beamtalk_class_metadata, 'Foo')` is the replacement. Tools that did `whereis('Foo class')` break. A class is no longer addressable as a process, which matches how a module is. The wire format they see is unchanged by stages (i) and (ii).
- **Production operator** (stage iii only). Fewer processes and no class-crash recovery path to reason about, but more reliance on a single lock for writers. A hung writer under the lock blocks class edits for that class, where today it blocks the one class process. Reads are never blocked. Hot reload is a row publish, so a reload is atomic to readers where today the process serialises it.
- **Tooling developer.** One place to read class facts and one resolver. LSP and REPL surface parity (`docs/development/surface-parity.md`) gain a single source. Anything that called `gen_server:call` on a class pid must move to the row API.

## Steelman Analysis

### Option A: keep the process, finish BT-5908 only
- **Newcomer**: "It works now. Every change is risk with no visible benefit."
- **Smalltalk purist**: "A class that is a live object with its own mailbox is Smalltalk-shaped: you send it a message and it answers."
- **BEAM veteran**: "A process per stateful thing is OTP. The process is the lock, for free. A crash is contained and supervised."
- **Operator**: "I can `observer` the class and see its mailbox. The recovery path is exercised and known."
- **Language designer**: "The cost is real but local to the runtime. The language does not see it."

### Option B: shrink the process to a writer (stages i and ii)
- **Newcomer**: "I never see it, and `new` no longer takes a round trip through a shared process."
- **Smalltalk purist**: "Class-side `new` running in the caller is how it works in Pharo: it is just a method."
- **BEAM veteran**: "Reads from ETS, writes through one process: a standard single-writer, many-readers pattern."
- **Operator**: "The risky machinery (pid identity, recovery) is unchanged, while the hot paths stop depending on one process."
- **Language designer**: "It deletes the self-call guards that exist only to route around the process, and fixes ADR 0153's table, with no wire risk."

### Option C: no per-class process, a registrar, name-keyed identity (stage iii)
- **Newcomer**: "A class I hold never goes stale after a crash restart."
- **Smalltalk purist**: "Held class references staying valid is the Smalltalk behaviour. The pid was an artefact."
- **BEAM veteran**: "A module is not a process. Identity by name is the Erlang way, and class objects already travel by name."
- **Operator**: "No class-crash recovery, no restart budget, no dead-incarnation table: fewer moving parts."
- **Language designer**: "One store, one writer path, one resolver. A new class fact is one row field."

### Option D: no registrar, `ets:insert_new` + version CAS
- **Newcomer**: "Fewer moving parts to explain."
- **Smalltalk purist**: "No hidden coordinator: the class table is just data."
- **BEAM veteran**: "No process, no lock, no queue; writers retry. That is how `persistent_term` and ETS-based registries are usually done."
- **Operator**: "No single point of failure: nothing to crash."
- **Language designer**: "Fewest components. Whole-row replacement is the natural unit."

### Option E: per-class lock instead of a registrar
- **Newcomer**: "Editing one class never waits behind another."
- **Smalltalk purist**: "The class is the unit of edit, and the lock is per class."
- **BEAM veteran**: "`beamtalk_fifo_lock` already exists and is used for supervisor starts: no new process."
- **Operator**: "A stuck edit blocks only that class, and the bounded wait turns a hang into an error."
- **Language designer**: "Reuses an existing leaf module instead of adding a registrar."

### Option F: opaque class id
- **Newcomer**: "My held class survives a rename."
- **Smalltalk purist**: "This is closest to `become:`: the object keeps its identity while its name changes."
- **BEAM veteran**: "A `make_ref()` is how Erlang names an identity that is not an address."
- **Operator**: "Two packages can ship a class of the same name and I can still tell them apart in a trace."
- **Language designer**: "It separates identity from name, which is the only way rename and packages both work."

### Option G: keep an owner process only where a constructor owns resources
- **Newcomer**: "`AtomicCounter new:` keeps working and I never learn why."
- **Smalltalk purist**: "No language rule changes."
- **BEAM veteran**: "A process that owns the ETS table is exactly how OTP does it."
- **Operator**: "Resource lifetime stays what the docs promise."
- **Language designer**: "It answers the one question the removal cannot, without a new lint."

### Option H: tagged tuple that keeps the pid
- **Newcomer**: "`Foo class` stops being an atom with a magic ending."
- **Smalltalk purist**: "A metaclass object finally knows its class."
- **BEAM veteran**: "A tagged tuple is idiomatic; matching on the first element beats a binary-suffix guard."
- **Operator**: "It fixes a distribution gap (BT-5275) without touching the process model."
- **Language designer**: "It decouples the tag decision from the process decision."

### Tension points

- Operators and BEAM veterans split on A versus C: the process is also a containment boundary (a class that crashes in `init` takes out only itself) and a lock. C trades that for fewer parts.
- Smalltalk purists like C's stable identity but dislike rename invalidating references. For ordinary classes rename already installs a new pid, so a held reference is dead today; for ClassBuilder classes the pid is kept and N and T lose that. F is the only option that keeps both.
- Operators and language designers split on a registrar (a single point of failure, and one mailbox for unrelated classes) against a per-class lock (which cannot cover `on_load`).
- Language designers prefer C or D for elegance, and B for risk. This ADR recommends B first.

## Alternatives Considered

### A. Keep the per-class process; land BT-5908 and stop
The row remains a mirror of a truth that lives in the process. Every new fact still needs a record field, a row field, a publish step and an invalidation. The 17 self-call guards, the recovery machinery and the pid-in-class-object stay. It is the baseline, and a defensible choice if the owner wants no change at all. If the owner wants any change, this ADR recommends B first.

### B. Row is the truth; the process stays as the single writer (stages i and ii) — recommended
Reads, `spawn` and `TestCase` runs, and the abstract/constructible/chain checks of `new`, are answered from the row. The process is a serialising writer, the owner of resources created by `new` / `new:`, and the owner of the class object's identity. No wire, identity or language-rule change. Removes the stale ADR 0153 table, the `call_new` calls into the process, 20 read clauses and the pdict mirror. Leaves `class_monitor`, recovery, the pid table, owner-stamping and the 17 guards (some become dead, and are removed as they do).

### C. No per-class process; a synchronous registrar; name-keyed identity (stage iii onward)
`on_load`, ClassBuilder and every edit write through one registrar `gen_server` that replies after the whole-row publish ([§2](#2-writers-go-through-a-synchronous-registrar-not-a-process-per-class-owner-only-if-the-process-is-removed)). Class objects are by name (N, O or T). Deletes the machinery above. Needs the owner's decisions in [§5](#5-class-object-identity) and [§3](#3-how-new-new-and-spawn-run-in-the-caller). Largest change and largest payoff. **Recommended as the target if the owner wants the process gone**, and only after B has landed, because B proves the row can carry every read and every construction path first.

### D. As C, but writers coordinate with `ets:insert_new` and a version field, no registrar
No lock and no process. Correct for whole-row replacement. Read-modify-write of per-method records spans several tables, and a retry loop over them is harder to prove than a mailbox. A reload is an update, not a duplicate, so a claim that "loses" cannot be the primitive. **Rejected** unless the method records are folded into the row.

### E. As C, but a per-class `beamtalk_fifo_lock` instead of a registrar
Serialises edits per class and not unrelated classes. **Cannot cover `on_load`** (BT-5850: the loader already holds the class lock, and a lock taken from a loading process deadlocks against an edit waiting on the load), which is the busiest writer. A mixed design (lock for edits, nothing for `on_load`) leaves a reload able to interleave with an edit's multi-table publish. **Ruled out as the whole answer**; it remains usable for the edit-only writers if a registrar is thought too heavy, at the price of that interleave.

### F. An opaque class id in the class object
A ref or unique integer in the pid slot, with name→id in the row (identity O in [§5](#5-class-object-identity)). References survive rename (the row keeps the id) and same-named classes from different packages are distinguishable, which neither N nor T allows. Costs: an id that means nothing on the wire (the wire keeps sending the name); a name→id lookup per send unless the id is cached; and the same metaclass and static-call re-keying as N and T. **Not rejected.** It is the only candidate that solves rename and packages, and it belongs in the owner's identity decision.

### G. Hybrid: keep a process only where a constructor owns resources
Remove the per-class process for ordinary classes, and keep an owning process for classes whose `new` / `new:` creates process-tied resources (`AtomicCounter` and the like), or for ClassBuilder classes. Resolves the ownership question without changing the language rule. Costs: two kinds of class, so the guards, recovery and pid-identity code survive for one of them, which is most of what Option C was meant to delete. A variant, one shared "resource owner" process for all such constructors, avoids two kinds of class and gives resources a single owner that outlives callers. **A serious candidate for the owner**, and the answer if resource ownership is to stay as documented.

### H. A tagged class tuple that keeps the pid (T+)
`{'$beamtalk_class', Name, Pid}` and `{'$beamtalk_metaclass', Name, Pid}` (see [§8](#8-a-class-objects-own-tuple-tag)). Removes the suffix read and names metaclass objects without removing the process. Can land before or without stage (iii). **Not rejected**: it is the independent answer to the issue's ninth question, and the cheapest way to close BT-5275 if the owner chooses to.

## Consequences

### Positive
- Stages (i) and (ii): one place holds class facts, so a new fact is a row field and a publish; `spawn` and `TestCase` runs stop depending on one process; ADR 0153 §5's table becomes true.
- One resolver replaces a dozen, and caches misses uniformly (stage v).
- Steady-state `persistent_term` replacement can be removed from the warm path (stage v).
- *Only if the owner chooses stage (iii):* about 17 self-call guards, `beamtalk_class_dispatch_recovery`, `beamtalk_class_monitor`, the pid table, owner-stamping, dead-incarnation pruning and the session-context mirroring into the class process (`beamtalk_class_session`) go. A class held across a crash restart stays valid. The local-pid patching for raw FFI and `erpc` results (`local_class_pid/3`, `ensure_local_class_object`) goes.

### Negative
- Stage (iii) is a large, cross-cutting change: about 70 pid pattern sites in 28 files, the metaclass shape, static-call keys, codegen's tuple emission.
- Stage (iii) changes approved boundaries and conventions: `beamtalk_runtime_api` (the only cross-context API) exports `all_classes() -> [pid()]`, `whereis_class/1`, `class_name(pid())` and `module_name(pid())`; 17 workspace modules use `whereis_class` or the `beamtalk_classes` pg group; 41 test files use `beamtalk_test_class`, which the banned-pattern lint requires for stopping a class process. All move to the row API.
- Writers need something the process gave for free, and read-modify-write paths must re-read inside it. `on_load` cannot take it (BT-5850).
- Nothing owns a ClassBuilder class's lifetime once the process goes. Today a crashed one is removed by `restart_class` (BT-4646), and a crash in the middle of a multi-table write is repaired by a `create`-mode republish on restart. Without a process, a partly applied write is not repaired by anything, unless the registrar or a startup sweep does it.
- Resource ownership of `new` / `new:` constructors needs an answer ([§3](#3-how-new-new-and-spawn-run-in-the-caller)) before stage (iii) can finish.
- Held class references to a renamed ClassBuilder class go stale under N and T (ordinary classes already do).
- A class stops being observable as a process in `observer`.
- Same-named classes from different packages remain impossible unless the key is made qualified (or identity O is chosen).
- A hung writer under a lock blocks edits to that class (not with a registrar's bounded call).

### Neutral
- Stages (i) and (ii) leave the wire format alone. For stage (iii) and identity changes, see [§5](#5-class-object-identity): metaclass objects and the raw-term paths make any pid-free identity a format change there.
- The per-method record and runtime-fun tables stay separate from the row. The "one insert" has the BT-5908 ordering exception.
- The workspace class edit lock is untouched.
- The ETS tables are not at risk: the app master owns them and `beamtalk_ets_heir` is the heir, so they already outlive any class process.
- Scalar-field reads from ETS are about 10x a trivial `gen_server:call`, uncontended (map-field and whole-row reads are about equal to it; see [§7](#7-caches)). Readers already use ETS first, so read latency is unchanged by stages (i) and (ii).

## Implementation

Affected components: runtime (`beamtalk_object_class*`, `beamtalk_class_*`, `beamtalk_dispatch`, `beamtalk_message_dispatch`, `beamtalk_primitive`), compiler (`class_info.rs` process-bound list; codegen tuple emission for stage iv), REPL and MCP surfaces (class pid readers), distribution (stages i and ii: no change; identity change: a format change for metaclass objects and raw-term paths, and the local-pid patching is deleted). Stages and their safety nets are in [§4](#4-staging). Each is a separate epic child after `/plan-adr`.

| Stage | Effort | Main files |
|---|---|---|
| (i) `spawn`, `spawnWith:`, `TestCase` runs, `new` checks from the row | M | `class_info.rs` (list), `beamtalk_class_dispatch.erl`, `beamtalk_object_class.erl`, `beamtalk_class_instantiation.erl`, `beamtalk_test_case.erl` |
| (ii) every write path ends in one insert; read clauses from the row; delete `#class_state{}` reads and the pdict mirror | L | `beamtalk_object_class*.erl`, `beamtalk_class_publish.erl`, `beamtalk_class_metadata.erl` |
| (iii) drop the process; registrar; delete recovery, monitor, pid table | XL | most of `beamtalk_class_*`, `beamtalk_runtime_api`, 17 workspace modules, 41 test files, REPL and MCP class-pid readers |
| (iv) tuple tag T+ | L | `beamtalk_message_dispatch.erl`, `beamtalk_class_registry.erl`, `beamtalk_wire.erl`, `beamtalk_primitive.erl`, codegen tuple emission |
| (v) one resolver; cache change | M + M | `beamtalk_class_dispatch.erl`, `beamtalk_dispatch.erl`, `beamtalk_method_resolver.erl`, `beamtalk_class_shadow_flags.erl`, `beamtalk_class_derived_cache.erl` |

**ADR text these stages amend** (each amendment is made in the stage's own PR, with a note at the top of the older ADR, as ADR 0142 did for ADR 0084): ADR 0153 §5 (the process-bound table and its undecided question "whether the process-bound selectors can leave the process"), ADR 0142 §1 rule 3 (process-bound selectors), ADR 0036 (the metaclass shape, stage iii/iv), ADR 0126 §5.1 (class refs on the wire, metaclass objects), ADR 0129 (the class-side facade and the `WorkspaceInterface`/`TranscriptStream` singletons that still lean on the class process), ADR 0130 (superseded, but its class-process-owns-invocation language survives in comments), and ADR 0038 (the `subclass:` desugaring to ClassBuilder, whose registration is a writer in §2).

Single-source-of-truth notes for implementers (per `AGENTS.md`):

- The process-bound selector list is generated into metadata from Rust (`class_info.rs`). Shrinking it is a Rust change, and the Erlang side reads the generated list. Do not add a second list.
- The `" class"` tag rule crosses the Rust/Erlang boundary today through a conformance fixture (`util.rs:89,521`). Stage (iv) changes that fixture, not a comment.
- The resolver in [§6](#6-one-resolver) must absorb the twins by deleting them. A "twin" comment with no test that enforces it is not allowed to survive the change.
- Every read-clause equivalence test in stage (ii) must compare the row to `#class_state{}` before the clauses are deleted. Once deleted, the test is dropped with them. It does not stay as a mirror check.

## Migration Path

- Stages (i) and (ii): none visible to users. `new` / `new:` keep their routing.
- Stage (iii), **only if the owner chooses it**: Erlang code that called `whereis('Foo class')` or `gen_server:call` on a class pid, including the `beamtalk_runtime_api` exports and the workspace modules above, must switch to the row API (`beamtalk_class_metadata`, `beamtalk_object_class_read`). Test code switches from `beamtalk_test_class` stop helpers to whatever replaces them. The class edit lock keeps its API.
- If `new` / `new:` move to the caller **(owner)**: resource-creating constructors (`AtomicCounter` and any user class with `ets new:`, `spawn_link`, `gen_udp open:` in `new`) must be reworked to hold the resource in an actor, with the lint extended to warn.
- Rename (stage iii, **owner**): either document that a held reference to the old name goes stale, or keep a short-lived alias row from the old name.

## Questions for the owner

Answered 2026-12-09 (see [Owner decisions](#owner-decisions-2026-12-09)).

1. **Is removing the per-class process wanted at all?** **Deferred (D3).** Not now. Reopen when class-side send / `new` / `spawn` rates on the hot paths of real packages (`beamtalk-exdura`, `beamtalk-symphony`) show the class process is a bottleneck. Stage (ii)'s write half (D1) and stage (iv) (D2) proceed independently.
2. **May a class object's identity change?** **The tag may change, the pid stays (D2); a pid-free identity is deferred (D4).** If reopened, the owner prefers an opaque class id rather than the bare name. Mixed-version policy for the tag: accept old, send new, no `?BT_WIRE_VERSION` bump (D2).
3. **Who owns what a class-side constructor creates?** **The class process, as today (D5).** `new` / `new:` stay process-bound; BT-4475's caller-side path for explicit class-side `new:` continues.

Not settled because stage (iii) is deferred: registrar versus per-class lock (§2), and the order of the class lock and the shadow-flag lock.

## Implementation Tracking

**Epic:** BT-5937 (accepted stages only)

| Issue | Stage | Status |
|---|---|---|
| BT-5938 | Atomic whole-row class-row writes | Done (#6190) |
| BT-5939 | Tagged class and metaclass tuples, metaclass wire fix | Done (#6197) |
| BT-5940 | Remove the per-class process (deferred, parked) | Backlog |

## References
- Related issues: BT-5916 (this ADR), BT-5908 (atomic class row publish, beamtalk#6172, merged), BT-5850 (`on_load` takes no lock)
- Related ADRs: ADR 0142 (class process owns only class state; BT-4464 amendment on resource ownership), ADR 0153 (remove class variables; §5 is the process-bound table), ADR 0135 (`supervise` starts in the caller), ADR 0084 (class-side runtime funs), ADR 0126 (distribution; §5.1/§5.5 class refs by name), ADR 0036 (metaclass tower), ADR 0031 and ADR 0070 (flat namespace and package namespaces)
- Documentation: `docs/internal/class-keyed-ets-tables-investigation.md`, `docs/beamtalk-language-features.md` § Where a class method runs, `docs/development/architecture-principles.md` § Duplication & the Shared-Leaf-Module Pattern, `docs/beamtalk-principles.md` §4 (no image mechanics)
- Benchmarks: `benchmarks/dispatch-overhead`, `benchmarks/derived-cache`, `benchmarks/class-row-store`
