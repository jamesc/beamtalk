# ADR 0157: One Owner for Live-Image Edits and Per-Request Jobs in the Workspace

## Status
Implemented (2026-12-10) — Epic BT-5926. Accepted 2026-12-09. See [Implementation Tracking](#implementation-tracking).

The owner decided on 2026-12-09. The decisions are in [Owner decisions](#owner-decisions-2026-12-09). The options, evidence and steelmans below are kept as the record of why. A1 is implemented. **A2 is approved (decision 5) and done:** the executor and the method save and remove entry points landed with BT-5952, rename/rewrite and `removeFromSystem` with BT-5955; file load and reload with BT-5953, protocol install with BT-5954, `ClassBuilder` registration with BT-5956, and BT-5957 deleted the class lock. Part B and the later phases landed under the same epic (BT-5926).

## Context

BT-5917 came out of a structural review of the workspace runtime (`runtime/apps/beamtalk_workspace`). Three separate shapes were found. They share one cause: **work that changes the live image, or that takes a long time, runs in whichever process happened to ask for it**, and the code around it has grown guards for each place that is true.

### 1. Edits to the live image have no single owner

An edit installs code and records it in several stores. For a single method (`beamtalk_repl_loader_methods:install_method_with_source/10` → `load_recompiled_method/8`) the sequence is:

1. capture the signature generation (`beamtalk_repl_loader_recheck:capture_signature_generation/1`)
2. `code:load_binary/3` (`beamtalk_repl_loader_support:load_binary_scoped/4`). **The class is live when this returns**: every generated class module has `register_class/0` as its `on_load`, which `code:load_binary/3` runs synchronously (`beamtalk_repl_loader_activate`, the `activate_module/4` doc)
3. activate the module (`beamtalk_repl_loader_activate:activate_module/2`): announce the classes (the load registered them, BT-6923), run `trigger_hot_reload` (suspend, `code_change` and resume every live instance), record the module in `beamtalk_workspace_meta`, spawn the rechecks
4. store the class source for every class in the module (`store_class_source/2` → `beamtalk_workspace_meta:set_class_source/2`)
5. emit the ChangeLog entry (`?ENTRIES:emit_change_entry/1`)
6. autoflush if enabled (`maybe_autoflush/1`)
7. re-check dependents (`beamtalk_repl_loader_recheck:maybe_trigger_recheck/4`)

There is no transaction. The window opens as soon as step 2 returns and closes when step 4 finishes; a stop anywhere in it is visible to users (see [Finding: kill-mid-install](#finding-kill-mid-install-divergence)).

The edit runs in the calling process. The callers are the WebSocket handler (`save-method`, `save-class`, `flush`), the shell gen_server (`load_file`, `load_source`), the eval worker (a REPL `Class >> sel => …`), a class or `ClassBuilder` process (`removeFromSystem`, `register`), a dist RPC process, and the recheck worker.

`beamtalk_workspace_class_lock` serialises edits per class. It has grown to:

| | |
|---|---|
| Acquisition modes (7) | `with_class/2`, `with_classes/2`, `with_available/2`, `with_free/2`, `with_free/3` (shared), `with_discovered/2`, `with_discovered_payload/2` |
| Raise-instead-of-wait outcomes (3) | `{class_lock_order, New, Held}`, `{class_lock_busy, Key}`, `{class_lock_shared_holder, New, Shared}` |
| Tickets that each added a mode or an exception | BT-5415, 5724, 5743, 5844, 5850, 5858, and others named in its moduledoc |

Deadlock is avoided by **refusal**: a nested acquisition that sorts out of order is taken only if free, and otherwise raises `class_lock_busy`, which the user sees as "Class X is being changed by another edit". A restart of the lock server "forgets every lock", and the holder's later release just logs.

**Per-class parallelism buys little today.** Every edit path goes through `beamtalk_compiler_server`, whose moduledoc says it "owns the port process and serializes compilation requests" (30 s call budget), and `code:load_binary/3` is served by the single OTP `code_server`. What can overlap is the post-install work (ChangeLog, autoflush, recheck) and the read of stored source.

### 2. Long ops block the WebSocket process

`beamtalk_ws_handler:dispatch_protocol_op/4` answers only `eval` and `run-entry` asynchronously (`handle_eval_async/3`, `handle_run_entry_async/3`, with `pending_eval` correlation). Everything else (`test`, `test-all`, `load-project`, `flush`, `save-method`, `save-class`, …) goes to `default_protocol_op/3` and runs **inside the WebSocket process**. While one runs, that connection cannot read a frame, push output, or receive a cancel (an `eval` in flight does not block it, because eval is asynchronous, but a `test-all` or `flush` does). `docs/development/surface-parity.md` says as much for tests: "the WebSocket transport serves a connection's requests one at a time, so a stop on the same connection waits behind the run".

That has produced three cancel mechanisms:

| Op | How to stop it | Where it is implemented |
|---|---|---|
| `eval`, `run-entry` | `interrupt` (optionally `target` = request `id`) on another connection | `beamtalk_repl_shell:handle_call({interrupt, TargetId}, …)` kills the worker |
| `test`, `test-all`, `load-tests` | `cancel-tests` with its own `run` id | `beamtalk_repl_test_runs`, plus a stop server, `beamtalk_repl_test_stops`, so a stop that arrives before the run registers is not lost |
| `load-project`, `flush`, `save-*`, … | none | n/a |

Clients open a second authenticated connection just to interrupt. The CLI does ("sends the interrupt over a throwaway connection", `docs/repl-protocol.md`), and so does the MCP client (`crates/beamtalk-mcp/src/client.rs`, `interrupt/0`).

BT-5906 (merged as #6167) bounded `printString` in REPL rendering. An unbounded `printString` in the WebSocket process is a symptom of the same shape; BT-5906 does not wait for this ADR and this ADR does not revisit it.

### 3. Session state lives in five places

| Place | Holds |
|---|---|
| shell gen_server tuple `{SessionId, State, Worker}` | the session `#state{}` (bindings, `loaded_modules`, `module_tracker`, counter, pending queues) |
| four pdict keys in the shell (`beamtalk_session_lifecycle`, `beamtalk_session_eval_queue`, `beamtalk_session_running_eval_id`, `$beamtalk_limited_eval_worker`) | attach/lifecycle, queued evals, running eval id, heap-limited worker |
| the worker's snapshot copy | the state passed into `do_eval/2` |
| `beamtalk_session_table` (ETS) | session id → shell pid |
| `#ws_state{}` in the WebSocket handler | connection, grant, `pending_eval`, subscriptions |

The worker returns a whole `#state{}` and the shell adopts it (`handle_info({eval_result, …})` in `beamtalk_repl_shell`). Changes the shell made while the worker ran reach the result only through bespoke queues (`pending_module_removals`, `pending_mutations`). A handler that is not covered by a queue, such as `clear_bindings` or `load_file`/`load_source` (which replace the shell's `State` directly while a worker is in flight), is not merged into the worker's returned state. This is a reading of the code, not a reproduction; it is orthogonal to the install question and is listed under [Open questions](#open-questions-for-the-first-implementation-issue).

## Finding: kill-mid-install divergence

> **Question (from the task):** can an eval or request that is killed partway through installing a method leave the loaded code and the stored source different?

**Yes. It reproduced.** Filed separately as [BT-5923](https://linear.app/beamtalk/issue/BT-5923) (Bug, priority High, runtime).

**Why it can happen (from the code).**

- A REPL `Class >> sel => …` is evaluated by `beamtalk_repl_eval:do_eval/2` in the eval worker spawned by `beamtalk_repl_shell:spawn_eval_worker/1`, and reaches `beamtalk_repl_loader:reload_method_definition/4` in that process.
- `interrupt` stops the worker with `erlang:demonitor(MonRef, [flush]), exit(WorkerPid, kill)` (`handle_call(interrupt, …)`), and the heap limit (`beamtalk_eval_limits:limit_heap/1`) also ends it as `killed`. `kill` cannot be trapped, so no `try … after` in the install can run.
- `load_recompiled_method/8` loads the module first (which already makes the class live, via `on_load`), activates it, and stores the class source afterwards (`store_class_source/2`, then ChangeLog). The class lock is only mutual exclusion: the lock server monitors its holder and simply releases on `DOWN`. Nothing checks, completes or undoes a half-finished install.

**The test.** `t_kill_mid_install_diverges` in `runtime/apps/beamtalk_workspace/test/beamtalk_repl_loader_tests.erl` passes on the current runtime. It runs `reload_method_definition/4` in a spawned process and parks that process at one of two points: on entry to `beamtalk_repl_loader_activate:activate_module/2` (after the load, before activation), and at the start of `beamtalk_workspace_meta:set_class_source/2` (after activation, before the store). Each case uses a `meck` gate (the same technique as the BT-5724 race tests in that module; the gate is deterministic, not a race), kills the process with `exit(Pid, kill)`, and asserts, for both cases:

| Observation after the kill | Result |
|---|---|
| `beamtalk_object_class:has_method_local(ClassPid, doubled)` | `true`: the method is live |
| stored class source (`beamtalk_workspace_meta:get_class_source/1`) | identical to before; does not mention `doubled` |
| ChangeLog entries for the class | none |
| after `install_method` of a second selector, `has_method_local(…, doubled)` | `false`: the next save recompiled from the stale stored source and dropped the live method |

**Other callers that kill an install.** `interrupt` and the heap limit are not the only ways in. `cancel-tests` kills the run process with `exit(Pid, kill)`, and a run is also killed when its requester dies (`beamtalk_repl_test_runs`); `load-tests` runs install code. `beamtalk_repl_shell:terminate/2` kills the running eval worker when the session closes or its shell stops. All of these reach the same window. (I did not find a path by which a dropped socket interrupts a save: saves run synchronously in the WebSocket process and a socket close arrives there as a message, so it cannot interrupt a callback.)

**What it does and does not show.** The kill point is injected, not timed: it shows that the window exists, that nothing repairs it, and what the user sees afterwards. It does not measure how often a real Ctrl-C or a heap-limit kill lands in the window. The window runs from the return of `code:load_binary/3` to the end of the source store and includes `activate_module/2`, whose hot reload waits up to 5 s per actor and which calls into the class and compiler processes, so it is not a few instructions wide. The same shape applies to any path that stores source after a load (file load, reload, protocol install, rename), because they share `load_binary_scoped/4` and `store_class_source/2`; the test covers only the method-save path, and BT-5923 asks for the other call sites to be covered by the fix.

**Consequence for this ADR.** The recommended design stops a caller-side kill from reaching an install (the job is not a child of the caller) and repairs a crash inside one (journal and recovery rule). Stage A1 alone fixes BT-5923.

## Decision

### Owner decisions (2026-12-09)

1. **A1 is accepted and is done first.** A1 is the unkillable supervised install job, with the journal and roll-forward recovery from the point `code:load_binary` returns. It fixes BT-5923. Two conditions apply:
   - **(a) Own memory bound.** The job runs outside the eval heap limit, so it gets its own memory bound (a `max_heap_size` on the job process, reported as a structured error), alongside the existing 30 s compile budget and the job deadline.
   - **(b) Explicit interrupt notice.** When an interrupt arrives after the install has committed, the REPL and MCP response says so: the edit landed despite the interrupt. It is a distinct, additive field and message, not a generic `interrupted`.
2. **Reserved decision 1: single writer (A2) instead of per-class parallel edits is accepted in principle.** Implementation stays gated on the ADR's measured critical-section p99 target and on the audit of edit entry points reachable from process-bound class selectors. It is not built until that measurement passes. If the measurement fails, G (prepare in the caller, commit under a short writer) or C (per-class writers) is chosen instead, recorded in this ADR.
3. **Reserved decision 2: protocol-visible ordering.**
   - **W6 is accepted:** an interrupted edit may still land, with the explicit notice in 1(b).
   - **W9 (immediate same-socket interrupt) is opt-in only.** The default ordering stays as today. MCP gets nothing from it until its client correlates replies by request `id`. That is a follow-up.
4. **Part B (per-request jobs) is accepted, opt-in, and sequenced after A1.**
5. **A2 (the single-writer edit executor) is approved to build, 2026-12-09.** The BT-5929 gate passed on latency (see [A2 gate results](#a2-gate-results-bt-5929-2026-12-09)): T1, p99 of one edit with live actors, was 124 / 145 / 184 ms against 250 ms at 135 / 535 / 935 loaded classes; T2, p99 with four editors sharing one writer and 200 ms think time, was 308 / 360 / 401 ms against 1000 ms. The owner **accepts the throughput cost the gate recorded**: with four concurrent editors, one writer gives 11 / 9 / 8 edits/s where today's per-class locks give 37 / 30 / 27, about a third. Alternative G (prepare in the caller, commit under a short writer), which the numbers support as the cheaper way to keep both properties, is not chosen. The class-process submitter rule (BT-5942) is an acceptance criterion of the executor. The work is Linear BT-5930, cut as BT-5952 (A2.1: executor core, class-process rule, method save and remove) to BT-5957 (A2.6: delete the class lock, interleaving corpus).

### Recommendation

**Adopt in stages, each justified by its own evidence, and gate the biggest stage on measurement.** An adversarial review of the first draft of this ADR made the case that the cheap stages deliver most of the value; the evidence supports that, so the recommendation is staged rather than all-at-once.

| Stage | What | Why now / why gated |
|---|---|---|
| **A1** | An unkillable commit section. **A1a:** the class-locked critical section (stored-source read, compile, load, activate, store, ChangeLog) runs in a supervised job that is not linked to its caller, with the caller-context snapshot. **A1b:** a journal and the recovery rule for a job that dies. | A1a fixes BT-5923 for every caller-side kill (interrupt, heap limit, `cancel-tests`, requester death, shell stop). A1b repairs a job that dies anyway. Medium to large (see the phase table): a lock-holder move, nine `store_class_source` call sites, caller context and a journal. Adopt. |
| **B** | Per-request jobs: every request is a job process keyed by its `id`, so `interrupt {target}` cancels any op and the WebSocket process never runs an op. | Fixes ops that block the socket and the three cancel mechanisms. Independent of A. Adopt. |
| **A2** | One supervised single-writer executor with a journal, replacing the class lock's seven modes. | Removes the lock zoo, but moves long steps (hot reload, the whole-world index build) into one global critical section. **Gated** on two things done before acceptance of this stage: the measured p99 of the critical section with live actors, and the audit of edit entry points reachable from process-bound class selectors. Either result can change the design (see "Alternatives G and H"). |

A1 and B can ship in either order. A2 is not needed to fix any reproduced bug; it is a simplification whose cost is the loss of per-class concurrency, and that trade is the owner's (reserved decision 1).

The recommendation is mine, with evidence below. Where the issue reserves a decision to the owner, I give options and mark a default, and the owner chooses.

### Part A: one owner for edits

#### A1: the unkillable commit section

A1 has two parts that can ship separately: **A1a, an unlinked job**, and **A1b, the journal and recovery rule**. A1a alone removes the interrupt, heap-limit and `cancel-tests` kills; A1b repairs the rest.

**Job boundary.** The job is the whole class-locked critical section, not only load → activate → store → ChangeLog: the lock also spans the read of the stored source and the compile (`with_module_classes_locked`, BT-5415, called from `reload_method_definition/4`, `install_class_method/9` and the other entry points). The job therefore starts at the lock and includes the compile, which carries the compiler server's 30 s call budget. Consequences the owner should know: Ctrl-C no longer stops an in-progress `Class >> sel =>` compile; the job runs outside the eval heap limit, so what bounds it is the compiler budget, a job deadline and the job's own memory bound (owner condition 1a), not the eval limit; the lock holder is the job, not the caller.

**Caller context is an A1a dependency**, not a later phase. The job runs outside the caller's process, so it needs the caller-context snapshot (author, changelog-warning delivery, group leader; see "Caller context, passed explicitly") from the first step. The REPL path takes its author from the evaluating process (BT-5805, `beamtalk_repl_loader`).

A job is started by a small supervisor under `beamtalk_workspace_sup` (`simple_one_for_one`, `temporary`), not linked to the eval worker, a WebSocket handler or a class process. The caller waits with a monitor on the job; if the caller dies, the job carries on and its reply is dropped. A wrapper process monitors the job and applies the **recovery rule** (below) if the job dies without finishing. `load_file` and `load_source` install from inside the shell gen_server rather than an eval worker: an eval interrupt does not reach them, but `close` or a shell stop does, so they get the same wrapper.

A1 is Option B ("guard only") plus the recovery rule. It changes who holds the class lock, so it is not "the same code either way" as an executor, and the first implementation issue must cover it.

#### A2: `beamtalk_workspace_edit_executor` (gated)

A gen_server under `beamtalk_workspace_sup`. It uses A1's job process; what it adds is the queue and the removal of key-based locking.

```erlang
%% The one entry point for every path that installs code or writes stored source.
-spec run(Edit :: #{keys := [binary()], author := {binary(), human | agent},
                    wait := infinity | {deadline, pos_integer()} | no_wait},
          Fun :: fun((edit_ctx()) -> Result)) ->
    {ok, Result, Warnings :: [binary()]} | {error, #beamtalk_error{}}.
```

- **One writer.** Edits run one at a time, first come first served. `keys` is no longer a lock set. It names the classes touched, for the queue (the "waiting for edit of `Foo`" message), for logging, and for the one place that needs to know (see ClassBuilder below).
- **The edit runs in a job the executor spawns and monitors**, not in the caller. Killing the caller cannot stop the job part-way; at most it drops the reply.
- **The executor monitors each submitter** and drops that submitter's edits that have not started. Without this, an interrupted eval's queued edit would land later, which is worse than W6. A deadline expiry removes the edit from the queue in the same step.
- **Author and warnings are arguments and results**, not process-dictionary reads (below).
- **No workspace running.** With no executor running (a unit test, or a node without the workspace supervisor), `run/2` runs `Fun` inline, as `with_class/2` does today when its server is not running. In the spirit of the repo rule against image mechanics (`AGENTS.md`, "No image mechanics"; `docs/beamtalk-principles.md` §4: behaviour should not differ between the REPL, `beamtalk run`, `beamtalk test` and releases), kill semantics should not differ either, so A1's job wrapper is used in that mode too.

```beamtalk
// REPL: the author is the session's; it is passed to the executor, not read from the worker
Foo >> doubled => self.v * 2
// => Foo>>doubled
```

#### What disappears, what stays

| Today | With the executor |
|---|---|
| `with_class`, `with_classes`, `with_available`, `with_discovered`, `with_discovered_payload` | gone: one `run/2`. The "discover the key set under the lock and widen until stable" loop exists only because the key set must be known before the lock is taken; with one writer there is no key set to get wrong |
| `with_free/3` shared mode and `{class_lock_shared_holder, …}` | gone: sibling `ClassBuilder` registrations simply queue (see the 5 s question below) |
| `{class_lock_order, …}` and the canonical-order rule | gone: there is only one lock |
| `{class_lock_busy, Key}` as an ordering refusal | gone. It is replaced by one backstop, `edit_queue_timeout`, for a caller with a deadline, and for the unavoidable case in "Re-entrant edits" |
| the lock server forgetting every lock on restart | gone: the executor's queue is its own state, and its journal is replayed in `init/1` |
| `beamtalk_repl_loader_support:with_module_classes_locked/2,3` and its busy-callback plumbing | gone from every entry point |

What the new single place must keep is the property the locks were added for (BT-5415, BT-5724, BT-5743): a read of stored source, the compile and the load are one critical section, so concurrent saves neither fail with `not_purged` nor drop each other's method.

#### The ClassBuilder 5 s deadline (`no_wait` / `{deadline, Ms}`)

A `ClassBuilder` registration runs inside the builder actor's 5-second call (`beamtalk_class_builder:register_locked/4`, BT-5844). It must not wait behind a long edit. The executor keeps one non-waiting mode: `wait => no_wait` answers `{error, #beamtalk_error{kind = load_error}}` ("Class X is being changed by another edit, try again") when the executor is busy, and `{deadline, Ms}` does the same after waiting that long. This is the old `with_free/2` semantics for exactly the callers that have a deadline. What does go away is the shared superclass hold (BT-5858): two registrations of subclasses of one superclass no longer need to share a key, because they no longer contend on keys. They contend only on the single queue, and a registration is short.

The cost: a registration can now be refused while an unrelated class's edit is running, where today it is refused only when its own class or superclass is locked. Per BT-5844's own rationale the refusal is "nothing changed, try again", and registrations are rare compared to method saves. The owner should confirm this is acceptable (it is part of reserved decision 1).

#### Re-entrant edits

Today re-entry is by process identity: a process that holds a key may take it again (`held/0`). The executor keeps the same rule at job granularity: code running in a job that calls `run/2` runs the nested `Fun` inline (the executor answers `current_job() =:= self()`; it never blocks on the job, so the question is always answerable).

Two cases are not covered by identity, and the second is **wider with a single writer than it is today**:

1. **An edit issued from a class process.** Class methods run in the *caller*, not in a class gen_server (ADR 0109, block-scoped class methods run blocks in the caller; ADR 0142, the class process owns only class state), so `removeFromSystem` and `ClassBuilder` code reached from an eval or a request submit normally. Only process-bound selectors (`new`, `spawn`, `startLink`, …) run in the class gen_server. Moving `Fun` into a job also breaks the self-call short-circuits in the class process (`ClassPid =:= self()` in `beamtalk_object_class:class_name/1` and others): code in the job that asks the class process for something while that process is blocked inside `run/2` waits on a process that waits on the job. **The audit of which edit entry points are reachable from a process-bound selector is a gate for A2, done before acceptance, because its result can change the design.** A candidate rule if some are: a submitter that is a class process is granted the executor's exclusion and runs `Fun` in its own process, as it does today.
2. **A job that synchronously calls a process that then submits an edit** (job → process → `run/2`). With key locks this deadlocks only when the key is the same; with one writer it deadlocks for any key. The backstop is a deadline: a `run/2` from a submitter that is not a request job (a `ClassBuilder` actor, a class process, a recheck worker) defaults to `{deadline, 30_000}`, aligned with the compiler server's call budget, and fails with `edit_queue_timeout`. A request job instead waits until cancelled, because Part B makes it cancellable. This is a safety net and not a design feature.

**Superseded (2026-12-27, BT-7200): constructors have no process of their own.** A constructor runs in the process that calls it, so an edit it makes inside another edit runs inline in that job, like any nested edit. The note below describes the time before.

**Note (2026-12-23, BT-6714): a constructor that edits while an edit waits for it.** A constructor can run in its class's constructor owner (ADR 0167 §4), so an edit that calls it waits for another process, and an edit that the constructor makes would queue behind the edit that waits (case 2). This one is known: the owner has the pid of its caller. The executor starts that edit at once, as an install job of its own, with its own journal and recovery, and admits the next edit only when both are over. An interrupt of the outer edit cancels both or neither. Case 2 stays for any other process: the inner edit waits until the outer edit's call times out, or until the job's deadline (`install_job_deadline_ms`, five minutes) ends the outer edit.

**Note (2026-12-24, BT-6714): case 1 is gone.** There is no class process (ADR 0167), so no edit can come from one, and the class-process submitter rule ("Fix for the self-edit hang", below) is deleted with it. What is left of the case is the constructor of the note above.

#### Atomic or recoverable? Recoverable

An in-process install cannot be made atomic: `code:load_binary/3` has no undo (the previous binary becomes "old code" and a following load purges it), and the stores (code server, class gen_server, `beamtalk_workspace_meta`, the ChangeLog, the signature store) are separate processes. So:

1. **Prevent the common cause (A1).** The job is not killable by an eval interrupt, the eval heap limit, `cancel-tests` or a dying requester. The last two matter: `load-tests` installs code, `cancel-tests` kills the run (`beamtalk_repl_test_runs`), and the run is also killed when its requester dies.
2. **Recover from the rest with a journal and a progress marker.** The job records its progress in a journal that **outlives the process that owns the queue**: an ETS table owned by a supervisor child with an heir (A1: the job supervisor; A2: owned by `beamtalk_workspace_sup`, not by the executor), so an executor crash does not erase it. `workspace_meta` is the alternative home if a disk-backed journal turns out to be needed; a node crash needs none (below).

   An entry holds one or more steps, since protocol fan-out, rename and `load-project` span several modules. Each step: classes, module, `beam_lib:md5(Binary)` (the value `code:module_md5/1` compares against, not `erlang:md5/1`), the merged sources, `MethodInfo`, the signature-capture outcome, and a marker.

   **The markers follow what is live, not what the code calls a step.** The class is live as soon as `code:load_binary/3` returns (its `on_load` runs `register_class/0`), so the markers are: `journaled` (before the load) → `loaded` (`load_binary` returned; class live; hot reload not started) → `activating` (`activate_module` entered; hot reload may be part-way) → `activated` → `stored` → `logged`.

   **Recovery rule**, run in a fresh job when the job that owned an entry dies (and, after an executor restart, before any new edit is admitted: the executor waits for every orphan job's `DOWN` first, so a restarted executor never overlaps a survivor):

   | Marker when the job died | Action |
   |---|---|
   | `journaled` | the job may have died inside `code:load_binary/3`, so do not assume nothing loaded. Compare `code:module_md5(Module)` with the journaled md5: equal means it loaded, so continue as `loaded`; different means nothing took effect: `rollback_signature_generation`, drop the entry |
   | `loaded` or `activating` | the class is live with the new method, so **roll forward**: run `activate_module/2` once, then store the journaled sources and emit the ChangeLog entry. Activation cannot fail to register the class (BT-6923): the load did that, and a load whose registration fails is a failed load (BT-5015) |
   | `activated` | store the journaled sources, then emit the ChangeLog entry (best effort, as today) |
   | `stored` | emit the ChangeLog entry |
   | `logged` | nothing. Autoflush and recheck are best effort and are not repeated |

   **Idempotency, stated.** The rule relies on re-running `activate_module/2` after a job died inside it. It does not register the classes again (BT-6923); its announcement and bookkeeping can be repeated. Hot reload is built for a reloader that died: the suspend/change/resume sequence runs in its own worker, a reload that finds a migration in flight waits behind it, and the next reload re-suspends and retries from the old shape version (`beamtalk_hot_reload`, BT-5084). That is evidence, not proof that a repeat cannot migrate an instance twice, so A1b has a gate: a test that kills a job during hot reload and recovers, with actors alive, and asserts each instance's state migrated exactly once.
3. **A node crash needs no rule:** loaded code is gone with the node, and the stored source is rebuilt from the project files on the next load. (Verify in the first implementation issue that `metadata.json` is not trusted over disk after a crash.)
4. **Shutdown.** The job supervisor's child spec gives a running job a shutdown period to finish before it is killed. A job killed anyway leaves a journal entry that the next supervisor start replays only if the ETS owner survived; otherwise point 3 applies.

Roll forward rather than back, because the code is already live and running actors may hold references to its closures (the comment in `load_recompiled_method/8` makes the same argument for autoflush). Rolling back is not available: the class is live from the load, and `code:load_binary/3` has no undo.

Alternative considered: a disk journal. Not recommended: the failure being fixed is an in-process kill, and a node crash needs no recovery by point 3.

#### Caller context, passed explicitly

A job does not inherit its caller's process dictionary or group leader. Everything the install reads from the caller has to be listed and passed. Found so far:

| Caller-side state | Where it is read | How the job gets it |
|---|---|---|
| Author stamp `'$beamtalk_author'`, `'$beamtalk_author_kind'` (set per op by `beamtalk_repl_ops_edit:with_author/2`) | `beamtalk_refactor_support:current_author_context/0` | read once in the submitter, passed as `Edit.author` |
| Session author in `beamtalk_session_meta` (BT-5842), and the propagated author carried in by an actor message or `fork` (BT-5863) | `beamtalk_refactor_support:session_author/0` | resolved in the submitter into the same `Edit.author`; the job never consults a dictionary |
| ChangeLog warnings queue `'$beamtalk_changelog_warnings'` / `'$beamtalk_changelog_eval'` | `note_changelog_result/1` | returned in `run/2`'s reply; the eval-side queue (`with_changelog_warnings/1`) stays as the eval worker's own delivery. `load_file`/`load_source` collect warnings in the shell gen_server (`load_reply/3`), so they take the reply too |
| Session context seeded into the worker (`seed_session_context/3`) | primitives such as `Session current` | not needed by the install; the job does not read it. A test pins this |
| Group leader and IO capture | output from an install (recheck notices, warnings written to the Transcript) | the submitter's group leader is passed and set in the job, or output goes to the reply; decide in the first implementation issue |

The install functions already take `Author, AuthorKind` explicitly (`install_method/8,9` and `MethodInfo`); only the primitives that reach `current_author_context/0` need the new argument. A lint added with the change (`just lint-banned-patterns`) should fail on a new `erlang:get('$beamtalk_author'` or `'$beamtalk_changelog_` read outside the submitting-side helper. One helper that snapshots this context in the submitter is the single source for the table above.

### Part B: per-request jobs

Every request on a socket becomes a job process, supervised per connection, registered under the request `id` (per session, since `interrupt` can arrive on another connection):

```json
{"op": "flush",     "id": "msg-021"}
{"op": "interrupt", "id": "msg-022", "target": "msg-021"}
```

- `interrupt {target}` kills the **request job**. If that job is waiting on an edit job (A1/A2), the edit job continues and the edit lands; if it is executing its own work (a test run, `load-project` compile), the work stops.
- The WebSocket process only decodes, routes and writes frames. It never runs an op, so it can push at any time and a cancel is never stuck behind a running op's code. This removes the slow-op-in-the-socket-process shape for every op. It does **not** by itself move the rendering of an eval result, which is the actual BT-5906 site: `beamtalk_repl_json` renders the value in the WebSocket process on `eval_done`, under `beamtalk_actor_print:with_budget` (a 250 ms budget, up to 5 s per result, #6167). Moving rendering into the job is the step #6167 deferred; this ADR leaves it as an option and does not claim it.
- **Default ordering is today's.** `eval` and `run-entry` stay asynchronous; every other op is answered in the order it arrived, even while an eval runs (today `handle_eval_async/3` returns at once and later frames go to `default_protocol_op/3`). For a client that has not opted in, the connection's non-eval jobs run one after another, so nothing is reordered. **Whether `interrupt` and `cancel-tests` may then jump the queue on the same socket is a separate, protocol-visible ordering change for every client (W9), and the owner decided it is opt-in only (decision 3).** Without the opt-in they wait behind a running op exactly as today, and the second-connection interrupt stays the only way in until the client opts in under W1. MCP gets nothing from W9 until its client correlates replies by request `id` (follow-up).
- `cancel-tests` becomes an alias that resolves its `run` id to a job. `beamtalk_repl_test_runs` already registers each run's process under its id, which is exactly a job registry for one op family; the work is generalising it, not inventing it. `beamtalk_repl_test_stops` (stop-before-start across connections, BT-5826) stays until every client that sends `cancel-tests` from outside the run's connection has moved to `interrupt`.
- **Connection close.** Today the CLI, REPL and MCP stop a test run by ending the client call, and a run dies with its requester (`beamtalk_repl_test_runs`, surface-parity line ~348). Rule: a job for a read-only or cancellable op dies when its connection closes, as test runs do now. An edit job never does (A1/A2): closing the socket cannot split an install.
- **MCP.** The MCP client sends one request at a time behind a socket mutex and takes the first frame with a `status` field, so cancellable jobs change nothing for it until it correlates by `id`. Mapping MCP's `notifications/cancelled` (it carries the request id) to `interrupt {target}` is the natural follow-up, and belongs to the MCP client work, not the server's.
- **Ids.** `docs/repl-protocol.md` requires unique ids only among the evals of shells joined to a session. A registry keyed by `(session, id)` widens that to every op that can be cancelled. Rule: a request whose `id` equals a live job's id is refused with `duplicate_request_id` (W10); clients that never reuse an id in flight, which is every client that correlates by id, are unaffected. Evals keep `interrupt_target_ambiguous` for two joined shells with one id.
- Evals still serialise per session (the BT-5768 queue). Jobs do not change that; they change that *other* ops no longer block behind a socket.

#### Wire-visible changes

This is the list the issue's acceptance criteria ask for. "Compat rule" is the constraint that keeps current clients working.

| # | Change | Who is affected | Compat rule |
|---|---|---|---|
| W1 | **Opt-in only:** several non-eval requests of one connection may run at once, and their responses may interleave. (Default behaviour is unchanged, see Part B.) | VS Code (`workspaceClient.ts` correlates by `id` in `pending: Map<string, PendingRequest>`) is safe. The MCP client is **not** id-matching: `send_once_with_timeout` holds the socket mutex and returns the first frame that has a `status` field, so it relies on one request in flight. The CLI REPL and LiveView facade need checking. | The default stays exactly today's rule. A capability sent in `auth`/`describe` (default off) turns on concurrency. Out-of-order replies already exist today (an eval's terminal frame versus replies to later ops), so id correlation is already required of any client that has an eval in flight. |
| W2 | Streamed output (`out` frames, Transcript) must carry the request `id` of the job that produced it, not rely on "the pending eval". Today `encode_out(Chunk, Msg, <<"out">>)` tags the frame from the one pending message. | VS Code, CLI | Frames already carry `id` for `eval`; extend to every streaming op; no change for clients with one request in flight. |
| W3 | `interrupt {target}` is accepted for any op with an `id`, not only evals. An interrupted non-eval op answers the same `interrupted` error eval answers. | all clients | Additive. Untargeted `interrupt` keeps its present meaning (the session's running eval). |
| W4 | `cancel-tests` kept as an alias of `interrupt` for a run id; its replies (`ok`, `stop_not_recorded`) unchanged. | LiveView Tests pane Stop | Unchanged on the wire; deprecation is a later step. |
| W5 | `eval_busy`: today a second concurrent `eval` on one socket is refused (`handle_eval_async/3` with `pending_eval =/= undefined`; the shell also refuses with `eval_busy` when the session is not joined). | VS Code, CLI | No change by default. Only for clients that opted in under W1, the transport-level refusal may be replaced by the session-level queue; the session-level rule (`eval_busy` for an un-joined session) stays. |
| W6 | An `interrupt` that lands while an edit is in the executor: the request answers `interrupted`, the edit **may still land**. New optional field `details.edit_in_flight: true` on that error. | VS Code, MCP (they show the error text) | Additive field. The owner must accept the semantics (reserved decision 2). |
| W7 | A refused edit (`edit_queue_timeout`, `class_busy`) is the same structured error shape as today's `class_lock_busy` reply. Whether refusals become rarer or more frequent under A2 depends on the measurement that gates it. | all | Same `#beamtalk_error{kind = load_error}` shape. |
| W8 | `describe` advertises the W1 opt-in. | all | Additive. |
| W9 | **Opt-in only (owner, 2026-12-09).** `interrupt` and `cancel-tests` are handled immediately on the same socket instead of waiting behind a running op. | every client that sends them on the connection that is running an op (today none do: the CLI and MCP use a second connection, and the LiveView facade sends `cancel-tests` from a task) | Off by default: they wait as today; only an opted-in client gets the immediate handling. |
| W10 | A request whose `id` equals a live job's id is refused with a `duplicate_request_id` error. | a client that reuses an id in flight | Additive refusal; no correlating client reuses an id in flight. |

#### Surface-parity impact (`docs/development/surface-parity.md`)

Operations not marked `surface-specific` must produce equivalent output across surfaces. When implemented:

- `interrupt` row (line ~267): target now applies to any op, still out-of-band by definition.
- `cancel-tests` row (line ~348): becomes "alias of `interrupt` for a run id"; the sentence "the WebSocket transport serves a connection's requests one at a time, so a stop on the same connection waits behind the run" is deleted for opted-in clients (and for clients that opt in to W9).
- `repl-join` row (line ~346): `eval_busy` wording (W5).
- A new row for the W1 capability.
- `docs/repl-protocol.md` (`interrupt`, `cancel-tests`, framing) and `docs/internal/repl-internals.md` (session state, evaluation flow) are updated in the same PRs as the behaviour.

No surface gets a new op, so the CLI/REPL/MCP/LSP parity matrix has no new row except the capability.

### Session state: derive, do not copy

The issue asks whether per-session `module_tracker` and `loaded_modules` can come from `beamtalk_workspace_meta`.

- `loaded_modules` (`beamtalk_repl_state:get_loaded_modules/1`) has **one reader**: `beamtalk_repl_loader_support:maybe_add_loaded_module/2`, which uses it to avoid adding a module twice. Nothing else reads it. `beamtalk_workspace_meta:loaded_modules/0` already holds the same fact for the whole workspace, written by `beamtalk_repl_loader_activate` (`register_module/2`, with the source path). It can be deleted from the session.
- `module_tracker` (`beamtalk_repl_modules`: name, source file, load time, actor count) has **one reader**: the `list-classes` op (`beamtalk_repl_ops_dev:list_classes_session_tracker/1`, for `source_file` and `actor_count`), which already falls back to an empty tracker when there is no session. The source file is in `workspace_meta`'s `loaded_modules`; the actor count is a registry lookup. `load_time` would have to be recorded in `workspace_meta` or dropped from the display. The shell touches the tracker in more places than that one reader: the `unload_module` handler edits it, `class_removed` and `pending_module_removals` (applied when a worker returns) remove from it, and `remove_from_tracker` is deferred while a worker runs. Those writers go too.

So: yes. Session state becomes bindings, the alias table and the eval counter, and the shell no longer needs pending queues for modules (`pending_module_removals`). A `load_file` during an eval then cannot be lost, because it no longer writes session state. Bindings still need the existing `pending_mutations` path or a move into the worker's reply; that is a smaller follow-up and not required for A or B.

### Should the compiler port own the class hierarchy?

**Recommendation: a separate ADR; this one only keeps the door open.** What the code shows:

- An install builds two whole-world indexes per request: `build_class_superclass_index/0` folds the hierarchy table; `build_class_module_index/0` does two `gen_server:call`s per loaded class (`class_name`, `module_name`) for every class pid. Both are rebuilt for every method save (`install_method_with_source/10`, `precheck_method_with_source/5`).
- A delta channel already exists for part of the data: registering a class casts its metadata to `beamtalk_compiler_server` (ADR 0050 Phase 4, relied on by the comment in `load_recompiled_method/8`). The compiler's ambient `classes` map is that state.
- The cost is O(loaded classes) calls per edit. With a single writer it is paid inside the one critical section, so it matters more, not less, if A2 is adopted. That is a reason to schedule the follow-up soon; it is not a reason to bundle it.

A2 would make it easier: the executor is the single place that builds the indexes, so replacing "build and send the whole world" by "send a delta since generation N" is a change in one module.

### REPL / operator view

```
> Foo >> doubled => self.v * 2        "Ctrl-C lands inside the install"
Interrupted
> Foo >> tripled => self.v * 3
Foo>>tripled
> Foo new respondsTo: #doubled
```

Today the last line can answer `false`: the first save's code was live, its source was never stored, and the second save compiled from the old stored source and dropped it (the reproduced sequence in the finding above). After A1 it answers `true`. The interrupted save reports `Interrupted`, and W6 adds `edit_in_flight` to that error.

## Prior Art

| System | What it does | What translates |
|---|---|---|
| **Squeak / Pharo** | Compile and install run in the process that accepted the edit; every accepted method's source is appended to the `.changes` file, which the image replays to recover edits after a crash | Recovery by replay of a durable record, not atomicity. The roll-forward journal is the in-process version of this |
| **Erlang/OTP code server** | `code:load_binary/3` is serialised through one process (`code_server`) | Single-writer for code load is already how BEAM works; per-class parallelism cannot exceed it |
| **Jupyter** | A separate control channel carries `interrupt_request` and shutdown so they are never queued behind the shell channel's execute requests | Cancellation must not share the path of the thing it cancels. Here: the WebSocket process stays free (Part B) |
| **LSP** | `$/cancelRequest` names a request by `id`; any in-flight request can be cancelled; the server may still finish and must reply | Exactly the semantics of `interrupt {target: id}` plus W6 |
| **Livebook / Elixir** | Cells of one runtime run in order in one evaluator; interrupt stops the cell being evaluated | Evals serialise per session (as here); edits are separate from evals |
| **nREPL (Clojure)** | `interrupt` names the evaluation by `id` and session; the server interrupts that one | The model for `interrupt {target: id}` across all ops |
| **MCP** | `notifications/cancelled` names an in-flight request by id; the receiver may already have finished | The same shape as W6: cancellation is a request, not a guarantee |
| **Newspeak** | Classes live inside module objects rather than one global namespace, so there is no image-wide class table to lock | Little to adopt: Beamtalk keeps a global class registry, so edits still need one owner |

## User Impact

- **Newcomer (from Python/JS):** fewer "Class X is being changed by another edit" errors that read as their fault, and Ctrl-C reaches ops it cannot reach today. Downside: Ctrl-C stops a request, but an edit that has started committing finishes first (W6), which is surprising if they expect Ctrl-C to undo, and a slow commit step such as a hot reload (up to 5 s per actor) cannot be cut short. Mitigation: the `Interrupted` message says when the edit was already committed.
- **Smalltalk developer:** the image is edited by one thing at a time, as in Squeak, and stored source and live code stay together. Downside: they lose per-class concurrency. From a reading of the code it is hardly available today (the compiler port and the code server serialise), but that is unmeasured, and the owner may weigh it differently. Mitigation: the A2 gate measures it first.
- **Erlang/Elixir developer:** one named, supervised process owns code installs and shows up in observer; `sys:get_state/1` on it shows the queue and journal. Jobs are plain supervised processes. Downside: a new singleton that every edit passes through; a bug or a stuck job there stalls all edits. Mitigation: per-job deadline and executor metrics (queue length, job age).
- **Operator:** a lock-server restart no longer silently drops mutual exclusion; the executor's journal is replayed. A slow edit blocks later edits visibly instead of failing them at random. Downside: the same slow edit now delays unrelated classes.
- **Tooling developer (VS Code, MCP, LSP):** W1 to W8 above. The one real risk is W1 for clients that assume one frame stream per socket (the MCP client does); the opt-in keeps them as they are.

## Steelman Analysis

### Option A: Staged: unkillable commit section, request jobs, then a single-writer executor (recommended)

| Cohort | Strongest argument |
|---|---|
| Newcomer | "I pressed Ctrl-C and it stopped. I did not know I needed a second connection." |
| Smalltalk purist | "The image is one thing with one editor at a time. That is how Squeak is." |
| BEAM veteran | "A single process owning code load matches `code_server`; supervised workers, monitors, no hand-built lock manager." |
| Operator | "One queue I can look at, one journal I can replay, no lock state lost on a restart." |
| Language designer | "Deletes three exception kinds and a canonical-order proof, and the invariant becomes structural, not a convention." |

### Option B: Keep per-class locks; add only a guard (A1 alone, with no executor and no jobs)

| Cohort | Strongest argument |
|---|---|
| Newcomer | "It already mostly works; change as little as possible." |
| Smalltalk purist | "Edits of different classes are independent; do not serialise them for no reason." |
| BEAM veteran | "A narrow fix: spawn the critical section so a kill cannot split it. No new architecture." |
| Operator | "Smallest blast radius, easy to roll back." |
| Language designer | "Fixes the one reproduced bug; resist redesign without measured need." |

This is a real alternative and the cheapest, and A1 is exactly it plus the recovery rule. It fixes the divergence but not the socket blocking, the cancel mechanisms or the five-place state, and it leaves the lock zoo, which is a maintenance cost rather than a user-facing defect. If the owner wants only the divergence fixed, A1 is the answer. The job process changes who holds the class lock, so the executor does not reuse it unchanged either.

### Option C: Per-class writer processes (one gen_server per class key)

| Cohort | Strongest argument |
|---|---|
| Newcomer | "Saving two different classes at once never makes me wait or see a busy error." |
| Smalltalk purist | "Classes are the unit of modularity in the image; editing one should not wait on another." |
| BEAM veteran | "Actor per resource is idiomatic; parallelism for free." |
| Operator | "Isolation: a stuck edit of one class does not stall the others." |
| Language designer | "Classes are already processes; make edits a message to the class's own writer." |

Rejected as a first step: multi-class edits (protocol fan-out, module with several classes, rename) still need cross-writer ordering, which is today's `class_lock_order` problem again. The compiler port and `code_server` serialise anyway, so the parallelism is not real. (Both of those are code readings, not measurements.)

### Option G: Prepare in the caller, commit under a short single writer

| Cohort | Strongest argument |
|---|---|
| Newcomer | "Ctrl-C still stops my compile, and my save never waits behind someone else's compile." |
| Smalltalk purist | "An edit is a short, atomic commit to the image, as in Squeak's change application; the slow thinking happens outside it." |
| BEAM veteran | "Optimistic concurrency with a generation check is the BEAM-idiomatic answer to a shared register: no lock, retry on conflict." |
| Operator | "The global critical section is as short as it can be: load, store, log. p99 is bounded by those, not by compile or the index build." |
| Language designer | "It separates what must be serial (the commit) from what need not be (the compile), so A2's cost goes away." |

### Option H: Detect on read, with a source hash

| Cohort | Strongest argument |
|---|---|
| Newcomer | "If something went wrong, the next save tells me instead of silently losing my method." |
| Smalltalk purist | "The image is the truth; a check that live code and recorded source agree is how a Smalltalker verifies a change set." |
| BEAM veteran | "Cheap, local and crash-agnostic: it covers executor crashes and kill sources nobody listed, with no journal to keep honest." |
| Operator | "Turns silent divergence into a visible, countable event, even for failures I did not design for." |
| Language designer | "A single invariant check at the one read of stored source (`get_class_source/1`) replaces a recovery protocol." |

### Option S: Status quo

| Cohort | Strongest argument |
|---|---|
| Newcomer | "I have never hit this." |
| Smalltalk purist | "The image is the user's responsibility; a killed edit is the user's to inspect." |
| BEAM veteran | "Let it crash: the locks are released on `DOWN`, and the next load rewrites the class." |
| Operator | "Nothing to deploy; the bug needs a kill in a window that is rare to hit." |
| Language designer | "Seven lock modes are ugly but each one has a test; do not touch what is tested." |

The rejection of S rests on BT-5923: the divergence reproduced and the failure is silent (a later save drops a live method), which a user cannot easily attribute to an earlier Ctrl-C.

### Tension points

- Operators and BEAM veterans prefer the full executor; people optimising for minimal change prefer B. They agree on the first step (the unkillable install section, A1), which is why it is the first phase and why A2 is gated rather than assumed.
- Smalltalkers will ask about per-class concurrency. The evidence says it is not available in practice (compiler port, code server); the owner may still weigh it differently (reserved decision 1).
- W6 (an interrupt does not undo an edit that has started) will surprise some users and please others (nobody wants half an edit).

## Alternatives Considered

### B: Guard only
As above. Not recommended because it leaves the problems the issue lists under "No single owner" and "Ops block the socket".

### Status quo
Rejected on the evidence of BT-5923; see Option S above.

### C: Per-class writers
As above.

### D: Make the install atomic with a prepare/commit protocol across the three stores
Rejected. It needs an undo for `code:load_binary/3` that BEAM does not offer (old code is purged by the next load), and adds a coordinator that is the executor anyway.

### E: Roll back instead of roll forward
Rejected. The new code is live and may be referenced by running actors; rolling back would reload the old binary under actors that may already hold new closures.

### G: Prepare in the caller, commit under a short single writer (optimistic concurrency)
Compile in the caller, where it runs in parallel and can be cancelled, then have one short writer commit the load, the source store and the ChangeLog only if the stored-source generation is unchanged since the compile; otherwise retry. This keeps the BT-5415 guarantees (no `not_purged`, no lost method) with a much shorter critical section, and it avoids putting the compile and the whole-world index build inside the global queue. The steelman above gives its strongest case; it is the answer if the A2 measurement shows the critical section is dominated by compile and index build. Not recommended as the first step: it needs a generation counter on stored source, a retry policy and a rule for multi-class edits, and the divergence is fixed without it by A1. It is the leading candidate to replace A2 if measurement says A2's critical section is too long.

### H: Detect on read instead of preventing
Record a hash of the stored source with each loaded module and have the next save compare it, refusing or repairing a mismatch. The steelman above gives its strongest case. Not recommended alone: it finds the divergence at the next save rather than preventing it, and "repair" means choosing which side wins, which is the recovery rule again. It is a good complement to A1 (cheap, and it makes the divergence visible to `Workspace` tooling).

### F: Move every op into the shell gen_server
Rejected. The shell is the session's mailbox; running ops there reproduces the socket-blocking problem one level down and makes `interrupt` as hard as it is for the WebSocket process.

## Consequences

### Positive
- The reproduced divergence cannot be caused by an eval interrupt or the heap limit, and a crash inside an install is repaired.
- The lock module's seven modes and three raise-outcomes reduce to one entry point and one backstop error.
- Any op can be cancelled through one mechanism; no second connection is needed for non-eval ops once clients move.
- Session state loses `loaded_modules` and `module_tracker` and the module pending queue.

### Negative
- A2 puts long steps in one global critical section: hot reload (waits up to 5 s per actor, `beamtalk_hot_reload`), the whole-world index build (`build_class_module_index/0` makes two `gen_server:call`s to every class process on every method save), the recheck and autoflush. One busy class process or actor can stall every edit in the workspace, and with the deadline backstop the queued edits of unrelated classes could fail with `edit_queue_timeout`. This is the main reason A2 is gated on a measurement, and a reason to move the index build and the post-commit steps out of the critical section.
- An edit job cannot be cancelled once it has started committing (W6), so a stuck hot reload keeps the writer busy until it times out.
- Edits of different classes no longer run side by side. The benefit of per-class concurrency today looks small from a reading of the code (the compiler port and the code server serialise) but is unmeasured, so it may not be zero, and long recheck/autoflush work inside the critical section would stall everyone. The post-commit steps (autoflush, recheck) should leave the critical section; that needs care because the recheck depends on the compiler's ambient cache being current (see the ordering comment in `load_recompiled_method/8`).
- A `ClassBuilder` registration can be refused when any edit is running (A2).
- W6: an interrupted edit may still land.
- New moving parts: the executor, its journal, and (Part B) a job registry. Each needs tests and a place in the supervision tree.

### Neutral
- `beamtalk_repl_test_stops` stays for a while.
- Wire protocol keeps one-request-at-a-time unless a client opts in.

## Implementation

Phased, each phase shippable alone. `/plan-adr` cuts the issues after acceptance; no implementation happens under BT-5917. Effort is S/M/L/XL as in the issue labels.

| # | Phase | Effort | Components | Tests that change |
|---|---|---|---|---|
| 1a | **A1a: unlinked job.** Run the class-locked critical section, compile included, in a supervised job not linked to the caller; move the lock holder to the job; snapshot caller context (author, warnings, group leader) explicitly. Fixes BT-5923 for caller-side kills. This is the napkin step: it proves the core assumption (a job outside the caller's reach) before any queue exists. | L | `beamtalk_repl_loader_methods`, `_loader_support`, `_loader`, `_loader_reload`, `_loader_newclass`, `_loader_rewrite` | `t_kill_mid_install_diverges` flips to asserting consistency; one kill-point test per `store_class_source` call site |
| 1b | **A1b: journal and recovery rule.** Progress markers, the ETS journal with an heir, the recovery rule, and the hot-reload kill-and-recover gate test. | M | the same loader modules plus the job supervisor | recovery tests for each marker; kill-during-hot-reload with live actors; the `journaled`-marker md5 check |
| 2 | **A2 (gated): executor.** Gate before this phase starts: measure the critical section's p99 with live actors, and audit the entry points reachable from process-bound class selectors; record both in this ADR. One `run/2`; migrate entry points one at a time (method save/remove, file load, reload, protocol install and fan-out, rename/rewrite, `removeFromSystem`, `ClassBuilder`), deleting lock modes as their last caller goes. If the measurement favours it, adopt alternative G instead. | XL | new `beamtalk_workspace_edit_executor`, `beamtalk_workspace_class_lock` (shrinks, then goes), `beamtalk_workspace_callback(_impl)`, `beamtalk_class_builder`, `beamtalk_behaviour_intrinsics` | the BT-5415/5724/5743/5844/5850/5858 race tests (`beamtalk_repl_loader_tests`, `beamtalk_class_builder_*`) are re-pointed at the executor; new journal-replay and crash-in-job tests; a generated interleaving corpus over the lock-mode scenarios they covered |
| 3 | **Explicit author and warnings.** Remove the pdict reads; add the banned-pattern lint. | M | `beamtalk_refactor_support`, `beamtalk_repl_ops_edit`, `scripts/ci/lint-banned-patterns.sh` | author/ChangeLog tests in `beamtalk_repl_ops_edit_tests` |
| 4 | **Derive session module state** from `beamtalk_workspace_meta`. | M | `beamtalk_repl_state`, `_repl_modules`, `_repl_shell`, `_repl_ops_dev`, `_workspace_meta` | `beamtalk_repl_state_tests`, `beamtalk_repl_modules_tests`, list-classes tests |
| 5 | **B: jobs.** Independent of phases 2 to 4; can ship right after phase 1. Registry, `interrupt {target}` for any op, W1 opt-in, W2 id-tagged frames; migrate `cancel-tests` to the registry; update the docs and the VS Code, MCP, CLI and LiveView clients. | XL | `beamtalk_ws_handler`, `beamtalk_repl_ops*`, `beamtalk_repl_shell`, `beamtalk_repl_test_runs/_stops`, clients | `just test-repl-protocol`, the op-payload fixture, VS Code vitest, MCP tests |
| 6 | **Separate ADR** for compiler-port delta sync. | n/a | n/a | n/a |

Single sources of truth touched: the lock key normalisation (formerly `beamtalk_workspace_class_lock:key/1`; `normalize_class_source_key/1` delegates) now lives in `beamtalk_workspace_edit_executor:key/1` (BT-5952), and the class lock calls it; the wire-visible fields (W1 to W8) go into the existing op-payload fixture (`beamtalk_repl_op_payload_examples`, `crates/beamtalk-repl-protocol/tests/op_payloads.rs`), which is the conformance mechanism across Erlang, Rust and TypeScript.

### A2 gate results (BT-5929, 2026-12-09)

Harness, method, noise and raw reports: `benchmarks/edit-critical-section/`. Production code unchanged; measured on `main` after BT-5923 (installs run in `beamtalk_workspace_install_job`).

**The pass target.** The ADR had no number, so the benchmark fixed one before measuring. **The owner should confirm or change it.** T1: p99 of one edit end to end, live actors, at most 250 ms. T2: p99 of an edit with four editors sharing one writer and 200 ms think time (queue wait plus section) at most 1000 ms. Both at every world size.

**Measurement** (moderate load: 140 live actors messaged continuously, about 19M messages per run, none failed; 3 VM runs x 300 edits, n=900 per cell; 4 vCPU, OTP 28, release compiler port; per-run p99 spread in the README):

| Loaded classes | one edit p99 (T1 <= 250) | four editors, one writer (emulated), 200 ms think p99 (T2 <= 1000) | same, today's per-class locks p99 |
|---|---|---|---|
| 135 | 124 ms | 308 ms | 136 ms |
| 535 | 145 ms | 360 ms | 178 ms |
| 935 | 184 ms | 401 ms | 198 ms |

Saturated load (about 230k messages/s, 2 runs, the third was lost) gave lower numbers and also passes (T1 p99 98 / 111 / 135 ms; T2 197 / 166 / 291 ms). I do not know why it was faster; it is not a load-sensitivity result. The whole-world index builds are 1.3 ms p99 at 935 classes. About 70% of the section is the two compile steps (the Erlang-side `compile_core_forms` alone is 56% under trace); load and hot reload with live actors are about 13 ms each.

**Result: the A2 gate passes against T1 and T2.** What the pass hides: the one writer is not free. Per-class locks give 4 concurrent editors 37 / 30 / 27 edits/s at the three sizes; one writer gives 11 / 9 / 8, about a third. So the ADR's "per-class concurrency is hardly available today" (Consequences, Smalltalk developer) is **wrong as measured**: today's locks do run edits to different classes concurrently, and the compiler server and code server do not serialise them here. A2 trades that away; at four editors with think time it costs 170 to 200 ms of p99, inside the target. Limits that matter: trivial synthetic classes (a real class compiles slower; T1 headroom is 65 ms at 935 classes), the one writer is a mutex emulation not an executor, no `load-project`-sized edit was timed, and one machine. Because the compile is about 70% of the section and does not depend on the world, **G (prepare in the caller, commit under a short writer) would cut the section to about 30 ms** and is the cheaper way to keep both properties; the owner may prefer it even though A2 passes.

**Audit: edit entry points reachable from a process-bound class selector** (`new`, `new:`, `startLink`, `startLink:`, `spawn`, `spawnWith:`, `supervise`, `spawnAs:`, `spawnWith:as:`; the `TestCase` `runAll`/`run:` family answers `test_spawn`, so the test body runs in a spawned process and not in the class gen_server).

* The class gen_server's own code (`beamtalk_object_class`, `_read`, `_teardown`, `beamtalk_class_lifecycle`, `beamtalk_class_dispatch`) calls **no** edit entry point; grep finds no use of `beamtalk_workspace_callback`, `beamtalk_class_refactor`, `beamtalk_selector_refactor` or the loader there. So nothing in the runtime reaches an edit by itself from the class process.
* Edit entry points that Beamtalk code can call, and so can run in a class process if a process-bound selector's body calls them: `removeFromSystem` (`beamtalk_behaviour_intrinsics:classRemoveFromSystemByName/1`, `with_class_edit_lock`), class rename (`beamtalk_class_refactor`, `with_discovered_classes_edit_lock`, two sites), selector rename (`beamtalk_selector_refactor`, one site), `ClassBuilder` registration (`beamtalk_class_builder:register_locked/4`, `with_free_class_edit_lock`; it runs in the builder actor, not the class), and `Workspace load:` / the loader entry points (shell and eval processes). Which bodies run in the class process: a user cannot override `new` as a class method on a `Value` subclass in the way I tried (the compiler refused the definition; I did not establish the rule), so I did not reach the case through user syntax. I **did** reproduce it by running the call inside the class gen_server (`sys:replace_state`, the same process context):

| Called from inside class process of X | Result today (BT-5923 on main) |
|---|---|
| no edit (control) | returns, 2 ms |
| `removeFromSystem` of a different class Y | returns, 27 ms (346 ms on a cold first call) |
| `removeFromSystem` of **X itself** | **no completion in 40 s** (the harness's limit) |

The self-edit case hangs today, with the job (not the caller) holding the class lock: the job calls the class process, which is blocked waiting for the job. This is the ADR's re-entrancy case 1 and it is **not caused by A2**, but **A2 does not fix it either**, and it widens: under one writer a class process that submits an edit waits for every earlier edit, and blocks all process-bound sends to its class meanwhile. The "other class" case works today and would still work under A2 when the writer is idle; it can deadlock under A2 when the job needs the submitting class process (the submitter is a superclass or subclass that the hot reload touches).

**Does a single writer deadlock them?** A self-edit from a class process: yes, exactly as it hangs now. An edit of another class from a class process: no, unless the job calls back into the submitter. Neither case is reachable from the runtime's own code. The rule the ADR proposed, that a submitter that is a class process is granted the exclusion and runs `Fun` in its own process, resolves the self-edit case and must be part of the executor's first issue, with a test for it (the probe `reentrancy_probe.escript` is the starting point).

**Fix for the self-edit hang (BT-5942, 2026-12-09).** The class-process submitter rule is in place today, in `beamtalk_workspace_install_job`, ahead of the executor. A caller that is a class process (`beamtalk_class_registry:class_name_for_pid(self())`) runs the locked region in its own process instead of in a job, so the job cannot call back into a process that waits for it. An edit whose locks include the caller's own class (including the classes sharing its module) is refused at once, before anything changes, with a structured `load_error` (`Class X cannot be edited from its own class process`); it would otherwise stop, reload or ask the process that is running it. Every entry point of the audit that takes a job (`removeFromSystem`, class rename, selector rename, the loader's method save and class install, protocol fan-out, reload) goes through `with_classes/2`, `with_available/2`, `with_discovered/2` or `with_discovered_payload/2`, so one rule covers them. The `ClassBuilder` registration lock (`with_free/3`) runs no job and cannot call back, so it needed no change. Tests: `beamtalk_workspace_revert_tests` (`class_process_*`, one per entry point) and `beamtalk_workspace_install_job_tests`. BT-5930's executor keeps the same rule.

**Decision.** A2 passes the gate as defined. Proceed to BT-5930 with: (1) the owner confirming T1/T2 (they are mine); (2) the class-process submitter rule as an acceptance criterion; (3) the owner noting the 3x throughput cost to concurrent editors, with G as the lower-cost alternative the numbers support. No fail occurred, so no fail sign-off is requested; the choice between A2 and G is the owner's.

### Open questions for the first implementation issue
- Which entry points are reachable from a process-bound class selector (re-entrancy case 1)? Answered in "A2 gate results" (BT-5929).
- What is the critical section's p99 with live actors (A2 gate)? Answered in "A2 gate results" (BT-5929): 124 to 184 ms.
- Group leader and IO capture for an install job (caller-context table).
- Does `clear_bindings` / `load_file` during an eval get overwritten when the worker returns? (Read from `handle_call(clear_bindings, …)` and `handle_info({eval_result, …})`; not reproduced. If it reproduces, it is a separate bug and A1, A2 and B do not fix `clear_bindings`.)
- What `describe`/`auth` field carries the W1 opt-in? Answered in "B1 implementation note" below (proposed, pending owner confirmation).
- The issue cites "ADR 0152 and follow-ups". ADR 0152 (Remove Cross-File Extension Methods) bears on which `Class >> sel` forms the REPL accepts, not on the install sequence, so this ADR does not change it. The ADRs that bear on edits and sessions are 0081 (session object, amended by BT-5733 and BT-5768), 0129 (class-side facades), 0153 and 0142 (blocks into class methods), 0082 (ChangeLog), 0105 (signature capture and recheck).

### B1 implementation note (BT-5933, 2026-12-09)

**Proposed, pending owner confirmation. The opt-in field is wire-visible.**

- **Opt-in carrier: a boolean `request_jobs` in the `auth` message** (default absent/false). The server echoes `"request_jobs": true` in `auth_ok` when it was accepted, and `describe` advertises `capabilities: {"request_jobs": true}` (W8) so a client can see support first.
- **Why `auth`, not `describe`.** Ordering is a property of the connection, and the server must know it before the first request is routed. `describe` is an ordinary op served like any other: it could arrive after other requests, and a state change on a stateless discovery op would be the wrong shape. `auth` already carries the connection-scoped switches (`access`, `resume`, `join`, `client`), an unknown key is ignored by a node that predates it (the client then sees no echo and no capability and serves one request at a time), and it needs no new op or state machine. `describe` stays read-only discovery.
- **Scope of B1.** Registry keyed by `(session, id)` in the node-local `pg` scope (`beamtalk_repl_jobs`); every op except `eval`, `run-entry`, `stdin`, `subscribe-logs`, `unsubscribe-logs`, `shutdown`, `interrupt`, `cancel-tests` and `close` (it names its connection by `self()`) runs as a job for an opted-in connection; `interrupt {target}` kills any registered job from any connection (W3); a reused in-flight id is refused (W10); `interrupt` and `cancel-tests` are answered at once for an opted-in connection (W9); a job dies with its connection, except a job that writes (`flush`, BT-6001: `beamtalk_repl_jobs:survives_owner/1`).
- **W6 field name.** The post-commit notice landed in A1 as the top-level `edit_landed: true` (owner decision 1(b)), not `details.edit_in_flight`. A job interrupted while its install has committed uses the same field.
- **W2 needs nothing new today.** Only `eval` and `run-entry` stream, and they keep the one-pending-eval rule and tag their `out` frames with the request id. W5 (replacing `eval_busy`) is not changed.
- **Not in B1:** `cancel-tests` as an alias of `interrupt` and retiring `beamtalk_repl_test_stops`, rendering an eval result in the job, and the client opt-in (CLI, REPL, MCP, VS Code, LiveView; B2, BT-5935 for MCP `id` correlation). Only the Rust `AuthHandshake::with_request_jobs` exists.

### B2 implementation note (BT-5934, 2026-12-10)

- **`cancel-tests` is an alias of `interrupt` for a run id.** A test request job (`test`, `test-all`, `load-tests` with `run`) is also registered under its `run` id (`beamtalk_repl_jobs:start/4`, `beamtalk_repl_test_runs:job_alias/2`). `cancel-tests` records the stop, interrupts the job registered under the run id (a no-op on a connection that did not opt in, which has none), then kills the run's processes. Replies to `cancel-tests` are unchanged. The one visible difference, for opted-in connections only: the stopped test request answers `interrupted` with the job rule's message `Interrupted` and not `Test run stopped`.
- **`beamtalk_repl_test_stops` and `beamtalk_repl_test_runs` stay.** The stop-before-start guard is still needed (a `cancel-tests` on another connection can reach the node before the request), connections that did not opt in (and MCP against a node that predates B1) and the LiveView op-layer path have no job. The retirement condition in the Part B text (every client that cancels from outside the run's connection has moved to `interrupt`) is not met.
- **Client opt-in.** VS Code opts in (it correlates by `id`). The CLI and REPL do not (no `id` correlation; they interrupt on a second connection). LiveView has no WebSocket. MCP opts in under BT-5935 (see the next note); it stops a test run with `interrupt {target}` by request id, so it does not use the alias.

### MCP client opt-in note (BT-5935, 2026-12-10)

- **MCP correlates by `id` and opts in.** `beamtalk-mcp` now runs each socket through one task that routes every reply to the request carrying its `id`, so a reply, an `out` chunk or a push arriving out of turn is no longer taken for the one request in flight. It sends `request_jobs: true` in `auth` and reads the `auth_ok` echo (`AuthHandshake::request_jobs_granted`).
- **Fallback kept.** Against a workspace that does not echo the opt-in (a node that predates B1), MCP serves one request at a time and interrupts over the second short-lived connection, exactly as before. The second-connection path stays as a fallback and is covered by its own test; it is not removed, because an MCP server and a workspace are upgraded separately (the version lock refuses a stale toolchain, but a workspace built before B1 and one after it share a protocol version).
- **Evals are still sent one at a time** on an opted-in socket (the session has one eval slot, W5 unchanged); every other op may overlap.
- **Cancelling.** The `interrupt` tool sends `interrupt {target}` on the same socket for every request in flight, which stops an eval and a test run alike. A request the caller gives up on (a client-side timeout, or a cancelled tool call dropping its future) is stopped the same way, and the socket stays open. MCP uses `interrupt {target}`, not `cancel-tests`; the alias is BT-5934.

## Decisions reserved to the owner

Both reserved decisions are resolved; see [Owner decisions](#owner-decisions-2026-12-09).

1. **Single writer (A2) vs per-class parallel edits:** accepted in principle, gated on the measured p99 and the process-bound-selector audit. A1 and B do not depend on it.
2. **Protocol-visible ordering:** W6 accepted with an explicit post-commit interrupt notice; W9 is opt-in only; the default ordering is unchanged. The MCP `id`-correlation follow-up is tracked separately.

## Implementation Tracking

**Epic:** BT-5926
**Issues:** BT-5923 (A1a), BT-5927 (A1b), BT-5928 (post-commit interrupt notice), BT-5929 (A2 gate), BT-5930 (A2 executor, approved 2026-12-09; parent of BT-5952 to BT-5957), BT-5952 (A2.1: executor core, class-process submitter rule, method save and remove), BT-5953 (A2.2: file load and reload), BT-5954 (A2.3: protocol install and fan-out), BT-5955 (A2.4: rename/rewrite and `removeFromSystem`), BT-5956 (A2.5: `ClassBuilder` registration, keeping its 5 s deadline), BT-5957 (A2.6: delete the class lock, re-point the race tests, interleaving corpus), BT-5931 (explicit author/warnings), BT-5932 (derive session state), BT-5933 (Part B1), BT-5934 (Part B2), BT-5935 (MCP id correlation)
**Status:** Done (2026-12-14): every issue of epic BT-5926 has landed (A1, A2.1 to A2.6, BT-5931 to BT-5935). A1 done; A2 implemented (BT-5952 landed the executor; BT-5953, BT-5954, BT-5955 and BT-5956 moved file load and reload, protocol install and fan-out, rename/rewrite and `removeFromSystem`, and `ClassBuilder` registration (`{deadline, 4500}`, below the builder actor's 5 s call); BT-5957 deleted `beamtalk_workspace_class_lock`, its tests and its supervisor child, and added the interleaving corpus `beamtalk_workspace_edit_interleaving_tests`). A class process takes the executor's slot and runs its edit itself (the "Re-entrant edits" candidate rule); the wrapper that finishes a dead job's install runs its recovery as part of that job's edit. A part-way job (BT-5927) is still recovered by the journal. The class-process backstop is `{deadline, 4500}` (`class_process_edit_deadline_ms`, below the 5 s class calls on both sides) and fails with the same structured busy `load_error` as a `ClassBuilder` registration that waits too long, not a separate `edit_queue_timeout` kind; while the executor restarts with the job supervisor up, `run/2` waits two seconds for it and then refuses with that error rather than run the edit unqueued.

**Note (2026-12-15, BT-6242):** file loads now compile inside the writer. File load, `load-project` and reload (edit kinds 5 to 11) used to compile outside the executor and enter it only to install; they now compile and install as one edit, as method saves and new classes already did. A `load-project` of N files holds the writer N times and releases it between files, so an edit queued behind it runs between two files. The cost is the one this ADR accepted for method saves, measured for loads at p50 about 60 ms, p99 about 0.6 s over the stdlib and examples, and 2.5 to 2.6 s for the largest file (`stdlib/src/system_navigation.bt`), which the owner accepted. The stale-view repair is gone: `recheck_users/3`, `recheck_users_locked`, `warn_recheck_skipped` and the `protocol_snapshot` plumbing.

**Note (2026-12-23, BT-6996, BT-7007):** a flush is one edit of the writer, from reading the ChangeLog to marking its entries as written. It was the one caller in the list under Context that still ran outside it, except when autoflush started it. An edit made between the two was recorded against text or a path that the flush then replaced, so a later flush reported an external edit nobody had made, or a missing file, and wrote nothing. Now that edit waits for the flush. A flush inside an edit (autoflush, or Beamtalk code that an edit runs) is part of that edit. `renameTo:` and `moveClass:to:` read the class's file inside their edit for the same reason. Cost, measured: 200 changed methods in 50 files hold the writer for about 60 ms; each renamed class adds about 57 ms, because it is compiled under its new path (2.9 s for 50 renamed classes in one flush). Other edits wait meanwhile; an edit sent by a class process gives up after 4.5 s with the busy error, as behind any long edit. A flush itself waits for the edits before it, and answers the busy error if the workspace's writer is restarting.

## Migration Path

No Beamtalk source changes. Wire compatibility is by opt-in (W1) and additive fields (W3, W6, W8); a client that never has two requests in flight sees no difference. Internal callers of the lock API (`with_class`, `with_classes`, `with_available`, `with_free`, `with_discovered*`, `with_module_classes_locked`) migrate to `run/2` during phase 2; each mode is deleted when its last caller goes, so no step needs a flag day. The `beamtalk_workspace_callback` behaviour (`with_class_edit_lock`, `with_free_class_edit_lock`) is a runtime-to-workspace contract. BT-5957 removed its shared-mode callback (`with_free_class_edit_lock/3`); `with_class_edit_lock`, `with_free_class_edit_lock/2` and `with_discovered_classes_edit_lock` stay as the runtime's way into the executor, and are renamed with a later runtime clean-up, not here.

## References
- Related issues: BT-5917, BT-5923 (the reproduced bug), BT-5906 (#6167), BT-5415, BT-5724, BT-5743, BT-5844, BT-5850, BT-5858, BT-5728, BT-5826, BT-5768
- Related ADRs: 0081 (session object), 0082 (ChangeLog), 0105 (signature generations and recheck), 0109 (blocks run in the caller), 0129 (class-side facades), 0142 (class process owns only class state), 0153 (remove class variables; Accepted, not yet Implemented)
- Code: `runtime/apps/beamtalk_workspace/src/beamtalk_workspace_class_lock.erl`, `beamtalk_repl_loader_methods.erl`, `beamtalk_repl_loader_support.erl`, `beamtalk_repl_shell.erl`, `beamtalk_ws_handler.erl`, `beamtalk_repl_test_runs.erl`, `beamtalk_repl_test_stops.erl`, `beamtalk_repl_modules.erl`; `runtime/apps/beamtalk_runtime/src/beamtalk_class_builder.erl`, `beamtalk_refactor_support.erl`; `runtime/apps/beamtalk_compiler/src/beamtalk_compiler_server.erl`
- Documentation: `docs/repl-protocol.md` (`interrupt`, `cancel-tests`), `docs/internal/repl-internals.md`, `docs/development/surface-parity.md`
