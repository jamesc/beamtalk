# Actor State Cell: Design Note

How ADR 0137 is implemented. The ADR states the user-level rule (a block
sees the actor's live fields inside the actor and a creation-time snapshot
elsewhere) and the decision; this note holds the mechanism, the verifier
rules, the measurements and the phase detail. Read the ADR first:
[ADR 0137](../ADR/0137-actor-closures-see-live-state.md).

Tracking: BT-4006 (epic), BT-4009 (Phase 2), BT-4010, BT-4020.

> **Status (ADR 0156, BT-5982).** The store/call/reload bracket described in
> §§ 1, 4 and 4b (`SyncedCall`, `UnbracketedUserCodeSend`, the guarded-operator
> loop checkouts, `ensure_write_through`, the exit store) was the lowering used
> before every actor method ran in cell mode. It has been deleted from the
> compiler (`synced_call.rs`, its verifier rules and `Fault` injections are
> gone); those sections are kept as the record of the design and its
> measurements, and are not a description of the code. In cell mode a method
> stores its state in the cell on entry and takes it back out for the reply, so
> there is no bracket to build or verify.
>
> **Status (ADR 0156, BT-5950).** The `Hybrid` loop mode (fields as loop
> parameters), the test-build NLR commit check (`BEAMTALK_CHECK_NLR_COMMIT`,
> `note_unwound/1`) and the `lower_hybrid_field_rebind` lowering are deleted too;
> the passages below that describe them are history. `module_abi` has been 5 or more since (6 with BT-6713, 7 with BT-6714): a module
> of the threaded convention is refused at load, so cell-mode and threaded
> classes never share a hierarchy.

## Current design (ADR 0156: cell-only)

This is what the compiler and runtime do now. Everything marked **Historical**
below describes machinery that has been deleted; it is kept as the record of
the design and its measurements.

- **One home for actor fields.** An actor instance method stores the `State`
  it is given in the actor-state cell (the `'$bt_actor_state'` process
  dictionary entry) on entry, reads and writes fields in the cell, and answers
  the cell (`take()`) for its reply. Nothing threads actor fields through the
  method's locals, so no call that may run user code needs a store/call/reload
  bracket, and there is no `SyncedCall`, no `UnbracketedUserCodeSend` and no
  `Hybrid` loop mode.
- **Closures** at home read and write the same cell; away from home they see
  their creation-time capture (§3, which is still current).
- **Self-sends.** A self-send at home calls the callee with the cell as it
  stands. If the callee raises, the cell keeps the callee's partial writes,
  whatever the send is spelled (`self foo`, an alias, `perform:`, a cascade).
  The earlier rule rolled the cell back to the callee's entry state.
- **`on:do:`** is unchanged: the handler continues with the state from before
  the protected block, and the catch arm stores that state to the cell before
  the handler runs (`OnDoCatch`, `CatchWithoutStateRestore`).
- **`ensure:`** cleanup sees every write the protected code made, including
  those of a callee that then raised (§5).
- **`^`** that reaches an actor method commits the cell as it stands
  (`beamtalk_actor_state:commit/2`: the cell at home, the carried state away).
  There is no test-build check of the cell against the throw's copy.
- **Still threaded.** Locals that a loop, fold or conditional writes thread
  through the `StateAcc` scratch map (the `Bindings` family,
  `VersionPrefix::Bindings`, renamed from `State` in ADR 0156 Phase 4; it
  renders as `State`/`StateAcc` in Core Erlang). The REPL's per-input
  bindings map uses the same family. Value types thread `Self` (`SelfVt`).
- **`module_abi` 5 and later.** A module compiled for the threaded convention (ABI 4)
  is refused at load with `abi_mismatch`, so a cell-mode class and a threaded
  class never share a hierarchy. `threads_actor_state` now means "the class's
  methods are cell-mode methods".

## Background

### The shapes ADR 0133 Phase 3 met

ADR 0133 Phase 3 met the cause given in ADR 0137's Context one shape at a
time, each answered with a compile-time rejection or a runtime guard that
also rejects some correct code:

| Issue | Shape | Response |
|---|---|---|
| BT-3922 (#4426) | Block assigns `self.field` and escapes | Compile error (`WriteKind::ObjectState`) |
| BT-3936 (#4450) | Self-send in a closure changes state, change lost | Runtime `stateful_block_dispatch` (`closure_self_dispatch_state_guard`) |
| BT-3948 (#4444) | Inline-block local in an actor loop body, unbound `StateAcc` | `RESIDUAL_DENY_SET` `InlineBlockLocalInLoop`; deleted by BT-3947 (closure-body frames and the evaluated-block producer) |
| BT-4003 | Self-sending or field-writing fold as an operand in an actor fold body leaks `{Value, State}` or drops writes | `RESIDUAL_DENY_SET` `StateFoldOperandInFold`; deleted by BT-4287 (a producer site of every frame); the narrowed `StateFoldUnsequencedOperand` row (an operand another lowering compiles) deleted by BT-4310 (a producer site of the frame there too) |
| BT-3971 (#4442) | Tier 2 body ending in `[...] value` answers `{Value, State}` | `CodeGenError::UnsupportedFeature` |
| BT-3952 (#4452) | Block reads `self.field`, is stored or passed to a self-send, reads stale | Compile error for every such read |
| BT-3981 (#4448) | Evaluated `[...] value` in an actor leaks `{Value, State}` | `RESIDUAL_DENY_SET` `EvaluatedBlockValue`; deleted by BT-3982 (the block is a producer wherever it sits) |
| BT-3985 (#4455) | Binary and `super` sends to `self` drop the callee's change | Extends the BT-3936 guard |
| BT-3998 (#4463) | Send to a local bound to `self` loses its change | Compile error (`check_actor_self_alias_send`) |
| BT-3988 | `on:do:` in a self-sending closure answers `{Result, State}` | Open |
| BT-3990 | Getter self-send in a block passed to a self-send reads creation-time state | Open |
| BT-3910, BT-3993 | `ensure:` cleanup sees entry state after `^` | Compile error for locals (`report_nlr_out_of_ensure`); fields read stale |

PR #4447 tried a narrow fix. It kept `State` threaded and published it to the
process dictionary on every field write so that closures could read it. It was
closed on 2026-10-20 because the publish had to stay complete forever, and
`fieldAt:` was already a gap. Its review found the general problem: each
lowering that discards a callee's `NewState` (a method-level self-cast, an
aliased self-send, an error arm) left the published copy ahead of the real
one.

### State before ADR 0137

A throwaway probe package, built with a debug build of `main` from
2026-10-20 and run with `beamtalk test`, answered:

| Method body | Expected | `main`, 2026-10-20 | `main` since BT-3998 |
|---|---|---|---|
| `self.x := 5. other := self. other x` | 5 | 0 | compile error |
| `other := self. other setX: 7. self.x` | 7 | 0 | compile error |
| `self bump!. self.x`, then `p x` from outside | 1 | 0 | 1 |
| `b := [self.x]. self.x := 9. b value` | 9 | 0 | 9 |
| `self apply: [self bump]. self.x` | 1 | `stateful_block_dispatch` | `stateful_block_dispatch` |

The first three had one cause. Every generated callback stashes the entry
`State` in `'$bt_actor_state'` (`pdict_stash` in
`gen_server/callbacks.rs`) so that an aliased self-send can take
`sync_send/3`'s Layer 1 path through `self_dispatch/2` instead of
deadlocking. The method's own writes never reach that stash, and what
`self_dispatch/2` writes into it is never read back. BT-3998 made `self foo!` a
real cast and made a state-changing send to a local bound to `self` a compile
error. `self` passed as an argument, or read back out of a collection, can
still lose a write.

An error that escapes a method returns the pre-call `State`. An actor's
`on:do:` continues with the `State` from before the protected block. Phase 1
(BT-4008) moved the runtime callback wrappers in `beamtalk_actor.erl` onto
`beamtalk_actor_state`, which installs the cell, adapts the method's
`{reply, R, NewState}` into it and takes it back on exit. Nothing hibernates.
`format_status/1` (BT-4567) redacts declared secrets and reads no state cell.

## Mechanism

### 1. Thread inside a method, sync at calls that may run user code

> **Historical (ADR 0156).** This section describes the store/call/reload bracket, which BT-5982 deleted. Actor methods now keep their fields in the cell for the whole method (see Current design).

Method bodies keep threading `State` in locals as today. A field read is
`maps:get/2` on the current version and a field write binds the next one,
with no process-dictionary access.

The cell `'$bt_actor_state'`, which every callback already installs, carries
the state across any call that might run one of this actor's blocks, tagged
with the owning actor as `{Owner, Map}`. Before such a call the compiler
emits one store of the current version to the cell; after it returns, one
load into the next version:

```erlang
let _ = call 'beamtalk_actor_state':'store'(State3) in
let R = call 'beamtalk_message_dispatch':'send'(Recv, 'do:', [Block]) in
let State4 = call 'beamtalk_actor_state':'take'() in
...
```

`store/1` keeps the cell's current owner, so a store made while another
actor's state is installed (a nested away `super_send/5`) does not claim that
state for the host process.

A call needs the bracket when it may run user code in this process: a
`value`-family call on a block that is not inlined, a send with a block
argument, an aliased self-send, a send to an in-process object (a value type,
a collection, any non-actor object), an Erlang FFI call, and any primitive or
runtime helper that receives a block or calls a user method. The last group
includes the `on:do:` handler and `ensure:` cleanup runners, `Result tryDo:`
and `protect/1`, the `beamtalk_collection` fold helpers, sort comparators,
`Timer`, and collection primitives such as `includes:` that send `=` to
elements. A send to another actor is bracketed too, because the compiler can
rarely prove the receiver is not `self`. A call that runs a block holding a `^` of
the method as a closure (a `timesRepeat:`, `to:do:` or `whileTrue:` that
carries nothing, `[^2] value`, a closure `ensure:`) is bracketed as well, even
when the block touches nothing else of the actor's: the closure's `^` carries
the cell, so the cell must hold the method's `State` first (ADR 0146 P0,
BT-4524). A call no bracket covers (a conditional's non-Boolean fallback
send, a conditional the compiler does not inline) stores that `State` just
before it instead, through a store-only `SyncedCall` node. The rule holds for
every operand that may be a block, not only literals (BT-4532): a construct
handed a block variable or parameter where it runs a block (`blk value`,
`3 timesRepeat: blk`, `xs do: blk`, `[…] ensure: blk`) runs whatever that
value is as a closure, so it is bracketed like any call into user code.

Three kinds of call need no bracket. A construct the compiler lowers in place
(`ifTrue:`, an inlined `do:`, `whileTrue:`, …) is not a call. An intrinsic or
primitive that can never dispatch to user code needs none: integer
arithmetic and `size` on a list qualify, and `,` qualifies only where every
argument is known to be a string, because it calls `printString` on anything
else. For a binary operator on a receiver of unknown type, `operators.rs`
already emits a guard whose `'true'` branch is the bare BIF and whose
`'false'` branch is the message send; the bracket goes in the `'false'` branch
only, so `count + 1` on an integer pays nothing. The third is a self-send
(§2).

The invariant is: at every bracketed call the cell equals the current
threaded `State`, and the caller reloads after it. Between callbacks the
`gen_server` state is the only copy, and the cell does not exist.

### 2. Self-sends

> **Historical (ADR 0156).** The threaded self-send convention below (pass `State` as an argument, rebind from the callee's answer, bracket an unresolved send) is the pre-cell-only lowering. Today a self-send at home calls the callee with the cell as it stands, and a callee that raises leaves its partial writes in the cell (see Current design). The rule about which self-sends resolve statically to a compiled method still decides the direct-call path.

A self-send whose selector statically resolves to a compiled Beamtalk
method of this actor class, or of a compiled actor superclass, is not
bracketed. It passes the current `State` as an argument and rebinds from the
callee's answer, as today. This covers unary, binary, keyword, `super` and
cascade sends to `self`, in sealed and open classes, with any arguments,
blocks included. A self-send the compiler cannot resolve that way is
bracketed at the call site like any other send. A block passed into a
threaded self-send runs only when the callee evaluates it, and the callee
brackets that evaluation with its own current
`State`, which is the caller's plus whatever the callee wrote before. In
`fire => self.cb value`, a threaded `self fire` passes the caller's `State`;
`fire` brackets `self.cb value`; the block's writes are loaded into `fire`'s
next version; `fire` answers that version. `self twice: [self add: 5]` is the
same case with the block as an argument. Every block runs inside some
bracket, emitted by the method or helper that holds the current version.
Phase 0 measured a bracketed self-send at 1.35x to 1.60x (§7), which is
the reason for the exception.

Methods keep today's calling convention. A compiled method is
`dispatch(Selector, Args, Self, State)` and answers `{reply, R, NewState}`.
The callback wrapper installs the `gen_server` state in the cell so that
closures can find it, runs the method, and returns the state the method
answered. In outline:

```erlang
dispatch_call(Selector, Args, From, State) ->
    Old = beamtalk_actor_state:install(State),
    try Module:dispatch(Selector, Args, Self, State) of
        {reply, Result, NewState} -> {reply, encode(From, Result), NewState}
    catch
        Class:Reason:ST -> {reply, encode(From, {error, ...}), State}
    after
        beamtalk_actor_state:uninstall(Old)
    end.
```

Not every arm of `dispatch/4` leads to a compiled Beamtalk method, even for
a selector the compiler resolved. The other arms each run Erlang code that does not bracket and may run a block, so each goes
through one runtime helper, `beamtalk_actor_state:call_foreign/3`:

- a native method clause (`native:` and `self delegate`, ADR 0056);
- the default arm's hierarchy walk, `beamtalk_dispatch:super/5`, which
  reaches inherited runtime methods on `Object` and `ProtoObject`, the
  reflective `fieldAt:put:` among them;
- the `doesNotUnderstand:args:` fallback.

Phase 2a adds a test that drives every arm of a generated `dispatch/4` and
checks that each one either is a compiled clause or calls `call_foreign/3`.

**The one direct inherited exit (BT-4280).** The default arm asks
`beamtalk_dispatch:inherited_target/2` for a memoised verdict
(derived-cache key `{inherited_target, Class, Selector}`). It answers
`{compiled, Owner, Module}` only when `resolve_owner/2` finds an owner from the
superclass, and the owner's `__beamtalk_meta/0` has
`'threads_actor_state' => 'true'` and lists the selector among its own
methods. The arm then calls `beamtalk_dispatch:invoke_resolved/6` directly,
with no `call_foreign/3`. This is the run-time twin of the static
`CompiledSelfSend` rule (§1): a compiled actor method stores its own threaded
`State` before every call that may run user code and on exit, so it never
relies on the cell being current at entry. The flag comes from the same Rust
predicate, `ClassHierarchy::threads_actor_state`, that decides
`CompiledSelfSend`. Every other answer takes the path above unchanged: `slow`,
and `{value, Owner, Module}`, the verdict for an owner whose methods take no
actor `State` (such as `Object`), which a value type's `dispatch/3` default arm
uses to call that owner's `dispatch/3` directly (BT-4260). Every source
that changes the answer (a method write or
`removeSelector:`, a reload, a class removal) flushes the derived cache. The
`dispatch/4` exit test allows `invoke_resolved/6` only under the
`{'compiled', ...}` arm.

`call_foreign/3` stores `State` to the cell, invokes the fun with it, and
returns the fun's own `{reply, R, NewState}` unless the cell changed during the
call (always on, every build): if the answer is the exact entry state, the cell
holds the only writes (a stored block run by an inherited `Object` method such as
`ifNotNil:` reached through `perform:withArguments:`) and the answer carries the
cell's state; if the answer is a different state and the cell changed to
something else, `call_foreign/3` raises `actor_state_conflict`; an answer equal
to the cell (a compiled callee that stored and threaded the same version) or an
unchanged cell passes through. A native method that runs a block
should still read the block's writes back from the cell
(`beamtalk_actor_state:get/2`) before it answers.

Phase 2b audit of what runs blocks behind a foreign exit: the only inherited
methods that evaluate a caller-supplied block are `Object>>ifNotNil:`,
`ifNil:ifNotNil:` and `ifNotNil:ifNil:` (compiled Beamtalk in `object.bt`; `ifNil:`
never runs its block), plus `perform:withArguments:` reaching them. Both shapes
are covered by `closure_cell_foreign_exit.bt`. No other native method
in the runtime evaluates a block against the actor's state.

The helper does not reconcile the cell with the answer; ADR 0137's
Alternatives Considered says why.

An aliased self-send (`other := self. other x`, `self` passed as an argument)
is an ordinary send and is bracketed. `sync_send/3` sees its own pid and runs
the method through `self_dispatch/2` on the cell, which is current, and stores
the answer back, so it starts from the live state and its writes persist.
`self foo!` is a cast to the actor's own pid and runs after the current
message (BT-3998); ADR 0137 keeps that.

### 3. Closures at home and away

A closure has no threaded `State`. Its field reads and writes go through
`beamtalk_actor_state` (`get`, `put`, and the reflective `fieldAt:`,
`fieldAt:put:`, `clearField:`, `hasField:`). A self-send in a closure reads the cell, calls the method
with it and stores the answer back, as `self_dispatch/2` does. A closure only
runs at home inside a bracketed call, so the cell is current when it starts
and the method that emitted the bracket loads its writes when it returns.

A block is at home when a callback of its own actor is running in the current
process, tested as `Self#beamtalk_object.pid =:= self()` with the cell
present *and owned by that same actor*. While a nested away `super_send/5`
runs, the cell holds the other actor's state, so a host block running inside
the call is away: its reads answer its capture, its writes raise
`actor_state_unreachable`, and its self-sends raise `deadlock_detected`
(the host's callback is blocked in that call, so the send could never be
served). Otherwise away, a field read answers the block's
capture, a write raises `actor_state_unreachable`, and a self-send is a
message to the actor's pid.
If the actor is blocked in the call that carried the block away,
`check_call_stack/2` raises `deadlock_detected` or the call times out, as for
any A→B→A cycle. A block passed to a class method is at home only when the
method is direct-called (ADR 0129 Phase 0b), because only then
does it run in the actor's process. An actor restarted by its supervisor is a new process, so a
block from the old process is not at home in the new one; ADR 0130 could not
use pid equality for classes because a class keeps its identity across
restarts.

A block literal that reads a field binds a capture when it is created. In a
method body the capture is the current threaded `State` version, which costs
nothing. In a closure it is `beamtalk_actor_state:capture(Self, Outer)`,
which answers the cell at home (current, since the closure runs inside a
bracket) and the enclosing block's capture otherwise. Reading the cell from a
method body would be wrong: the method's writes since its last bracket are
only in its locals; Phase 0's two stale-read regressions were reads of the
cell from code that held a newer version in its locals. The capture is
consulted only away from home.

A Tier 2 block (ADR 0041) can write both a captured local and a field. The
local comes back through its `StateAcc` return channel as today; the field
goes to the cell. After the call the caller takes locals from the returned
`StateAccN` and fields from the cell load, never fields from `StateAccN`. A
new `VerifyError`, `FieldReadFromStateAcc`, fails if a lowering rebinds the
actor `State` from a Tier 2 block's `StateAcc`. (Historical: BT-5919 deleted the
Tier 2 stateful-block path and this check with it.)

### 4. One node, one check

> **Historical (ADR 0156).** `SyncedCall`, `UnbracketedUserCodeSend` and the fast-path rules were deleted in BT-5982. Nothing below this heading in this section describes the code.

The bracket is emitted in one place, the send emitter, as one `ThreadedIr`
node, `SyncedCall`, that renders the store, the call and the load together,
as `OnDoCatch` does for its snapshot and restore. A new `VerifyError`,
`UnbracketedUserCodeSend`, fails when a call that may run user code is not a
`SyncedCall`, so a missed sync point is a build failure and never a stale
read. `just verify-threaded-ir` runs it over the stdlib and bootstrap corpus.

The default is "may run user code". A direct self-send (receiver `self` or
`super`) whose selector resolves statically to a compiled method is accepted
whatever its arguments, because every non-compiled arm of `dispatch/4` goes
through `call_foreign/3` (§2). Any other call is exempt only if the
emitter built it from one of two existing sources. Inlined constructs come
from `beamtalk-core/src/state_threading_selectors.rs` and `WellKnownSelector`
(`beamtalk-core/src/ast/well_known.rs`) and never produce a call node. Exempt
intrinsics come from the one table codegen already uses to emit them: the
`'true'` branch of the operator guard in `operators.rs`, and the entries of
`PrimitiveBindingTable` (`primitive_bindings.rs`, built from the stdlib's
`@primitive` pragmas) that carry a new `no_user_code` mark. The mark means
the primitive can never dispatch to user code for any argument, and it is set
in the stdlib source next to the pragma. Every parameter of a marked binding must be a primitive type or a sealed value
type; `build-stdlib` rejects any other parameter type, a block or an open
class included, since either could dispatch to user code. A
primitive that is pure only for some argument types (`,` for strings) stays
unmarked and is exempt only where the type checker shows every argument is a
`String`. The emitter and the verifier read the same mark, so there is no
second list to keep in step. An unmarked primitive is bracketed, which costs
about 10 ns and is never wrong.

**Guarded fast paths (BT-4279).** A third source exempts one *arm* of a
bracketed send rather than the send. When the emitter guards the send with a
test that, when it holds, proves the send runs no user code, the
`SyncedCall` node carries that test as a `FastPath`. It renders as one `case`:
the test's `true` arm answers the fast value and hands the stored `State`
through as the reload, with no store and no `take`; every other arm stores,
runs the whole guarded send and reloads, exactly as the plain bracket. The
node's version step (store to load) is unchanged, so every existing verifier
rule still applies; `FastPathOnUnsplittableBracket` fails for a fast path on a
bracket that has no value or no reload (the store-only self-send form) or a
Tier 2 merge. The bracket decision itself is untouched: a fast path changes
how a bracket renders, never whether a site brackets, and a loop that holds no
whole `State` still brackets at the loop (§4b), never at the site.

Two emitters offer one, each only for the send its innermost window owns:

- **The operator guard** (`operators.rs`): its bare-BIF arm under the
  guard's own test (`is_number`, or number-or-binary for comparisons); and,
  where the true arm is the number-on-the-left coercion `try`/`catch` (whose
  `catch` dispatches a reflected selector), integer `+ - *` under
  `is_integer` on both operands, which never raise. A coercing `/` has none.
- **A typed slot read** (`dispatch_codegen.rs`): a unary send to a receiver
  typed as a tagged Value class that declares a field of that name. The test
  is the exact class tag plus the loaded module's generated `__is_slot/1`,
  which answers `true` only for the selectors whose `dispatch/3` clause is the
  auto getter; the fast value is `maps:get/2`. Because the answer comes from
  the module loaded at run time, a reload that turns the getter into a method
  (which might run a block that writes this actor's fields) is seen at the
  next send, and the send takes the bracketed arm. A module compiled before
  `__is_slot/1` existed fails the export check and is always bracketed.

#4447 needed an un-publish wherever a state change was discarded. Here the
method body is the source of truth between sync points and the cell is the
source of truth across them. Every crossing is either a `SyncedCall` or a
threaded self-send that passes `State` as an argument, and the verifier
checks both.

### 4b. Stateless loops bracket the guarded-operator slow path

> **Historical (ADR 0156).** The whole of §4b is history. The guarded-operator bracket (BT-5982) and the `Hybrid` loop mode (BT-5950) it refers to are deleted, so every paragraph that mentions a bracketing loop or a hybrid loop ("A hybrid loop cannot bracket", "A hybrid loop keeps `PreState`", `lower_hybrid_field_rebind`, `FieldWriteInBracketedLoop`, `StaleReadInBracketedLoop`, `UnbracketedGuardedOperator`) describes machinery that no longer exists.

A loop that keeps its variables in parameters (tuple-accumulator folds,
direct-params counted and `while` loops, the dict and list lowerings) holds
no whole `State`, so the slow path of a guarded operator in its body or
condition (`acc + m`, where `m` is a user object with its own `+`) would run
user code against whatever the cell held at method entry — a stale cell
(BT-4121). Threading `State` through every such loop would close it at the
cost of gate 3. The bracket closes it without threading (BT-4121):

- Before the body and condition lower, the loop pushes a marker
  (`push_guarded_op_loop`, `synced_call.rs`). A walk over the same
  `classify_binary` the send emitter uses decides `will_bracket`, so the two
  cannot disagree; loops whose operators are all statically numeric emit no
  guard, push a no-op marker, and compile byte-identical code to before.
- When the marker brackets, the loop-entry `State` is stored before the loop,
  every field read inside the loop body and condition reads through the cell
  (`take()`), and the loop's exit packs and loads seed from the cell too.
  The fast path is untouched; the slow path runs against a current cell and
  the exit pack loads its writes back.
- A loop nested in another stateless loop's `fun` has no `State` in scope to
  store, so it hands its need to the enclosing marker, whose own walk saw
  the same operators and whose bracket keeps the cell current for both. Its
  exit packs still seed from the cell.
- A hybrid loop cannot bracket: its pre-extracted field parameters advance
  past the entry `State` every iteration, so a store of the entry would be
  stale at once. Mode selection routes a hybrid body carrying a guarded
  operator to the `StateAcc` fallback instead, and a hybrid checkout that
  still reaches the bracket reports loud (below).
- An `on:do:` inside a bracketing loop (directly, or in a stateless loop
  nested in one) snapshots the cell on entry to the protected block and
  restores that snapshot on catch (`CellBoundary::Snapshot`, as in an actor
  closure), because the loop-entry `State` is stale for the slow paths'
  writes (BT-4179). Elsewhere it stores the threaded `State`
  (`CellBoundary::PreState`). A hybrid loop keeps `PreState`: its body runs
  no user code (an operator, self-send or user-code send, handler included,
  routes it to `StateAcc`), and it is never nested in a bracketing loop,
  since no loop that brackets admits a field write in its body (BT-4369,
  below).
- A `StateAcc` loop or fold nested in a bracketing loop (a fold whose body
  holds a parenthesised conditional writing an outer local keeps the
  enclosing loop's direct parameters) seeds its accumulator from the cell
  (`take()`), like the loop's exit pack, not from the loop-entry `State`:
  every store the nested construct makes (a bracket, an `on:do:` boundary)
  would otherwise put that stale `State` back (BT-4179).
- **No loop that brackets admits a field write in its body (BT-4369).** Mode
  selection keeps a body with a field write off the stateless paths
  (before BT-6097, `select_direct_params` and `select_tuple_acc` required
  `!has_state_effects()`; mode selection is now `ModeChoice::select`), so such a loop is a `StateAcc` frame that holds a
  whole `State` and never brackets around the write. The rule is also checked
  independently of mode selection: every field-write lowering calls
  `note_field_write` (`lower_simple_field_write_bind`,
  `lower_hybrid_field_rebind`, the arm and method-body field `Put`s, and the
  dynamic-key writers `fieldAt:put:` and `clearField:`, noted as
  `"<dynamic>"`), which records the write on the innermost loop marker; the checkout that brackets
  reports each one as `FieldWriteInBracketedLoop`, and a loop that does not
  bracket hands them to the enclosing marker, so a write in a nested loop is
  seen by a bracketing ancestor. This is the rule the nested-`StateAcc` seed
  below relies on: a field write a frame holds only in its threaded `State`
  has not reached the cell, so a nested seed taken from the cell would drop
  it. It holds for every scope kind: a direct-params, tuple-accumulator or
  hybrid body, a `StateAcc` loop or fold nested in the region, a conditional
  arm and an `on:do:` body all call the same hook. A write inside an actor
  closure goes through the cell view (`cell_field_write_doc`), is never part of
  the loop's frame and records nothing. (Historical: a source test counted the field `Put` constructions and the hook's callers per file; both went with the hook, BT-5982.) (A self-send, which `fieldAt:put:` and `clearField:` are, keeps a
  body off the stateless paths too, so for those the record is a second guard.) (The test that showed the finding firing under a test-only fault went with the bracket, BT-5982.)
- Each marker records the loop-entry `State`, and each threaded-`State` use
  in its body (an `on:do:` `PreState` boundary, a `StateAcc` seed) is noted
  on the innermost marker. A loop whose checkout brackets reports a use of
  its entry `State` (`CatchWithoutStateRestore` with `PreStateOverLiveCell`,
  or `StaleStateSeedInBracketedLoop`), and a loop that does not bracket
  hands its uses outward. So both rules are checked against the bracket
  decision, not against the gates that chose the shapes.
- An actor closure created inside a bracketing loop captures the cell
  (`take()`) at creation, bound around its `fun`, not the loop-entry
  `State`: run away from home it reads the slow paths' writes of the
  iterations before its creation (BT-4180). A conditional or `on:do:` in a
  plain closure frame (a loop condition) seeds its scratch map from the cell
  for the same reason, and so does the exit pack of a loop nested in the
  region that does not bracket itself (a `detect:ifNone:` in a conditional
  arm): its plan's initial state is the region's entry `State`.

**Read-side backstop (BT-4180).** Inside a *bracketed region* (the body and
condition of a stateless loop whose checkout bracketed, plus everything
lowered inside it, nested loops of any mode included) every actor-state read
source must be the cell. Every site that hands a lowering the state map to
read from — a `self.x` or bare field read, a `^`'s carried state, an actor
closure's creation-time capture, a plain closure's scratch seed or exception
outer state, a nested loop plan's exit rebuild, repack or hybrid
pre-extraction — asks one choke point, `actor_state_read_source`
(`synced_call.rs`), which answers the cell where `guarded_op_take_reads`
predicts a bracket and otherwise records the source it handed out
(`StaleStateUseKind::Read`) on the innermost marker, beside the `on:do:` and
seed uses above. The records travel outward with the marker's other uses and
the checkout that brackets reports each one as `StaleReadInBracketedLoop`,
whatever variable it read: the check compares the emitted source with the
checkout *outcome*, never with the push-time prediction that chose it, so a
drift between the two is caught too. A read in a whole-`State` frame nested
in the region (a `StateAcc` loop or fold) records nothing, since that frame's
state was seeded from the cell and the seed is checked itself. Stores are not
reads: a loop's pre-store, an `on:do:` pre-region `State` and a loop plan's
initial state go through the non-recording `state_var_to_store`, and a source
test (a source test, deleted with the choke point's recording, BT-5982) keeps every other codegen file off the
accessors the choke point is built from. The check is emitter-recorded, like
`UnbracketedGuardedOperator`, rather than a `verify()` tree walk: field reads
are AST-directed `Document`s inside opaque `Statement`/`ValueRef::Doc` nodes
and the bracket itself is a spliced pre-store `Document`, so the IR cannot see
either; typing every read into the IR would be a change of its own.

A new `VerifyError`, `UnbracketedGuardedOperator` (`verify.rs`, kept as a
separate variant for BT-4122), fails the build when a guarded operator
escapes the bracket: a hybrid checkout, an operator the push-time walk
missed (the walk/emitter drift alarm — field reads already lowered against
the entry `State` cannot be covered after the fact), or a nested need with
no enclosing marker. A missed sync point stays a build failure, never a
stale read.

### 5. Rollback and `ensure:`

The rule is ADR 0130 §4's. An error that escapes a callback discards its
writes: the wrapper returns the pre-call state, as today. `on:do:` already
continues with the `State` from before the protected block; its catch arm now
also stores that version to the cell before the handler runs, so a closure or
callee in the handler sees it. The `OnDoCatch` node owns the store, and the
verifier's `CatchWithoutClassVarRestore` becomes `CatchWithoutStateRestore`.
`Result tryDo:` and the other runtime catchers do the same through
`protect/1`. A `^` stores the current version to the cell before the
`$bt_nlr` throw. The actor NLR 4-tuple `{'$bt_nlr', Tok, Val, State}` keeps its
`State` slot, but the slot is not the state of record (ADR 0146, BT-4535).

**The NLR boundary commits the cell.** When a `^` reaches the actor method it
returns from, the method's catch arm answers `{'reply', Val,
beamtalk_actor_state:commit(Self, State)}`. At home `commit/2` is the cell as
it stands: an `ensure:` cleanup's writes made while the `^` unwound are there,
and the throw's own `__local__` keys are dead at the method boundary, so none
is merged back. Away (an away `super_send/5` runs the method in another
process) there is no cell of the actor's, and the commit is the carried
`State` unchanged, as before. Ownership is `at_home/1`'s, decided by process
identity. So a block an actor created and another actor ran (BT-4459), whose
`^` carries the block's creation-time capture, no longer rolls the actor back
to that capture, and a `^` from a block passed to another method of the same
actor keeps that method's inlined cleanup's writes (ADR 0146 R1). An actor a
`^` merely passes through still keeps its entry state, because its callback
exits by the throw. `VerifyError::ActorNlrCommitBypassesCell` rejects an actor
NLR boundary that commits the carried copy.

The cell is the one home of the actor's fields (ADR 0156), so a `^` that
reaches its method commits the cell as it stands: nothing is compared with the
copy the throw carries. (BT-5950 deleted the test-build check that did,
`BEAMTALK_CHECK_NLR_COMMIT` / `actor_nlr_stale_cell`, with `note_unwound/1`,
`store_unwound/2` and `rethrow_from_away/1`, which only fed it. An `ensure:`
cleanup that writes the cell while a foreign `^` unwinds stores with `store/1`
and re-raises the throw as it came; a `^` relayed back from another process is
re-thrown plain.)

`Block>>ensure:` reached dynamically (`perform:`) is a plain catch: its closure
cleanup writes the cell in place and the `^` is re-raised as it came, since the
method commits the cell (BT-4536). The relay that used to resume such a throw
with the cell over its carried state (`refresh_carried/2`, BT-4429), and the
owner stamp it read to tell this actor's state from another's (BT-4448), are
gone. A closure's `^` carries `view/2`: the cell at home, the creation-time
capture away.

An `ensure:` cleanup runs against the cell, which holds every write the
protected code made. On a normal exit, on a `^` and after an error the cleanup
sees them all, including the writes of a callee that then raised, whatever
the callee's shape (ADR 0156 owner decision 3). Before cell-only mode a callee
could hold its writes in its locals when it raised, so the cleanup saw the
state at `ensure:` entry plus the protected body's own lexical writes only; the
cleanup now sees more, and the CHANGELOG lists the change. The next catch
boundary or the callback still discards those writes on an error that escapes.
This fixes the actor half of BT-3910 and BT-3993.

Each `gen_server` callback keeps its own contract. A callback returns the
state its method answered only when it exits normally; on an exception it
returns, or stops with, the state it was called with.

| Callback | User code | Cell | Normal exit | Exception |
|---|---|---|---|---|
| `init/1` | none; `initialize` runs in `handle_continue` (ADR 0078) | not installed | `{ok, State, {continue, initialize}}` | unchanged |
| `handle_continue(initialize, _)` | the `initialize` chain, parent first | installed around the chain, snapshotted before each step | `{noreply, S}` with `S` the last step's answer, after the field check | `{stop, Reason, S}` with `S` the state before the failing step, as today; `terminate:` sees `S` |
| `handle_call`, `handle_cast`, `handle_info`, BT-3968 continuations | one method | around the dispatch | `{reply, R, NewState}` / `{noreply, NewState}` from the method's answer | pre-call state; `handle_call` replies with the error, no-reply handlers follow ADR 0134 |
| `terminate/2` | `terminate:` if defined | around the dispatch | `ok`, cell erased | caught and ignored, as today; cell erased |
| `code_change/3` | none; `beamtalk_hot_reload:code_change/3` | not installed | `{ok, NewState}` | unchanged |
| `format_status/1` | none; `beamtalk_actor_redaction:format_status/2` redacts the class's compiled `secretState` / `secretSelectors` (BT-4567) and the `secretFields` of any value in the status (BT-6812) | not installed | the status map with secret slots, secret-selector arguments and their replies replaced by `"[redacted]"` | fails closed: state, message and log replaced |

## 6. OTP fit

A throwaway `gen_server` (OTP 28) that installs the cell on entry, mutates it
through closures and returns it on exit was used to check the following;
Phase 0 turned the checks into EUnit tests against `beamtalk_actor_state`.

System messages are handled only between callbacks, so `sys:get_state/1` and
`sys:replace_state/2` see the returned state. A `get_state` sent during a
200 ms callback waited for it and got the committed value. `code_change/3`
runs while the process is suspended between callbacks; there was no cell and
it received the `gen_server` state. A callback that crashed the process took
the cell with it, and the restarted process had `init`'s state and no cell. A
callback whose error is caught leaves no cell because `after` erases it. A
`{reply, R, S, hibernate}` happens after the cell is erased; the hibernated
process (`gen_server:loop_hibernate/4`) woke with its state and no cell.
Supervisors see processes and exit reasons, not state. A block sent to another
node is away. Nested callbacks save and restore the cell through
`restore_dispatch_pdict/1`, as they do today.

Erlang style discourages the process dictionary for data that should be
passed as arguments. Here a method body still passes `State` as a value; the
cell carries it only across calls into code that cannot take it as an
argument, and the `gen_server` contract of state in, state out holds exactly.
OTP keeps process-scoped context in the dictionary (`'$ancestors'`,
`'$initial_call'`, logger metadata), and so does Beamtalk (`'$bt_call_stack'`).

## 7. Cost and gates

> **Historical (ADR 0156).** The bracket costs and gates in this section were measured for the design ADR 0137 chose, which ADR 0156 replaced. Read them as the record of that decision; the cell-only measurements are in ADR 0156.

**Sealed actors in cell mode (BT-5994).** A cell-mode self-send lowers to
`beamtalk_actor_send:self_dispatch_cell/3`, which resolves the instance class at
run time. A sealed class cannot be subclassed, so a self-send in one of its
method bodies (not a closure, which may run away from home) is bound statically
instead: a selector the class defines calls its standalone `__sealed_<selector>`
function, an inherited one calls `dispatch/4`, both with the state taken from the
cell (`take/0`) and answered back into it by `sealed_self_reply/2`. The cell
stays the one home of the fields, a raise keeps the callee's writes and re-raises
with the same `'selector'`/`'class'` breadcrumb, and open classes keep
`self_dispatch_cell/3`. Pinned by `crates/beamtalk-codegen/src/core_erlang/tests/sealed_self_dispatch.rs` and
`stdlib/test/sealed_self_send_error_test.bt`.

Phase 0 (BT-4007, #4478) measured a prototype behind a codegen flag, in the VM
on the generated Core Erlang, with `runtime/perf/bench_adr0137_gates.escript`
(added by #4478): medians over 101 interleaved batches on a quiet 18-core
machine (load average 1.5 to 2.3), with `+S 1` and with 18 schedulers.

| Measure | `+S 1` | 18 schedulers |
|---|---|---|
| Field loop, 10 reads + 3 writes, intrinsics only (identical code) | 1.009x | 1.010x |
| Store + load pair, isolated | 7.8 ns | 9.0 ns |
| Bracketed in-process send, added per send | +9.9 ns | +10.4 ns |
| Self-send (~31 ns), bracketed, open and sealed, top level and in a `do:` arm | 1.35x–1.38x | 1.49x–1.60x |
| Self-send, threaded under §2 (identical code) | 0.99x–1.02x | |

An intrinsic-only field loop and a self-send compile to the same code as
today, so their cost is unchanged by construction. A send that may run user
code pays one store and one load, about 10 ns. Entering an `ensure:` and each
field write inside its protected body add one `put`, which was not measured
separately. End-to-end `gen_server:call` runs vary by 1% to 2% between rounds
on identical builds, about 50 ns over ten sends, so they cannot resolve a
10 ns difference. The in-VM figures are the ones to use.

Gate 2 is accepted at 10.4 ns. The sends it adds to are sends to value types,
collections and other objects that may run user code, each at least a
function call plus a dispatch, and the alternative designs either rejected
those programs or cost more on every field access. Phase 2b may skip the
store when no field write happened since the last sync, which removes the
store from read-only stretches; it is an optimisation, not a requirement.

The gates, as Phase 0 left them:

1. A method looping over ten field reads and three writes with intrinsics
   only: at most 1.05x today. Passed.
2. A method making ten in-process sends that each update a field: at most
   10 ns more per send than today. Measured 9.9 ns with `+S 1` and 10.4 ns
   with 18 schedulers, just over the line.
3. Open and sealed actor self-sends to compiled methods, top level and in a
   `do:` arm: the generated call site is identical to today's. Bracketing them
   failed this gate, which is why §2 threads them. Phase 0 measured
   self-sends without block arguments only; with one, the call site is the
   same code by construction.
4. Zero `UnbracketedUserCodeSend` over the full corpus. This is the exit
   criterion of Phase 2a. The prototype left 187 of 511 may-run-user-code
   sends in BUnit actor methods unbracketed (loop bodies, branch arms,
   mutation-threaded statements) and produced two stale reads there.

## 8. Deletion inventory

> **Historical (ADR 0156).** This inventory is ADR 0137's. ADR 0156 deleted the bracket, `Hybrid` and the NLR commit check on top of it; the deletion counts are in the PR descriptions of BT-5949, BT-5982 and BT-5950.

Classified against `main` at `d887c155a` (2026-10-21).

| Deleted | Where |
|---|---|
| `closure_self_dispatch_state_guard`, `CLOSURE_SELF_SEND_STATE_CHANGE_HINT`, `closure_drops_state` (BT-3936) | `dispatch_codegen.rs`, `blocks.rs`, `generator/body_state.rs` |
| `in_state_dropping_closure` on the `super` path, and the binary-selector state drop (BT-3985) | `dispatch_codegen.rs`, `generate_super_send` |
| The actor-field and class-variable halves of `WriteKind::ObjectState`, `outer_state_writes`, `OuterWriteWalker::state_write`, `is_captured_self_field_write` and `Walker::escape_write_of` (BT-3922); the value-type half stays | `block_facts.rs`, `validators/local_threading.rs` |
| `outer_state_reads`, `outer_self_send`, `may_change_actor_state`, `report_stale_read`, `report_stale_self_send`, `Escape::{LaterUse, ActorSelfCall, SelfCascade, CollectionResult}` (BT-3952) | `block_facts.rs`, `validators/local_threading.rs` |
| `check_actor_self_alias_send` (BT-3998) | `validators/class_validators.rs` |
| "cannot assign to field '{name}' inside a stored closure" | `block_analyzer.rs` |
| The actor-state `stateful_block_dispatch` for a callable forwarded to a list op | `control_flow/list_ops/mod.rs` |
| `detect_tier2_self_send`, `scan_class_for_tier2_blocks`, `tier2_method_info`, `tier2_block_params` (unreachable since BT-3922) | `block_facts.rs`, codegen |
| The closure use of `generate_discarding_self_dispatch` | `dispatch_codegen.rs` |

The `testSelfSendStateChangeThrough*Raises` tests (BT-3936) in
`stdlib/test/actor_self_send_hom_test.bt` flip to the correct answers. The
BT-3922 actor, BT-3952 and BT-3998 `@load-error` cases in
`tests/repl-protocol/cases/adr0133_escaping_block.btscript` become loads.
BT-3988 and BT-3990 close.

The oracle (BT-3950) settles the rows that mix actor state with locals. Phase 0
ran it with the flag on and off and every cell agreed, because the matrix
probes local threading and the prototype did not change it, so they are
decided after Phase 2b: `RESIDUAL_DENY_SET` `EvaluatedBlockValue` (BT-3981,
with its PIN-BUGs in `bt3971test.bt` and `bt3939tier2inlined_test.bt`) and the
roughly 15 `DENY_SET` rows marked `stateful`, 11 of them for actors.
(`GroupByValue` is gone: ADR 0133 Phase 3, BT-3912, deleted that residual.)

Phase 2b (BT-4009) result: the generated corpus
(`scripts/gen-actor-closure-matrix.py`, 260 at-home and 6 away cells) agrees with
the rule for every shape it generates, on a BEAM. The corpus leaves out the
shapes the surviving validator rows still reject (an inlined `[...] value` that
writes a field or sends to `self` as a message argument; the local-threading
rows), so those rows stay until Phase 3 (BT-4010) deletes them.

Phase 3 (BT-4010) result: the §8 table is deleted (the BT-3936 guard with its
`closure_drops_state` plumbing, the BT-3985 super guard, the Tier 2 self-send
promotion, the list-op forwarded-state-change error, the actor and class-var
halves of BT-3922, the BT-3952 stale-read rejection, the BT-3998 alias check).
Of the oracle rows: the five `stateful` `DENY_SET` rows are deleted (dead: every
candidate shape is a local-threading producer, accepted before `DENY_SET`);
`EvaluatedBlockValue` and `InlineBlockLocalInLoop` stay (re-measured on a BEAM
with the model on: the tuple still leaks, the loop shape still fails `erlc`
with unbound `StateAcc`). BT-3982 re-measured the `EvaluatedBlockValue` grid
with the row bypassed: every plain-block cell (stored block, FFI argument, block
passed to a method) answered the value, since an actor closure threads no
`State`; only the `State`-threading hosts (method body, arm, `collect:`,
protected body) leaked. It lowers the evaluated block as a producer there and
deletes the row. BT-3990's residuals (getter self-send in a block
passed to a self-send, stored, and nested) are fixed, with `BUnit` cells in
`stdlib/test/bt3990stale_getter_test.bt`; BT-1325's alias tests are restored.

These stay because method bodies and plain self-sends still thread: the
`State` family, the actor frame mode, the `{reply, R, State}` method
convention with the state arms of `unwrap_dispatch_result/1`, the `State` slot
of the actor NLR tuple, ADR 0118's self-send preludes, `strip_local_temps/1`,
and `generate_discarding_self_dispatch` in method bodies (ADR 0118 owns it).
`RESIDUAL_DENY_SET` `InlineBlockLocalInLoop` (BT-3948) stayed; it was about the
actor loop frame (BT-3947 deleted it once the closure-body frames and the
evaluated-block producer lowered every shape). The locals rules stay: the `WriteKind::Local` half of
`Tier2BlockNoReturnChannel` with `Escape::Ffi` (BT-3917), `Passed` and
`Cascade`; `report_nlr_out_of_ensure` and `nlr_dropped_local` (BT-3910,
BT-3993); `reject_last_statement_block_value` (BT-3971) and
`reject_loop_rebind_of_body_local` (BT-3939); the Tier 2
`stateful_block_dispatch` sites in `intrinsics.rs`, `while_loops.rs` and
`exception_handling.rs`; the locals half of
`beamtalk_collection:refuse_writing_fold/3`; and the
`Local` and `SelfVt` families. (`ALLOW_SET`, the other `DENY_SET` rows,
`RIGHT_STATEMENTS` and `MatchArmWrite` were here too until BT-3913 retired
the position check with the rest of ADR 0133 Phase 3.)

## 9. Phase detail

> **Historical (ADR 0156).** These are ADR 0137's phases. The bracket phases (`SyncedCall`, the guarded-operator checkouts) were later deleted by ADR 0156.

**Phase 0 (S, done: BT-4007, #4478).** A prototype behind a codegen flag,
the four gates, the oracle and the OTP checks as EUnit tests. Gate 3 failed
for bracketed self-sends, which led to the self-send exception in §2. The
results are in §7.

**Phase 1 (M, done: BT-4008, #4472).** `beamtalk_actor_state` (`install`,
`take`, `uninstall`, `installed`, `adapt`, `get`, `put`, `has`, `clear`,
`capture`, `protect`), used by every callback wrapper in `beamtalk_actor.erl`
and by `self_dispatch/2`, and the `actor_state_unreachable` error kind. It
was written for the convention before the amendment, where the callback takes
the cell as its new state (`take/0`) and `adapt/1` stores a native's
`NewState` into the cell.

**Phase 2a (L).** Align `beamtalk_actor_state`'s moduledoc and `adapt/1`
with the amended convention: the method's `{reply, R, NewState}` is the new
state. Add `call_foreign/3` (always on: it adopts the cell or raises `actor_state_conflict`), and route every
non-compiled arm of `dispatch/4` (§2) through it, with the test that drives
every arm. Reword the `actor_state_unreachable` hint, which today says a
block "run after the method returned" is away; a block run in a later
message of its own actor is at home. The `SyncedCall` node in `threaded_ir/`
and bracket emission, behind a flag, from the send emitter in
`dispatch_codegen.rs` and the `'false'` branch of the operator guard in
`operators.rs`, with §2's self-send exception. The `UnbracketedUserCodeSend`
and `FieldReadFromStateAcc` verifiers, and an invariant test that no send
`Document` is emitted outside an IR node in actor context, so a send the
verifier cannot see fails the build too. Drive the `UnbracketedUserCodeSend`
count to zero over the stdlib, BUnit, REPL and generated corpora, fixing each
miss in the `ThreadedIr` node that owns the scope. If the count does not
converge that way, stop and report before Phase 2b.

**Phase 2b (L).** Closure field access and closure self-sends go through the
cell helpers, and field-reading block literals bind the capture as in §3.
Tier 2 blocks that write both a local and a field merge as in §3, with a
corpus case. Entering an `ensure:` stores, and field writes inside its
protected body write through. `OnDoCatch` stores its pre-region version
under `CatchWithoutStateRestore`. `^` stores before the throw. The
`no_user_code` mark goes on `PrimitiveBindingTable` entries, set from the
stdlib pragmas and checked by `build-stdlib`. Audit the native actor methods
that run a user block, and make each read the block's
writes from the cell before answering. Optionally skip the store when no
field write happened since the last sync (§7). The exit gate is a generated
actor-field-closure corpus (block shape × send kind × at home or away ×
position), compiled and run on a BEAM, with every case answering what the
rule in ADR 0137 says. Remove the flag and bump the module ABI marker (done in BT-4009: the one marker, now 2; ADR 0153 renamed it `module_abi`).

**Phase 3 (M).** Delete the §8 table and whatever the oracle confirms
after Phase 2b. In `docs/beamtalk-language-features.md`, replace the BT-3922
field sentence and the BT-3952 paragraph under "What Works and What Doesn't",
the BT-3998 alias paragraph under "Explicit Async Cast", and the "MUST use !"
note under "Timer Lifecycle" with the rule in ADR 0137.

**Phase 4 (S).** The `actor-state-abroad` lint with
`@expect actor_state_abroad`, covering field writes, field reads and
self-sends in blocks passed to `Timer`, another actor or a non-direct class
method (ADR 0137, The rule), the amendment notes in ADR 0133 and ADR 0041,
and `docs/agents/expanded.md` § State-Threading Codegen.

#4452, #4455 and #4463 landed as stopgaps because each removed a silent wrong
answer. No new actor-state rejection should be added before Phase 3.

## 10. Pinned rules before the cell-only change (ADR 0156, C1 and C2)

[ADR 0156](../ADR/0156-single-home-for-actor-state-in-compiled-methods.md)
(Accepted) moves actor state to a single home, the cell. These rules hold
under either of its options. They are pinned by
`stdlib/test/bt5946actor_state_rules_test.bt` (fixture
`stdlib/test/fixtures/bt5946pin.bt`, `bt5946sink.bt`) before any threading code
changes (BT-5946). Tests of kept behaviour pass on `main` now and must pass
unchanged in cell mode.

### Exception rules

| Situation | Rule | Pinned by |
|---|---|---|
| `on:do:` catches an error | The handler continues with the state from before the protected block, whether the write was lexical, in a self-send callee or in a `do:` block. The handler's own writes then commit. A protected block that does not raise keeps its writes. | `testOnDo*` |
| `ensure:`, error raised | The cleanup sees every write the code made, whatever the callee's shape. Intended: lexical 7, `viaSelfSend` 9, `viaDoBlock` 9 (ADR 0156 owner decision 3). | `testEnsure*` |
| Error escapes a callback | The wrapper returns the pre-call state; every write of the call, the cleanup's included, is discarded. | `testEscapingError*` |
| `^` inside a protected block | The `^` commits: the method answers the cell, so body writes and the cleanup's writes made while unwinding persist. | `testNlr*` |

**Known change (BT-5949).** Before cell mode, `viaSelfSend` printed **0**: the
callee held its write in its locals when it raised (§5 limit). Cell mode
(ADR 0156 Phase 2, now the default for actor instance methods) makes it 9, and
the aliased, `perform:` and cascade spellings below with it. The pins
(`testEnsureViaSelfSendCleanup` and its three siblings) asserted 0 by default
and 9 under a temporary compile flag while both lowerings existed; they now
assert 9 only, and the CHANGELOG lists the change. `lexical` and `viaDoBlock`
already answered 7 and 9.

**One rule for every spelling (BT-5975, BT-5950).** A self-send at home keeps the
callee's partial writes in the cell when it raises, whatever the send is
spelled: a plain `self foo`, an aliased `other := self. other foo`, the inner
send of `self perform: #foo`, or a cascade to `self`. While both lowerings
existed, codegen marked every cell-mode module with a `beamtalk_cell_mode`
attribute and `beamtalk_actor_send:self_dispatch/2` read it to choose between
keeping the cell and rewinding it to the callee's entry state. BT-5950 deleted
the attribute, the `rewind` mode and `adapt/1`'s error clause: `module_abi` 5
refuses a module of the threaded convention, so every loadable module keeps the
cell. The pins are `testEnsureViaSelfSendCleanup`,
`testEnsureViaAliasedSelfSendCleanup`, `testEnsureViaPerformSelfSendCleanup` and
`testEnsureViaCascadeSelfSendCleanup` (all 9).

**Methods that no longer keep the threaded lowering (BT-5977, BT-5949, BT-5979, BT-5980, BT-5981).**
Cell mode is the default and no method opts out of it any more
(`cell_mode_opt_out` and its `cell mode: ... keeps the threaded lowering`
diagnostic are gone). A list operation whose block writes an outer local no
longer opts out (BT-5980, below). A `^` in a loop body no longer opts out
(BT-5981, owner decision 2026-12-10: a non-boolean conditional receiver inside
such a loop that implements the selector and calls the block now runs the arm,
where the threaded lowering raised `stateful_block_dispatch`; one that does not
understand the selector raises `does_not_understand` in both). A nil conditional whose arm
assigns a local no longer opts out (BT-5980): the arm is a closure, and a
producer right-hand side in a cell closure's local assignment now lowers
through `threaded_expression`, which unpacks the locals the producer packs.
Self slot reflection (`fieldAt:`, `fieldAt:put:`, `hasField:`, `clearField:`)
no longer opts out either (BT-5979): in a cell-mode method (or a closure in
one) it reads and writes the cell through `beamtalk_reflection:read_field/2` on
the state view and `beamtalk_actor_state:put/3`, `has/2` (`has/3` with the
capture in a closure, so `hasField:` never raises away from home) and
`clear/2`.
With no method opting out, aliased and `perform:` self-sends keep the cell in
every module; the `beamtalk_cell_mode` attribute that used to select this was
deleted by BT-5950 (above).
The bracket machinery (`SyncedCall` and its verifier rules) was deleted in
BT-5982.

**List operations in a cell frame (BT-5980).** `flatMap:`, `takeWhile:`,
`dropWhile:`, `partition:` and `sort:` do not opt out. A statement of one of
them whose block writes an outer local is a local-threading producer in a cell
frame (a cell-mode method body, or a closure in one) and, since BT-6008, in a
class or value-type method: its fold packs the locals
it writes into the construct tuple and the statement rebinds them
(`is_list_op_statement`, which `construct_tuple_locals`,
`producer_locals_at_site` and the site registration read). Core's producer
table (`producer_body_arg_index`) is unchanged on purpose: the Phase 0 position
check reads it, and it still rejects a write of these ops in an assignment, `^`
or argument position, for every kind of method. The threaded actor lowering
carried such a write through the `State` map; there is no such map in cell mode.
These ops answer as they do in non-actor code (owner decision, 2026-12-10):
`takeWhile:`/`dropWhile:` stop evaluating at the first false, and `partition:`
answers a `Dictionary`. A block that writes only a field is a plain closure on
the cell. A block that writes an outer local runs the stateful fold, which skips
the block once `takeWhile:`/`dropWhile:` have passed their first false (BT-5997,
`FoldOp::guard_decided`) and answers `beamtalk_list:partition_result/2` from
`partition:`. The fold does this in every frame, so a class or value-type method
matches (BT-6008). `MutationMatrixTest` pins both cases.

**`^` through a cell-mode `ensure:` (BT-5977).** A cell-mode method's
`[blk value] ensure: [self.n := 40]` is a plain `try`/`catch` whose cleanup
writes the cell in place. When a `^` of another method of this actor (from a
block it passed in) unwinds through it, the cell is ahead of the state the
throw carries, and the method that answers it commits the cell (ADR 0146). The
catch re-raises the throw as it came after the cleanup (BT-5950 deleted the
`note_unwound/1` call this catch once made to tell a test-build commit check).
Pinned by `testForeignReturnThroughAnInlinedEnsureCommitsTheCleanupsWrite` and
`testOwnAndForeignReturnsThroughOneEnsureKeepTheCleanupsWrite`, unchanged: the
answer (n is 40, then 20) is the same in both modes.

### Runtime catch sites that carry on after an error

`protect/1` in `beamtalk_actor_state.erl` restores the cell to its value at
entry and re-raises (a `^` passes through). **It has no caller today**, so
every site below that runs user code at home needs a rule. Under cell-only mode
a catcher that carries on would otherwise see a failed callee's partial
writes, which threaded state discarded.

A site matters only if it runs user code in the actor's own process (at home).
Sites that run user code in another process are away: there is no cell of the
actor's, a field access raises `actor_state_unreachable`, and nothing carries
over.

| Site | Runs user code | Carries on with | Rule |
|---|---|---|---|
| `on:do:` (compiled `OnDoCatch`) | at home | the handler | Snapshot the cell at entry, restore it on catch (BT-5948). |
| `beamtalk_result:tryDo/1` (`Result tryDo:`) | at home | `Result error:` | Wrap in `protect/1`: the block's partial writes are discarded, as `on:do:`. `^` passes through. |
| `beamtalk_result:tryDo/2` (threaded) | at home | `{Result error:, StateAcc}` | Already returns the entry `StateAcc`; same rule, no change. |
| `beamtalk_dispatch` (`dispatch/4` try/catch, both arms) | at home | returns `{error, _}` to the callback wrapper | The wrapper returns the pre-call state, so the writes are discarded (rule 3 above). Nothing to add. |
| `beamtalk_class_dispatch` (`apply_class_method_body/7,8`) | in the caller, at home if the caller is an actor | re-raises (`class_send_dispatch/3`) | Does not carry on, so no rule. The caller's own catcher applies. |
| `beamtalk_telemetry` span (`Fun()`) | at home | re-raises | Does not carry on. |
| `terminate/2` callback | at home | stops | Caught and ignored, cell erased (§5). |
| `handle_continue(initialize)` | at home | stops | Stops with the state before the failing step (§5). |
| `Timer after:do:` (`beamtalk_timer`) | away (spawned process) | exits quietly | Away: no cell, no rule. |
| `beamtalk_announcements` handlers (`dispatch_one_veneer`, `gather_replies`) | away (spawned or bus process) | logs the crash | Away: no cell, no rule. |
| `beamtalk_parallel` worker | away | collects the error | Away: no cell, no rule. |
| `beamtalk_actor_print` `printString`, `beamtalk_actor_send` | in the target actor's process | the caller | The caller's cell is untouched; the target's wrapper discards its own writes. |
| `TestCase should:raise:` (`beamtalk_test_case`) | in the test process | the test | A `TestCase` is not an actor: no cell. |

Any new catcher that runs user code at home and carries on must either call
`protect/1` or appear in this table with a rule.

### Evaluation order (C2)

Operands of a send, and the arguments of a keyword send, are evaluated left to
right, and a field read takes the field's value at that point. A send
evaluated earlier in the same expression, a self-send that writes the field
included, is therefore visible to a field read written after it, and not to
one written before it:

| Expression (`x` is 1, `bumpX` adds 10 and answers `x`) | Answer |
|---|---|
| `self.x + (self bumpX)` | 12 |
| `(self bumpX) + self.x` | 22 |
| `self pair: self.x with: (self bumpX)` | 1011 |
| `self pair: (self bumpX) with: self.x` | 11011 |

Today `self.x` is `maps:get/2` on a fixed `State` version, so the order is
fixed by which version the lowering binds. Under cell-only mode a field read is
`erlang:get`, which is impure, and erlc must not be left to pick the argument
order: the lowering makes this order explicit (BT-5948). Pinned by
`testFieldRead*`.
